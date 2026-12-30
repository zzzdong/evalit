# evalit GC 设计文档 (移植自 biujs)

> 状态：**现行**，与 `src/runtime/vm/gc.rs` 对应。契约变更需同步更新本文与 `AGENTS.md`。
> 基于 biujs `docs/GC-DESIGN.md` 精简适配，保留核心不变量与契约。相关历史设计见 `docs/archive/`。

---

## 1. 设计目标

| 目标 | 方案 |
|------|------|
| 精确 GC | `Trace` trait 枚举所有强引用，无保守扫描 |
| 无移动 | 分块 arena，槽地址分配后永不变，`Gc` 可直接解引用 |
| 低开销 | `Gc<T>` = `Copy` 句柄 (8 字节)，`generation` 编码指针高位 |
| 安全 | `slot` debug 断言 + `try_slot` 受控探测，release 不 abort |
| 所有权清晰 | `Heap` 归 `VM` 所有，分配显式 `&mut Heap`，随 VM 析构整片释放 |

---

## 2. 核心数据结构

### 2.1 Slot (堆槽)

```rust
#[repr(u8)]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum SlotState {
    Free = 0,   // 已释放，free list 可复用
    Live = 1,   // 已分配，本轮未标记
    Marked = 2, // 本轮已标记 (可达)
}

pub(crate) struct Slot {
    state: Cell<SlotState>,       // 状态：GC 标记阶段不借用 RefCell 即可读写
    generation: Cell<u16>,        // 代次：每次分配(含复用)递增
    cell: RefCell<Box<Object>>,   // 实际对象
}
```

**不变量 INV-1**：`Slot` 的所有可变字段都是 `Cell`/`RefCell`；状态、代次与对象的写入都只经过
共享引用 `&Slot`，**整个 `Heap` 不持有 `&mut Slot`**（见 INV-6）。

### 2.2 `Gc<T>` (Copy 句柄)

```rust
pub struct Gc<T> {
    ptr: NonNull<Slot>,
    _marker: PhantomData<*const T>,
}

// Send：允许把 VM/Value 整体移动到另一个线程（tokio）。
// 不实现 Sync：RefCell 没有线程同步，禁止跨线程共享 &Gc。

impl<T> Copy for Gc<T> {}
impl<T> Clone for Gc<T> { fn clone(&self) -> Self { *self } }
```

**指针标记 (64 位)**：
- 用户态地址低 48 位，高 16 位存 `generation`
- `tag_pointer(ptr, gen)` / `untag_pointer(tagged) -> (ptr, gen)`
- 标记/去标记用 `ptr.addr()` + `ptr.map_addr(...)` 保留 provenance；**不要** `ptr as usize`
  再 `as *mut Slot` 往返——Miri 会把这种指针当成 wildcard，Stacked Borrows 报
  “no exposed tags have suitable permission”。
- 32 位平台 `generation` 恒为 0 (无高位空间)，仅靠 `state` 保护

### 2.3 Heap (分块非移动)

```rust
pub struct Heap {
    chunks: Vec<Box<Chunk>>,             // 每个 Chunk 自带 Vec<usize> free list；Chunk 地址固定
    worklist: Vec<Gc<Object>>,           // 标记阶段的工作列表
    bytes_allocated: usize,
    next_gc_threshold: usize,
}

const CHUNK_BYTES: usize = 64 * 1024; // 按字节非槽数，适应对象大小变化
```

**为什么 chunks 是 `Vec<Box<Chunk>>`**：`Chunk` 里的 `slots: Box<[Slot; N]>` 是 `Gc` 句柄的
指向目标。若直接 `Vec<Chunk>`，扩容会把已有 `Chunk`（连同其 `slots` Box）搬走；在 Stacked
Borrows 下这次移动等价于对槽位数组的 Unique retag，会让已发出的 `Gc` 句柄（包括存活对象）
失效。把 `Chunk` 固定在外层 `Box` 里后，新增 chunk 只移动 `Box<Chunk>` 指针，槽位数组不再
移动（`gc_handles_survive_chunk_growth_and_collect` 覆盖 2+ chunk、回收与槽位复用）。

---

## 3. 关键契约 (必须遵守)

| 契约 | 说明 | 违反后果 |
|------|------|----------|
| **C1** `Gc` 无 `Drop`、无引用计数 | 释放完全由 `Heap::collect` 控制 | 双重释放或泄漏 |
| **C2** `Gc` **不得活过**所属 `Heap`/`VM` | 随 VM 析构整片释放 | 悬垂指针 UB (release `panic=abort`) |
| **C3** 分配显式接收 `&mut Heap` | `Heap` 归 `VM` 所有 | 隐式全局堆、跨 VM 污染 |
| **C4** 只有分配需要接触堆 | `Gc::borrow` 直接解引用 | 引入锁竞争、失去零开销优势 |
| **C5** `Trace` 精确根协议 | `VM` 实现 `Trace` 枚举所有强引用 | 漏根 → 提前释放 / 保守扫描 |

---

## 4. 分配与回收流程

### 4.1 分配 (`Heap::alloc`)

```rust
impl Heap {
    pub fn alloc(&mut self, obj: Object) -> Gc<Object> {
        // 1. 从当前 Chunk 的 free_list 取槽，或新建 Chunk
        // 2. 从槽位当前 generation 递增（复用也递增，不能清零）
        // 3. 写入对象，state = Live
        // 4. 返回 tag_pointer(slot_ptr, generation)
        // 5. bytes_allocated += size_of::<Object>()
        // 6. bytes_allocated >= next_gc_threshold 时只置 gc_pending，不在 alloc 内回收
    }
}
```

### 4.2 回收 (`Heap::collect`)

```rust
// 通过 VMRoots 分离借用（见下），避免 self 同时被不可变/可变借用
impl VM {
    fn gc_safepoint(&mut self) {
        if self.heap.should_collect() { // gc_pending：分配越过阈值时置位
            // 用 VMRoots 分离借用：state/global/function_cache/env/roots 作为根集合，
            // heap 单独借用，避免 self 同时可变借用的冲突。
            let VM { state, heap, global_object, function_cache, env, roots, .. } = self;
            let mut roots_guard = VMRoots { state, global_object, function_cache, env, roots };
            heap.collect(&mut roots_guard);
        }
    }
}

impl Heap {
    fn collect(&mut self, roots: &mut impl Trace) {
        // MARK: 先 roots.trace(&mut worklist) 把根入队；循环弹出时
        //       Live -> Marked，再展开该对象字段（子引用只入队）。
        // SWEEP: 遍历所有槽，Live -> Free (push free_list)，Marked -> Live
        // 生成阈值更新：live_bytes * 2 (最小 1MB)
    }
}
```

**安全点位置**（`Heap::alloc` 只置 `gc_pending`，**不在** `alloc` 内部触发 `collect`）：

- **基本块/循环回边**：`Jump`/`BrIf` 后、`Ret` 前（函数返回/调用边界）；
- **分配指令把结果写入目标后**：`MakeFuncObj`/`MakeArray`/`MakeMap`/`MakeTable`/`MakeSlice`/
  `MakeStruct`/`MakeEnum`/`Range*`/`MakeIter`（先 `set_value` 入根，再检查 pending）；
- **调用/回调边界**：`Call`/`CallEx` 进入被调帧前、`CallEx` native 结果写回 R0 后、
  `CallNative`/`CallMethod`/`pcall` 结果入根后、续体 `finish_continuation` 写回 R0 后；
- **`Await`**：已就绪结果物化并写回后、等待 host 挂起前；
- **长直线基本块兜底**：每 `GUARD_CHECK_INTERVAL=1024` 步的 `guard_check_slow` 开头先
  `gc_safepoint()`，再执行 step/timeout/memory 检查（因此内存护栏看到的是回收后的 live bytes）；
- **`gc_stress` 测试模式**：用 `const GC_STRESS: bool` 泛型在 `poll_run_value_inner` /
  `run_sync_until_depth_inner` 中保留每指令 `gc_collect_inner()`；正常热循环没有每指令
  GC 检查/分支。

`collect` 清 `gc_pending` 并按存活量重算阈值；`set_gc_threshold`/`set_min_collect_threshold`
同步重算 `gc_pending`。分配点安全点必须在结果已写入寄存器/栈（或续体结果已写入 R0）之后：
`Heap::alloc` 内部不能回收，因为 `MakeEnum` 刚从数据栈弹出的字段、续体刚构造的 Rust `Vec`
等值此时只在 Rust 局部变量里，尚未成为 GC 根。

---

## 5. 句柄探测双轨制

```rust
impl<T> Gc<T> {
    /// 正常路径：debug 断言保护，release 直接返回槽
    fn slot(&self) -> &Slot {
        let (ptr, handle_gen) = untag_pointer(self.ptr);
        let slot = unsafe { &*ptr.as_ptr() };
        debug_assert!(slot.state.get() != SlotState::Free, "use after free");
        debug_assert_eq!(handle_gen, slot.generation.get(), "stale Gc: generation mismatch");
        slot
    }

    /// 弱容器/ephemeron 路径：受控返回 Option，不 panic
    pub(crate) fn try_slot(&self) -> Option<&Slot> {
        let (ptr, handle_gen) = untag_pointer(self.ptr);
        let slot = unsafe { &*ptr.as_ptr() };
        if slot.state.get() == SlotState::Free || handle_gen != slot.generation.get() {
            return None;
        }
        Some(slot)
    }
}
```

| 场景 | 使用哪个 | 理由 |
|------|----------|------|
| 正常 `borrow`/`borrow_mut` | `slot` | 违反契约即 bug，debug 立刻发现 |
| `WeakMap`/`WeakSet` 遍历 | `try_slot` | 陈旧句柄合法存在，静默跳过 |
| `FinalizationRegistry` 清理 | `try_slot` | 对象可能已死 |

**陈旧句柄探测为何在 Stacked Borrows 下合法**：槽位数组在 `Heap::new`/新增 chunk 时分配，随
`Box<Chunk>` 固定在堆上并存活到 `Heap` 析构，槽位内存不会提前释放或移动；分配/复用与 GC
清除又只通过共享 `&Slot` + `Cell`/`RefCell` 写字段（`Slot::reuse`、`**slot.cell.borrow_mut() = obj`、
`chunk.slots.iter()`），不会对槽位或槽位数组产生唯一借用。因此旧 `Gc` 的 tag 只要不被弹出，
`try_slot` 读取 `state`/`generation` 后返回 `None` 就是合法的内存访问；它从不解引用已释放的旧
对象（旧对象在清除时已被替换并析构）。若未来把槽位改成独立堆分配并真正释放内存、引入会取
`&mut Slot` 的遍历，或把 `chunks` 改回会移动 `Chunk` 的容器，必须重新审视这条契约。

---

## 6. Trace 协议

```rust
pub trait Trace {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>);
}

// 实际实现是 VMRoots（而非 VM 本身）：用分离借用把根集合传给 heap.collect，
// 包含 state / global_object / function_cache / env（物化后的 Value）/ roots（Root 守卫）。
// VM 只有单一 State，没有任务表或挂起帧；HostAwaitable 不是 GC 对象，不参与 Trace。
impl Trace for VMRoots<'_> {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        self.state.trace_into(worklist);          // 数据栈 + 寄存器
        self.global_object.trace(worklist);
        for gc in self.function_cache.values() { gc.trace(worklist); }
        for var in self.env.symbols.values() { /* 物化后的环境变量对象 */ }
        // ... Root 守卫
    }
}

impl Trace for Gc<Object> {
    /// 只把句柄入队；真正的标记与字段展开在 Heap::collect 的循环里。
    /// 这样环和共享引用都不会造成递归，也不会重复展开同一对象。
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        if let Some(slot) = self.try_slot() {
            if slot.state.get() == SlotState::Live {
                worklist.push(*self);
            }
        }
    }
}
```

**注意**：`Trace` **不可失败**。`EnvCell` 借用失败时静默跳过 (biujs INV-3)，这是已知风险面，后续可改为 `Result`。

---

## 7. 与 evalit 集成点

### 7.1 Value 定义

```rust
// src/runtime/value.rs
#[derive(Debug, Clone)]
pub enum Value {
    Null,
    Bool(bool),
    Int(i64),
    Float(f64),
    Char(char),
    String(Arc<str>),             // Arc 而非 Rc：VM 必须 Send
    Object(Gc<Object>),           // 唯一堆引用
    HostAwaitable(HostAwaitable), // 非 GC 对象：Arc<Mutex<状态机>>，不参与 Trace
}
```

### 7.2 VM State

```rust
// src/runtime/vm.rs
pub struct State {
    pub data_stack: Box<[Value]>,        // 直接存 Value (Copy)，放堆上避免 VM 移动时拷贝 ~100KB
    pub registers: [Value; 16],
    pub frames: Vec<Frame>,
    pub rsp: usize, pub rbp: usize, pub pc: usize,
}
```

### 7.3 分配辅助

```rust
// src/runtime/vm.rs
impl VM {
    pub fn new_array(&mut self, items: Vec<Value>) -> Value {
        Value::Object(self.heap.alloc(Object::Array(ArrayObject::from_items(items))))
    }
    pub fn new_map(&mut self, entries: BTreeMap<String, Value>) -> Value { /* ... */ }
    pub fn new_object(&mut self, fields: BTreeMap<String, Value>) -> Value { /* ... */ }
    // 工厂方法返回 Value::Object(Gc<Object>)，不是裸 Gc
}
```

---

## 8. 调试与压测

| 开关 | 作用 |
|------|------|
| `VM::with_gc_stress(true)` / `Limits::with_gc_stress(true)` | 每条指令边界触发 `collect()`，炸 rooting bug；确定性回归在 `tests/system/gc_roots.rs` |
| `RUST_BACKTRACE=1` | `slot` debug_assert 失败时给完整栈 |

护栏不再读取环境变量：`VM::with_memory_limit` / `Limits::with_memory_limit` 统计从 VM 根
可达对象的真实字节（`Slot` + `Object::payload_bytes()` + 根/对象内字符串 + `Enumerator`
快照），并调低 GC 触发阈值让垃圾先回收；`heap.bytes_allocated()` 只用于 GC 阈值判断。
没有独立的 GC 统计日志开关。

---

## 9. 已知风险面 (biujs 同源)

| 编号 | 描述 | 状态 | 缓解 |
|------|------|------|------|
| INV-1 | `Slot` 可变字段全部 `Cell`/`RefCell`，只经共享 `&Slot` 写 | ✅ 设计保证 | `Slot::reuse` / `**slot.cell.borrow_mut() = obj`；禁止 `&mut Slot` |
| INV-2 | `generation` 高位编码 | ✅ 64 位平台 | 32 位平台退化为仅 `state` 保护 |
| INV-3 | `Trace` 不可失败，`EnvCell` 借用失败静默跳过 | ⚠️ 已知风险 | 后续改 `Result`、或引入 `Root` 显式入根 |
| INV-4 | `alloc` 内不触发 GC | ✅ 分配只置 `gc_pending`，安全点回收 | 基本块/回边、分配/调用/续体/`Await` 安全点 + 1024 步检查点；`gc_stress` 每指令慢路径 |
| INV-5 | `Gc` 不得活过 `Heap`/`VM` | ✅ 文档契约 + 测试 | 宿主异步函数只接收 owned 参数；安全入口在 VM 析构前物化成 `OwnedValue`；`HostObject` 回调只交换 owned 数据；**不要**把堆对象跨 `Interpreter::eval` 边界返回后再解引用 |
| INV-6 | `Gc` 句柄 provenance 保留、槽位从不被唯一借用、Chunk 地址固定 | ✅ Miri 验证 | `ptr.addr()` / `ptr.map_addr(...)` 编解码 generation；`Heap.chunks: Vec<Box<Chunk>>`；分配/GC 只用共享 `&Slot`；`cargo +nightly miri test --lib` |

---

## 10. 迁移检查清单（均已完成）

- [x] `Slot` / `SlotState` / `Gc<T>` / `Heap` 实现完整
- [x] `Value::Object(Gc<Object>)` 替换 `ValueRef`
- [x] `Object` 具体枚举，移除 `dyn Object` trait
- [x] `Trace` 覆盖所有强引用（`VMRoots`：栈 / 寄存器 / 全局 / 函数缓存 / env 物化值 / Root 守卫）
- [x] 所有分配点改为 `vm.heap.alloc(...)` 或 `vm.new_xxx()`
- [x] `VM::run` 循环开头加入 `gc_safepoint()`
- [x] 单测：`Gc` copy/drop/生成器/弱引用/循环引用/槽位复用 generation
- [x] 压测：`VM::with_gc_stress(true)` 的 `tests/system/gc_roots.rs` 全绿
- [x] Miri（Stacked Borrows / provenance）：`cargo +nightly miri test --lib` 本地通过（2026-12-22；
      修复 `Gc` 指针标记与槽位唯一借用；新增多 chunk 增长/回收回归）
- [x] 文档同步：`AGENTS.md` 运行时章节反映 GC 架构

---

*基于 biujs `docs/GC-DESIGN.md` (c470886) 精简，evalit 语境下简化了 ephemeron/弱引用/分代等高级特性，后续按需扩展。*

## P1-F 更新：活跃槽根扫描与可观测性

- **活跃槽扫描**：`Frame` 记录函数入口 `AddC` 分配的 `stack_size`（主程序由 `State.main_stack_size`
  记录）；`Module.live_slots[pc]` 给出该 pc 处活跃的局部槽（来自 `slot_ranges`，包含 def 点与
  边复制约束；块出口 spill 的 pc 映射到终结符索引，避免分支前的 GC 安全点漏掉已写入槽位的
  边值/块参数）。GC 扫描每个帧局部窗口内的活跃槽，并全量扫描窗口之外的实参、寄存器备份、
  临时 push、host 同步调用保存的寄存器等；`registers`、帧闭包、全局对象、函数缓存、env
  物化值与根守卫照常追踪。顶层 `Ret`/`Halt` 完成后清空 `registers`/`rsp`/`frames`，使返回值
  与旧局部不再作为根。
- **可观测 API**：`VM::gc_collect()`、`VM::gc_stats() -> GcStats`（`live_objects` / `live_bytes` /
  `slot_bytes` / `next_collect_threshold` / `min_collect_threshold` / `collections` / `allocations` /
  `roots`）；阈值通过 `VM::with_gc_threshold` / `Limits::with_gc_threshold` /
  `Script::with_gc_threshold` 配置；`VM::root_named` / `VM::root_names` / `Root::name` 支持命名根守卫。
- 测试：`tests/system/gc_observability.rs`（统计/显式回收、阈值触发、死亡槽不保活、命名根、
  跨线程 drop 根、直线分配安全点与循环回边安全点）；既有 `gc_roots`、`guardrails`、`stack_usage`
  继续全绿。

## GC 操作点优化（2026-12-22）

- **分配驱动**：`Heap` 增加 `gc_pending`；`Heap::alloc` 在 `bytes_allocated >= next_gc_threshold`
  时置位；`collect` 清除；阈值 setter 重新判断。`should_collect()` 现在返回该标志，不再由
  VM 每条指令比较阈值。
- **安全点**：见第 4 节与 `AGENTS.md` 运行时章节；热循环不再有 `if gc_stress || should_collect()`
  每指令检查；`gc_stress` 用 const 泛型独立实例保留“每条指令边界 GC”的测试语义。
- **测试**：`runtime::vm::gc::tests::gc_pending_is_latched_by_allocation_and_cleared_by_collect`
  （lib，pending 置位/回收清除/阈值调整）、`gc_observability::straight_line_allocations_trigger_gc_at_allocation_safepoint`
  （小于 1024 步的直线块）、`gc_observability::loop_back_edge_collects_gc_requested_by_host_getter`
  （host getter 分配由回边消费，不依赖分配指令 hook/1024 检查点）。

## P1-E 补充（调用帧/续体）

`pcall` 与数组高阶方法改为 VM 续体驱动后，回调期间需要保活的值不再靠临时 `Root` 守卫，而是
保存在 `VM.continuations`（`Continuation::Pcall{callable,args}` / `Continuation::Array{predicate,
elements,acc,results}`）里。`VMRoots::trace` 与 `VM::heap_live_bytes` 都显式遍历续体中的每个
`Value`，因此回调触发 GC、回调里清空接收者、快照元素/累加器/中间结果都保持可达；回调帧通过
`Frame.callback` 标记，`Ret` 后由 `resume_continuation` 恢复，不再有 native 回调的 Rust 递归栈。
