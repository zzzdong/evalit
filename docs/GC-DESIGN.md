# evalit GC 设计文档 (移植自 biujs)

> 基于 biujs `docs/GC-DESIGN.md` 精简适配，保留核心不变量与契约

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

#[repr(C)]
pub struct Slot {
    pub state: Cell<SlotState>,      // 偏移 0：GC 标记阶段不借用 RefCell 即可读写
    pub(crate) generation: Cell<u16>, // 代次：每次分配(含复用)递增
    pub(crate) cell: RefCell<T>,      // 实际对象
}
```

**不变量 INV-1**：`offset_of!(Slot, state) == 0`，从 `Gc` 裸指针取状态位零偏移。

### 2.2 Gc<T> (Copy 句柄)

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
- 32 位平台 `generation` 恒为 0 (无高位空间)，仅靠 `state` 保护

### 2.3 Heap (分块非移动)

```rust
pub struct Heap {
    chunks: Vec<Chunk>,                  // 每个 Chunk 自带 Vec<usize> free list
    worklist: Vec<Gc<Object>>,           // 标记阶段的工作列表
    bytes_allocated: usize,
    next_gc_threshold: usize,
}

const CHUNK_BYTES: usize = 64 * 1024; // 按字节非槽数，适应对象大小变化
```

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
    pub fn alloc<T>(&mut self, obj: T) -> Gc<T> {
        // 1. 从当前 Chunk 的 free_list 取槽，或新建 Chunk
        // 2. 从槽位当前 generation 递增（复用也递增，不能清零）
        // 3. 写入对象，state = Live
        // 4. 返回 tag_pointer(slot_ptr, generation)
        // 5. bytes_allocated += size_of::<Object>()
        // 6. 超过阈值标记 should_collect
    }
}
```

### 4.2 回收 (`Heap::collect`)

```rust
// 两段式借用：先 &self 收根，再 &mut self.heap 回收
impl VM {
    fn gc_safepoint(&mut self) {
        if self.heap.should_collect() {
            let mut roots = Worklist::new();
            Trace::trace(self, &mut roots);  // &self
            self.heap.collect(roots);         // &mut self.heap
        }
    }
}

impl Heap {
    fn collect(&mut self, mut roots: Worklist) {
        // MARK: roots.trace 只把句柄推入 worklist；循环弹出时
        //       Live -> Marked，再展开该对象字段（子引用只入队）。
        // SWEEP: 遍历所有槽，Live -> Free (push free_list)，Marked -> Live
        // 生成阈值更新：live_bytes * 2 (最小 1MB)
    }
}
```

**安全点位置**：`VM::run` 循环开头 (指令边界)，**不在** `alloc` 内部。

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

---

## 6. Trace 协议

```rust
pub trait Trace {
    fn trace(&self, roots: &mut Worklist);
}

impl Trace for VM {
    fn trace(&self, roots: &mut Worklist) {
        // 数据栈 (含实参、局部槽、寄存器备份)
        for i in 0..self.state.rsp {
            roots.push_gc(&self.state.data_stack[i]);
        }
        // 寄存器文件
        for reg in &self.state.registers {
            roots.push_gc(reg);
        }
        // 全局强引用
        roots.push_gc(&self.global_object);
        roots.push_gc(&self.realm); // 若有
        // ... 其他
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
#[derive(Debug, Clone, Copy)]
pub enum Value {
    Null,
    Bool(bool),
    Int(i64),
    Float(f64),
    String(Rc<str>),
    Object(Gc<Object>),  // 唯一堆引用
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
    pub fn new_object(&mut self, obj: Object) -> Gc<Object> {
        self.heap.alloc(obj)
    }
    
    pub fn new_array_object(&mut self, elements: IndexedElements) -> Gc<Object> {
        self.new_object(Object::Array(ArrayObject { elements, .. }))
    }
    // ... 其他工厂方法
}
```

---

## 8. 调试与压测

| 环境变量 | 作用 |
|----------|------|
| `EVALIT_GC_STRESS=1` | 每次分配触发 `collect()`，炸 rooting bug |
| `EVALIT_GC_STATS=1` | 打印 mark/sweep 耗时、存活对象数、碎片率 |
| `RUST_BACKTRACE=1` | `slot` debug_assert 失败时给完整栈 |

---

## 9. 已知风险面 (biujs 同源)

| 编号 | 描述 | 状态 | 缓解 |
|------|------|------|------|
| INV-1 | `Slot.state` 偏移 0 | ✅ 设计保证 | `#[repr(C)]` + 静态断言 |
| INV-2 | `generation` 高位编码 | ✅ 64 位平台 | 32 位平台退化为仅 `state` 保护 |
| INV-3 | `Trace` 不可失败，`EnvCell` 借用失败静默跳过 | ⚠️ 已知风险 | 后续改 `Result`、或引入 `Root` 显式入根 |
| INV-4 | `alloc` 内不触发 GC | ✅ 只在指令边界 | `VM::run` 循环开头安全点 |
| INV-5 | `Gc` 不得活过 `Heap`/`VM` | ✅ 文档契约 | 库内长生命周期值用 `mem::forget(vm)` |

---

## 10. 迁移检查清单

- [ ] `Slot` / `SlotState` / `Gc<T>` / `Heap` 实现完整
- [ ] `Value::Object(Gc<Object>)` 替换 `ValueRef`
- [ ] `Object` 具体枚举，移除 `dyn Object` trait
- [ ] `VM::Trace` 实现覆盖所有强引用 (栈、寄存器、全局、帧)
- [ ] 所有分配点改为 `vm.heap.alloc(...)` 或 `vm.new_xxx()`
- [ ] `VM::run` 循环开头加入 `gc_safepoint()`
- [ ] 单测：`Gc` copy/drop/生成器/弱引用/循环引用
- [ ] 压测：`EVALIT_GC_STRESS=1 cargo test` 全绿
- [ ] 文档同步：`ARCHITECTURE.md` 反映 GC 架构

---

*基于 biujs `docs/GC-DESIGN.md` (c470886) 精简，evalit 语境下简化了 ephemeron/弱引用/分代等高级特性，后续按需扩展。*