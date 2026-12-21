> **已归档（2026-12-21）**：文中 4 阶段计划均已落地，仅为历史记录。当前架构见 `AGENTS.md`，GC 见 `docs/GC-DESIGN.md`。

# evalit 从 biujs 回源优化设计文档

> 创建时间：2026-12-14
> 依据：biujs `c470886` 架构审查结论 + evalit 现状分析
> 目的：将 biujs 中经验证的优秀设计移植到 evalit，提升核心架构质量

---

## 1. 背景与目标

### 1.1 现状对比

| 维度 | evalit (当前) | biujs (参考标杆) | 差距评估 |
|------|---------------|------------------|----------|
| **值表示** | `Value(Box<dyn Object>)` + `ValueRef(Arc/Rc<RefCell>)` | `Value` 枚举直存 + `Gc<Object>` Copy 句柄 | 类型擦除双重间接，性能与 GC 精度受限 |
| **对象模型** | `dyn Object` trait + `Any` downcast | 具体枚举 `Object` (零 `dyn`) | 虚表分派、无法模式匹配、GC 不可精确枚举 |
| **内存管理** | 引用计数 (`Arc`/`Rc`) | 分块非移动堆 + 精确 mark-sweep + generation | 无法处理循环引用、内存压力不可控 |
| **内建分派** | 字符串/名字匹配 | `NativeSpec` 零名字分派 | 字符串比较开销、维护成本高、易错 |
| **验证体系** | Golden bytecode + 单测 | test262 逐 test ID 基线 + 三档护栏 | 无法检测状态互换、回归发现滞后 |
| **异常/控制流** | 无 (预留位) | Frame-owned completion + EH 侧表 | 如需实现 try/catch 需重新设计 |

### 1.2 优化目标

1. **核心架构现代化**：`Value` 枚举 + 具体枚举 `Object` + `Gc<T>` 精确 GC
2. **零开销内建分派**：`NativeSpec` 消除字符串匹配
3. **工程质量跃升**：三档护栏 + 逐 test ID 基线 + 确定性编译
4. **为后续特性铺路**：try/catch、生成器、数组单一所有者模型

---

## 2. 分阶段实施计划

### Phase 1：值表示与 GC 重构（核心，预计 1-2 周）

#### 2.1.1 目标
- `Value` 从 `Box<dyn Object>` 改为直接枚举
- `Object` 从 `dyn Trait` 改为具体枚举
- 引入 `Gc<T>` Copy 句柄 + 分块非移动堆
- 移除 `ValueRef` 双重包装层

#### 2.1.2 新类型设计

```rust
// src/runtime/value.rs
#[derive(Debug, Clone, Copy)]
pub enum Value {
    Null,
    Bool(bool),
    Int(i64),
    Float(f64),
    String(Rc<str>),           // 后续可替换为 Wtf8Buf
    Object(Gc<Object>),        // Gc 句柄，Copy 语义
    // 未来扩展：Symbol, FunctionRef 等
}

// src/runtime/object.rs
#[derive(Debug)]
pub enum Object {
    Ordinary(OrdinaryObject),       // 普通对象：Shape + properties
    Array(ArrayObject),             // 数组：IndexedElements 单一所有者
    Function(FunctionObject),       // 用户函数：FunctionCode + closure
    NativeFunction(NativeFunctionObject), // 原生函数：NativeSpec
    // StructObject, Map, Range, Tuple, Iterator 等按需添加
}

// src/vm/gc.rs (新建)
pub struct Gc<T> {
    ptr: NonNull<Slot>,
    _marker: PhantomData<*const T>,
}

impl<T> Copy for Gc<T> {}
impl<T> Clone for Gc<T> { fn clone(&self) -> Self { *self } }

// generation 编码在指针高 16 位 (64 位平台)，句柄保持 8 字节
// Slot { state: Cell<SlotState>, generation: Cell<u16>, cell: RefCell<T> }
```

#### 2.1.3 GC 契约（必须文档化并遵守）

| 契约 | 说明 |
|------|------|
| `Gc` 无 `Drop`、无引用计数 | 释放完全由 `Heap::collect` 控制 |
| `Gc` **不得活过**所属 `Heap`/`VM` | 否则悬垂指针 UB (release `panic=abort`) |
| 分配显式接收 `&mut Heap` | `Heap` 归 `VM` 所有，随 VM 析构整片释放 |
| 只有分配需要接触堆 | `Gc::borrow` 直接解引用，不碰 `Heap` |
| `Trace` 精确根协议 | `VM` 实现 `Trace`，枚举 `data_stack`/`registers`/`frames`/`globals` |

#### 2.1.4 关键迁移点

| 文件 | 变更 | 风险等级 |
|------|------|----------|
| `src/runtime/value.rs` | 重写 `Value`/`ValueRef` | 🔴 高 |
| `src/runtime/object.rs` | 重写 `Object` trait → 枚举 | 🔴 高 |
| `src/runtime/vm.rs` | `State.data_stack: [Value; STACK_MAX]`，根枚举 | 🔴 高 |
| `src/runtime/environment.rs` | `EnvVariable` 存 `Value` 而非 `ValueRef` | 🟡 中 |
| `src/compiler/codegen.rs` | `Operand` 适配新 `Value` | 🟡 中 |
| `src/compiler/regalloc.rs` | 栈槽类型 `ValueRef` → `Value` | 🟢 低 |
| `src/bytecode.rs` | `Constant` 增加 `Object(Gc<Object>)` | 🟢 低 |
| `src/vm/gc.rs` | **新建**，移植 biujs 核心逻辑 | 🔴 高 |

#### 2.1.5 验收标准
- [ ] `cargo test --lib` 全绿
- [ ] `cargo test --test test_smoke` 全绿
- [ ] `cargo test --test test_system` 全绿
- [ ] `cargo test --test test_correctness` 全绿
- [ ] `EVALIT_UPDATE_GOLDEN=1 cargo test --test test_bytecode_golden` 重生成快照无语义差异
- [ ] 无 `unsafe` 内存泄漏 (可选：`cargo test --features=leak-check`)

---

### Phase 2：NativeSpec 零名字分派 + 字节码验证器（预计 1 周）

#### 2.2.1 NativeSpec 设计

```rust
// src/vm/native.rs (新建)
pub struct NativeSpec {
    pub call: fn(&mut VM, &[Value], &Module) -> Result<Value, RuntimeError>,
    pub construct: fn(&mut VM, &[Value], &Module) -> Result<Value, RuntimeError>,
    pub length: usize,
    pub display_name: &'static str,
}

pub struct NativeFunctionObject {
    pub spec: &'static NativeSpec,
    // 可选：捕获的环境、prototype 等
}

// 注册宏：编译期生成 spec 并注册
macro_rules! register_native {
    ($name:ident, $call:expr, $construct:expr, $len:expr) => {
        static SPEC: NativeSpec = NativeSpec {
            call: $call,
            construct: $construct,
            length: $len,
            display_name: stringify!($name),
        };
        // 注册到 VM 内建表
    };
}
```

#### 2.2.2 迁移清单

| 当前实现 | 目标实现 |
|----------|----------|
| `CallNative` 指令按名字查 `NativeFunction.func` | `CallNative` 从 `NativeFunctionObject.spec.call` 取入口 |
| `Environment::define_function` 存 `Box<dyn Function>` | 存 `NativeFunctionObject { spec: &SPEC }` |
| `NativeFunction::call` trait 分派 | 直接调用 `spec.call(vm, args, module)` |
| arity 表、名字前缀约定 | 编译期 `spec.length`/`spec.display_name` |

#### 2.2.3 字节码验证器

```rust
// src/compiler/verifier.rs (新建)
pub fn verify(module: &Module) -> Result<(), VerifyError> {
    // 1. 栈模拟：每条指令栈高度变化、下界不负、上界不超 STACK_MAX
    // 2. 寄存器活跃：读前必写、写后必读或溢出
    // 3. 跳转目标：在 [0, instructions.len()) 内
    // 4. phi 参数：Jump/BrIf args 数量与目标块 params 数量一致
    // 5. 函数边界：Call/Ret 栈平衡、返回值在 R0
}
```

**集成点**：`src/compiler.rs::compile_inner` 末尾 `verifier::verify(&module)?`，CLI 增加 `verify` 子命令。

#### 2.2.4 验收标准
- [x] 所有内建函数迁移到 `NativeSpec`，无字符串匹配残留
- [x] `verifier` 捕获故意构造的坏字节码（栈不平衡、跳转越界、phi 参数错位）
- [x] 全量测试通过，字节码 golden 无回退

#### 2.2.5 实施记录（2026-12-15）

**零名字分派的落地方式**：方法名在**语义分析**阶段就解析成 `BuiltinMethod` id，
解析不到直接是编译错误（`ErrKind::UnknownMethod`）；IR 指令由
`Instruction::PropertyCall` 改为 `Instruction::MethodCall`（方法名不再进入 IR，
也不必进常量池）；字节码 `call_method` 的操作数携带**方法 id**，VM 按 id 取静态
`NativeSpec` 直接调用，运行期没有任何名字比较。

内建方法的 spec 表在 `src/runtime/vm/builtin.rs`；宿主注册的 native 函数此前是
占位实现（调用必然报 `Internal`），现在真正可用——`NativeFunctionObject::Host`
承载闭包，`Callable` 的 `&mut self` 改为 `&self` 以便用 `Rc` 共享。

**验证器的位置与范围**：`src/compiler/verifier.rs`。`verify(&Module)` 做字节码层
的四类检查（栈模拟、寄存器活跃、跳转目标、函数边界）；第 5 类「phi 参数」需要
CFG 里的块参数个数（字节码里没有记录），因此由 IR 层的 `verify_phi_arguments`
单独检查，两者在 `compile_inner` 里都接上了。CLI 为 `examples/verify.rs`
（`cargo run --example verify -- <脚本文件> [--dump]`）。

**验证器抓出并修复的两个真实缺陷**：

1. **幽灵 CFG 边**——`Block::emit` 会丢弃已 seal 块里的指令（`break`/`continue`
   之后的自然回边就属于这种情况），但 `ControlFlowGraph::emit` 仍然记录了前驱边。
   同一个前驱因此在表里出现两次，SSA 阶段给同一条跳转边追加了两份 phi 实参，
   而 codegen 的 `zip` 会静默截断——运行期表现为「值偶尔是错的」。
2. **多余的 phi**——`for` 循环里嵌 `while` 时，`while` 的循环变量在支配边界闭包
   传播下被放到了 `for` 头块，但该变量在头块里是死的（每轮都会重新赋值），
   预前驱提供不出实参。改用经典 pruned SSA（按 live-in 剪枝）后消失。

另外顺带修好了字符串方法：旧实现只处理 `Object::String`，而字符串字面量实际是
`Value::String` 直存，因此字符串方法此前根本调不到。

---

### Phase 3：验证基建与工程质量（预计 3-5 天）

#### 2.3.1 三档护栏

```rust
// src/runtime/vm.rs 在 VM::run 循环开头
const GUARD_CHECK_INTERVAL: u64 = 1024;

impl VM {
    pub fn run(&mut self) -> Result<Option<Value>, RuntimeError> {
        let mut steps = 0;
        let mut next_guard_check = GUARD_CHECK_INTERVAL;
        
        while let Some(inst) = self.program.instructions.get(self.state.pc).cloned() {
            // 安全点：指令边界
            if self.heap.should_collect() { self.gc_collect(); }
            
            // 护栏检查 (间隔化，避免热路径开销)
            steps += 1;
            if steps >= next_guard_check {
                next_guard_check = steps + GUARD_CHECK_INTERVAL;
                if self.step_limit.map_or(false, |lim| steps > lim) {
                    return Err(RuntimeError::RangeError("step limit exceeded"));
                }
                if self.deadline.map_or(false, |dl| Instant::now() >= dl) {
                    return Err(RuntimeError::RangeError("timeout"));
                }
                if self.memory_pressure() {
                    return Err(RuntimeError::RangeError("memory limit exceeded"));
                }
            }
            
            self.step(inst)?;
        }
        Ok(None)
    }
}
```

**内存护栏**：复用 biujs `BudgetAllocator` 模式（全局分配器 + 原子计数 + `TEST262_MEMORY_MB` 环境变量）。

#### 2.3.2 逐 test ID 基线 + 比较器

```python
# tools/compare_test_artifacts.py
# 输入：baseline.jsonl, current.jsonl
# 每行：{"test_id": "...", "status": "passed|failed|skipped", "error": "..."}
# 输出：状态互换列表、回退列表、提升列表
# 非零退出码表示有回退
```

**产出格式**：测试框架每条用例结束写一行到 `artifact.jsonl`。

#### 2.3.3 文档数字自动生成

```bash
# tools/gen_doc_numbers.sh
# 从 artifact 汇总通过率，写入 README.md `<!-- doc-numbers -->` 标记间
# 格式：**XX.XX%**（passed / 执行 total；跳过 skipped；DATE 基线，护栏预算）
```

#### 2.3.4 确定性编译补全

检查并修复所有可能导致非确定性的点：
- [ ] `HashMap`/`HashSet` → `BTreeMap`/`BTreeSet` (迭代顺序)
- [ ] phi 放置点、块参数顺序显式排序 (已在 `ssabuilder.rs` 做到)
- [ ] `Module::Display` symtab 按 pc 排序 (已做)
- [ ] `codegen.rs` `block_map`/`insts` 有序容器

---

### Phase 4：按需语义模块（后续，按特性驱动）

| 模块 | 触发条件 | biujs 参考文件 |
|------|----------|----------------|
| `IndexedElements` 数组单一所有者 | 加数组 splice/reverse/accessor 语义 | `src/vm/object.rs` |
| `FrameCompletion` + `EhRegion` + `SehStack` | 实现 try/catch/finally/throw | `src/vm/exec.rs` `src/vm/mod.rs` |
| 生成器快照仅存帧几何 | 实现生成器/async | `src/vm/mod.rs` `GeneratorObject` |
| WTF-8 字符串 | 需正确处理孤立代理位 | `src/vm/wtf8.rs` |
| RegExp 翻译层 | 加正则支持 | `src/vm/regex_translate.rs` |

---

## 2.5 异步与 Rust 集成（2026-12-15 追加）

这一节记录在 Phase 2 之后追加的一轮改造：让 evalit 能在 **tokio 上跑**
（HTTP 网关场景），并与 Rust 做**双向**集成。

### 2.5.1 为什么 biujs 不能直接照搬

审查 biujs 的结论（`src/vm/mod.rs`、`src/vm/exec.rs`、`src/builtins/promise.rs`）：

- biujs 的 `VM::run` 是**同步**的；它的 `await` 只是「当场把微任务队列抽干」
  （`await_value` → `run_promise_jobs` 循环），**没有 `Waker`、没有事件循环**；
- biujs 没有 tokio / futures 依赖，`Cargo.toml` 里根本没有异步运行时；
- biujs 的 `Gc` 用 `PhantomData<*const T>` 故意做成 `!Send`，VM 因此**不能跨线程**；
- biujs 的 `Promise` 是 ES 语义的状态机（Pending/Fulfilled/Rejected + reaction），
  与 evalit 需要的「宿主 future 的句柄」不是一回事。

所以：**biujs 提供的是 GC rooting 协议与 `NativeSpec` 分派的形状，异步模型要自己设计。**

### 2.5.2 异步模型

**核心决定：删掉 `async` cargo feature。**

过去 `async` feature 会让 `VM::run` 在两种配置下**签名不同**（一边 `fn`，一边
`async fn`），对使用者是陷阱。现在两个入口**始终都在**：

| 入口 | 语义 |
|---|---|
| `VM::run(&mut self)` | 同步执行，阻塞当前线程；`await` 未就绪的 promise 直接报错 |
| `VM::run_async(&mut self)` | 异步执行；`await` 未就绪的 promise 时**挂起**，把控制权交还调度器 |

两者共用同一个核心循环 `run_core`（`async fn`）：同步入口用一次性 waker 驱动它
一次，返回 `Pending` 就说明脚本在等未就绪的 promise，于是给出明确错误。

**promise 的表示：`Value::Promise(TaskId)`，任务表由 VM 独占。**

`Pin<Box<dyn Future>>` 是自引用结构：放进 GC 堆的 `RefCell` 里既无法安全轮询
（借用冲突），也会被 GC 的槽位复用破坏 pin 稳定性。因此任务表
（`src/runtime/vm/task.rs`）**不参与 GC**，由 `VM` 独占：

- 挂起中的 future 不会被 GC 看见（它不持有 `Gc` 句柄时）；
- 已完成任务里存放的 `Value` 由根集合（`VMRoots`）追踪，否则结果值里的 `Gc`
  句柄会在下一次 GC 时失效。

**宿主异步函数**：`Environment::define_async_function`。调用它会启动一个 future
并立刻返回 promise 句柄；脚本 `await` 该句柄时引擎挂起。

**根守卫**：宿主 future 若捕获了 `Value`，必须用 `VM::root(&value)` 钉住——
脚本在 `await` 之前还会继续执行，GC 也照常运行。这个模式沿用 biujs 的
`Root` / `Roots` RAII 守卫思路，但根栈换成 `Arc<Mutex<..>>`，让守卫能跨线程移动。

### 2.5.3 栈占用：tokio 工作线程的硬约束

tokio 工作线程默认只有 **2MB 栈**。第一版网关示例直接栈溢出，根因是
`State.data_stack: [Value; STACK_MAX]`（4095 × 24B ≈ 100KB）**内联在 VM 里**：
每移动一次 VM（`VM::new` 的返回值、`Script::build_vm`、异步 future 的状态机……）
都要在栈上拷贝这么多。

修法是把数据栈搬到堆上（`Box<[Value]>`），VM 因此只有几百字节，移动廉价。
现在「编译 + 执行」整个流程在 **128KB 栈**内完成，并有
`tests/system/stack_usage.rs` 把这个预算钉死（CI 里也跑）。

### 2.5.4 Rust 集成

两条互补的路径：

| 需求 | 机制 | 位置 |
|---|---|---|
| **数据**（struct ↔ 脚本） | serde 桥接：字段映射，字段名按 serde 规则 | `src/runtime/serde_bridge.rs`（`serde` feature） |
| **行为**（struct 的方法） | 宿主对象：字段读写直接落到宿主数据 | `src/runtime/host.rs` |

**serde 桥接**：`Value` 实现 `Serialize`；`to_value(&T, &mut VM)` 与
`from_value(&Value)` 提供任意 `T` 的双向转换。

`Deserialize` **没有**为 `Value` 实现——反序列化要凭空造出数组 / map，而它们是
**堆对象**，`Deserialize` 手上没有 VM。回路因此走
「脚本值 → `serde_json::Value` → `T`」，中间的 `serde_json::Value` 是纯 Rust 数据。

**宿主对象**：`HostObject::new("User", user).field_rw("name", get, set).method("greet", f)`。
数据放在 `Arc<Mutex<..>>` 里，因此宿主对象可 `Clone`、克隆体共享同一份数据，
脚本改了字段宿主立刻能看到。

方法名在**编译期**校验：环境登记了宿主提供的方法名，它们和内建方法一样合法；
运行期按**接收者**的方法表分派（不同宿主类型可以有同名方法）。字节码里
方法键非负是内建方法 id（零名字分派），负数是宿主方法（常量池下标的补码）。

**延迟物化**：环境在 VM **之前**就存在（编译期要先知道有哪些宿主变量名），
而堆在 VM 构造时才诞生。因此需要堆分配的值（数组 / map / 宿主对象）不能提前
算好，只能延迟到 VM 就绪之后再物化（`Environment::insert_host` /
`insert_host_object` → `VM::materialize_deferred`）。

### 2.5.5 验收标准

- [x] `VM::run` / `VM::run_async` 始终存在，没有 feature 分叉
- [x] `VM` 是 `Send`：脚本能在 tokio 上 `spawn`
- [x] `await` 宿主 future 会真正挂起（`tests/feature/async_support.rs`）
- [x] 脚本引擎在 **128KB 栈**内跑完（`tests/system/stack_usage.rs`）
- [x] serde 双向转换（`tests/system/serde_interop.rs`）
- [x] 宿主对象的字段读写与方法调用是**双向**的（`tests/system/host_interop.rs`）
- [x] HTTP 网关示例跑通（`examples/gateway.rs`）


---

## 3. 详细技术设计

### 3.1 Gc<T> 实现细节

```rust
// 64 位平台：用户态地址低 48 位，高 16 位存 generation
#[cfg(target_pointer_width = "64")]
const ADDRESS_BITS: usize = 48;
#[cfg(target_pointer_width = "64")]
const ADDRESS_MASK: usize = (1 << ADDRESS_BITS) - 1;

fn tag_pointer(ptr: NonNull<Slot>, gen: u16) -> NonNull<Slot> {
    let addr = ptr.as_ptr() as usize;
    debug_assert_eq!(addr & !ADDRESS_MASK, 0);
    unsafe { NonNull::new_unchecked((addr | ((gen as usize) << ADDRESS_BITS)) as *mut Slot) }
}

fn untag_pointer(tagged: NonNull<Slot>) -> (NonNull<Slot>, u16) {
    let addr = tagged.as_ptr() as usize;
    let gen = (addr >> ADDRESS_BITS) as u16;
    let real = addr & ADDRESS_MASK;
    (tagged.with_addr(NonZero::new(real).unwrap()), gen)
}

// Gc::live_slot() - debug 断言版本
fn live_slot(&self) -> &Slot {
    let (ptr, handle_gen) = untag_pointer(self.ptr);
    let slot = unsafe { &*ptr.as_ptr() };
    debug_assert!(slot.state.get() != SlotState::Free, "use after free");
    debug_assert_eq!(handle_gen, slot.generation.get(), "stale Gc: generation mismatch");
    slot
}

// Gc::try_live_slot() - 受控版本，供弱容器/ephemeron 用
fn try_live_slot(&self) -> Option<&Slot> {
    let (ptr, handle_gen) = untag_pointer(self.ptr);
    let slot = unsafe { &*ptr.as_ptr() };
    if slot.state.get() == SlotState::Free || handle_gen != slot.generation.get() {
        return None;
    }
    Some(slot)
}
```

### 3.2 VM 根枚举

```rust
// src/vm/gc.rs - Trace trait
pub trait Trace {
    fn trace(&self, roots: &mut Worklist);
}

impl Trace for VM {
    fn trace(&self, roots: &mut Worklist) {
        // 数据栈
        for i in 0..self.state.rsp {
            roots.push(&self.state.data_stack[i]);
        }
        // 寄存器
        for reg in &self.state.registers {
            roots.push(reg);
        }
        // 帧局部变量 (在栈上已覆盖)
        // 全局对象、Realm、内建原型等
        roots.push(&self.global_object);
        // ... 其他强引用
    }
}
```

### 3.3 编译期与运行时的 Value 一致性

| 编译期 IR `Value` | 运行时 `Value` | 说明 |
|-------------------|----------------|------|
| `Variable` | `Value` (栈槽/寄存器) | 同一语义 |
| `Primitive` | `Value::Int/Float/Bool/Null` | 直译 |
| `Constant` | `Value::String/Object` | 运行时从 `Module.constants` 取 |
| `Function` | `Value::Object(Gc<FunctionObject>)` | 编译期 FunctionId → 运行时对象 |

---

## 4. 风险评估与对策

| 风险 | 影响 | 概率 | 缓解措施 |
|------|------|------|----------|
| **破坏性变更面太大** | 编译不通过、测试大面积失败 | 🔴 高 | 分阶段提交：Phase 1.1 只改类型定义+存根，Phase 1.2 适配 VM，Phase 1.3 适配编译器 |
| **Gc 生命周期 Bug** | UAF、内存泄漏、错误收集 | 🔴 高 | 1. `debug_assert` 守护 `live_slot`<br>2. `try_live_slot` 受控路径<br>3. `BIUJS_GC_STRESS=1` 每次分配触发 GC 压测<br>4. 单测覆盖 `Gc` copy/drop/生成器/弱引用场景 |
| **async feature 兼容** | `Arc<RwLock>` → `Gc` 单线程模型冲突 | 🟡 中 | 方案 A：保留 async 但 `ValueRef` 内部用 `Gc` + 线程局部堆<br>方案 B：去掉 async feature (biujs 无 async，简化巨大)<br>**建议：评估后决定，倾向方案 B** |
| **性能回归** | mark-sweep 比 Rc 慢 | 🟡 中 | 1. 非移动分块 + free list 复用<br>2. generation 编码指针高位，无额外内存<br>3. 后续可加增量/分代，当前 RwLock 写锁竞争更重 |
| **Golden bytecode 大量变更** | 快照需全量重生成 | 🟢 低 | `EVALIT_UPDATE_GOLDEN=1` 重生成，语义对比脚本验证无功能差异 |

---

## 5. 里程碑与验收清单

### M1：类型系统重构完成 (Phase 1 结束)
- [ ] `Value`/`Object`/`Gc` 编译通过
- [ ] 所有单测通过 (`cargo test --lib`)
- [ ] 系统测试通过 (`cargo test --test test_system`)
- [ ] 字节码 golden 重生成无语义差异
- [ ] 无 `unsafe` 内存问题 (MIRI/valgrind 可选)

### M2：架构洁癖完成 (Phase 2 结束)
- [x] 零名字分派：全仓 `grep -r "call_native_by_name\|StringOp::from_name\|set_like_method"` = 0
- [x] 字节码验证器拦截 5 类坏字节码
- [x] CLI `evalit verify <file>` 可用（`examples/verify.rs`）

### M3：工程质量达标 (Phase 3 接近完成)
- [x] 三档护栏 step/timeout/memory 检查已接入（环境变量控制）
- [x] 确定性编译：编译器侧 + 运行时侧 HashMap/HashSet 全量改 BTreeMap/BTreeSet，
      golden 未回退，`bytecode.rs` symtab Display 里的手动 sort 可去掉（BTreeMap 迭代有序）
- [x] artifact.jsonl + 基线 + 比较器：`tools/run-tests.ps1` 内置 cargo test 输出解析，
      `tools/compare_artifacts.py` 可跑，`docs/test-baseline.jsonl` 已生成（309 全通过）
- [x] README 通过率标记 `<!-- doc-numbers -->` 已更新为 100.00%
- [x] CI 集成：`.github/workflows/rust.yml` 已升级——env 级设置护栏预算、
      `EVALIT_ARTIFACT=1 bash tools/run-tests.sh all,lib` 一次性跑全量、
      compare_artifacts.py 做逐 test ID 基线检查（非零退出 = CI 失败）、
      增加 `cargo clippy --lib --tests`（0 warnings）
- [ ] ~~`BudgetAllocator` 全局分配器~~（按需延期，当前 `heap.bytes_allocated()` 已足够）
- [ ] 单测/集成测默认开启护栏（库内不显式强制，CI 通过 env var 设置）

### M4：生产就绪 (Phase 4 持续)
- [ ] 文档同步：`ARCHITECTURE.md`、`GC-DESIGN.md` 反映实现
- [ ] 性能基线：`cargo bench` 记录关键指标
- [ ] 后续特性按此架构扩展

---

## 6. 文件级变更清单（供实施参考）

### 6.1 新建文件
```
src/vm/gc.rs              # 核心 GC 实现 (~300 行)
src/vm/native.rs          # NativeSpec + NativeFunctionObject (~150 行)
src/compiler/verifier.rs  # 字节码验证器 (~400 行)
tools/compare_artifacts.py # 基线比较器
tools/gen_doc_numbers.sh   # 文档数字生成
```

### 6.2 重写文件
```
src/runtime/value.rs      # Value 枚举 + Gc<Object> (移除 ValueRef)
src/runtime/object.rs     # Object 具体枚举 (移除 dyn Object trait)
src/runtime/vm.rs         # State.data_stack: [Value; ...] + 根枚举 + 护栏
```

### 6.3 修改文件
```
src/runtime/environment.rs    # EnvVariable 存 Value
src/compiler/codegen.rs       # Operand/常量适配新 Value
src/compiler/regalloc.rs      # 栈槽类型 Value
src/bytecode.rs               # Constant 增加 Object 变体
src/compiler.rs               # 集成 verifier
src/lib.rs                    # 导出调整
Cargo.toml                    # 依赖调整 (移除 parking_lot/futures 可选？)
tests/test_bytecode_golden.rs # 适配新指令格式
```

---

## 7. 附录：biujs 关键设计文档索引

| 文档 | 对应章节 | 备注 |
|------|----------|------|
| `docs/ARCHITECTURE.md` | §2, §3, §5, §6, §7 | 当前实现地图 |
| `docs/ARCH-REFACTOR-2026-12-12.md` | B0-B9 | 现行改造计划 |
| `docs/GC-DESIGN.md` | 全文 | GC 设计、不变量、风险面 |
| `docs/REVIEW-2026-12-12.md` | §2, §3, §4 | 已验证正确地基、语义缺陷、架构层问题 |
| `docs/PLAN.md` | 批次状态表 | P0-P6/B0-B9 完成记录 |
| `docs/CORRECTION-2026-12-10.md` | C0-C7 | 解环判据、方向修正 |

---

## 8. 启动清单

开始 Phase 1 前请确认：

- [ ] 当前 `main` 分支所有测试通过 (`cargo test --all-targets`)
- [ ] 创建 `feat/arch-refactor-phase1` 分支
- [ ] 备份当前 `tests/golden/bytecode/` 目录
- [ ] 阅读 biujs `src/vm/gc.rs` 与 `src/vm/value.rs` 核心实现
- [ ] 确认团队对 `unsafe`/`Gc` 契约理解一致

---

*文档版本：v0.1 (2026-12-14 初稿)*
*维护：随实施进度同步更新，完成后归档为 `docs/archive/`*