# evalit Async 支持系统设计

> 状态：**已实施（P0-B + P1-E，2026-12-21；2026-12-22 起改为 await-only yield，移除 `PollBudget`）**。旧的 VM 内置 `TaskTable`、`Value::Promise`、脚本 `spawn` 与内部调度器已删除；P1-E 已把 `pcall`/数组高阶方法/回调改成 VM 帧 + 续体驱动（旧 Rust 递归回调实现已删除）。本文描述的是当前实现遵循的契约。宿主同步调用边界（`Session::call_function`/`VM::call_value`）仍是同步入口，见第 9 节。
>
> 关联文档：`AGENTS.md`、`docs/GC-DESIGN.md`、`docs/TESTING.md`、`docs/REFACTOR-PLAN.md`。

## 1. 决策摘要

本设计采用以下不可回退的原则：

1. **架构优先**：允许破坏性 API 变更，不为旧 Promise/TaskTable 保留兼容层。
2. **脚本引擎不提供 Promise**：没有语言层 Promise 构造、组合、resolve、缓存或任务表。
3. **没有 `spawn`**：脚本不能创建任务，引擎内部也不做多任务调度。
4. **host 拥有异步工作**：真实 Future/Task 由 host 调度，通过 `Resolver` 把结果交回引擎。
5. **Resolver 模式**：host 异步函数返回一个 opaque awaitable，host 在任意线程/任务中 resolve/reject/cancel；VM 只负责挂起和恢复。
6. **host 驱动 VM**：`VM` 暴露 `poll_run(cx)`，host 用 tokio 或自己的 executor 驱动它；`await` 是唯一让出点，VM 不提供 CPU 时间片；引擎不做嵌套 executor。
7. **单执行上下文**：一个 VM 同一时刻只有一个脚本执行状态；需要并行脚本时由 host 创建多个 VM/Session。

**非目标**：脚本 Promise、脚本任务抢占、任务公平性、CPU 时间片/无 await 时的主动让出、任务表、脚本 `spawn`、Promise 组合器、引擎内置 executor、自动依赖 tokio、跨 VM 异步句柄。

## 2. 术语

| 术语 | 含义 |
|---|---|
| `HostAwaitable` | host 提供的 opaque 异步值；脚本只能持有、传递和 `await`，不能构造或解析 |
| `Resolver` | host 持有的控制端；`resolve` / `reject` / `cancel` 一次 awaitable |
| `OwnedValue` | VM 无关的 owned 数据值，用于跨 VM/host 线程边界传递结果 |
| `HostContext` | host 函数在 VM 线程上拿到的上下文，可创建 awaitable、访问 VM 能力 |
| `poll_run` | 宿主调度的 VM 单次推进入口；执行到完成或等待未完成 host awaitable 时返回 `Ready` / `Pending`，无指令预算 |
| `Session` | 宿主持有并可多次驱动 VM 的会话；一个 Session 同一时刻只有一个活动脚本调用 |

## 3. 总体架构

```text
┌─────────────────────────────────────────────────────────────┐
│ host executor（tokio / 自定义）                             │
│  - 调度 host async task / IO                                │
│  - poll VmRun / Session::poll                               │
│  - timeout / select! / cancel                               │
└───────────────┬─────────────────────────────────────────────┘
                │ poll_run(cx) / waker
                ▼
┌─────────────────────────────────────────────────────────────┐
│ VM 执行引擎（单状态机）                                      │
│  - 单一 State：数据栈、寄存器、帧、pc                       │
│  - await 遇到未完成 HostAwaitable → 登记 waker 并挂起        │
│  - 仅在 await 挂起时返回 Pending；无 await 的 CPU 执行不让出 │
│  - 无 TaskTable、无脚本任务、无内部时间片/公平调度            │
└───────────────┬─────────────────────────────────────────────┘
                │ HostAwaitable 共享状态（Arc）
                ▼
┌─────────────────────────────────────────────────────────────┐
│ HostAwaitableState                                          │
│  Pending → Resolved(OwnedValue) | Failed(RuntimeError)      │
│          | Cancelled → Consumed                             │
└───────────────▲─────────────────────────────────────────────┘
                │ resolve/reject/cancel + wake
┌───────────────┴─────────────────────────────────────────────┐
│ Resolver（host 持有，Send）                                 │
│  - host 自己调度真实 Future                                  │
│  - 完成后写入 owned 结果并唤醒 VM                            │
└─────────────────────────────────────────────────────────────┘
```

异步边界只发生在两处：

- **VM → host**：脚本 `await` host 提供的 awaitable；host Resolver 唤醒 VM。
- **host → VM**：host 通过 `poll_run`/`VmRun` 驱动 VM，并可在最后 await 脚本执行结果。

引擎不拥有 host Future，也不创建 Promise。

## 4. 值表示与所有权

### 4.1 内部值

`Value` 仍是 VM 内部运行时值，保留标量、字符串、`Gc<Object>` 等表示；**删除 `Value::Promise(TaskId)`**。

新增 opaque 的 host awaitable 值，建议形态：

```rust
pub enum Value {
    // ... existing variants
    HostAwaitable(HostAwaitable),
}
```

`HostAwaitable` 内部是 `Arc<HostAwaitableState>`：

- 它不是 GC 对象，不参与 GC Trace；
- 它不包含 `Gc`/`Value`；
- 脚本不能构造它，只能从 host 函数返回值或 host context 获得；
- 它可以被脚本保存在变量/数组/对象中并稍后 `await`；
- VM 销毁时，若 Resolver 仍持有 `Arc`，host 侧解析仍安全；没有 VM 指针可悬垂。

`HostAwaitable` 不是语言层 Promise：不提供 `then/all/race/resolve`，不暴露给脚本创建，也不实现结果缓存。

### 4.2 Host 边界数据

host 与 VM 跨线程/跨生命周期传递结果使用 `OwnedValue`（具体类型名可在实现时确定）：

- 只包含 VM 无关的 owned 数据（标量、字符串、容器等深拷贝）；
- **不包含 `Gc`、`Value`、`HostAwaitable`**；
- 由 VM 在恢复执行时转换为 `Value` 并分配 GC 对象；
- 失败结果使用不含 `Gc` 的 owned `RuntimeError`；`Thrown` 若保留，应携带 owned 错误值。

因此 host future 不需要 root 任何脚本对象；不要再要求“future 捕获 `Value` 时调用 `vm.root`”。

## 5. HostAwaitable 生命周期

### 5.1 状态机

```text
Pending
  ├─ resolve(OwnedValue) ──> Resolved(OwnedValue)
  ├─ reject(RuntimeError) ─> Failed(RuntimeError)
  └─ cancel / Resolver drop ─> Cancelled

Resolved / Failed / Cancelled
  └─ VM await 取走结果 ─────> Consumed
```

规则：

1. **one-shot**：一个 awaitable 只能成功 `await` 一次；第二次 await 返回已消费/无效 awaitable 错误。
2. `Resolver` 不实现 `Clone`，`resolve`/`reject`/`cancel` 消费自身；状态机在锁内拒绝重复终态转换。
3. `Resolver` 未 resolve 就被 drop，等价于 `cancel`，必须唤醒等待者，避免 VM 永久挂起。
4. resolve-before-await 合法：先保存结果，脚本之后 await 时立即完成。
5. VM 在 await 后丢弃/销毁也是安全的：awaitable 状态只在 `Arc` 内，不访问已释放的 VM 堆。
6. 需要多次读取结果时，由 host 提供自己的 shared awaitable 或业务对象；引擎不实现 Promise 缓存。

### 5.2 Waker 协议

`HostAwaitableState` 内部使用同步原语（例如 `Mutex<AwaitableInner>`）保护状态和 `Option<Waker>`：

- VM poll 到 `Pending` 时，在**同一把锁内**检查状态并登记/替换 `cx.waker()`；不能先检查再锁外登记，否则会丢 wake。
- Resolver 写入终态时，在锁内取出 waker，**释放锁后**调用 `wake()`。
- waker 来自宿主 executor 对 VM future/Session 的 poll 上下文，可以被 host 从其他线程唤醒。
- waker 只负责唤醒“驱动 VM 的任务”，不直接调用 VM。

## 6. VM 执行模型

### 6.1 单状态

一个 VM 只有一个活动 `State` 和帧栈：

- 删除 `TaskTable`、`TaskSlot`、脚本任务 `State` 切换、`suspended_main`、`spare_state`；
- 删除脚本任务队列、时间片、任务公平性、脚本任务取消和 deadlock 检测；
- `await` 挂起的是整个 VM 状态，不是某个脚本任务；
- 同一 VM 同一时刻只允许一个活动脚本调用；并行脚本由 host 创建多个 VM/Session。

### 6.2 `await`

执行 `await expr` 时：

1. 要求 `expr` 是 `HostAwaitable`。建议严格化：非 awaitable 返回明确错误，不再保留旧 `7.await` 直通语义；需要统一链时 host 可返回已 resolved 的 awaitable。
2. 轮询 awaitable 共享状态：
   - `Resolved(value)`：在 VM 线程把 `OwnedValue` 物化为 `Value`，标记 `Consumed`，继续执行；
   - `Failed(err)`：把 owned 错误映射为 `RuntimeError`，标记 `Consumed`，抛给脚本；
   - `Cancelled`：返回取消/awaitable 已关闭错误；
   - `Pending`：登记 waker，挂起 VM 状态，`poll_run` 返回 `Pending`；
   - `Consumed`：返回已消费错误。
3. 回调运行在 VM 回调帧上，但内建回调（`pcall`/数组高阶方法）仍是同步操作：回调里 await **已就绪** awaitable 可以完成并继续；await **未完成** awaitable 返回 `CannotSuspend`（消息指明 native callback），不会挂起内建调用；`poll_run` 路径同样转成该错误，可由外层 `pcall` 捕获或向上抛（与同步路径一致）。

### 6.3 `poll_run` 与 await-only yield

```rust
impl VM {
    /// 同步执行：不替 host 驱动异步工作；遇到 pending awaitable 返回明确错误。
    pub fn run_blocking(&mut self) -> Result<Option<OwnedValue>, RuntimeError>;

    /// 宿主调度入口：执行到完成，或等待未完成 host awaitable 时返回 Pending。
    pub fn poll_run(
        &mut self,
        cx: &mut Context<'_>,
    ) -> Poll<Result<Option<OwnedValue>, RuntimeError>>;
}
```

契约：

- `poll_run` 执行脚本直到完成、返回错误，或等待未完成的 host awaitable；
- **只有等待未完成 host awaitable 才返回 `Pending`**，返回前必须已登记 waker；不存在“预算耗尽”返回路径或 self-wake；
- 无 await 的 CPU 执行在一次 poll 内连续执行到完成/错误，**不主动让出**；VM 不提供 CPU 时间片；
- 主脚本完成后返回 `Ready`；之后再次 poll 属于调用方错误（wrapper 可标记完成）；
- `run_async`/`Script::run` 是 `poll_run` 的薄 `Future` 包装；它们只在 await 挂起，不包含隐藏的 CPU 时间片；
- `run_blocking` 走直接同步循环，不经过 `poll_fn`，不 poll host Future；若脚本 await 未完成的 host awaitable 则返回明确错误；
- VM 自身仍保留 step/timeout/memory 等“脚本执行护栏”，它们只覆盖脚本执行边界，不覆盖 host awaitable 的等待时间；需要限制纯 CPU 循环时由宿主配置 `with_timeout` / `with_step_limit`，或把 CPU 密集脚本交给 `run_blocking` + `spawn_blocking`；
- IO 等异步脚本应在等待点 `await`；不依赖 `poll_run` 对纯 CPU 段的抢占。

### 6.4 调度权

`poll_run` 只在等待 host awaitable 时返回 `Pending`，waker 由 Resolver 触发。**`await` 是唯一让出点**：脚本在等待 host 异步结果时把执行权交还 host，宿主可以调度其他任务、`select!` 或取消等待中的 awaitable；纯 CPU 循环不会被抢占。

因此：

- host 的 `tokio::time::timeout` / `select!` 只对**等待 host awaitable 的脚本**生效；
- 纯 CPU 执行若需要强限制/取消，用 VM 的 `with_timeout` / `with_step_limit`，或放到 `run_blocking` + `spawn_blocking` 的独立线程，由任务层控制；
- 不再有 VM 内部 256 指令时间片循环。

## 7. Host API 与 Resolver 模式

### 7.1 host 异步函数

host 函数返回一个 `HostAwaitable`，并在 host 侧自行调度真实工作：

```rust
env.define_async_host("fetch", |cx: &mut HostContext, url: String| {
    let (awaitable, resolver) = cx.create_awaitable();
    // host 自行选择 runtime、线程、oneshot 或手动 resolve
    host_runtime.spawn(async move {
        match fetch(url).await {
            Ok(body) => resolver.resolve(OwnedValue::from(body)),
            Err(err) => resolver.reject(RuntimeError::internal(err)),
        }
    });
    Ok(awaitable)
});
```

`HostContext::create_awaitable()` 在 VM 线程上创建对象/句柄并返回：

- `Value`/opaque awaitable，交给脚本；
- `Resolver`，host 可以移动到任意线程或任务。

核心引擎不依赖 tokio；host 若使用 tokio，可自行捕获 runtime handle，或使用可选的宿主适配层。

### 7.2 链的归属

- host 可以把多个 Future、重试、并发、超时全部封装在自己的 async task 中，最后只 resolve 一个 awaitable；
- 脚本只看到“调用 host 函数 → await 一个 awaitable → 取结果”；
- 脚本没有 Promise 组合器、没有 `spawn`、没有任务对象；
- 若业务需要脚本侧“并发”，由 host 提供返回 awaitable 的函数，或使用多个 VM；引擎不提供任务并发。

### 7.3 host 驱动 VM

host 可以用：

```rust
let result = tokio::spawn(async move { script.run().await }).await;
```

或用手动 `Session::poll(cx)` 把 VM 纳入自己的事件循环：

```rust
let mut session = session;
let fut = poll_fn(|cx| session.poll(cx));
tokio::time::timeout(Duration::from_secs(5), fut).await
```

该 timeout 只能在脚本等待 host awaitable 时生效；无 await 的 CPU 循环不会让出（见 6.4）。需要抢占 CPU 段的宿主应改用 VM 的 `with_timeout` / `with_step_limit`，或通过 `run_blocking` + `spawn_blocking` 在独立线程运行。

`Script::run`/`Session` 的最终结果是脚本执行结果，host 可作为异步链的最后一节来 await。

### 7.4 取消与超时

- 单个 awaitable：host 调用 `Resolver::cancel`/`reject`，或 drop Resolver；等待中的 VM 会收到取消错误。
- 整次 VM 执行：等待 host awaitable 时，host 可在 executor 层 timeout/abort 或丢弃 `VmRun`；纯 CPU 执行期间 `poll_run` 不主动让出，外层 timeout 不会生效，需用 VM 的 `with_timeout` / `with_step_limit`，或改用 `run_blocking` + `spawn_blocking`。
- VM 不再承诺“在 await host future 时触发 VM 内部 timeout”；这是 host executor 的职责。
- 引擎可提供 `Cancelled` 等结构化错误，不能让取消变成脚本可达 panic。

## 8. 错误语义

建议新增/明确以下错误分类，避免把 async/cancel 混进 `RangeError(String)` 或 `Internal`：

- await 非 awaitable；
- await 已消费 awaitable；
- awaitable 被取消/Resolver 关闭；
- host reject 携带的 owned `RuntimeError`；
- 资源限流（step/timeout/memory）与脚本执行错误分离。

所有跨 host 边界的错误都不含 `Gc`。`RuntimeError::Thrown` 若保留，必须使用 owned 值。

## 9. 调用边界与重入（P1-E 已实施）

**当前实现**：

- **脚本→脚本调用**：字节码 `Call/CallEx` 直接压 VM `Frame`，与是否在回调中无关。
- **内建回调（`pcall`、`map/filter/find/find_index/for_each/every/some/reduce`）**：由
  `VM.continuations: Vec<Continuation>` 显式续体栈 + `Frame.callback` 回调帧驱动。
  调用点保存 `CallerState { pc, rsp, rbp, depth }` 并把快照元素/谓词/累加器/中间结果放进续体
  （它们由 `VMRoots`/`heap_live_bytes` 作为 GC 根追踪）；脚本回调通过
  `State::open_callback_frame` 开帧，回调 `Ret` 后 `resume_continuation` 继续下一个回调，
  完成后写 R0 并跳到调用指令下一条。原生回调（如 `map(abs)`）仍同步执行，但不再递归进入脚本。
- **错误展开**：循环在错误点 `attach_trace` 后调用 `handle_error`/`handle_error_until` 从内向外
  弹续体：`Continuation::Pcall` 把错误转成 `[false, message]` 并继续；数组高阶方法丢弃续体继续
  向外冒泡（外层 `pcall` 仍可捕获）。trace 帧包含回调帧与脚本调用者。
- **`await` 与回调**：回调运行在 VM 帧上，但内建回调没有可挂起的续体；回调里 await 已就绪
  awaitable 正常完成，await pending awaitable 在同步路径返回 `CannotSuspend`，在 `poll_run`
  路径检测到续体栈非空时同样返回 `CannotSuspend`（`tests/feature/async_support.rs`、
  `tests/system/call_frames.rs`）。
- **护栏**：主循环与 `run_sync_until_depth` 共享 `guard_steps`/`next_guard_check` 与
  step/timeout/memory 检查，回调内部指令同样计入；`pcall` 捕获限流错误后下一条指令立即再次触发。
- **宿主边界（保留同步重入）**：`VM::call_value`/`Session::call_function` 仍通过
  `invoke_script_sync -> run_sync_until_depth` 同步执行（保存/恢复寄存器、pc、栈；`cont_base`
  隔离本层续体，本层错误不会误触发外层脚本的 `pcall`）；这是宿主主动发起的同步调用，
  不是脚本回调递归。`MAX_NATIVE_CALL_DEPTH = 128` 只约束宿主 `call_value` 重入与
  `VM::call_value(pcall)` 回退（`call_value_inner` 的 pcall 分支）。脚本内 `pcall`（含作为
  函数值的 `CallEx`）与数组回调不再消耗该深度，递归深度由 `STACK_MAX` 帧/数据栈上限保护并
  返回 `StackOverflow`（`tests/system/stack_usage.rs` 在小栈上验证）。

**与 P1-E 目标的对应/偏差**：

1. 所有脚本回调（`pcall`/数组高阶方法/脚本函数调用）都在 VM 帧/续体上，不依赖 Rust 调用栈；
2. 2MB 线程栈安全：小栈（256KB）下 300 层 `map` 回调递归通过，1500 层返回 `StackOverflow`；
3. 回调内 `await` 的规则已明确为 `CannotSuspend`（未完成）而不是让其挂起内建调用——这是
   保留的语义决策，因为内建方法本身不返回 awaitable；`poll_run` 与同步路径一致；
4. 尚未实现可 poll 的 host→script 异步调用（`Session` 的 `call_function` 仍是同步 API，需在
   `poll` 的 `Ready` 后调用），属于宿主边界而非回调递归；`VM::call_value(pcall)` 回退仍多一层
   Rust 重入（单层，内部回调走续体）。

## 10. 删除/替换清单

| 旧实现 | 新设计 |
|---|---|
| `Value::Promise(TaskId)` | 删除；由 opaque `HostAwaitable` 表示 host 异步值 |
| `TaskId` 公共导出 | 删除；host 不感知内部句柄 |
| `runtime/vm/task.rs` 的 `TaskTable`/`TaskSlot` | 删除；由 `HostAwaitableState` + `Resolver` 替代 |
| 脚本任务 `TaskSlot::Script/Ready/Failed` | 删除；引擎无脚本任务 |
| `spawn` 全局函数、`spawn_script_call`、`VM::spawn_task`、`VM::tasks` | 删除 |
| VM 内部时间片、任务公平性、deadlock 检测 | 删除；host executor 负责调度 |
| `AsyncFunction`/`AsyncCallable` 持有 `Future` 由 VM poll | 改为 host 调度 + `HostContext::create_awaitable` + `Resolver` |
| future 捕获 `Value` 需 `vm.root` | 删除该规则；future 只处理 owned 数据，结果由 Resolver 交回 |
| 重复 await promise 的内建语义 | 删除；one-shot awaitable，需要缓存由 host 提供 |
| 旧 async feature 测试 | 替换为 Resolver/宿主调度测试 |

## 11. 不变量与测试矩阵

实现必须维持：

- `I1`：引擎内部无脚本任务、无 Promise、无 `spawn`、无嵌套 executor。
- `I2`：`poll_run` 返回 `Pending` 当且仅当等待未完成的 host awaitable，且返回前已登记 waker；不存在预算耗尽/self-wake 路径。
- `I3`：`HostAwaitableState` 的终态转换和 waker 登记在同一同步原语下完成；wake 在锁外。
- `I4`：Resolver 不持有 VM 指针，不调用 VM；只写共享状态并唤醒 waker。
- `I5`：`OwnedValue`/error 不含 `Gc`；VM 恢复执行时才物化 GC 对象。
- `I6`：一个 awaitable 只能被成功 await 一次；Resolver drop 必须变成 Cancelled。
- `I7`：一个 VM 同一时刻只有一个活动脚本执行状态。

测试矩阵：

1. resolve-before-await；
2. pending-await 后由 Resolver 唤醒；
3. Resolver 在另一线程 resolve；
4. reject 错误传播；
5. Resolver drop → await 收到取消错误；
6. 重复 await 返回已消费错误；
7. awaitable 存入数组/对象/闭包，GC 后仍可 await（按 VM 根保障）；
8. VM drop 后 Resolver 仍可安全 resolve（无 UB）；
9. 无 await 的 CPU 脚本在 `poll_run` 一次内完成且不 self-wake；等待 host awaitable 时 `Pending` 并由 Resolver 唤醒；
10. tokio spawn 驱动、`select!`/timeout/取消；
11. host 手动 poll `Session`；
12. 无 `spawn`、无 Promise 构造与组合器的编译/运行测试；
13. native 回调路径的 await 限制显式测试；
14. `VM::with_gc_stress(true)` 下 host awaitable 结果物化与容器 GC 压测（`tests/system/gc_roots.rs`）。

## 12. 与既有 P0/P1 计划的融合

**能融合，而且 async 重构应直接并入 P0-A（值所有权）与 P0-B（async 重构）；但不是原清单简单叠加，必须删除/改写旧计划中假设 VM 内部有多任务的部分。** 详表见 `docs/REFACTOR-PLAN.md`，关键调整：

- 保留：P0-A owned value/跨 VM 边界、P0-C GC root（去掉异步 future 部分）、P0-D 编译器、P0-E panic/abort、P0-G 错误、P0-H 测试 CI。
- 改写：P0-F 不再处理 TaskTable 上限/回收；改为 host awaitable 生命周期由 Resolver 管理，VM 内存计费仍覆盖脚本侧对象。
- 删除：旧 P1-4 的脚本任务生命周期、任务公平性、任务取消、任务表回收、deadlock 检测。
- 替换：P1-D 的 host async API 采用 `HostContext::create_awaitable` + Resolver；`Session::poll` 成为宿主驱动入口。
- 新增/强化：P1-E 调用帧统一（已实施）：`pcall`/数组回调走 VM 续体，`run_sync_until_depth` 只保留为宿主同步重入入口；回调内 `await` pending 统一报 `CannotSuspend`。
- 语言层：P1-G 要求 `await` 严格只接受 `HostAwaitable`，旧 Promise 测试删除或迁移到 host awaitable 测试。

旧计划中的 async 部分不再独立存在；它是“值所有权 + 单状态 VM + Host Resolver + poll_run”这一条主线的组成部分。
