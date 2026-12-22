# evalit 改造操作日志

> 对应 `docs/REFACTOR-PLAN.md`。记录工作包、提交、验证结果与执行中的偏差点。

## 2026-12-21

- `66294f2` docs: 添加 async 目标设计与 P0/P1 改造计划。
  - 新增 `docs/ASYNC-DESIGN.md`、`docs/REFACTOR-PLAN.md`，更新文档索引与 TODO。
  - 下一步从 Wave 1（不破坏公共 API 的正确性修复）开始。

- P0-D（部分）：寄存器分配不再在耗尽时回退到 R0 并静默覆盖操作数。
  - `RegAlloc::alloc/alloc_def` 改为返回 `Result`；删除被锁定寄存器耗尽时的
    `registers[0]` 兜底。
  - codegen 改为逐个生成实参/捕获/枚举字段并立即 Push、写回并释放寄存器，
    避免一条 MIR 指令要求超过寄存器文件容量的操作数同时驻留。
  - 修复 `store_jump_args` 中 `locked` 跨实参累积导致大量 phi 实参耗尽寄存器。
  - 新增 17 实参调用与 17 捕获闭包回归测试；更新受影响字节码 golden。
  - 偏差：无。golden 变化仅限 `call_with_live_values.txt`（调用序列语义等价，
    操作数生成顺序调整）。

- P0-D（部分）：修复闭包参数解析与条件位置的结构体字面量歧义。
  - `closure` 语法改用与函数一致的 `fn_params`，`parse_closure` 遍历完整参数列表；
    支持多参数/可选类型注解，`|a, b|` 不再丢失第二个参数。
  - `if`/`while` 条件和 `for` 迭代器改用 `scrutinee_expression`，避免 `if x {}`
    被解析成空结构体字面量。
  - 新增多参数闭包、map 双参数回调、空块条件/迭代测试。
  - 偏差：无。语义/类型检查与 lowering 原本就支持多参数闭包，仅修复解析入口；
    golden 不受影响。

- P0-D（部分）：统一名字解析、命名函数捕获与函数身份。
  - `lower_call` 改为局部绑定优先，局部闭包遮蔽同名顶层函数时走间接调用；
    静态无捕获函数仍保留直接 `Call`。
  - 具名函数提前声明，带捕获具名函数在第二趟通过新增
    `LoadCurrentClosure` MIR/bytecode opcode 获取当前闭包，支持捕获函数自递归。
  - VM 增加按 `FunctionId` 缓存的静态函数对象并纳入 GC roots，保证 `f == f`
    且避免每次取函数值都分配对象。
  - 新增遮蔽、捕获命名函数、捕获递归、函数身份测试。
  - 偏差：新增了一个仅用于闭包自引用的 `LoadCurrentClosure` opcode；
    嵌套具名函数仍受既有语义/类型检查器不支持的限制（非本工作包引入）。

- P0-E（部分）：加固内建方法、JSON 序列化与数值边界，脚本输入不再触发 panic。
  - `pad_start`/`pad_end` 统一为 `pad_text`：按字符数补齐（多字节安全），负长度 / 空
    填充串 / 目标超过 `MAX_PAD_TARGET_CHARS = 1_000_000` 返回运行时错误；原先按字节
    截断可能切坏 UTF-8 或无限循环。
  - `last_index_of` 在空字符串 / 空数组上先返回 `-1`，修复 `len - 1` 下溢 panic。
  - `to_fixed`/`to_exponential`/`to_precision` 的精度参数限制在 `0..=100`，越界返回
    运行时错误，避免巨量分配或非法格式。
  - `merge` 先校验接收者类型并快照参数后释放共享借用再修改接收者：`m.merge(m)` 不再
    `RefCell` panic；Map 合并 Table 遇到非字符串 key 返回 `InvalidArgument` 而非
    `unwrap` panic；Table 写入错误向上传播。
  - `format()` 无参不再索引 `args[0]` panic；`abs(i64::MIN)` 返回 `Overflow`。
  - `runtime::json::to_json` 统一 JSON 边界（`json_stringify` 与
    `serde_bridge::value_to_json`），加入循环引用检测（`BTreeSet<Gc<Object>>`）与
    `MAX_JSON_DEPTH = 128` 深度上限；循环引用返回 invalid operation，超深返回
    RangeError。`Serialize for Value` 也加线程局部深度 / 循环守卫，避免栈溢出。
  - 新增 `native_method_bad_inputs_return_errors_instead_of_panicking` 与 JSON 循环 /
    深层嵌套错误测试。
  - 验证：`cargo test --all-targets --no-fail-fast` 全绿；`cargo test
    --no-default-features` 全绿；`EVALIT_GC_STRESS=1 cargo test --test feature native`
    全绿。
  - 偏差：`pad_*` 从按字节改为按字符计数（与 JS `padStart`/`padEnd` 语义一致，
    现有测试均为 ASCII 未受影响）；精度参数上限 100 为行为收紧；`to_json` 的 visited
    集合在错误路径提前返回时不做回滚（每次调用新建集合，顶层返回即丢弃，无状态泄漏）。

- P0-G（部分）：`Script::run_blocking` / `Script::run` 保留 `RuntimeError` 变体。
  - 两个入口原先都用 `RuntimeError::internal(format!("{err:?}"))` 重新包装运行时
    错误，宿主拿到的永远是 `Internal`，无法匹配 `Overflow` / `RangeError` /
    `StackOverflow` 等具体错误；`run_blocking_as` / `run_as` 却直接透传，行为不一致。
  - 改为 `map_err(Error::from)` 原样透传；`run_blocking` 的 `'static` 生命周期不变。
  - 新增 `script_blocking_entry_point_preserves_runtime_error_variants` 与
    `script_async_entry_point_preserves_runtime_error_variants`。
  - 验证：`cargo test --test system error_boundary` 全绿。
  - 偏差：无；属于 P0-G 的先行修复，错误边界其余项（`Error` 的 `Display` /
    `std::error::Error`、`CompileError` 访问器、`Thrown(OwnedValue)`）仍待办。

- P0-E（部分）：内建方法 / `pcall` 回调脚本的重入深度上限，避免 Rust 栈溢出 abort。
  - 复现：`fn rec(n) { ... [n].map(|x| rec(x - 1)) ... } return rec(1500);` 在 2MB
    线程（tokio 工作线程默认栈）上直接 `fatal runtime error: stack overflow`。
  - 根因：`run_instruction` 的巨型 match 在 debug 构建下栈帧约 50KB（asm 实测
    49,952 字节）；内建方法经 `call_value -> invoke_script_sync ->
    run_sync_until_depth -> run_instruction` 重入时，每层都压着这个大栈帧，
    2MB 只能撑 ~35 层。
  - 新增 `VM::exec_instruction` 分派：`CallMethod` / `CallNative` 直接进入独立的
    `exec_call_method` / `exec_call_native`（`run_instruction` 的对应 arm 也改为
    调用它们），重入链上不再经过大栈帧；debug 下每层降到约 10KB。
  - `VM::call_value` 拆为包装层 + `call_value_inner`，用 `native_call_depth`
    计数并在所有返回路径递减；超过 `MAX_NATIVE_CALL_DEPTH = 128` 返回
    `RuntimeError::StackOverflow`。
  - 新增 `callback_recursion_is_bounded_on_a_two_megabyte_stack`：2MB 线程上
    1500 层回调递归返回 `StackOverflow`，50 层正常返回；另用探针确认
    map/filter/reduce/for_each/find/find_index/every/some/pcall 在 2MB 上均安全
    （depth 128 最小约需 1.4MB）。
  - 验证：`cargo test --all-targets --no-fail-fast` 全绿；`cargo test --test system
    stack_usage` 全绿。
  - 偏差：`run_instruction` 自身仍是约 50KB 的 debug 栈帧（非重入路径）；
    彻底消除 Rust 递归属于 P1-E 的统一帧改造。回调递归超过 128 层会报
    `StackOverflow`，而纯字节码递归仍由数据栈上限约束。

- P0-E（部分）：编译输入静态资源上限，深嵌套 / 长链 / 超大源码返回 `CompileError`。
  - 复现（2MB 线程）：`return [[[...1...]]];`（500 层）在 **parse** 阶段 abort
    （pest 的 native stack guard 按每检查点 64KB 估算，debug 下深层 `[`/`{` 的语法
    规则帧远大于该值，守卫来不及触发）；`return 1 + 1 + ...`（1000 项）、
    `else if` 链（1000）、`f(1)(1)...`（1000 层）在 typecheck / lowering 递归中 abort。
  - 新增 `src/compiler/limits.rs`：
    - 解析前：源码 ≤ `MAX_SOURCE_BYTES = 1MB`；词法括号嵌套深度（`(` `[` `{` 合计）
      ≤ `MAX_NESTING_DEPTH = 128`，扫描时跳过字符串 / 字符字面量 / 行注释 / 嵌套块注释。
    - 解析后：AST 深度 ≤ `MAX_AST_DEPTH = 256`，遍历语句 / 表达式 / 模式 / 类型 /
      item / match arm 全部节点，拦截不增加括号深度的长链。
  - `ErrorKind` 新增 `Limit(String)`；`compile_inner` 在 parse 前后接入检查。
  - 验证：2MB 线程上此前 abort 的输入全部返回 `Limit` 编译错误；边界内输入
    （128 层数组 / 块 / 括号，250 项运算符链，125 层 `else if` / 调用链）编译成功；
    字符串 / 注释 / 字符字面量里的括号不计深度；`cargo test --all-targets
    --no-fail-fast` 全绿。
  - 偏差：AST 深度上限 256 会把一些原本能编译的超长链（如 1000 层 `o.a.a...`、
    1000 个 `!`/`-` 前缀）从「可用」收紧为编译错误；这是有意的静态资源上限。
    嵌套块注释 4000 层仍由 pest 返回 ParseError（`stack limit reached`），仍是可捕获的
    `CompileError`，未单独加词法上限。

- P0-G（部分）：`Error` 实现 `Display + std::error::Error`，`CompileError` 暴露结构化访问器。
  - `CompileError` 新增 `kind() -> CompileErrorKind`（`Parse`/`Type`/`Semantic`/`Verify`/
    `Limit`，稳定分类，不暴露内部错误结构）、`line()`、`col()`、`span_text()`、
    `detail()`；`CompileError::new` 收为 `pub(crate)`。
  - `CompileError` 的 `Display` 从 `Error on {}@{:?}, detail: {:?}` 改为可读格式：
    有出错片段时 `Error on {span} at line: {line}, col: {col}: {kind}`，无片段时
    `Compile error at line: {line}, col: {col}: {kind}`；保留既有 `Error on` /
    `line:` / `col:` 定位信息。
  - `Error` 实现 `Display` 与 `std::error::Error`，可自然参与 `?` 与 `Box<dyn Error>`；
    `lib.rs` 导出 `CompileError`、`CompileErrorKind`。
  - 新增 `compile_error_exposes_structured_accessors` 与
    `error_implements_display_and_std_error`。
  - 验证：`cargo test --all-targets --no-fail-fast` 全绿（含 smoke 对错误文本的断言）。
  - 偏差：`Error::source()` 暂未返回内部错误（`CompileError<'i>` 借用源码，无法作为
    `'static` trait object 返回；运行时错误可返回但为保持一致暂留默认 `None`），
    待 P1-C 让编译错误持有源码/行表后统一；`Type`/`Semantic` 的 `detail` 仍用内部
    结构的 Debug 文本，P1-C 再统一格式化。`Thrown(OwnedValue)` 依赖 P0-A，仍待办。

- P0-A（阶段 1）：引入 `OwnedValue`，`Script`/`Interpreter`/`Environment`/`RuntimeError`
  不再泄漏裸 `Gc`。
  - 新增 `src/runtime/owned.rs`：VM 无关的 owned 值（标量 / 字符串 / 数组 / 元组 / map /
    普通对象 / 表 / 结构体 / 枚举 /宿主对象），`Value::to_owned_value()` 深拷贝快照
    （循环引用检测 + `MAX_OWNED_DEPTH = 128`），`OwnedValue::to_value(&mut VM)` 在 VM 堆上
    物化（子对象用 `VM::root` 保活）。`OwnedValue` 提供 `as_*`/类型名/`PartialEq` 与
    `From` 标量、`Vec`、`Option`、map 转换；`Serialize` + `to_json()`（serde feature）。
  - `RuntimeError::Thrown(Value)` → `Thrown(OwnedValue)`；`error`/`assert`/`panic` 在抛出时
    快照，`pcall` 通过 `error_value(vm, err)` 物化回脚本值。错误不再持有 `Gc`，可安全显示。
  - `Environment::insert` / `with_variable` 接受 `Into<OwnedValue>`；`EnvVariable` 新增
    `Owned(OwnedValue)`，VM 启动时 `ensure_prepared()` 物化（每个 VM 独立一份）；
    `remove_as` 替换为 `remove_owned`。
  - `Interpreter::eval` / `eval_async` 与 `Script::run_blocking` / `run` 返回
    `Option<OwnedValue>`；`Script::run_*_as` / `run_*_serde` 仍在 VM 存活期间转换。
  - 测试：新增 `tests/system/owned_value.rs`（每 VM 独立物化、跨 VM 往返结构体/枚举/数组、
    VM 销毁后读取、循环引用/深嵌套拒绝、Thrown owned、owned→JSON）；测试辅助迁移到
    `OwnedValue`；serde 跨 VM 注入测试改用 `with_serde`/`run_blocking_serde`；
    `value_to_json` 的 gateway 用例改用 `OwnedValue::to_json`。
  - 验证：`cargo test --all-targets --no-fail-fast`、`cargo test --no-default-features`、
    `cargo test --doc` 全绿；`EVALIT_GC_STRESS=1` 下 `system owned_value` 与 `feature native`
    全绿。
  - 偏差：`VM::run` / `VM::run_async` / `VM::call_value` 暂时仍返回裸 `Value`（低层接口，
    调用方必须保持 VM 存活）；P0-B 会把 `VM::run_blocking` / `poll_run` 定为 owned 入口。
    `HostObject` 字段/方法签名仍是 `Value`（P0-C 处理）；`to_value`/`from_value`/
    `value_to_json` 仍是 VM 绑定的低层接口，宿主优先用 owned 路径。

- P0-B：async 目标架构落地（HostAwaitable + Resolver + 单状态 `poll_run`），P0-A/B 里程碑完成。
  - 删除 `Value::Promise(TaskId)`、`runtime/vm/task.rs`（`TaskTable`/`TaskSlot`/`ScriptTask`）、
    `TaskId` 导出、`spawn` 全局函数、`VM::spawn_task`/`tasks`/`spawn_script_call`、内部任务
    调度器（`ready_tasks`/`current_task`/时间片/公平队列/死锁检测/`suspended_main`/`spare_state`）
    与相关 GC 根。
  - 新增 `src/runtime/awaitable.rs`：
    - `HostAwaitable`（`Arc<Mutex<AwaitableState>>`：Pending / Resolved / Failed / Cancelled /
      Consumed）与 `Resolver`（非 `Clone`，`resolve`/`reject`/`cancel` 消费自身；未解析 drop
      等价取消并唤醒等待者）；状态与 waker 同锁转换、wake 在锁外；`HostAwaitable` 不持有 VM
      指针，VM 销毁后 Resolver 仍可安全写终态。
    - `HostContext`（`create_awaitable` / `resolved`）与 `AsyncHostFunction`/`AsyncHostCallable`、
      `HostArg`（owned 实参：标量 / `String` / `Option` / `Vec` / map / `OwnedValue`，不接收
      裸 `Value`）、`IntoAwaitableResult`。
    - `Environment::define_async_host` / `with_async_host` 取代 `define_async_function`；
      `NativeFunctionObject::AsyncHost` 改持 `Arc<dyn AsyncHostFunction>`，调用时在 VM 线程
      执行 host 闭包并返回 `Value::HostAwaitable`。
  - `Value::HostAwaitable`：`type_of` 为 `awaitable`，`Display` 为 `<awaitable>`，`==` 按
    Arc 指针；JSON / serde / TableKey / `OwnedValue` 快照均明确拒绝；`await` 严格只接受
    host awaitable（普通值不再直通）。
  - VM 单状态机：`VM` 只保留一个 `State`；`poll_run(cx, PollBudget)` 有指令预算（默认
    256 步），预算耗尽 `wake_by_ref` 后 `Pending`，await pending awaitable 时登记 waker 后
    `Pending`，完成后返回 `Ready(Ok(Option<OwnedValue>))`，再次 poll 报错。`run_async` /
    `run_async_value` 是其薄 Future 包装；`run_blocking` 同步循环（pending awaitable →
    `CannotSuspend`）；`run` 保留为低层裸 `Value` 同步入口。`poll_run_value` 同时承载
    Halt/Ret/Await 与护栏/GC 安全点。
  - 新增结构化错误：`RuntimeError::InvalidAwaitable { got }`、`AwaitableConsumed`、
    `AwaitableCancelled`、`CannotSuspend { message }`；host `reject` 原样携带 owned
    `RuntimeError`。
  - native 回调（`pcall` / 数组高阶方法）的同步重入：await 已就绪 awaitable 正常物化；
    await pending awaitable 返回 `CannotSuspend`（消息指明 native callback）。
  - 测试与调用方迁移：`tests/feature/async_support.rs` 重写为 19 条 Resolver 契约测试
    （resolve-before-await、跨线程 resolve、reject、drop 取消、one-shot、容器内存活、
    同步入口/回调限制、预算 self-wake、timeout、无 spawn、opaque、arity、VM drop 后
    resolve）；删除 `embedded.rs` 的 3 条脚本 `spawn` 测试；`gateway_flow` / `examples/gateway`
    改用 `define_async_host` + `tokio::spawn` + `Resolver`；`examples/scripting` 比较 owned 值。
  - 文档同步：`AGENTS.md` 异步/GC/运行时章节、`docs/ASYNC-DESIGN.md` 状态与第 9 节、
    `docs/GC-DESIGN.md` 的 VMRoots/Value 定义、README、`docs/TODO.md`、`docs/README.md`、
    `docs/REFACTOR-PLAN.md` 状态。
  - 验证：`cargo test --all-targets --no-fail-fast` 全绿（lib 162 / smoke 32 / feature 144 /
    correctness 18 / regression 24+13 / system 89）；`cargo test --no-default-features` 全绿；
    `cargo test --doc` 全绿；`EVALIT_GC_STRESS=1` 下 feature / system gateway_flow / async
    用例全绿。
  - 偏差：`HostContext` 目前只暴露 `create_awaitable` / `resolved`，未开放裸 `&mut VM`
    （避免 host 把 `Value`/`Gc` 捕获进 future；P1-D 需要 VM 能力时再提供安全封装）；
    `HostArg` 目前覆盖常用 owned 类型，自定义类型需实现 `HostArg`；`VM::run` 与
    `VM::call_value` 仍是返回裸 `Value` 的低层接口；`pcall`/数组回调的 Rust 递归与 step
    计数局部化留待 P1-E/P0-F；`HostObject` 仍使用 `Value` 签名（P0-C）。

- P0-C：GC root 完整性 + `HostObject` owned 边界（附带修复 P0-D 多捕获闭包顺序）。
  - `Enumerator` 改为可 Trace 的具体状态（`Snapshot { values, index }` / `RangeFrom`），
    `Object::make_iterator` / `Value::make_iterator` 直接返回 `Enumerator`；数组 / map / table /
    string / range 快照里的对象由 Enumerator 自身保活。修复 `for x in a { a.clear(); ... }`
    在 GC stress 下读取悬垂 `Gc`。
  - 数组高阶方法 `map`/`filter`/`find`/`find_index`/`for_each`/`every`/`some`/`reduce`
    通过 `root_callback_operands` 把快照元素与回调对象钉成 GC root；回调清空接收者后，
    后续快照元素、`map` 中间结果、`reduce` 累加器均存活。
  - `HostObject` 字段 getter/setter 与方法实参/返回值全部改为 `OwnedValue`（getter 泛型
    `Into<OwnedValue>`，method 返回 `Result<OwnedValue, RuntimeError>`）；VM 在 `PropGet`/
    `PropSet`/`call_host_method` 边界做快照与物化，并在调用宿主方法前 clone 出 `HostObject`
    （Arc 共享数据）释放 GC 槽位借用，避免实参/返回值再次访问同一宿主对象时 `RefCell` 冲突。
    宿主数据里不再能通过安全 API 拿到属于 VM 的 `Gc`；`Object::property_get/set` 对 `Host`
    的直调返回内部错误（必须经 VM）。
  - 修复 **多捕获闭包顺序颠倒**（P0-D 补充）：`MakeFuncObj` 在按栈弹出捕获值后又
    `reverse()` 了一次，而 codegen 已按 `captures.iter().rev()` 逆序压栈（与 `MakeEnum`
    约定一致），导致两个以上捕获互换。单捕获与交换律运算看不出来；`a.len() + t` /
    `x * 10 + y` 才会暴露。删除多余 reverse 并新增 `multiple_captures_preserve_capture_order`、
    `callback_closure_multiple_captures_preserve_order`、`three_captures_preserve_order`。
  - `VM::with_gc_stress(bool)` 显式构建器（等价 `EVALIT_GC_STRESS=1`）；新增
    `tests/system/gc_roots.rs`（8 条确定性 GC stress 回归：Enumerator、8 个数组回调、
    owned 环境物化）。
  - 测试 / 示例迁移：`host_interop`、`gateway_flow`、`examples/gateway` 的 HostObject 回调改
    用 `OwnedValue`；新增 `host_object_boundary_exchanges_owned_snapshots` 验证实参快照与
    getter 物化隔离。
  - 验证：`cargo test --all-targets --no-fail-fast`（lib 162 / smoke 32 / feature 147 /
    correctness 18 / regression 24+13 / system 98）、`cargo test --no-default-features`、
    `EVALIT_GC_STRESS=1` 下的 feature 与 system 全绿。
  - 偏差：`HostObject` 的公开签名破坏性变更（`Value` → `OwnedValue`）；`HostObject` 的
    `data` 仍是任意 `dyn Any + Send` 宿主数据，`with_data` 可读写宿主自有数据，但安全 API
    已不再向宿主回调传递 `Value`/`Gc`。`Value::Object(Object::Host)` 的
    `property_get/set` 不再支持脱离 VM 的调用（仅 VM 指令路径可用）。

- P0-F：资源沙箱与能力边界（真实内存计费、全局护栏、惰性 range、显式 `Limits`、内建白名单）。
  - **结构化限流错误**：新增 `RuntimeError::LimitExceeded { resource: &'static str, message }`
    （`"step"` / `"timeout"` / `"memory"`）与 `RuntimeError::limit_exceeded` 构造器；step / timeout /
    memory 护栏不再混用 `RangeError`。`tests/performance/guardrails.rs`、`tests/system/error_boundary.rs`
    改为匹配 `LimitExceeded` 并断言 `resource`。
  - **显式 `Limits` 配置**：新增 `Limits { step_limit, timeout, memory_limit_bytes, gc_stress }`
    （`VM::with_limits` / `Script::with_limits` / `Limits::with_*`）；`VM::new` 不再隐式读取
    `EVALIT_STEP_LIMIT` / `EVALIT_TIMEOUT_MS` / `EVALIT_MEMORY_MB` / `EVALIT_GC_STRESS`；
    `Script` 内部改持 `Limits` 并提供 `with_limits` / `with_gc_stress`。移除 CI 的四个护栏 env。
  - **真实内存计费**：`Object::payload_bytes()` 覆盖对象头 + 容器容量（Array/Tuple/Function
    closure/Enumerator 快照）+ 键/属性表开销 + 内联字符串；`Heap` 暴露 `SLOT_BYTES` 与只读
    `Gc::try_borrow_live`；`VM::heap_live_bytes` 从 VM 根（栈/寄存器/帧闭包/全局对象/函数缓存/
    env 物化值/Root 守卫）做 visited 遍历，计 `Slot` + payload + 根/对象内字符串，不再只数
    `size_of::<Object>()`。`VM::with_memory_limit` 同时调低 GC 阈值（`Heap::set_min_collect_threshold`），
    垃圾对象先回收再检查可达字节；宿主对象私有数据仍由宿主管理。
  - **step 全局化**：主循环与 `run_sync_until_depth`（`pcall`/native 回调重入）共用
    `tick_guard()` 与同一份 `guard_steps`/`next_guard_check`，重入不能重置步数/超时预算；
    `pcall` 循环回归验证累计超限会触发 `LimitExceeded("step")`。
  - **惰性 Range**：`EnumeratorState` 增加 `Range { next, end, inclusive, finished }` 游标，
    `for i in 0..N` 不再在 `MakeIter` 预收集 `Vec<Value>`；`0..` 仍为 `RangeFrom`。1MB 内存上限下
    `for i in 0..100000` 成功，旧快照方案会占 ~2.4MB 触发限流。
  - **能力白名单**：`Environment::empty()` 不安装任何默认全局函数；`Environment::with_builtins([...])`
    只安装白名单内建函数，未知名字返回 `SymbolNotFound`；`stdlib` 改为 `BUILTIN_FUNCTIONS` 静态表 +
    `install_builtins_subset`。`tests/system/sandbox.rs` 验证禁用 `print`/`pcall`/`panic` 等、
    空环境仍可注入宿主值与函数。
  - 测试：`guardrails.rs` 新增字符串增长内存、数组容量增长内存、惰性 range、moderate 脚本不误伤、
    pcall 不绕过 step、`Limits` + `Script::with_limits`/`VM::with_limits` 等 6 条；`sandbox.rs` 5 条。
  - 验证：`cargo test --all-targets --no-fail-fast`（lib 162 / smoke 32 / feature 147 / performance 24+2
    ignored / correctness 32 / regression 24+13 / system 103）、`cargo test --no-default-features`、
    `cargo test --doc` 全绿。
  - 偏差：`awaitable` 状态与已 resolve 的 owned 结果仍由 host 负责内存生命周期（只有物化进 VM 的
    结果才计入堆预算），与 ASYNC-DESIGN 的 host 调度模型一致；内存计费是**近似值**（BTreeMap 节点
    按固定开销估算、分配器块大小未计入），对 64KB 级沙箱预算足够保守；`Chunk` 固定槽数组不计入
    （否则 64KB 上限在空 VM 就失败），只按存活对象的 `Slot` 计费。

- P0-H：P0 回归、CI gate、clippy 清理与基线/文档工具修正（P0 里程碑收尾）。
  - **clippy/fmt 清零**：`cargo fmt` 全仓格式化；`cargo clippy --all-targets -- -D warnings`
    零告警（含 examples；auto-fix 处理 collapsible_if / needless_borrow 等 60+ 处）。
  - **死代码清理**：删除未编译的旧参考解释器 `src/compiler/ast/interpreter.rs`、重复且未使用的
    `runtime/object/tuple.rs` 与 `runtime/object/function.rs` 中的 `UserFunction`/`NativeFunction`；
    移除 parser 永不产生的 `Statement::Block`、`Expression::Range`、`PostfixOp`/`PostfixExpression`
    及 `ValueRef`、`BuiltinMethod::name`、`MirConstant::as_f64`、未用 typing helpers；
    `Span::is_empty` 收为 `#[cfg(test)]`；`Gc::from_raw` 移除；`Slot` 提升为 `pub(crate)` 修复
    private-interface；复杂类型抽成 `PendingPatch` / `HostValueFactory` / `EnumPair` 别名；
    `check_value_use` 加 `too_many_arguments` 说明性 allow。
  - **编译错误可读性**（P0-G 遗留）：为 `typing::ErrKind`/`TypeError` 与
    `semantic::ErrKind`/`SemanticError` 实现 `Display`；`ErrorKind::Display` 改用 `{error}`
    而不是 `{error:?}`，`CompileError::detail()` 不再输出 Debug 结构。
  - **CI gate**：`.github/workflows/rust.yml` 增加 `cargo fmt -- --check`、
    `cargo clippy --all-targets -- -D warnings`、`tests/system/gc_roots.rs` 的 debug 与
    `--release` GC stress 步骤；保留 golden / serde / no-default-features / 基线 / 栈预算。
    CI 不再设置 `EVALIT_STEP_LIMIT` 等 env（护栏由测试显式 `Limits` 配置）。
  - **基线与文档数字**：重新生成 `docs/test-baseline.jsonl`（505 条用例，全部 passed；
    2026-12-21）；README 通过率更新为 505/505；`tools/gen_doc_numbers.sh` 修复百分比计算
    （旧实现把 Python f-string 变量名当字面量，恒输出 0.00%）并去掉硬编码旧预算文案；
    `tools/compare_artifacts.py` 把「基线中 passed 但当前被删除」的测试判为回退（退出码非零）。
  - **文档同步**：`AGENTS.md`（命令、CI、GC/护栏、测试组件、删除旧解释器引用）、
    `docs/GC-DESIGN.md`、`docs/TODO.md`、`docs/ASYNC-DESIGN.md`、`docs/AOT-CRANELIFT-DRAFT.md`、
    `docs/REFACTOR-PLAN.md`（P0 状态完成、P0-F/P0-H 验收更新）。
  - 验证：`cargo fmt -- --check`；`cargo clippy --all-targets -- -D warnings`；
    `cargo test --all-targets --no-fail-fast`（lib 162 / smoke 13 / feature 147 / correctness 32 /
    regression 24 / system 103 / performance 24+2 ignored）；`cargo test --no-default-features`；
    `cargo test --doc`；`cargo test --release --test system gc_roots`；
    `EVALIT_ARTIFACT=1 bash tools/run-tests.sh all,lib` → 505 passed、比较器无回退。
  - 偏差：旧 `src/compiler/ast/interpreter.rs` 删除后 `AGENTS.md` 不再声称存在该模块测试；
    `Error::source()`/runtime 源码位置/调用栈仍归 P1-C；Miri/fuzz/ASan/MSRV/benchmark 拆分归 P1-H；
    `Value` 的 `is_empty` 以 allow 注释说明（len 返回 `Result`，不提供 bool 判空）。

- P1-A：验证器完整覆盖（字节码全函数体 / 数据流取交 / Call clobber + MIR effects 下界 / 入口与边不变量 + 公共 Module 入口校验）。
  - **字节码 verifier**：`traverse` 从主程序入口 + 所有 `symtab` 函数入口同时出发（旧实现只从 pc=0，
    函数体内坏字节码不会被检查）；入边寄存器状态用不动点**交集**（块入口/函数入口仍为空），
    高度不一致继续报 `StackUnderflow`；`Call`/`CallEx`/`CallNative`/`CallMethod` 视为破坏
    **全部通用寄存器**（`next_written.clear()` 后只保留 R0），调用方必须 `Push`/`Pop` 恢复。
  - **修复 native/method 调用未保存活跃寄存器**：验证器收紧后暴露 `gen_call_native` / `gen_method_call`
    只 `SubC` 而没有 backup/restore；同时发现备份必须发生在**装填 callable/receiver 之后**才
    覆盖「操作数本身跨调用存活」的情况（如循环里 `keys.push(k)` 的 `keys`、`m.len()` 后的 `m`）。
    统一四类调用序列：先 `gen_operand(callable/receiver)` → `Push` 备份 `in_use_registers()` →
    `push_args` → `spill_return_register` → `Call*` → `SubC` → 逆序 `Pop` → `gen_operand_def`。
    `tests/regression/abi.rs` 新增 3 条 live-register 回归（嵌套 map 回调、pcall 脚本回调、普通方法调用）；
    `tests/feature` 147 条全部恢复通过。
  - **MIR verifier 下界与不变量**：
    - `required_effects` + `check_effects_lower_bound`：`InsufficientEffects` 错误；分配需 `may_gc`、
      调用需 `may_throw+may_gc`、属性/索引/迭代/切片需 `may_throw+may_gc`、`Await` 需 `SUSPEND`、
      `LoadEnv`/`LoadCurrentClosure` 需 `may_throw`。
    - `LoadArg` 仅在入口块且 `index < param_count`；入口块必须有空参数列表且无任何前驱
      （`EntryBlockHasParams` / `EntryBlockHasPredecessors` / `LoadArgOutsideEntry` /
      `LoadArgIndexOutOfRange`）。
    - 边实参顺序写槽安全：若 `arg_i` 是目标块 `param_j` 且 `j < i`，顺序写会覆盖未读槽位，报
      `EdgeParallelCopyConflict`（要求 `j >= i`，自引用/前向引用安全）。
    - 新增 lib 单测 4 条（effects 下界、LoadArg、入口、并行复制冲突）。
  - **公共入口校验**：`Module::verify()`；`Script::from_module` 改为
    `Result<Self, VerifyError>` 并先验证；新增 `VM::try_new`（先验证；`VM::new` 保留为低层
    unchecked 构造器并加文档）；`tests/correctness/verifier.rs` 新增函数体坏指令、Call clobber、
    块入口不继承寄存器、公共入口校验 4 条。
  - 验证：`cargo test --all-targets --no-fail-fast`（lib 166 / correctness 36 / feature 147 /
    system 103 / performance 24+2 ignored / regression 27 / smoke 13）全绿。
  - 偏差：MIR 边并行复制只做静态合法性约束（`j >= i`），未给后端实现带临时槽的通用并行复制；
    如未来 SSA 产出冲突边，需要改 SSA 消除或 codegen 增加临时寄存器轮换。`VM::new` 仍是
    unchecked 低层入口（所有安全入口与 `Script::from_module`/`VM::try_new` 已校验）。

- P1-B：栈槽按活跃区间复用 + 间接调用参数个数检查（含护栏 hard-stop 修复）。
  - **栈槽复用**：`LiveInterval` 增加 `slot_ranges`（活跃区间 + def 点 + 目标块参数在前驱终结符处的边复制约束），`Liveness::assign_stack_slots` 按首次索引/变量 id 确定性 first-fit 复用槽位；无冲突区间的死 def/未知临时共享最后一个 scratch 槽。寄存器着色仍用原 `ranges`（避免无谓的寄存器分配变化），槽位在生成期间保持稳定。
  - **死亡绑定不再 spill**：`RegAlloc` 记录 `begin_instruction(index)`（codegen 每条指令/终结符同步 liveness 索引）；`spill_register` / `spill_return_register` / `spill_all_bound` / 驱逐路径只在变量当前仍活跃时发 `Spill`，死亡绑定仅释放。修复了「20 条点后旧值槽位复用给新值，但旧值仍绑定在寄存器里，块出口/驱逐时被 spill 覆盖新值槽位」的静默错误（`a.map(|x| { a.clear(); ... })`、表迭代循环、`pcall` 等用例暴露）。
  - **函数对象与参数个数**：`FunctionObject` 增加 `param_count`；`Module` 增加与 `symtab` 对齐的 `param_counts`（codegen 从 `MirFunction.signature` 填充）；`CallEx` 的 `operands[1]` 编码 argc。间接脚本调用、符号形式 `CallEx`、`VM::call_value`/`invoke_script_sync` 严格检查参数个数，缺参/多参统一返回 `InvalidArgumentCount`（不再读调用者旧栈或静默忽略）。`CallEx` 新增原生函数值分派（`let f = len; f([1,2,3])` 可用），非可调用值返回结构化 `InvalidOperation(Call)`。
  - **回调 arity 适配**：内建高阶方法（map/filter/find/find_index/for_each/every/some/reduce）改走 `VM::call_callback`：脚本回调按声明 `param_count` 截断多余实参（`|x|` 只收元素、`|x,i|` 收索引；reduce 支持 `|acc,x|` 与 `|acc,x,i|`），缺参仍报错；原生回调原样传参；`pcall` 与宿主显式 `call_value` 不做适配（严格检查）。
  - **护栏 hard-stop**（P0-F 后续）：`tick_guard` 只在检查通过后推进 `next_guard_check`；步数/超时/内存超限后不推进，若 `pcall` 捕获限流错误，下一条指令立即再次触发，不能靠捕获继续执行（旧实现 `pcall` 可在下一次 1024 步检查前逃逸；新 codegen 指令数变少后原有性能用例暴露此问题）。
  - 测试：`tests/regression/abi.rs` 新增间接调用缺参/多参、原生函数值调用、pcall 捕获、回调 arity 4 类断言；`tests/regression/stack.rs` 新增 2100 局部变量低活跃长函数；`tests/regression/regalloc.rs` 单测更新为 liveness-aware spill / scratch 槽语义；`tests/golden/bytecode/` 7 份快照按新槽位/更少死亡 spill 更新（先验证全量语义，再 `EVALIT_UPDATE_GOLDEN=1` 刷新）。
  - 验证：`cargo test --all-targets --no-fail-fast`（lib 166 / correctness 36 / feature 147 / performance 24+2 ignored / regression 30 / smoke 13 / system 103）、`cargo test --no-default-features`、`cargo test --doc`、`cargo clippy --all-targets -- -D warnings`、`cargo fmt -- --check`；artifact 519 passed，基线/README 更新（519/519）。
  - 偏差：手写 `Module` 若未填 `param_counts`，符号形式 `CallEx` 跳过参数个数检查（编译产物总会填；`VM::try_new` 只验证字节码不补表）；直接 `Call` 仍依赖编译期/MIR 验证器参数个数（bytecode 无 argc）；回调 arity 截断仅针对脚本函数，原生回调由自身 arity 校验；槽位分配是近似 first-fit（未做最优着色），但确定性且满足冲突约束。

- P1-C：源码位置、调用栈与诊断链路。
  - **MIR span**：`BuilderState` 记录当前 `SourceSpan`；AST lowering 在 `lower_statement` / `lower_expression` 进入节点时设置、子节点返回后恢复父区间（`lower_program` 对 function item 同样设置），`emit_inst` 写入 `MirInst.span`。这样二元/调用/索引等父操作拿到自己的 span，不会被最后子表达式覆盖；终结符仍无 span（当前终结符不产生运行时错误）。
  - **Module 源码/函数表**：`Module` 新增 `source`、`line_starts`、`span_map`（`with_source` 计算行表）；codegen 记录每条 MIR 指令起点 pc 的 span 并按 `func_offset` 重定位；函数入口 prologue 继承首条指令 span；`Module::function_at_pc(pc)` 与 `Module::location(pc)`（限定在本函数范围内取最近 span，计算 1-based 行/字符列）返回 `SourceLocation { pc, function, line, col, span }`。`SourceSpan` 从 `compiler` 公开再导出，`lib.rs` 导出 `SourceLocation`/`SourceSpan`/`RuntimeFrame`/`RuntimeTrace`。
  - **运行期错误位置/调用栈**：新增 `RuntimeFrame`、`RuntimeTrace` 与 `RuntimeError::Located { error, trace }`；`RuntimeError::trace()/inner()/into_inner()`。VM 在 `poll_run_value`、同步 `run`（`CannotSuspend`）与 `run_sync_until_depth` 的错误出口调用 `attach_trace`（只在最内层包装；`frames` 最内层在前，调用点取 `return_pc - 1`，含 `tick_guard` 限流与 await 错误）。`Display` 输出原始消息、`at <fn> at line/col (pc)`、多帧 `stack:`；`RuntimeError` 的 `Error::source` 指向内部错误。
  - **错误边界统一**：`Error::source()` 对 `Runtime` 返回内部 `RuntimeError`（编译错误因 `CompileError<'i>` 非 `'static` 返回 `None`）；`pcall`/`error_value` 在 VM 内剥掉位置包装——`Thrown` 仍物化为脚本对象/值，其余转消息字符串，保持 `pcall(...)[1] == "boom"` 等既有语义。
  - 测试：`tests/system/error_boundary.rs` 新增 4 条（顶层错误位置+调用栈+Display、三层嵌套帧、`Box<dyn Error>`/`source()`、`Module` 源码映射）；既有 20 余处 `Error::Runtime(RuntimeError::X)` 断言更新为 `RuntimeError::inner()`，性能护栏断言同步。`cargo test --all-targets --no-fail-fast` 全绿（lib 166 / correctness 36 / feature 147 / performance 24+2 ignored / regression 30 / smoke 13 / system 107），`cargo clippy --all-targets -- -D warnings`、`cargo fmt -- --check` 通过。
  - 偏差：`RuntimeError` 具体变体被 `Located` 包装（破坏性变更是 P1 允许的；提供 `inner()`/`into_inner()`）；`pcall` 捕获的错误值不带位置文本（脚本语义优先，宿主仍可拿 trace）；编译错误 `source()` 为 `None`（生命周期限制，未改为 owned 源码）；`Module::location` 对无 `span_map` 的手写模块返回 `None`；宿主直接 `VM::call_value` 在开帧阶段失败（极少数栈溢出路径）可能没有 trace；MIR 终结符无 span。

- P1-D：`Session` 宿主驱动集成（跨 poll、调用脚本函数、读写全局、Resolver 适配）。
  - **Module 函数名表**：`Module.function_names: BTreeMap<String, FunctionId>`（codegen 从 `MirFunction.name` 填充；闭包/匿名函数不登记），新增 `Module::function_id(name)`；`Module::new`/测试字面量同步补空表。
  - **`Session`**（`src/session.rs`，`lib.rs` 导出）：持有 `VM + Arc<Module>`；`Session::new(module, env)->Result<Self, VerifyError>`（`VM::try_new` 验证）、`Session::from_script(script)`（接管模块/环境/`Limits`，`Script::into_parts`）；`poll(cx, PollBudget)`/`run().await`/`run_blocking()` 跨多次 poll 推进；`call_function(name, &[OwnedValue])` 按 `function_names` 查具名函数，严格检查参数个数，经 `VM::function_value` + `VM::call_value` 执行并在 VM 存活期间快照 `OwnedValue`；`get_global`/`set_global` 经 `VM::get_global_owned`/`set_global_owned` 读写 `Environment` 全局（脚本 `load_env` 可见；函数型全局不能快照，返回 `InvalidOperation`）；`module()`/`is_pending()`。
  - **单活动约束**：`Session` 记录 `pending`；`poll` 返回 `Pending` 期间（等待 awaitable 或预算耗尽）`call_function` 返回 `InvalidOperation`，必须驱动到 `Ready`；`Session` 不引入任务表/调度器。
  - **Resolver 适配**：`tests/system/host_driven.rs` 7 条：小预算跨 poll + budget self-wake、`call_function` 成功/缺参/未知函数/带位置错误、`get_global`/`set_global` 后脚本读取新值、tokio 任务持有 `Resolver` 驱动的 `Session::run().await`、手动 waker + 后台线程 resolve（锁外 wake、不依赖 tokio）并验证挂起期间拒绝重入、`Resolver::cancel` 唤醒并返回带 trace 的 `AwaitableCancelled`、同步入口 `CannotSuspend` 带 trace。
  - 验证：`cargo test --all-targets --no-fail-fast`（lib 166 / correctness 36 / feature 147 / performance 24+2 ignored / regression 30 / smoke 13 / system 114）全绿；`cargo clippy --all-targets -- -D warnings`、`cargo fmt -- --check` 通过。
  - 偏差：`call_function` 只支持具名脚本函数（匿名闭包不能按名调用，宿主可通过返回/注入的可调用值走低层 `VM::call_value`）；「全局」指 `Environment` 变量而非脚本顶层 `let`（后者在编译期是局部符号）；`set_global` 仅对编译期已存在的名字有意义；`Session::run` 使用默认 `PollBudget` 循环（单次 poll 预算见 `Session::poll`）；`Session` 不暴露裸 `&mut VM`。

- P1-F：GC 可观测、阈值配置、命名根守卫与按活跃槽扫描。
  - **可观测/配置**：`Heap` 增加 `HeapStats`（live_objects / slot_bytes / 阈值 / collections / allocations / chunks），`Heap::set_gc_threshold`；`VM::gc_collect()` 公开，`VM::gc_stats() -> GcStats`（含 `live_bytes` 近似计费与根守卫数）；`Limits::gc_threshold_bytes` + `Limits::with_gc_threshold`、`VM::with_gc_threshold`、`Script::with_gc_threshold`；`GcStats` 从 `lib.rs` 导出。
  - **命名根守卫**：`RootStack` 存 `RootEntry { gc, name }`；`Root::named` / `Root::name`、`VM::root_named` / `VM::root_names`；数组高阶回调的根改名为 `callback-predicate` / `callback-element`。
  - **按活跃槽扫描**（P1-F 核心）：
    - `Frame.stack_size` + `State.main_stack_size` 记录函数入口 `AddC rsp += n` 的局部窗口；`Module.live_slots: pc → Vec<slot>` 由 codegen 记录（`RegAlloc::live_stack_slots` 用 `slot_ranges`：活跃区间 + def 点 + 边复制约束；块出口 `spill_all_bound` 的 pc 也映射到终结符索引）。
    - `live_stack_indices`：主程序/各帧按其当前或挂起 pc（下层帧取更高帧 `return_pc - 1`，主程序取首帧 `return_pc - 1`）查活跃槽；帧局部窗口之外（实参、寄存器备份、临时 push、`invoke_script_sync` 保存的寄存器、host 调用栈）全量扫描；`VMRoots::trace` 与 `heap_live_bytes` 共用这套索引，保持 GC 根与内存计费一致。
    - 顶层 `Ret`/`Halt` 完成后清空 `registers`/`rsp`/`frames`，返回值/旧局部不再当根；修复了调试中发现的「块出口 spill 的 pc 未映射导致 GC 在分支前回收目标块参数/边值」问题（`gc_roots` 2 条 for-loop 用例暴露；把 poll 的 `start_pc` 提前到 `spill_all_bound` 之前）。
  - 测试：新增 `tests/system/gc_observability.rs` 5 条（统计与显式回收、阈值触发、死亡槽不保活 3000 元素数组/长字符串、命名根可观测与保活、跨线程 drop 根）；既有 `gc_roots`/`guardrails`/`stack_usage`/全部组件通过。
  - 验证：`cargo test --all-targets --no-fail-fast`（lib 166 / correctness 36 / feature 147 / performance 24+2 ignored / regression 30 / smoke 13 / system 119）；`cargo clippy --all-targets -- -D warnings` 通过。
  - 偏差：活跃槽扫描按 `slot_ranges` 保守覆盖 def 点与边约束（可能短暂保活旧槽值，但不会漏根）；帧内活跃槽按**值**而非寄存器内容扫描（值在寄存器时其槽位内容可能陈旧，仅保守保留）；寄存器文件仍整组扫描（函数内可能短暂保留死值）；异常退出路径（非顶层完成）不清空 registers/frames；`HostAwaitable` 仍不是 GC 对象，生命周期边界由 `Resolver` 状态机与 Host 持有权保证（`host_driven`/`async_support` 的取消/跨线程 resolve/VM drop 测试覆盖）。

- P1-G：语言/类型一致性（复合赋值单次求值、数组切片、类型检查盲区、数值与 Char 策略）。
  - **复合赋值单次求值**：`AssignExpression` 增加 `op: Option<BinOp>`；parser 的 `+=`/`-=`/`*=`/`/=`/`%=` 不再展开为 `Assign(IndexGet/PropertyGet, Binary(IndexGet/PropertyGet, rhs))`（会二次求值目标/索引，且索引/属性目标会报 `non-identifier assignment target`），而是保留为单个 `Assign { object, op: Some(op), value }`。semantic 允许标识符、`PropertyGet`、`IndexGet` 作为复合 lvalue（其余/普通 `=` 仍拒绝）；typechecker 复用 `check_binary_types` 推导结果类型并检查可写回；lowering 对变量/属性/索引分别只求值一次目标（对象→索引）与右值，读旧值→计算→写回，返回新值。`a[f()] += 1`、`get().x *= 4`、嵌套 `a[1][0] += 5` 均单次求值。
  - **数组切片**：VM `MakeSlice` 改走 `VM::make_slice_value`：数组用 `RangeObject::get_range` 截取元素并 `new_array` 分配**独立新数组**；字符串返回子串；越界 `IndexOutOfBounds`、反向范围 `InvalidOperation(MakeSlice)`、不可切片类型报错；移除 `Object::make_slice`/`Value::make_slice` 死代码（旧数组分支返回 null 的 TODO 删除）。
  - **类型检查盲区**：`check_closure` 检查闭包参数与闭包体（保存/恢复 `current_function_return_type`，闭包无返回标注）；`check_index_get`/`check_index_set` 检查 object/index/value 子表达式；`check_call_method` 检查 receiver 与全部实参（方法名仍编译期校验、接收者错误维持运行期 `MissingMethod`）；`check_for_statement` 为循环变量建独立作用域（与 semantic/lowering 一致，不再泄漏到循环后）；`check_index_get` 元素类型与 `check_call_method` 返回类型仍为动态 `Any`。
  - **数值与 Char 策略**：整数 `+ - * / %`、一元 `-` 全部改为 checked，溢出/除零/取余零/`i64::MIN / -1` 统一返回 `RuntimeError::Overflow`（旧实现 add/sub/mul/neg 静默饱和，与 div/rem 不一致）；浮点保持 IEEE 754（`1.0/0.0=inf`、`1.0%0.0=NaN` 允许），补 Int/Float 混合取余；`Char` 加入 `compare_values`，与 `equal_values` 一致按 Unicode 标量排序。静态 `int`/`float` 严格不互转保持不变（`type_system.rs` 固定该策略）；`Any` 动态值继续走运行期混合规则。
  - **文档**：README 增加「语义约定（P1-G）」（赋值/复合赋值、切片、数值、类型、类型检查范围、闭包按值捕获、`await` 仅 HostAwaitable）；AGENTS 增加语言语义约定；闭包捕获语义明确为创建时按值快照（堆对象/容器共享 Gc 身份）。
  - 测试：新增 `tests/feature/consistency.rs` 4 条（复合赋值单次求值与写回/溢出/非法目标、数组切片独立性与错误、类型检查盲区与合法闭包/for、数值溢出+IEEE+Char 比较）；`tests/feature` 151 passed；全量通过。
  - 偏差：静态类型检查仍不拒绝「已知类型接收者的错误方法/索引」——方法/索引分派是动态语义且 `wrong_receiver_type_is_a_runtime_error` 固定为运行期 `MissingMethod`；元素/方法返回类型仍 `Any`（无泛型/流敏感类型）；闭包捕获仍按值（不引入按引用捕获）；`i64` 溢出改为报错可能影响依赖饱和的脚本（现有测试无）；`slice` 的越界错误用 `IndexOutOfBounds`、反向范围用 `InvalidOperation`，未新增独立 `SliceError` 变体。

- P1-E：回调调用模型统一为 VM 帧 + 显式续体（移除 `pcall`/数组高阶方法的 Rust 递归重入）。
  - **续体模型**：`VM` 新增 `continuations: Vec<Continuation>`；`Continuation::Pcall{caller, callable, args}` 与 `Continuation::Array{caller, op, predicate, elements, index, acc, results}`，`CallerState{pc,rsp,rbp,depth}` 记录调用点。`Frame` 新增 `callback: bool`、`State::open_callback_frame`；回调 `Ret` 后 `resume_continuation` 继续下一个回调（原生回调同步完成时循环）或写回 R0 并跳到调用指令下一条。`resume_continuation`/`start_array_continuation` 精确保留原数组方法语义：map 结果、filter 保留快照元素、find/find_index/for_each/every/some 的短路、reduce 有/无 initial 与空数组、回调实参按声明参数截断（`callback_args`）、arity/接收者错误（`MissingMethod`）、原生回调同步执行。
  - **错误与 trace**：`handle_error`/`handle_error_until` 在错误点先 `attach_trace`，再从内向外弹续体；`Pcall` 用 `error_value` 转 `[false, message]`（`Thrown` 保持脚本值）并继续，数组高阶方法丢弃续体继续冒泡（外层 pcall 可捕获）；展开时 `frames.truncate(caller.depth)`、恢复 rsp/rbp/调用点 pc。trace 新增回调帧与调用者帧（`tests/system/call_frames.rs` 验证）。
  - **pcall 入口**：`CallNative`（全局 `pcall`）、`CallEx`（pcall 作为函数值）与 `CallMethod` 内建回调方法在 `exec_instruction` 分流到 `exec_call_native_step`/`try_start_call_ex_pcall`/`exec_call_method_step`；`start_pcall` 对脚本可调用值走续体，原生/不可调用/arity 不匹配同步生成 `[false, message]`（与原 `call_pcall` 捕获语义一致；`pcall()` 缺参数仍抛 `InvalidArgumentCount`）。宿主经 `VM::call_value` 调用 pcall 函数值由 `call_value_inner` 的 `pcall_host_sync` 同步处理（单层重入）。
  - **await 与护栏**：回调内 await 已就绪 awaitable 正常完成；await pending 在同步路径与 `poll_run` 路径（续体栈非空时）都返回 `CannotSuspend`（消息含 native callback），可由外层 pcall 捕获。`handle_error` 接入两个循环的所有错误点（tick_guard、取操作数、await 错误、set_value、Ret/resume、exec_instruction）；`run_sync_until_depth` 增加 `cont_base`，本层错误只展开本层续体，不误触发外层 pcall。守卫共享 `guard_steps`，回调内部指令计入 step/timeout/memory（测试 1024 步限流在回调内触发及限流后立即再触发）。
  - **删除旧递归实现**：删除 `builtin.rs` 的 `call_find/call_find_index/call_filter/call_map/call_for_each/call_every/call_some/call_reduce` 与 `root_callback_operands`；删除 `VM::call_callback`；删除 `stdlib.rs::call_pcall`；对应 `NativeSpec` 表项改为 `call_driver_builtin`/`call_pcall_driver_stub` 占位（仅保留方法名/arity 解析）。`invoke_script_sync`/`run_sync_until_depth`/`MAX_NATIVE_CALL_DEPTH` 仅保留为宿主同步调用边界（`Session::call_function`/`VM::call_value`）。
  - **GC**：`VMRoots`/`heap_live_bytes` 遍历 `continuations` 中的 callable/args/predicate/elements/acc/results，作为 GC 根；回调清空接收者 + 每指令 GC stress 下结果正确（`call_frames.rs`）。
  - 测试：新增 `tests/system/call_frames.rs` 5 条（256KB 小栈 300 层 map 回调递归；pcall 成功/失败/arity/不可调用/嵌套/数组回调错误捕获；回调错误 trace 含回调+调用者帧；GC stress 下续体根与接收者清空；步数/超时护栏覆盖回调内部），system 124；全量通过（`stack_usage` 1500 层仍返回 `StackOverflow`）。
  - 偏差：回调内 pending await 仍报 `CannotSuspend`（内建回调同步完成，不挂起内建调用）而非让回调继续挂起；host→script 异步调用（可 poll 的 `Session::call`）未实现，`Session::call_function`/`VM::call_value` 仍同步；`VM::call_value(pcall)` 回退保留一层宿主重入；`run_sync_until_depth` 作为宿主同步入口仍存在（不再是脚本回调递归路径）。

- P1-H：工程收尾（MSRV/CI、fuzz-lite + fuzz 目标、基准分组、文档与基线）。
  - **MSRV**：`Cargo.toml` 加 `rust-version = "1.88"`。计划写 1.85（edition 2024 基线），但代码库广泛使用 `if let ... && let ...` let-chains（Rust 1.88 才稳定），1.85 无法编译；按事实固定为 1.88，CI 新增 `msrv` 作业（`dtolnay/rust-toolchain@1.88.0`：`cargo build` + `cargo test --lib` + `cargo test --test smoke`）。本地工具链为 stable 1.100/nightly 1.102，未单独安装 1.88 实测，已在日志记录偏差。
  - **CI**：保留既有 build/fmt/clippy/全组件 artifact/baseline/golden/serde/no-default-features/GC stress debug+release/stack_usage；新增 `msrv` 作业与 `nightly-advisory` 作业（`continue-on-error: true`，advisory）：Miri `cargo miri test --lib`、ASan `RUSTFLAGS="-Zsanitizer=address" cargo test -Zbuild-std --target x86_64-unknown-linux-gnu --test system gc_roots`。本地未预装 Miri/cargo-fuzz，advisory 作业未本地执行，作为非门槛检查并在 `docs/TESTING.md` 说明。
  - **fuzz/robustness**：新增 `fuzz/Cargo.toml` + `fuzz/fuzz_targets/compile_and_run.rs`（cargo-fuzz：随机字节编译，能编译的脚本以 `with_step_limit(5_000)` 运行，不 panic）；CI 门槛用无外部依赖的确定性 fuzz-lite：`tests/correctness/robustness.rs` 2 条（xorshift64* 随机 token 流 400 例 + 8 条合法脚本随机字节变异 400 例，`catch_unwind` 断言编译/VM 不 panic、带步数预算保证终止）。
  - **基准**：`benches/vm_benchmark.rs` 重写为 5 个 criterion group：`compile`（只编译 arith / control_flow_and_function）、`startup`（预编译后 `VM::new`+run）、`steady`（预编译复用 Module：loop_arithmetic / function_calls / array_index / map_callback）、`gc`（allocate_default_threshold / allocate_low_threshold 8KB / allocate_then_explicit_collect 并断言 `gc_collect` 生效）、`host`（native_function_call / host_object_method_call）；`cargo bench --bench vm_benchmark -- --test` 验证 12 个基准全部编译并通过精确断言。
  - **dead code / 文档**：clippy `--all-targets -D warnings` 清零；`AGENTS.md` 同步 P1-E/P1-G/MSRV/CI/测试组件/基准；`docs/TESTING.md` 补齐 feature/system/correctness 新模块表与「扩展验证（可选）」章节（Miri/ASan/cargo-fuzz 命令、advisory 说明）；`docs/ASYNC-DESIGN.md` 更新 P1-E 状态与调用边界；`docs/GC-DESIGN.md` 增加续体 roots 节；`docs/TODO.md` 更新里程碑与后续方向；README 增加「开发与验证」节并去重 doc-numbers 块；`docs/test-baseline.jsonl` 与 README 通过率按最终全量重生成。
  - 偏差：MSRV 1.88 而非计划 1.85（let-chains）；Miri/ASan 为 CI advisory 且未本地执行（环境无工具链）；cargo-fuzz 目标未本地运行（无 cargo-fuzz/nightly fuzz 环境），以确定性 fuzz-lite 作为门槛；benchmark 不再保留旧的 flat 命名（改成分组命名）。

- 运行性能优化（P0/P1 + 32 寄存器/寄存器传参 ABI + 放弃 AOT）：2026-12-21。
  - **实测（WSL2 i7-7700，`taskset -c 2`，3 次交替 × 5 轮中位数；pre=`7612da4`，final=本条目提交前）**：
    `arith_loop` 65.7→33.4ms（1.97×）、`function_calls` 43.4→21.8ms（1.99×）、`fib_recursive`
    85.9→49.3ms（1.74×）、`array_index` 31.7→17.1ms（1.85×）、`callbacks_map_reduce`
    6.08→3.75ms（1.62×）、`gc_alloc_arrays` 22.8→12.8ms（1.79×）、`deep_recursion`
    387→237µs（1.63×）、`string_key_map` 8.49→5.79ms（1.47×）、`string_concat` 2.34→1.56ms
    （1.50×）。对 PUC Lua 5.5.1 的 `run` 差距由 26–40× 收窄到：arith 21.1×、function 20.6×、
    fib 15.3×、array 21.2×、callbacks 14.4×、gc 4.35×、string map 5.02×、concat 2.24×、
    deep 16.6×；`compile` 仍 29–75×（0.21–0.68ms，绝对值 <1ms）；单请求 `startup` 275µs vs
    32.3µs（8.5×）。
  - **P0（`ab3efd4`）**：MIR 定义位置统一 `alloc_def`（不先 Restore 旧值）；`emit_mov` 跳过
    `dst == src` 自拷贝（调用结果/Return 常见 `mov r0,r0`）。验证器 `Len` 原先漏记写操作数、
    靠多余的 Restore 掩盖，P0 暴露后补进 `write_operands`（含 `Len` 的 feature 测试回归）。
    单轮循环 `arith` 字节码 23→16 条；P0 实测约 13–28%。
  - **P1 护栏（`e407df3`）**：`poll_run_value` 把 `guard_steps/next_guard_check` 放局部变量，
    只在检查点、`CallNative`/`CallMethod`/`CallEx` 前后（可能重入宿主）与所有返回路径同步；
    `tick_guard` 拆 `#[inline]` 快路径 + `#[cold]` 慢路径。回调 `Ret` 恢复续体不再同步
    （进入回调帧的必是脚本函数，原生回调在 `open_cont_callback` 同步完成）。单独去
    `tick_guard` 的实验中 arith/function/fib/array 约 9–13%；局部计数实测 5–15%。
  - **P1 调用点（`c01a2c8` / `976e0a4`）**：调用点备份只保留**调用后仍活跃**的寄存器，
    仅作为实参/捕获使用后即死的值不再 Push 落槽；随后统一为「调用前把活跃绑定落回固定栈槽并
    清空 `reg_set`」；函数入口/参数改由 VM 构造的扁平平铺表按 `FunctionId` 索引（>64K 函数回退
    `BTreeMap`），`open_cont_callback` 同样走扁平表。调用点/回调实测约 6–22%。
  - **P1 常量与宿主调用（`7704dde` / `9cc0783`）**：`bytecode::Constant::String` 改为
    `Arc<str>`（`load_const`/属性名/方法名只克隆句柄）；`load_string` 直接返回常量 Arc；
    宿主/内建调用实参用 `CallArgs` 栈上 4 槽缓冲，≤4 个实参不再分配 `Vec`。字符串负载
    `string_key_map`/`string_concat` 约 11–13%；host criterion 明显下降。
  - **P1 MIR 复制传播（`f5e0869`）**：新增 `pass/copy_prop.rs`，传播纯 `Move { dst, src }`
    （`dst` 非函数/块参数），收集全部原始映射后再链式解析（块文本顺序可能晚于后继块，边收集
    边解析会产生悬空值），改写指令/终结符使用点并删 Move；实测 arith/function/array/callbacks
    再快 7–16%。过程中暴露并修复 `regalloc` **块参数 live-out bug**：`compute_liveness_sets`
    曾把本块 `block.params` 从 `live_out` 移除，导致块参数不被视为在块内活跃、其栈槽与块内
    临时值复用冲突（`repeat/continue`、`match` 实参丢值）；正确做法是只从 `live_in` 的 `cur`
    移除，块参数仍可流向 successor。另修复 copy_prop 跨块解析顺序（`struct`/match 测试的
    `use of undefined/undominated value`）。
  - **P0/P1 之外验证但未采纳**：为常见 Mov/整数算术/比较/`BrIf` 加直读寄存器快路径仅 3–5%
    （额外顶层分派抵消，非首要瓶颈）；单独把 `tick_guard` 拆 inline/cold 收益在噪声内；仅把
    `arith` 循环去护栏的收益主要来自去掉每指令自增/比较，故采用局部计数而非删检查。
  - **寄存器文件 + 寄存器传参（`9e0caf5`）**：`Register::general()` 扩到 32（R0..R31），
    `allocatable()` = R0 + R9..R31（24 个），R1..R8 固定为实参寄存器不参与分配；R0 兼作
    `CallEx`/`CallNative`/`CallMethod` 的 callable/receiver 与返回值；>8 实参逆序 Push 溢出，
    `LoadArg`（codegen `Mov dst,R1+i` 或 `[rbp-1-(i-8)]`）与 `State::call_arg` 读取；四类调用
    序列改为「装参 → 装 callable 到 R0 → 活跃绑定落槽清空 → Call* → 仅溢出实参 SubC → 结果」，
    删除 Push/Pop 备份与全部实参 SubC；`CallEx`/`CallNative` 操作数改为 `[argc]`，
    `CallMethod` 改为 `[method_key, argc]`；验证器按 `param_counts` 在函数入口预置 R1..R8，
    并按 argc 检查调用实参寄存器；宿主 `call_value`/回调帧按同一 ABI 装载实参。
    32 寄存器单独实验约 0–8%，与寄存器传参合计相对 P1d 约 5–12%。
    新增 `tests/regression/abi.rs` 4 条溢出实参回归（直接/CallEx、pcall、宿主 native、
    `Session::call_function`）。
  - **放弃 AOT**：按用户 2026-12-21 裁决「项目只作为可嵌入脚本引擎，不考虑 AOT」，删除
    `src/compiler/mir/aot.rs` 与 `docs/AOT-CRANELIFT-DRAFT.md`，清除源码/AGENTS/README/TODO/
    REFACTOR-PLAN 中 AOT 预留说明；reg+stack 保留理由改为解释执行性能而非 AOT。
  - **验证**：`cargo test --all-targets --no-fail-fast`（lib 168 / correctness 38 / feature 151 /
    performance 24+2 ignored / regression 34 / smoke 13 / system 125 = 553 passed）；
    `cargo test --no-default-features`、`cargo test --doc`、debug+release `gc_roots`、
    `stack_usage`、`performance -- --ignored`、`cargo fmt --check`、`cargo clippy --all-targets
    -- -D warnings` 全部通过；`artifact.jsonl` 写入 `docs/test-baseline.jsonl`（553 条，无回退），
    README 通过率 100.00%。相比旧基线有意删除 8 个测试（AOT 占位 4 个、16 寄存器/栈传参旧测试
    与旧备份测试等），新增/替换 14 个测试（copy_prop 5 个、regalloc 绑定落槽/保留 R0 2 个、
    寄存器/溢出实参传参 ABI 4 个、旧测试改名/替换等），基线已重建。
  - **偏差/后续**：WSL 测量噪声较大，以上比率用交替进程取中位数；`compile`/`startup` 未专门
    优化（仍 29–75× / 8.5×，绝对值 <1ms / 0.28ms）；Lua 为 PUC 5.5.1 解释器，未对标 LuaJIT；
    `array_index`/`gc_alloc_arrays` 基准仍含 `push` 方法调用，后续可将内建方法降为 MIR/字节码
    指令；表 `BTreeMap`→哈希、`Value` 紧凑表示、数值 range 循环特化、跨块寄存器驻留是下一步
    大项；Miri/ASan 仍仅 CI advisory、未本地执行。

- P2：环境槽位 + Any 收紧 + 脚本 struct 封闭固定布局（2026-12-22）。
  - **提交**：`3dce6d3` 环境槽位/原生函数预物化缓存；`95314e5` Any 收紧 + `Type::Null`；
    `c7f4518` 脚本 struct 固定布局 + `FieldGet/FieldSet` + 封闭字段；后续 test/docs 提交
    （`tests/regression/struct_layout.rs`、验证器/环境测试、文档/基线刷新）。
  - **环境槽位**：`MirModule.env_names` 按 lowering 首次引用分配 slot；`LoadEnv` 操作数从字符串常量
    改为槽位下标；`Module.env_names` 供 VM 解析名字。`prepare_env_slots` 在 `ensure_prepared` 中按
    `Module.env_names` 从 `Environment` 预物化 `env_slots: Vec<Option<Value>>`：普通值克隆；函数型全局
    **只分配一次** `NativeFunction` GC 对象并缓存（旧实现每次 `LoadEnv` 都查 `BTreeMap<String,_>` 并
    `heap.alloc` 一个新对象）。`env_slots` 纳入 `VMRoots`/`heap_live_bytes`；`Session::set_global` 同步更新
    槽位；缺失环境变量执行到 `LoadEnv` 时报 `undefined variable`；verifier 校验槽位范围。
    测试：原生函数全局身份稳定 + GC stress、运行期缺全局变量报错。
  - **Any 收紧**：新增 `Type::Null`（`null` 字面量独立类型；未标注 `let x = null` 仍推断动态 `Any`）；
    `null` 可用于 `any` 字段或 struct/enum 引用字段（可空 let/返回/实参/字段），`null == x`/`!=` 返回
    Boolean、`null &&/||` 保留动态逻辑；具体类型 `let`/参数/返回/字段只接受精确同类型（`any` 接收任意值），
    struct/enum 字段不再接受任意 `Any`（只接受 `null`）；`-> any` 接受任意返回类型；赋值保留
    `Any→具体类型` 的动态容器逃生口（`total += arr[i]` 等）。运行期 `add/sub/mul/div/rem/compare`
    删除 `Int↔Float`、`String+Int/Float` 隐式转换（跨类型 `==` 返回 false），静态已拒绝的混合运算
    经 `Any` 也在运行期报 `InvalidOperation`。`match` 统一时 null/Any 分支跳过以保留可空返回语义。
    测试：`tests/feature/type_system.rs` 新增运行期严格性 + 具体字段拒绝 Any/可空引用用例。
  - **脚本 struct 固定布局**：用户裁决封闭字段。`StructDef.fields` 排序作为布局；
    `MirModule.struct_layouts`、`Module.struct_layouts: Vec<StructLayout { id, name, fields }>`；
    `StructObject` 对脚本 struct 使用 `Arc<StructLayout>` + `Box<[Value]>` 槽位（`with_layout`），
    宿主/serde struct 保持开放名字 map（`with_type`；`VM::new_struct` 若类型名/字段命中脚本布局则建槽）。
    新字节码：`MakeStruct dst, layout_id`、`MakeStructField obj, packed, value`、
    `FieldGet dst, obj, packed`、`FieldSet obj, value, packed`（高 16 位 layout id / 低 16 位 slot，
    `encode_field_access`/`decode_field_access`，上限 65536，MIR/字节码验证器检查）；MIR 同步
    `MakeStruct{layout}`、`MakeStructField{object,layout,slot,value}`、`FieldGet/FieldSet` 及
    defs/uses/operands_mut/effects/verify。`TypeChecker` 记录
    `property_resolutions[(receiver.span, property)] -> {struct_name, slot}` 并传给 `ASTLower`
    （嵌套函数/闭包共用）；静态 struct 接收者字段读写降为 `FieldGet/FieldSet`，struct pattern 字段也走槽；
    `Any`/`a[0].x`/动态对象仍走 `PropGet/PropSet`。运行期 layout 守卫防止 `Any` 赋值换类型后按同 slot
    误读；未知动态字段写报 `MissingPropertySetter`、读报 `MissingProperty`；开放宿主/serde struct 仍动态。
    测试：`tests/regression/struct_layout.rs` 6 条（静态槽位字节码、字段顺序、嵌套/函数参数、封闭字段、
    layout mismatch、宿主同名 struct、struct pattern）；verifier 4+2 条（字段 layout/slot、env slot）。
  - **微基准（before=`78bf5ce`，after=本条目提交前；临时 harness，2M 次 while、交替进程、5 轮×3 次中位数）**：
    `local` 1.147→1.117s（+2.6%，噪声）、`struct` 1.388→1.210s（**+12.8%**）、`struct_many`（8 字段）
    1.641→1.296s（**+21.0%**）、`global_abs` 1.369→1.209s（**+11.7%**）、`global_len` 1.370→1.217s
    （**+11.2%**）、`method_builtin` 1.014→1.003s（+1.1%）、动态表 `t.x` 1.577→1.612s（-2.2%，未改）。
    另一轮 2 次×3 轮中位数：`struct_read` +5.1%、`struct_nested` +18.1%、`array` +6.1%；WSL 噪声大，
    局部/内建方法/表应视为不变；struct 槽位后已接近数组索引开销。
  - **验证**：`cargo test --all-targets --no-fail-fast` **569 passed**（lib 174 / correctness 38 /
    feature 153 / performance 24+2 ignored / regression 40 / smoke 13 / system 127）；
    `cargo test --no-default-features`、`--doc`、debug+release `gc_roots`、`stack_usage`、
    `performance -- --ignored`、`fmt --check`、`clippy --all-targets -D warnings` 全通过；
    golden 未变（8 份快照脚本不含 env/struct；struct 布局由 regression 直接检查字节码）；
    artifact 569 条无回退，README 100.00%，基线重建；`docs/TODO.md`/`README`/`TESTING`/`AGENTS` 同步。
  - **偏差/后续**：`Any` 赋值逃生口保留（否则 `total += arr[i]`/宿主值写入具体变量不可用；运行期已严格
    校验）；`PropGet/PropSet` 动态路径与宿主方法/字段、表属性仍是名字/字符串寻址（`NameId` 化留后续）；
    `TypeTag`/struct pattern 类型检查仍是字符串比较；`TypeChecker→lowering` 用 `(receiver.span, property)`
    作为解析键（依赖同一 AST 节点在两阶段 span 一致；已覆盖复合赋值/嵌套/函数参数/pattern）；layout/slot
    打包上限 65536；宿主同名 struct 只有字段全部在布局内才走槽，否则开放 map；正式 benchmark 尚未加入
    property/global-heavy 负载（微基准为临时 harness）。

- P2 补丁：Miri / Stacked Borrows GC 修复（2026-12-22）。
  - **提交**：`82b620a` 修复 `Gc` 句柄 provenance、槽位唯一借用与 chunk 地址稳定性 + 多 chunk 回归；
    后续文档/基线提交。
  - **背景**：CI `nightly-advisory` 的 `cargo miri test --lib` 在
    `runtime::vm::gc::tests::gc_basic_alloc_and_collect` 报 Stacked Borrows UB：
    `try_slot` 从 wildcard 指针 retag 失败（`no exposed tags have suitable permission`）。
    追查后是三层问题叠加，而不是我们的 P2 改动本身引入：
    ① `Gc::tag_pointer`/`untag_pointer` 用 `ptr as usize` 再 `as *mut Slot` 做 generation 高位
    编解码，丢失 provenance，Miri 将其视为 wildcard 指针（并给出 int-to-pointer 警告）；
    ② 即使保留 provenance，`Chunk::allocate` 的 `slots[idx] = Slot::new(...)` / `&mut self.slots[idx]`
    与 `Heap::collect` 的 `chunk.slots.iter_mut()` 对槽位数组做唯一借用，Stacked Borrows 会弹出已发出的
    `Gc` tag，导致存活与陈旧句柄后续访问都 UB；
    ③ `Heap.chunks: Vec<Chunk>` 扩容时移动 `Chunk`（连同 `Box<[Slot; N]>` 字段），这次移动被 Miri
    视为对槽位数组的 Unique retag，新建 chunk 的句柄在 `chunks.push(chunk)` 后立即失效——新加的
    chunk 增长回归抓到了该问题。
  - **修复**：generation 编解码改用 `raw.addr()` + `raw.map_addr(|addr| ...)`（保留 provenance，消除
    int-to-pointer 警告）；`Slot` 删除 `new`、新增 `Slot::reuse(&self, obj, generation)`，`Chunk::allocate`
    只拿共享 `&self.slots[idx]`；`Heap::collect` 清除阶段改为 `chunk.slots.iter()` 与
    `**slot.cell.borrow_mut() = Object::Ordinary(Default::default())`（复用已有 `Box<Object>`，同时满足
    clippy `replace_box`）；`Heap.chunks: Vec<Box<Chunk>>`（`#[allow(clippy::vec_box)]` 注明原因），新
    chunk 先在独立 `Box<Chunk>` 中分配再 push。陈旧句柄 `try_slot` 只读 `state`/`generation`，依赖槽位
    数组不释放、不被唯一借用、Chunk 地址固定。
  - **回归**：`gc_handles_survive_chunk_growth_and_collect`（清空 chunk 0 free list 强制新 chunk ⇒
    `chunks.len() == 2`，两个 chunk 各留句柄，只根两个对象，第三个回收后旧句柄失效、fresh 复用槽位；
    覆盖 chunk 增长、跨 chunk 存活句柄、陈旧句柄探测与槽位复用）。
  - **验证**：本地 nightly（2026-12-15，Miri 0.1.0）下 `cargo +nightly miri test --lib` **175 passed**
    （全量单命令，1044.11s / 约 17 分钟；`runtime::vm::gc::tests` 6 条单跑 53.85s）；ASan GC stress
    `RUSTFLAGS="-Zsanitizer=address" cargo +nightly test -Zbuild-std --target x86_64-unknown-linux-gnu --test system gc_roots`
    **8 passed**；普通 `cargo test --all-targets --no-fail-fast` **570 passed**（lib 175 / correctness 38 /
    feature 153 / performance 24+2 ignored / regression 40 / smoke 13 / system 127）；
    `cargo test --no-default-features`、`--doc`、release `gc_roots`、`performance -- --ignored`、
    `cargo fmt -- --check`、`cargo clippy --all-targets -- -D warnings` 通过；`artifact.jsonl` 570 条无
    回退，基线重建、README 100.00%；文档同步（`AGENTS.md` GC 契约、`docs/GC-DESIGN.md` INV-1/INV-6、
    `docs/TESTING.md`、`docs/README.md`、`docs/TODO.md`）。
  - **偏差/后续**：Miri/ASan 仍为 CI advisory；`cargo miri test --lib` 本地较慢（lib 单测含大量脚本
    `eval`，且每个 chunk 初始化 4096 个占位 Slot/Box；CI 为单命令运行，必要时可拆子集或减少占位分配）；
    无新增 unsafe 语义面，`Heap` 仍保持 `Send`（`Vec<Box<Chunk>>`）；若未来真正释放槽位内存、引入
    `&mut Slot` 遍历或改回会移动 `Chunk` 的容器，必须重审 `try_slot`/句柄契约。

- await-only yield：移除 `PollBudget`/每指令预算检查（2026-12-22）。
  - **提交**：`6e73d13`。`VM::poll_run(cx)`、`Session::poll(cx)`、`run_async`/`run`/`Session::run`
    不再接收指令预算；删除 `PollBudget`/`DEFAULT_POLL_BUDGET` 与主循环的 `executed >= budget.steps`
    检查；`Pending` 只表示等待未完成 host awaitable（登记 waker、不 self-wake），无 await 的 CPU
    执行在一次 poll 内跑到完成/错误。`run` 不再使用 `PollBudget::steps(usize::MAX)` 哨兵。
  - **背景/裁决**：P0-B 曾把预算作为“纯 CPU 循环每 N 条指令 self-wake 让出”的协作抢占机制；
    当前 async 定位是单 VM 单活动状态、只在 `await` host awaitable 时挂起、不做脚本任务调度。
    用户裁决按 await-only yield 删除：CPU 密集脚本改用 `run_blocking` + `spawn_blocking`，或由
    VM 的 `with_timeout` / `with_step_limit` 限制；`tokio::timeout` 等宿主层超时只对等待 host
    awaitable 的脚本生效，不再抢占纯 CPU 段。
  - **测试**：`poll_run_respects_budget_and_self_wakes` 改写为
    `poll_run_runs_cpu_script_to_completion_without_self_wake`；
    `session_survives_budgeted_polls_and_completes` 改写为
    `session_poll_runs_cpu_script_to_completion_without_self_wake`（断言无 await 时一次 `Ready`、
    不 self-wake，完成后再次 poll 报错）；等待 host awaitable 的 `Pending`/手动 waker/取消用例继续
    覆盖唤醒与单活动约束。测试总数仍为 570，基线仅更新这两条 test ID。
  - **验证**：`cargo test --all-targets --no-fail-fast` **570 passed**（lib 175 / correctness 38 /
    feature 153 / performance 24+2 ignored / regression 40 / smoke 13 / system 127）；
    `cargo test --no-default-features`、`cargo test --doc`、`cargo test --test performance -- --ignored`、
    `cargo fmt -- --check`、`cargo clippy --all-targets -- -D warnings` 通过；`EVALIT_ARTIFACT=1
    tools/run-tests.sh all,lib` 570 条，`compare_artifacts.py` 对更新后的基线无回退；README 100.00%。
  - **文档**：`AGENTS.md` 异步章节（`poll_run(cx)`/`Session::poll(cx)`/await-only yield）、
    `docs/ASYNC-DESIGN.md` 6.3/6.4/7.3/7.4/I2/测试矩阵、`docs/TODO.md` 里程碑与基线说明、
    `docs/README.md` 基线描述、`docs/test-baseline.jsonl`。
  - **偏差/后续**：`docs/REFACTOR-PLAN.md` 与 `docs/REFACTOR-LOG.md` 旧条目中的“有预算
    `poll_run`/`PollBudget`”保留为历史记录；当前契约以 `AGENTS.md`/`docs/ASYNC-DESIGN.md` 为准。
    本次只删控制流，无 unsafe/GC/存储布局变更，未重跑 Miri；CI advisory 的 Miri/ASan 继续运行。
    若未来确实需要“无 await 时也能被宿主抢占 CPU”，再以显式 budgeted poll 或安全点预算加回，
    不默认把每指令预算放回所有路径。

- GC 操作点优化：分配驱动 `gc_pending` + 安全点回收（2026-12-22）。
  - **提交**：`6bb295f`。主循环不再每指令 `if gc_stress || heap.should_collect()`；`Heap` 增
    `gc_pending`，`Heap::alloc` 在 `bytes_allocated >= next_gc_threshold` 时只置位（不在 alloc
    内回收），`collect` 清除，阈值 setter（`set_gc_threshold`/`set_min_collect_threshold`）重算；
    `should_collect()` 返回该 pending 标志。VM 新增 `gc_safepoint()`，只在安全点回收：
    - 基本块/循环回边：`Jump`/`BrIf` 后、`Ret` 前；
    - 分配指令结果 `set_value` 入根后：`MakeFuncObj`/`MakeArray`/`MakeMap`/`MakeTable`/
      `MakeSlice`/`MakeStruct`/`MakeEnum`/`Range*`/`MakeIter`；
    - 调用/回调边界：`Call`/`CallEx` 进入被调帧前、`CallEx` native 结果写回 R0 后、
      `CallNative`/`CallMethod`/`pcall` 结果入根后、续体 `finish_continuation` 写回 R0 后；
    - `Await` 恢复/挂起边界；
    - 长直线基本块兜底：`guard_check_slow`（每 1024 步）开头先 `gc_safepoint()` 再查
      step/timeout/memory，内存护栏看到回收后的 live bytes；
    - `gc_stress` 是测试专用模式：用 `const GC_STRESS: bool` 泛型在 `poll_run_value_inner` /
      `run_sync_until_depth_inner` 保留每指令 GC，正常热循环不再含每指令 GC 分支。
  - **为什么不在 alloc 内直接回收**：`MakeEnum` 刚从数据栈弹出的字段、`MakeFuncObj` 的捕获
    `Vec`、续体刚构造的结果数组/`ret` 等此时只在 Rust 局部变量里，尚未成为 GC 根；先在
    `alloc` 置位、等结果写入寄存器/栈/续体后再回收，才能保持精确根契约。
  - **测试**：lib 新增 `gc_pending_is_latched_by_allocation_and_cleared_by_collect`（pending 置位/
    collect 清除/阈值调高撤销/再次置位）；system 新增
    `straight_line_allocations_trigger_gc_at_allocation_safepoint`（120 个 `[1];`、小于 1024 步的
    直线块，验证分配点安全点）与 `loop_back_edge_collects_gc_requested_by_host_getter`（host
    getter 在 `PropGet` 物化数组、无分配指令 hook/`CallMethod`/1024 检查点，由循环回边消费）。
    全量 **573 passed**（lib 176 / correctness 38 / feature 153 / performance 24+2 ignored /
    regression 40 / smoke 13 / system 129）；基线新增 3 条（无改名/删除），README 100.00%。
  - **验证**：`cargo test --all-targets --no-fail-fast` 573 passed；`cargo test --no-default-features`
    （176+38+153+24+40+13+115，2 ignored + 6 doc ignored）、`cargo test --doc`、`cargo test --test
    performance -- --ignored`、`cargo fmt -- --check`、`cargo clippy --all-targets -- -D warnings`
    通过；`EVALIT_ARTIFACT=1 tools/run-tests.sh all,lib` 573 条，`compare_artifacts.py` 无状态互换/
    无回退；release `gc_roots` 8 passed；ASan `gc_roots` 8 passed；Miri
    `cargo +nightly miri test --lib runtime::vm::gc::tests` 7 passed（61.73s）；未重跑完整 Miri。
  - **基准（临时 harness，WSL2 i7-7700，`taskset -c 2`，release，base=`c83674d` vs new，交替
    9 轮取中位数，结果均 match）**：`alloc_gc` 1.03×、`gc_churn` 1.06×、`callbacks` 0.97×
    （15 轮复测 1.05×）、`arith_for` 1.01×、`arith_while` 1.02×、`nested_for` 1.13×（15 轮复测
    0.94×，噪声）、`array_push` 1.04×、`table_int` 1.14×（15 轮复测 1.00×，噪声）、`array_index`
    1.09×、`dynamic_prop` 1.02×、`string_create` 0.99×、`fib27` 1.08×（15 轮复测 1.10×）。
    WSL2 噪声约 ±5–10%；较稳定的是 `fib27` ~1.08–1.10×、`array_index` ~1.09×、`alloc_gc`/
    `gc_churn` ~1.03–1.06×，其余多在噪声内；没有稳定回退。GC 的 mark/sweep 成本与阈值策略未变，
    这次只去掉每指令阈值轮询并把回收点前移到分配/回边/调用/续体/检查点；分配密集负载与 Lua 的
    3–4.5× 差距仍需后续 GC/分配器与字节码/分派优化。
  - **偏差/后续**：host getter 的 `PropGet` 物化没有单独分配 hook，依赖循环回边/`Ret`/1024 检查点
    （已有回边回归）；若将来要求直线块里 host getter 分配也立即回收，可在 `PropGet` host 分支或
    MIR 侧加安全点。`gc_pending` 仍按 `bytes_allocated`（`size_of::<Object>()` 槽位口径）判断，
    不按对象 payload 大小改变触发；payload 由内存护栏单独计费。长直线块（无回边/调用/分配 hook，
    如只做 host getter）由 1024 步检查点兜底，最多延迟 1024 步。文档同步：`AGENTS.md` 运行时/GC
    契约/性能要点、`docs/GC-DESIGN.md` 4.1/4.2/INV-4/P1-F/新增「GC 操作点优化」、`docs/TESTING.md`、
    `docs/TODO.md`、`docs/README.md`、`README` 文档数字、`docs/test-baseline.jsonl`。
