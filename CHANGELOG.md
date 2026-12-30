# Changelog

## 0.3.0 (2026-12-30)

首个稳定的嵌入式字节码脚本引擎版本（由 `0.3.0-beta.0` 转正）。

### 语言与标准库

- 类型系统：`null` 独立类型、`Any` 运行期严格化（不做隐式数值/字符串转换）、静态类型检查、checked 整数算术与 IEEE 754 浮点。
- 控制流与模式匹配：`if/else`、`loop`/`while`/`repeat...until`/`for`、`match` + guard；or/struct/tuple/enum/字面量/通配模式与穷尽性检查。
- 声明与表达式：封闭字段 `struct` + 固定布局 `FieldGet/FieldSet`、`enum` 单元/元组/具名字段变体、按值捕获闭包、复合赋值单次求值、数组/字符串切片、范围 `..` / `..=`。
- 标准库：数值/字符串/数组/映射内建方法与全局函数；`json_parse` / `json_stringify` 无需额外 feature；编译期方法名解析、零名字分派。

### 引擎与运行时

- 单一 MIR 主线（SSA + 优化 pass + 验证器）→ 32 寄存器字节码 + R1..R8 调用约定 → 字节码验证器。
- 分块非移动精确 GC、安全点回收、GC 观测/阈值/`gc_stress`。
- 三档运行护栏（step / timeout / memory）与编译期资源上限（源码 1MB、括号嵌套 128、AST 深度 256）。
- 源码位置与调用栈诊断、确定性编译与字节码 golden 快照。
- 宿主异步 `HostAwaitable` / `Resolver` 与 `poll_run`；无脚本 Promise / spawn / 任务表。

### 宿主集成

- `Script`（编译一次、重复执行、`Send`）、`Session`、`Environment::empty()` / `with_builtins` 能力白名单。
- `OwnedValue` 跨 VM 边界、serde 桥接（默认开启）、`HostObject`、`ToValue` / `FromValue`。
- 必需依赖仅 `log` / `pest` / `pest_derive` / `petgraph` / `serde_json`，`serde` 可选。

### 验证

- `cargo test --all-targets --no-fail-fast` 共 600 条全部通过；`cargo fmt -- --check`、`cargo clippy --all-targets -- -D warnings`、
  `cargo test --no-default-features`、`cargo test --doc`、`cargo doc --no-deps` 与 `cargo package` 均通过。
- 128KB 栈预算、GC stress（debug/release）、Tokio 2MB 工作线程与基线比较见 `AGENTS.md` 与 `docs/TESTING.md`。

### 已知边界

- 未实现异常处理（`try/catch/finally/throw`）、`if let`、`?`、`switch`、`as`、幂运算 `^`、tuple 表达式；
  回调内 `await` 未就绪 awaitable 返回 `CannotSuspend`；`Session::call_function` 同步且 pending 期间拒绝重入。
- `VM::new` / `Script::compile` 默认不设护栏；执行不可信脚本时宿主必须显式配置 `Limits` 与能力白名单。
  `Script` / `Environment` 为 `Send` 而非 `Sync`，跨线程共享编译产物请用 `Arc<Module>` + `Script::from_module`。
- 完整契约与开放项见 `AGENTS.md`、`docs/TODO.md` 与 `docs/review/20261229/README.md`。
