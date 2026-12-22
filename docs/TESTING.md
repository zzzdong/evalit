# 测试体系

本文说明 evalit 的测试套件是如何划分的、每个组件负责什么、以及改动代码时
应该跑哪些。文档索引见 `docs/README.md`；历史设计文档已归档到 `docs/archive/`。

## 总览

测试被划分成 **6 个组件**（component）+ crate 内的单元测试。每个组件是一个
独立的 Cargo 测试 target，放在 `tests/<组件名>/main.rs` 下，模块之间通过
`#[path = "../support/mod.rs"] mod support;` 共享支撑代码。

| 组件 | Cargo target | 目录 | 回答的问题 | 典型耗时 |
|---|---|---|---|---|
| 冒烟 | `smoke` | `tests/smoke/` | 核心功能还在不在？ | < 1s |
| 特性 | `feature` | `tests/feature/` | 某个语言特性的语义对不对？ | ~1s |
| 系统 | `system` | `tests/system/` | 多个模块协同时整条链路通不通？ | ~1s |
| 正确性 | `correctness` | `tests/correctness/` | 实现本身满足不变量吗？ | ~1s |
| 回归 | `regression` | `tests/regression/` | 架构契约有没有被改坏？ | ~1s |
| 性能 | `performance` | `tests/performance/` | 负载下结果还精确吗？资源会不会失控？ | ~1s |
| 单元 | `--lib` | `src/unit_tests.rs` 等 | 纯函数的局部行为对不对？ | < 1s |

> 部分模块覆盖专门场景：`feature/async_support.rs`（await）、
> `feature/native.rs`（标准库全局函数与内建方法）、`system/host_interop.rs`（宿主对象）、
> `system/serde_interop.rs`（serde 桥接）、`system/stdlib.rs`（标准库端到端）、
> `system/gateway_flow.rs`（HTTP 网关）、`system/stack_usage.rs`（栈预算）。


## 为什么这样划分

划分依据是**一条测试失败时能定位到的范围**：

- `smoke` 失败 → 解释器整体坏了，先修这个；
- `feature` 失败 → 某个语言特性退化了；
- `system` 失败 → 编译 / 运行 / 宿主之间的协作出了问题；
- `correctness` 失败 → 产物本身畸形（跳转越界、编译不确定），运行结果可能
  碰巧正确但不可靠；
- `regression` 失败 → 寄存器分配、栈槽布局、调用约定、字节码布局被改动；
- `performance` 失败 → 负载下算错，或者资源护栏失效。

组件之间的断言深度是递进的：`smoke` 只看「值对不对」，`feature` 深入到
类型规则与边界值，`correctness` / `regression` 直接检查产物结构与架构契约。

## 各组件详情

### 冒烟测试 `smoke`

`tests/smoke/main.rs`

- 表驱动的核心用例（算术、变量、分支、循环、函数、递归、布尔、字符串、
  数组、map、方法调用、无显式返回值），以及标准库全局函数/内建方法的冒烟覆盖；
- 输入边界：空脚本、纯空白、CRLF + 注释、语法错误、16 条非法输入不 panic；
- 宿主交互：注入变量、注册 native 函数；
- 刻意只做浅层断言 —— 它是**每次改动的第一道关卡**，必须秒级。

### 特性测试 `feature`

`tests/feature/`，按语言特性分模块：

| 模块 | 覆盖 |
|---|---|
| `basic_types.rs` | null / bool / int / float / string / array / map |
| `control_flow.rs` | if / else / while / for / loop / break / continue / return |
| `functions.rs` | 定义、参数、返回值、作用域、递归、高阶函数、栈溢出边界 |
| `operators.rs` | 算术 / 一元 / 比较 / 逻辑 / 赋值 / 区间 / 切片 |
| `structs.rs` | 声明、字段访问、嵌套结构体、结构体数组（脚本 struct 为封闭字段 + 固定布局槽） |
| `type_system.rs` | 类型标注、类型检查、any/null 行为、严格性规则（含 Any 运行期不做隐式数值/字符串转换、具体字段拒绝 Any、null 可空引用） |
| `consistency.rs` | P1-G 一致性：复合赋值单次求值/写回、数组切片、类型检查盲区、整数溢出/浮点/Char 比较 |
| `match_and_enums.rs` | match 模式、枚举变体、嵌套构造器 |
| `native.rs` | 标准库全局函数与内建方法（`json_parse` / `json_stringify` 等） |
| `embedded.rs` | 嵌入场景下的脚本行为 |
| `async_support.rs` | await 与宿异步函数 |

### 系统测试 `system`

`tests/system/`

| 模块 | 覆盖 |
|---|---|
| `pipeline.rs` | 编译器 → `Module` → `VM` → 宿主的协同；模块复用；同步/异步入口一致性 |
| `embedding.rs` | 宿主值注入、编译产物跨 VM 复用、异步嵌入 |
| `error_boundary.rs` | 编译期 vs 运行期错误的分层；失败运行不污染模块；错误定位信息 |
| `stdlib.rs` | 标准库端到端：编译 → Module → VM → 结果，含护栏 |
| `host_interop.rs` | 宿主对象：字段双向同步与方法调用 |
| `serde_interop.rs` | serde 数据桥接（默认开启的 `serde` feature） |
| `gateway_flow.rs` | HTTP 网关端到端：inbound headers/token → 脚本 → host async HTTP 客户端（带 Authorization 访问本地外部 HTTP 服务）→ 脚本解析 JSON 并返回；另覆盖错误 token、缺失 token、host reject 传播、`pcall` 不能挂起 pending await 的现状与 `Module`/`Session` 跨请求复用 |
| `gc_roots.rs` | 每条指令边界强制 GC 的 rooting 回归（回调清空接收者、宿主边界等） |
| `gc_observability.rs` | GC 统计/阈值、命名根、死亡局部槽不保活、跨线程 drop 根 |
| `host_driven.rs` | 宿主驱动 `Session`：跨 poll、`call_function`、全局读写、tokio/手动 Resolver、取消 trace |
| `call_frames.rs` | P1-E：回调/`pcall` 走 VM 帧+续体；小栈深回调、错误 trace、续体 GC roots、护栏覆盖回调 |
| `sandbox.rs` | 资源沙箱：内存计费、全局护栏、惰性 range、内建白名单、`Limits` |
| `owned_value.rs` | `OwnedValue` 跨 VM/host 边界所有权与快照 |
| `stack_usage.rs` | 128KB 栈预算（tokio 2MB 工作线程） |

这些用例直接操作 `compile` / `Module` / `VM` / `Environment` 等公开出口，
而不是只走 `Interpreter::eval` 这条便利路径。

### 正确性测试 `correctness`

`tests/correctness/`

| 模块 | 覆盖 |
|---|---|
| `invariants.rs` | 编译产物的结构不变量：函数入口、跳转目标、终止指令、常量池去重、已移除寄存器的残留 |
| `determinism.rs` | 重复编译逐字节一致；同一模块在多个 VM 上结果一致 |
| `reference.rs` | 与宿主独立实现的参考结果对照（闭式解、迭代斐波那契、双重求和等） |
| `semantics.rs` | 错误分层，以及历史缺陷的语义回归钉子（短路求值、`continue`、闭包、多参数调用……） |
| `verifier.rs` | 字节码验证器拦截坏字节码（栈不平衡、跳转越界、phi 参数错位等） |
| `robustness.rs` | 确定性 fuzz-lite：固定种子随机 token 流与变异源码不得 panic（走步数预算） |

> `determinism` 不是可有可无的：SSA 阶段一旦把有序容器换回 `HashSet`，
> 迭代顺序就会让同一份源码跨进程生成不同字节码，golden 快照会假失败。

### 回归测试 `regression`

`tests/regression/`，贴着实现细节写，用于守住架构契约：

| 模块 | 覆盖 |
|---|---|
| `abi.rs` | 调用约定：返回值走通用寄存器 `R0`，无专用 `Rv` |
| `regalloc.rs` | 寄存器分配器的活跃区间、溢出与 phi 交接 |
| `stack.rs` | 单栈 + 显式帧的栈槽布局；被调函数不得碰坏调用方局部槽 |
| `struct_layout.rs` | 脚本 struct 固定布局 / `FieldGet/FieldSet` 槽位 / 封闭字段 / layout 运行期守卫 / 宿主同名 struct 布局匹配 |
| `send.rs` | `VM` / 脚本 future 的 `Send` 约束（tokio 场景） |
| `bytecode_golden.rs` | 字节码快照（`tests/golden/bytecode/`，8 份） |

### 性能测试 `performance`

`tests/performance/`

| 模块 | 覆盖 |
|---|---|
| `workloads.rs` | 负载下的**结果精确性**：长循环、嵌套循环、大数组、大 map、字符串累加、深递归 |
| `guardrails.rs` | VM 的步数 / 超时 / 内存三档护栏，以及可选的耗时预算 |

设计要点：

- `workloads` 断言的是**精确数值**而不是耗时，因此在任何机器上结果一致，
  不会有 CI 抖动问题；
- 递归深度用二分动态探测当前实现的栈上限，而不是把魔法数字写死在用例里；
- 耗时预算受机器速度影响，标记为 `#[ignore]`，需要时显式运行；
- 真正的性能剖析用 criterion 基准（见下）。

## 怎么跑

### 常用命令

```bash
cargo test --test smoke              # 只跑冒烟
cargo test --test feature            # 只跑特性
cargo test --test feature control_flow   # 只跑特性里的一个模块
cargo test --test system             # 只跑系统
cargo test --test correctness        # 只跑正确性
cargo test --test regression         # 只跑回归
cargo test --test performance        # 只跑性能
cargo test --lib                     # crate 内单元测试
cargo test --all-targets --no-fail-fast   # 本地全量回归
```

### 组件运行器

`tools/run-tests.ps1`（Windows）与 `tools/run-tests.sh`（Linux/macOS）会按
「先快后慢」的顺序依次运行组件，并在任一组件失败时立刻停下：

```bash
./tools/run-tests.sh                    # 全部组件
./tools/run-tests.sh smoke              # 只跑冒烟
./tools/run-tests.sh smoke,feature      # 跑多个组件
./tools/run-tests.sh --no-default-features
./tools/run-tests.sh --include-ignored  # 连同 #[ignore] 用例一起跑
./tools/run-tests.sh --list             # 只列出组件
```

### 性能剖析

`cargo bench --bench vm_benchmark` 按成本域分成 5 组，避免把编译成本混进执行成本：

| 组 | 测什么 |
|---|---|
| `compile` | 只编译（`compile(script, &env)`），不含执行 |
| `startup` | 预编译 `Module` 后新建 VM 并跑最小脚本 |
| `steady` | 预编译并复用 `Module`/`Environment`，只测 VM 持续执行（循环/函数/数组/回调） |
| `gc` | 分配密集负载：默认阈值、低阈值强制回收、显式 `gc_collect` |
| `host` | 宿主 native 函数与宿主对象方法调用的跨边界开销 |

只校验基准能编译/通过断言、不跑完整采样：

```bash
cargo bench --bench vm_benchmark -- --test
```

### 字节码快照

```bash
# 普通运行：对比快照，产物漂移会失败
cargo test --test regression bytecode_golden

# 重新生成快照（改动编译产物后显式执行，并把新快照一起提交）
EVALIT_UPDATE_GOLDEN=1 cargo test --test regression bytecode_golden
```

## 扩展验证（可选，非合并门槛）

确定性回归（`robustness.rs` + GC stress + `call_frames` + `stack_usage`）已在 CI 中强制；下面是更重的
可选检查与配置说明：

- **工具链**：edition 2024；代码使用 let-chains（≥1.88 工具链）。`Cargo.toml` 不再固定
  `rust-version`；CI 的 `msrv` 作业当前用 stable 跑 `cargo build`、`cargo test --lib`、
  `cargo test --test smoke`。
- **Miri**（UB/指针/借用，需 nightly + `rustup component add miri`）：
  `cargo +nightly miri test --lib`。CI 的 `nightly-advisory` 作业以 `continue-on-error` 运行，作
  advisory 而非合并门槛。2026-12-22 已在本地 nightly（2026-12-15）跑通 175 个 lib 测试；GC 的
  `Gc` 指针标记用 `ptr.addr()`/`map_addr` 保留 provenance，槽位分配/复用/GC 清除只经共享 `&Slot` +
  `Cell`/`RefCell` 写入（不产生 `&mut Slot`），详见 `docs/GC-DESIGN.md` 的 INV-6 与
  `src/runtime/vm/gc.rs` 的 `Slot::reuse`。
- **ASan**（GC stress 下的内存错误，需 nightly + `rust-src`）：
  `RUSTFLAGS="-Zsanitizer=address" cargo +nightly test -Zbuild-std --target x86_64-unknown-linux-gnu --test system gc_roots`。
  同样在 `nightly-advisory` 作业中 advisory 运行。
- **cargo-fuzz**（覆盖驱动 fuzz，需 nightly + `cargo install cargo-fuzz`）：
  `cargo +nightly fuzz run compile_and_run`（目标见 `fuzz/fuzz_targets/compile_and_run.rs`：随机字节
  转源码编译，能编译的脚本带步数预算运行，不得 panic）。无 cargo-fuzz 环境时，
  `tests/correctness/robustness.rs` 的固定种子 fuzz-lite 回归作为 CI 门槛。
- 说明：2026-12-22 已在本地 nightly（2026-12-15）跑通 Miri `cargo +nightly miri test --lib`
  （当时 175 条）与 ASan GC stress（`gc_roots` 8 条）；GC 安全点改造后本地已重跑 Miri
  `runtime::vm::gc::tests`（7 条）、ASan `gc_roots`（8 条）与 release `gc_roots`（8 条），未重跑
  完整 Miri（CI advisory 继续运行）；`cargo-fuzz` 仍未安装，fuzz 目标以
  `tests/correctness/robustness.rs` 的确定性 fuzz-lite 回归作为 CI 门槛。Miri/ASan 作业仍以
  `continue-on-error` 作 advisory。`cargo bench --bench vm_benchmark -- --test` 已验证 5 组基准
  均可编译并通过精确断言。

## 推荐的工作顺序

改动代码后，按「代价从低到高」推进：

1. `cargo test --test smoke` —— 几秒内知道有没有把基本功能改坏；
2. `cargo test --test feature` —— 语义层面的回归；
3. `cargo test --test system` —— 跨模块协作；
4. `cargo test --test correctness` —— 产物不变量与确定性；
5. `cargo test --test regression` —— 架构契约与字节码快照；
6. `cargo test --test performance` —— 负载与资源护栏。

提交前再跑一次全量：

```bash
cargo test --all-targets --no-fail-fast
cargo test --no-default-features
```

## 基线比较

设置 `EVALIT_ARTIFACT=1` 后运行组件，会生成 `artifact.jsonl`；用
`tools/compare_artifacts.py` 与基线逐用例比较，可以发现「状态互换」：

```bash
EVALIT_ARTIFACT=1 ./tools/run-tests.sh
./tools/compare_artifacts.py docs/test-baseline.jsonl artifact.jsonl
```

脚本在发现回退（基线通过 → 当前失败/跳过）时返回非零退出码；新增用例
（基线中不存在）不视为回退。`docs/test-baseline.jsonl` 会随用例扩充刷新（当前为
2026-12-22 P2 + Miri GC 修复 + await-only + GC 安全点快照，573 条全部通过）。

## 共享支撑代码

`tests/support/mod.rs` 集中放各组件共用的辅助函数：

- `eval_value` / `eval_int` / `eval_bool` / `eval_str` / `eval_char` —— 求值并断言结果类型；
- `compile_script` / `run_module` / `run_module_value` —— 编译与运行；
- `expect_compile_error` / `expect_runtime_error` / `assert_compiles` —— 断言错误层次；
- `Expect` / `assert_value_eq` / `ScriptCase` / `run_cases` / `run_cases_with_env`
  —— 表驱动用例与复杂值比较；
- `init_logger` —— 打开调试日志。

> `tests/support/mod.rs` 放在子目录里，因此**不会**被 Cargo 当成独立测试
> target；各组件通过 `#[path = "../support/mod.rs"] mod support;` 引入它。

## 跨 VM 边界的返回值

数组 / 对象 / map 是 VM 堆上的 GC 句柄，**不能**在 VM 析构后再解引用。
`Interpreter::eval` 返回的是裸 `Value`，在脚本外调用 `as_array()` /
`as_map()` 会命中悬垂句柄。测试长值时应把断言放进脚本（返回长度、标量、
`type_of(...)` 等），或用 `Script::run_blocking_as::<T>` 在 VM 存活期间完成转换。
新增标准库方法时尤其要注意这条边界。
