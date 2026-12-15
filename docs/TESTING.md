# 测试体系

本文说明 evalit 的测试套件是如何划分的、每个组件负责什么、以及改动代码时
应该跑哪些。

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

> 组件目录下还有几个**按需**模块（需要 `serde` feature 或专门场景）：
> `feature/async_support.rs`（await）、`system/host_interop.rs`（宿主对象）、
> `system/serde_interop.rs`（serde 桥接）、`system/stack_usage.rs`（栈预算）。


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

- 16 条表驱动的核心用例（算术、变量、分支、循环、函数、递归、布尔、字符串、
  数组、map、方法调用、无显式返回值）；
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
| `structs.rs` | 声明、字段访问、嵌套结构体、结构体数组 |
| `type_system.rs` | 类型标注、类型检查、any/null 行为、严格性规则 |

### 系统测试 `system`

`tests/system/`

| 模块 | 覆盖 |
|---|---|
| `pipeline.rs` | 编译器 → `Module` → `VM` → 宿主的协同；模块复用；同步/异步入口一致性 |
| `embedding.rs` | 宿主值注入、编译产物跨 VM 复用、异步嵌入 |
| `error_boundary.rs` | 编译期 vs 运行期错误的分层；失败运行不污染模块；错误定位信息 |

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

> `determinism` 不是可有可无的：SSA 阶段一旦把有序容器换回 `HashSet`，
> 迭代顺序就会让同一份源码跨进程生成不同字节码，golden 快照会假失败。

### 回归测试 `regression`

`tests/regression/`，贴着实现细节写，用于守住架构契约：

| 模块 | 覆盖 |
|---|---|
| `abi.rs` | 调用约定：返回值走通用寄存器 `R0`，无专用 `Rv` |
| `regalloc.rs` | 寄存器分配器的活跃区间、溢出与 phi 交接 |
| `stack.rs` | 单栈 + 显式帧的栈槽布局；被调函数不得碰坏调用方局部槽 |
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

```bash
cargo bench --bench vm_benchmark
```

### 字节码快照

```bash
# 普通运行：对比快照，产物漂移会失败
cargo test --test regression bytecode_golden

# 重新生成快照（改动编译产物后显式执行，并把新快照一起提交）
EVALIT_UPDATE_GOLDEN=1 cargo test --test regression bytecode_golden
```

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

## 基线比较（Phase 3）

设置 `EVALIT_ARTIFACT=1` 后运行组件，会生成 `artifact.jsonl`；用
`tools/compare_artifacts.py` 与基线逐用例比较，可以发现「状态互换」：

```bash
EVALIT_ARTIFACT=1 ./tools/run-tests.sh
./tools/compare_artifacts.py baseline.jsonl artifact.jsonl
```

脚本在发现回退（基线通过 → 当前失败/跳过）时返回非零退出码。

## 共享支撑代码

`tests/support/mod.rs` 集中放各组件共用的辅助函数：

- `eval_value` / `eval_int` / `eval_bool` —— 求值并断言结果类型；
- `compile_script` / `run_module` —— 编译与运行，`run_module` 抹平了
  `async` feature 打开与否的差异；
- `expect_compile_error` / `expect_runtime_error` —— 断言错误层次；
- `Expect` / `ScriptCase` / `run_cases` —— 表驱动用例；
- `init_logger` —— 打开调试日志；
- `record_artifact` —— Phase 3 产物记录。

> `tests/support/mod.rs` 放在子目录里，因此**不会**被 Cargo 当成独立测试
> target；各组件通过 `#[path = "../support/mod.rs"] mod support;` 引入它。

## 已知限制的钉子

有几条用例断言的是「**当前尚未实现**」的行为，它们是刻意的characterization
test，等功能补齐后会失败并提醒改成正向断言：

- `smoke::host_native_function_registration_is_visible_to_the_script`
  —— native 函数的调用分派尚未接通（`Environment::define_function` 写入的是
  占位 `NativeFunctionObject`，而 VM 的 `CallNative` 只对 `Object::NativeFn`
  变体走 trait 分派）；
- `system::error_boundary::host_native_functions_are_not_yet_dispatchable`
  —— 同上，从系统层视角钉住该缺口。

另有若干行为限制写在对应用例的注释里（如字符串方法暂不能通过属性调用
分派到 `Value::String`）。
