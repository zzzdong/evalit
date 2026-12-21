# CODEBUDDY.md This file provides guidance to CodeBuddy when working with code in this repository.

## Commands

命令在仓库根目录执行；表格中的环境变量按所用 shell 设置，这里给 POSIX 写法（CI 为 ubuntu-latest）。

| 命令 | 说明 |
| --- | --- |
| `cargo build` | 构建库与默认 target，也是 CI 的第一步。 |
| `cargo test` | CI 的默认测试步骤，覆盖 lib 单测与全部测试组件。 |
| `cargo test --no-default-features` | CI 的一步。关闭默认开启的 `serde` feature，验证同步路径仍可用。 |
| `cargo test --all-targets --no-fail-fast` | 本地全量回归，跨所有测试 target。 |
| `cargo test --features serde --all-targets` | 带 serde 桥接的全量回归（数据 struct ↔ 脚本值）。 |
| `cargo test --lib` | 分模块纯函数单测：`src/unit_tests.rs` 以及 `parser.rs`、`regalloc.rs`、`vm.rs`、`ast/interpreter.rs` 内的模块内测试。 |
| `cargo test --test smoke` | 冒烟组件：16 个表驱动脚本加输入边界，秒级，改动后的第一道关卡。 |
| `cargo test --test feature` | 特性组件：按语言特性分模块（基础类型/控制流/函数/运算符/结构体/类型系统）。 |
| `cargo test --test system` | 系统组件：编译器→Module→VM→宿主全链路，含嵌入与错误边界。 |
| `cargo test --test correctness` | 正确性组件：字节码不变量、编译确定性、与参考实现对照。 |
| `cargo test --test regression` | 回归组件：寄存器分配、栈槽、调用约定、字节码快照。 |
| `cargo test --test performance` | 性能组件：负载下的结果精确性与步数/超时/内存护栏。 |
| `cargo test --test feature control_flow` | 只跑某个特性模块；集成测试都支持按名字过滤。 |
| `cargo test --lib ir_cfg::block_layout_iter_rev_and_positions` | 按完整路径跑单个单测；集成测试同理，如 `cargo test --test smoke smoke_suite`。 |
| `cargo test --test performance -- --ignored` | 额外跑耗时预算用例（受机器速度影响，默认不运行）。 |
| `EVALIT_UPDATE_GOLDEN=1 cargo test --test regression bytecode_golden` | 重新生成 `tests/golden/bytecode/` 下的 8 份字节码快照；普通运行前取消该环境变量。 |
| `./tools/run-tests.sh`（或 `tools/run-tests.ps1`） | 按「先快后慢」顺序跑全部组件，任一组件失败立刻停下；`--list` 只列组件。 |
| `cargo fmt` / `cargo fmt -- --check` | 格式化 / 校验格式。 |
| `cargo clippy --lib --tests` | 静态检查。`--all-targets` 目前会被 `src/runtime/value.rs` 里既有的 `approx_constant` 告警拦住。 |
| `cargo bench --bench vm_benchmark` | criterion 基准，Cargo.toml 里声明为 `harness = false`。 |
| `cargo run --example verify -- <脚本> [--dump]` | 字节码验证 CLI：编译脚本并做静态验证，失败时退出码非零。 |

### 重构专用命令 (Phase 1-3)

| 命令 | 说明 |
| --- | --- |
| `EVALIT_GC_STRESS=1 cargo test` | 每次分配触发 GC，炸 rooting bug (Phase 1 验收必跑) |
| `EVALIT_STEP_LIMIT=10000 cargo test` | 单测步数上限 (护栏验收) |
| `EVALIT_TIMEOUT_MS=5000 cargo test` | 单测墙钟上限 |
| `EVALIT_MEMORY_MB=128 cargo test` | 单测增量内存上限 |
| `cargo test --test correctness -- verify` | 运行字节码验证器相关测试 (Phase 2) |
| `EVALIT_ARTIFACT=1 ./tools/run-tests.sh` | 跑全部组件并生成 `artifact.jsonl` (Phase 3) |
| `./tools/compare_artifacts.py baseline.jsonl current.jsonl` | 逐 test ID 基线比较 (Phase 3) |
| `./tools/gen_doc_numbers.sh` | 从 artifact 更新 README 通过率 (Phase 3) |

## Architecture

### 核心文档（重构必读）

| 文档 | 用途 |
|---|---|
| `docs/ARCH-REFACTOR-FROM-BIUJS.md` | **唯一现行重构计划**：从 biujs 回源的 4 阶段实施方案、验收标准、风险对策 |
| `docs/GC-DESIGN.md` | GC 设计、不变量、契约、调试手段 (移植自 biujs 精简版) |
| `docs/TODO.md` | 逐项追踪看板，每完成一项即时勾选 |
| `docs/TESTING.md` | 测试组件划分、各组件职责、运行方式与推荐工作顺序 |

### 入口与编译产物

`evalit` 是自有脚本语法的 toy 解释器（edition 2024，默认开启 `serde` feature；可用 `--no-default-features` 关闭）。`src/lib.rs` 是唯一对外出口：`Compiler`/`compile`、`Interpreter`/`eval::<T>`、`eval_async`、`Script`、`Module`、`VM`/`Environment`/`Value`/`Object`/`Null`/`HostObject`、`ToValue`/`FromValue`、`Error`/`RuntimeError`。`Interpreter::eval` 与 `eval::<T>` 内部完成 `Compiler::compile` → `Arc<Module>` → `VM::new(...).run()`；需要复用编译产物、挂护栏、或把执行放到别的线程时用 `Script`。`Environment` 通过 `insert`/`with_variable`/`define_function`/`with_function` 注入宿主值与 native 函数，`insert_host`/`insert_host_object` 注入需要堆的宿主值与宿主对象，`define_async_function` 注册异步宿主函数，`remove_as::<T>()` 取回。

README.md 的示例已过时：它用 `Interpreter::eval_script`、`Evaluator`，且没有导入 `Environment`。以 `src/lib.rs` 的导出和 `examples/eval.rs` 为准，不要照抄 README 片段。README 的 syntax 章节（primitive type、variable、expression/operator、control flow、fn item）仍是语言语法的有效索引。

### 编译流水线

`src/compiler.rs::compile_inner` 是一条固定顺序的流水线，改动任一阶段都要意识到下游依赖：pest `parse_file` → `TypeContext::check_type_def` → `SemanticAnalyzer::analyze_program` → `TypeChecker::check_program` → `ASTLower::lower_program` 通过 `MirBuilder` **直接构造 MIR**（唯一 IR）→ `mir::ssa::convert_module_to_ssa`（MIR 上的支配树版本化 / block params phi / 边实参 / 参数与 flags）→ `verify_mir` → `mir::optimize_mir`（const_fold / cfg_simplify / dce 固定点，每 pass 后 verify）→ `mir::codegen::compile_module` 产出 `bytecode::Module` → 字节码 `verifier::verify`。

**单一 IR 约定**：旧的 `compiler/ir*`、旧 `compiler/codegen.rs`、MIR→legacy 桥接与 `verify_phi_arguments` 已全部移除；不要再引入 HIR/SSA 旧类型或让 bytecode 后端造第二套 Instruction/CFG。`src/compiler/mir/` 组成：`inst.rs`（`MirOperand` 支持 SSA 值/内联常量/函数引用，静态名字使用 `MirConstantId`）、`module.rs`、`builder.rs`（AST lowering 直接写的 MIR builder；终结符后自动封块）、`cfg.rs`（MIR 纯分析：前驱/可达/支配/块布局，不是 IR）、`ssa.rs`（MIR SSA pass）、`verify.rs`、`pass/`、`codegen.rs`（`MirCodegen` 直接消费 MIR 生成字节码并组装 `Module`；`RegAlloc` 也直接消费 MIR）、`aot.rs`（MIR→Cranelift 预留接口与能力校验）。

`Module.instructions` 里主程序代码在前，各函数代码按 `MirFunctionId` 顺序追加；`symtab` 记录每个函数的起始 pc（MIR 函数 id `i+1` 映射回 bytecode `FunctionId(i)`），`Jump`/`BrIf` 用相对 pc，`debug_instructions` 存 MIR 文本调试信息并用 `func_offset` 重定位后再追加。这个「先主后函数」的布局是 `compile_inner` 与 `Module::Display`（排序后输出 symtab）共同约定的，也是字节码 golden 快照的比对基础：`tests/test_bytecode_golden.rs` 只 dump constants / symtab / instructions，调试文本不进快照。MIR 主线上线后 bytecode golden 已随常量折叠/DCE/CFG 简化与死指令裁剪有意更新。

MIR 用**块参数表达 phi**（`MirBlock.params` 配 `MirTerminator::Jump/BrIf.args`），`mir::ssa` + `mir::cfg` 用有序容器并排序 phi 放置点、`handle_jump_args` 的实参与块参数顺序对齐——`HashSet` 迭代顺序会让同一份源码跨进程生成不同字节码，golden 会假失败。新增 MIR 指令要同步 `mir_inst_defs`/`mir_inst_uses`（以及 `_mut` helpers）、`Display`、`codegen` match 与对应 bytecode `Opcode`。

### 寄存器分配与调用约定（reg + stack，为 AOT 保留）

用户已明确裁决：**保留寄存器分配与 reg+stack 混合模式，不走 biujs 的 `FrameSlots` 全内存驻留**，因为后续要做 AOT。不要「顺手简化」成纯栈帧。

`src/compiler/regalloc.rs` 直接消费 `MirFunction` + `mir::cfg::MirBlockLayout` 计算 liveness（不再经旧 CFG）。契约（文件头有完整不变量说明）：每个 MIR 值一个永不变更的固定栈槽，栈槽是跨块权威值；寄存器只是块内加速副本。块入口 `begin_block()` 清空 `reg_set`，块出口 `spill_all_bound()` 全量落栈，phi 由 `store_jump_args` 每条边写槽并 `invalidate` 旧副本——单趟按布局顺序的 codegen 无法知道真正走的是哪条前驱，编译期 `reg_set` 在块入口不可信。`alloc` 返回**按序**的 `Vec<Action>`（先 Spill 被驱逐者、再 Restore 目标），`codegen.emit_actions` 必须全部发射；同一条 IR 指令内已生成的操作数寄存器进入 `locked`，驱逐与固定寄存器分配都不得抢占。活跃区间用逐块后向存活扫描构造精确 `ranges`，按 `ranges` 判重叠而非整体 start/end。

寄存器模型向真实机器靠拢：`Register::general()` 是 16 个虚拟通用寄存器 R0..R15，`RETURN_REGISTER = Register::R0`（类比 x86-64 RAX / AArch64 x0），**没有专用 Rv**；`Rsp`/`Rbp` 是栈寻址伪寄存器，不在 16 槽寄存器文件里。`Return` 无论有无值都写 R0（无值写 `Primitive::Null`），顶层 `Ret` 从 R0 取结果，`Halt` 返回 null。R0 是 caller-clobbered：调用点 `spill_return_register()` 把它上面的活跃值落槽，`in_use_registers()` 排除 R0 以免 `Pop` 备份时覆盖返回值，result 目标走 `alloc_def()` 避免 Restore 抢先覆写 R0。四类调用序列（`gen_call`/`gen_call_ex`/`gen_call_native`/`gen_prop_call`）共享这套约定。

预留但**不要实现**：`regalloc.rs` 头部注明 AOT 阶段把寄存器/栈槽抽象成 `Location`；异常边引入后 handler 入口复用「清空 reg_set + 从栈槽 Restore」。Cranelift 路线只预留了 `src/compiler/mir/aot.rs`（`AotCapabilities`/`validate_aot_subset`/`AotBackend`/`CraneliftBackend` 占位与错误类型）；MIR 保持后端无关（effects/flags/常量/操作数），未来直接消费 MIR 降 CLIF，不复用 regalloc/bytecode 约定。

### 运行时：单栈 + 显式帧 (Phase 1 重构中)

> **注意**：Phase 1 正在将 `ValueRef` 替换为 `Value` 枚举直存，`Object` 从 `dyn Trait` 改为具体枚举，引入 `Gc<T>` 精确 GC。以下描述为**重构目标状态**，当前代码可能处于中间态。

`src/runtime/vm.rs::State` 只有一个数据栈：`data_stack: Box<[Value]>`（值、实参、局部槽、寄存器备份都在其中，`Value` 为 `Copy` 枚举；**放堆上**，否则 VM 移动一次要在栈上拷 ~100KB，见「异步模型」一节）+ `registers: [Value; 16]` + `frames: Vec<Frame>` + `rsp/rbp/pc`。独立的 `ctrl_stack` 与 `PushC/PopC/MovC` 指令已删除，控制信息收进 `Frame { return_pc, base }`。

`open_frame(callee_pc)` 保存返回地址、令 `rbp = rsp`（参数顶）并跳到被调函数；`close_frame()` 一次回退 `rsp`/`rbp`/`pc`，返回 `false` 表示已是最外层。不变量：`rbp` 只在开帧写，退帧时由帧派生。`Operand::Stack(offset)` 是 `[rbp+offset]`：函数参数在负偏移（`LoadArg` 用 `[rbp-1-i]`），局部槽在正偏移（函数入口 `AddC rsp += stack_size`）；native/method 调用不改 rbp，实参按 `rsp-1-i` 由 `State::call_arg` 读取。`AddC/SubC` 只操作 rsp 且已做越界检查。调用方 cleanup 是 `SubC rsp -= argc`、逆序 `Pop` 备份寄存器、`Mov result, R0`。

`VM::run` 循环开头包含 **GC 安全点** (`gc_safepoint()`) 与 **三档护栏** 检查 (step/timeout/memory，间隔 `GUARD_CHECK_INTERVAL=1024`)。`ValueRef` 已移除，`Value::Object(Gc<Object>)` 直接持有 GC 句柄。

**GC 契约 (必须遵守)**：
- `Gc` 无 `Drop`、无引用计数，释放完全由 `Heap::collect` 控制
- `Gc` **不得活过**所属 `Heap`/`VM`，随 VM 析构整片释放
- 分配显式接收 `&mut Heap` (`vm.heap.alloc()` 或 `vm.new_xxx()`)
- 只有分配需要接触堆，`Gc::borrow` 直接解引用
- `Trace` 精确根协议：`VM` 实现 `Trace` 枚举 `data_stack[0..rsp]`/`registers`/全局对象

### 零名字分派与字节码验证器 (Phase 2)

**方法调用**：方法名在**语义分析**阶段就解析成 `runtime::vm::builtin::BuiltinMethod` id，
解析不到是编译错误（`ErrKind::UnknownMethod`）。MIR 指令是 `MirInstKind::CallMethod`
（方法名不进 IR、不进常量池），字节码 `call_method` 的操作数携带**方法 id**，VM 按 id
取静态 `NativeSpec` 直接调用——运行期没有任何名字匹配。新增内建方法要同时改
`builtin.rs` 的 `BuiltinMethod` 枚举、`BUILTIN_METHODS` 静态表与对应的 spec 实现。

**原生函数**：`NativeFunctionObject` 分两种——`Builtin(&'static NativeSpec)`（内建，零名字
分派）与 `Host { callable }`（宿主注册的闭包）。闭包带捕获状态，无法表示成
`&'static NativeSpec`，因此宿主函数保留一条 trait 分派路径；`Callable`/`Function` 的
`&mut self` 已改为 `&self`，以便用 `Rc` 共享。

**MIR / 字节码验证器**：`mir::verify_mir` 在 MIR 层检查支配性、终结符使用、phi/调用
参数、函数/常量引用、Effects、flags；`src/compiler/verifier.rs` 的 `verify(&Module)`
做字节码层检查（栈模拟、寄存器活跃、跳转目标、函数边界）。两者都在 `compile_inner`
里接上了，CLI 是 `examples/verify.rs`。`mir::ssa` 会在不可达块裁剪、
phi/pruned SSA、边实参缺失时报错（不再静默 `filter_map` 丢实参）。**改动 codegen / SSA
时要保证验证器不报新的错**。

**SSA 的两个坑**（不要改回去）：
- `MirBuilder` 在终结符后自动封块（丢弃后续死指令）；`mir::ssa` 先 `compact_reachable`
  删除不可达块，再在 MIR 上插入 phi/重命名，避免给同一条边追加重复实参。
- phi 放置点必须满足「变量在块入口是活的」（pruned SSA，按 live-in 剪枝）；`handle_jump_args`
  找不到前驱版本时要明确报错，不能静默丢实参。

### 异步模型（无 feature 分叉）

**没有 `async` cargo feature**：过去它会让 `VM::run` 在两种配置下签名不同（一边
`fn`、一边 `async fn`），是使用者踩的坑。现在两个入口**始终都在**：

- `VM::run(&mut self)` —— **同步**执行，阻塞当前线程；脚本 `await` 一个未就绪的
  promise 会直接报错（同步上下文没有事件循环，等它就是堵死工作线程）。
- `VM::run_async(&mut self)` —— **异步**执行；`await` 未就绪的 promise 时**挂起**，
  把控制权交还调度器（tokio 等）。返回的 future 是 `Send` + `'static` 的。

两者共用核心循环 `run_core`（`async fn`）；同步入口用一次性 waker 驱动它一次，
返回 `Pending` 就说明脚本在等未就绪的 promise。

**promise 的表示是 `Value::Promise(TaskId)`**，任务表（`runtime::vm::task`）由 VM
**独占、不参与 GC**：`Pin<Box<dyn Future>>` 是自引用结构，放进 GC 堆的 `RefCell`
里既无法安全轮询（借用冲突），也会被槽位复用破坏 pin 稳定性。已完成任务里存放的
`Value` 由根集合追踪。

**宿主异步函数**用 `Environment::define_async_function` 注册：调用它会启动 future
并立刻返回 promise 句柄。future 若捕获了 `Value`，必须用 `VM::root(&value)` 钉住
——脚本在 `await` 之前还会继续执行，GC 也照常运行。

**栈占用是硬约束**：tokio 工作线程默认只有 2MB 栈。`State.data_stack` 必须是
`Box<[Value]>`（堆上），**不能**内联回 `State`——否则每移动一次 VM 都要在栈上
拷贝 ~100KB，网关示例会直接栈溢出。`tests/system/stack_usage.rs` 把 128KB 预算
钉死，CI 里也跑。

**`VM` 必须保持 `Send`**（`Gc<T>` 实现了 `Send`/`Sync`，字符串用 `Arc<str>` 而不是
`Rc<str>`，迭代器必须 `+ Send`）。网关场景要求脚本 future 能交给 `tokio::spawn`。

### Rust 集成

两条互补的路径：

| 需求 | 机制 | 位置 |
| --- | --- | --- |
| **数据**（struct ↔ 脚本） | serde 桥接：字段映射，字段名按 serde 规则 | `runtime::serde_bridge`（`serde` feature） |
| **行为**（struct 的方法） | 宿主对象：字段读写直接落到宿主数据 | `runtime::host` |

- `Value` 实现 `Serialize`，**不实现** `Deserialize`（反序列化要造堆对象，而
  `Deserialize` 手上没有 VM）。回路走「脚本值 → `serde_json::Value` → `T`」。
- 宿主对象的数据放在 `Arc<Mutex<..>>` 里，因此可 `Clone`、克隆体共享同一份数据，
  脚本改了字段宿主立刻能看到。
- 方法名在**编译期**校验：环境登记了宿主提供的方法名；运行期按**接收者**的方法表
  分派。字节码里方法键非负是内建方法 id（零名字分派），负数是宿主方法。
- 环境在 VM **之前**就存在（编译期要先知道有哪些宿主变量名），而堆在 VM 构造时才
  诞生：需要堆分配的值必须**延迟物化**（`Environment::insert_host` /
  `insert_host_object` → `VM::materialize_deferred`）。

### 错误边界与未实现特性

`Error` 只有 `Compile(CompileError)` 与 `Runtime(RuntimeError)` 两层；编译期错误由 `ErrorKind` 分类，语义层 `ErrKind::Unsupported` 明确拒绝 `?` 表达式和 enum 声明（避免落到 `lowering.rs` 的 `unimplemented!`），VM 未支持 opcode 返回 `RuntimeError::internal`。`try/catch/finally/throw` 在 grammar 里只是保留字，**没有语法、AST、lowering 或 VM 实现**。异常处理方案调研结论（推荐 Exception Region 静态区域表、不搬 biujs 的 `seh_stack`）已存档，用户明确「暂时不开工」；AOT 同样只预留了 `src/bytecode.rs::Module` 注释里的 `eh_regions` 侧表与 pc→native offset 重定位入口。除非用户改口，不要动手实现这两块。

### 测试体系与仓库约定

测试按**组件**划分，每个组件是一个独立的 Cargo 测试 target（`tests/<组件名>/main.rs`），共用的辅助代码放在 `tests/support/mod.rs`（放在子目录里，因此不会被 Cargo 当成独立 target；各组件用 `#[path = "../support/mod.rs"] mod support;` 引入）：

| 组件 | target | 目录 | 职责 |
| --- | --- | --- | --- |
| 冒烟 | `smoke` | `tests/smoke/` | 核心功能面是否还在（秒级，改动后的第一道关卡） |
| 特性 | `feature` | `tests/feature/` | 单个语言特性的语义：`basic_types` / `control_flow` / `functions` / `operators` / `structs` / `type_system` / `native`（内建方法） / `async_support`（await） |
| 系统 | `system` | `tests/system/` | 编译器→Module→VM→宿主全链路：`pipeline` / `embedding` / `error_boundary` / `host_interop`（宿主对象） / `serde_interop`（serde 桥接） / `stack_usage`（栈预算） |
| 正确性 | `correctness` | `tests/correctness/` | 产物不变量与编译确定性：`invariants` / `determinism` / `reference` / `semantics` / `verifier` |
| 回归 | `regression` | `tests/regression/` | 架构契约护栏：`abi` / `regalloc` / `stack` / `bytecode_golden` |
| 性能 | `performance` | `tests/performance/` | 负载下的结果精确性（`workloads`）与步数/超时/内存护栏（`guardrails`） |

另外：`src/unit_tests.rs` 按模块分组测 crate 内可见的纯函数（它用 `#[path]` 挂在 `compiler` 模块下，因为 `mir`/`ast`/`symbol` 是私有子模块，不要为此放宽生产代码可见性）；`vm.rs`/`regalloc.rs` 内的模块内测试覆盖私有状态；`tests/golden/bytecode/` 下 8 份字节码快照防止编译产物非确定性变化。

各组件的断言深度是递进的：冒烟只看「值对不对」，特性深入到类型规则与边界值，正确性/回归直接检查产物结构与架构契约，性能断言负载下的**精确数值**（不是耗时，因此不会有 CI 抖动）。完整说明见 `docs/TESTING.md`。

仓库中的文本文件以 **LF** 行尾存储；Windows 上 git 的自动换行转换会把工作区显示为 CRLF，提交时再转回 LF，因此新写文件用 LF，不要按工作区显示去「统一」行尾（编辑已被转换的现有文件时保持其工作区行尾，可避免整文件 diff 噪声）。golden `.txt` 同为 LF，golden 测试读取时会归一化行尾。CI（`.github/workflows/rust.yml`）有 `cargo build`、分层 `cargo test --test <组件>`、`cargo test --lib`、`cargo test --features serde --all-targets`、`cargo test --no-default-features` 与栈预算检查，没有 fmt/clippy/bench 步骤。用户偏好「修复好一处，提交一次代码」，提交无需 push。
