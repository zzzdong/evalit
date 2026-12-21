# AGENTS.md

本文件是 evalit 仓库的**唯一总入口**：命令、架构、不变量与仓库约定。
专题文档索引见 `docs/README.md`；历史设计 / 审查记录已归档到 `docs/archive/`。

## 命令

在仓库根目录执行；环境变量按所用 shell 设置（下表为 POSIX 写法，CI 为 ubuntu-latest）。

| 命令 | 说明 |
|---|---|
| `cargo build` | 构建库与默认 target，CI 第一步。 |
| `cargo test` | 默认测试：lib 单测 + 全部测试组件。 |
| `cargo test --lib` | 纯函数单测：`src/unit_tests.rs` 及 `parser.rs` / `regalloc.rs` / `vm.rs` 内的模块内测试。 |
| `cargo test --test smoke` | 冒烟组件，秒级，改动后第一道关卡。 |
| `cargo test --test feature` | 特性组件：基础类型 / 控制流 / 函数 / 运算符 / 结构体 / 类型系统 / match / 内建方法 / 异步 / 嵌入。 |
| `cargo test --test system` | 系统组件：编译器 → Module → VM → 宿主全链路，含标准库、宿主对象、serde、网关、栈预算。 |
| `cargo test --test correctness` | 正确性组件：字节码不变量、编译确定性、参考实现对照、验证器。 |
| `cargo test --test regression` | 回归组件：寄存器分配、栈槽、调用约定、`Send`、字节码快照。 |
| `cargo test --test performance` | 性能组件：负载结果精确性与步数 / 超时 / 内存护栏。 |
| `cargo test --test feature control_flow` | 只跑某个特性模块；集成测试都支持按名字过滤。 |
| `cargo test --lib ir_cfg::block_layout_iter_rev_and_positions` | 按完整路径跑单个单测；集成测试同理，如 `cargo test --test smoke smoke_suite`。 |
| `cargo test --all-targets --no-fail-fast` | 本地全量回归，跨所有测试 target。 |
| `cargo test --features serde --all-targets` | serde 全量回归；`serde` 已默认开启，此命令用于显式确认。 |
| `cargo test --no-default-features` | 关闭默认开启的 `serde` feature，验证同步路径仍可用。 |
| `cargo test --test performance -- --ignored` | 额外跑耗时预算用例（受机器速度影响，默认不运行）。 |
| `EVALIT_UPDATE_GOLDEN=1 cargo test --test regression bytecode_golden` | 重新生成 `tests/golden/bytecode/` 下 8 份快照；普通运行前取消该环境变量。 |
| `./tools/run-tests.sh`（或 `tools/run-tests.ps1`） | 按「先快后慢」跑全部组件，任一失败立即停下；`--list` 只列组件。 |
| `cargo fmt` / `cargo fmt -- --check` | 格式化 / 校验格式。 |
| `cargo clippy --all-targets -- -D warnings` | 静态检查（含 examples/benches），CI 步骤之一。 |
| `cargo bench --bench vm_benchmark` | criterion 基准（`harness = false`，criterion 0.8）；按 `compile` / `startup` / `steady` / `gc` / `host` 分组，`-- --test` 只做断言冒烟。 |
| `cargo run --example verify -- <脚本> [--dump]` | 字节码验证 CLI：编译并静态验证，失败时退出码非零。 |

护栏通过显式 [`Limits`] 配置（`VM::with_limits` / `Script::with_limits` 或
`with_step_limit` / `with_timeout` / `with_memory_limit` / `with_gc_stress`）；`VM::new`
不读取任何 `EVALIT_*` 环境变量。资源耗尽返回 `RuntimeError::LimitExceeded { resource, message }`
（`resource` 为 `"step"` / `"timeout"` / `"memory"`）。

| 变量 / 命令 | 作用 |
|---|---|
| `VM::with_gc_stress(true)` / `Limits::with_gc_stress(true)` | 每条指令边界触发 GC，炸 rooting bug；确定性回归在 `tests/system/gc_roots.rs`。 |
| `EVALIT_UPDATE_GOLDEN=1 cargo test --test regression bytecode_golden` | 重新生成字节码 golden 快照。 |
| `EVALIT_ARTIFACT=1 ./tools/run-tests.sh` | 跑全部组件并生成 `artifact.jsonl`。 |
| `python3 tools/compare_artifacts.py docs/test-baseline.jsonl artifact.jsonl` | 逐 test ID 基线比较。 |
| `./tools/gen_doc_numbers.sh` | 从 artifact 更新 README 通过率。 |

## 架构

### 入口与编译产物

`evalit` 是自有脚本语法的可嵌入脚本引擎（toy 解释器；edition 2024，MSRV 1.88——edition 2024 基线 1.85 +
代码库使用的 let-chains 1.88；`Cargo.toml` 的 `rust-version` 固定，CI `msrv` 作业验证；默认开启
`serde` feature，可用 `--no-default-features` 关闭）。`src/lib.rs` 是唯一对外出口：
`Compiler`/`compile`、`Interpreter`/`eval::<T>`、`eval_async`、`Script`、`Module`、
`VM`/`Session`/`Environment`/`Value`/`OwnedValue`/`Object`/`Null`/`HostObject`、
`ToValue`/`FromValue`、`Error`/`RuntimeError`。`Interpreter::eval` 与 `eval::<T>` 内部完成
`Compiler::compile` → `Arc<Module>` → `VM::new(...).run()`；需要复用编译产物、挂护栏、
或把执行放到别的线程时用 `Script`。`Environment` 通过 `insert`/`with_variable`（接受
`Into<OwnedValue>` 的宿主数据，每个 VM 物化独立一份）、`define_function`/`with_function`
注入宿主值与 native 函数，`insert_host`/`insert_host_object` 注入需要堆的宿主值与宿主对象，
`define_async_host` 注册异步宿主函数（HostAwaitable + Resolver），`remove_owned()` 取回注入的 owned 值。
`Environment::new()` 安装全部默认全局函数；`Environment::empty()` 不安装任何内建函数，
`Environment::with_builtins([...])` 只安装白名单里的内建函数（未知名字返回 `SymbolNotFound`），
用于禁用 `print` / `pcall` / `panic` 等未授予能力。
`Interpreter::eval` / `eval_async` 与 `Script::run_blocking` / `run` 返回 `Option<OwnedValue>`。

README 的主示例已更新为 `Script::compile` + `run_blocking`，并导入 `Environment`；
语言语法索引（primitive type / variable / expression / control flow / fn item）仍有效。

### 编译流水线

`src/compiler.rs::compile_inner` 是固定顺序的流水线，改动任一阶段都要意识到下游依赖：
pest `parse_file` → `TypeContext::check_type_def` → `SemanticAnalyzer::analyze_program` →
`TypeChecker::check_program` → `ASTLower::lower_program` 通过 `MirBuilder` **直接构造 MIR**
（唯一 IR）→ `mir::ssa::convert_module_to_ssa`（支配树版本化 / block params phi / 边实参 /
参数 / flags）→ `verify_mir` → `mir::optimize_mir`（copy_prop → const_fold → cfg_simplify →
dce 固定点，每 pass 后 verify）→ `mir::codegen::compile_module` 产出 `bytecode::Module` →
字节码 `verifier::verify`。

**单一 IR 约定**：旧的 `compiler/ir*`、旧 `compiler/codegen.rs`、MIR→legacy 桥接与
`verify_phi_arguments` 已全部移除；不要再引入 HIR/SSA 旧类型或让 bytecode 后端造第二套
Instruction/CFG。`src/compiler/mir/` 组成：`inst.rs`（`MirOperand` 支持 SSA 值 / 内联常量 /
函数引用，静态名字用 `MirConstantId`）、`module.rs`、`builder.rs`（终结符后自动封块）、
`cfg.rs`（MIR 纯分析：前驱 / 可达 / 支配 / 块布局，不是 IR）、`ssa.rs`、`verify.rs`、
`pass/`（含 `copy_prop.rs`）、`codegen.rs`（`MirCodegen` 直接消费 MIR 生成字节码，`RegAlloc`
也直接消费 MIR）。本项目定位为**可嵌入的脚本引擎**，**不做 AOT/Cranelift 后端**；MIR 与
bytecode 仍是唯一编译主线。

`Module.instructions` 里主程序代码在前，各函数代码按 `MirFunctionId` 顺序追加；`symtab`
记录每个函数的起始 pc，`param_counts` 与 `symtab` 对齐记录声明参数个数、`function_names` 记录具名脚本函数、`live_slots` 记录 pc→活跃局部槽（GC 扫描用）（闭包/匿名函数不登记）（MIR 函数 id `i+1` 映射回 bytecode `FunctionId(i)`），`Jump`/`BrIf` 用相对 pc，`debug_instructions` 存 MIR 文本调试信息并用 `func_offset` 重定位后再追加。
这个「先主后函数」布局是 `compile_inner` 与 `Module::Display` 共同约定的，也是字节码 golden
快照的比对基础：`tests/regression/bytecode_golden.rs` 只 dump constants / symtab /
instructions，调试文本不进快照。

MIR 用**块参数表达 phi**（`MirBlock.params` 配 `MirTerminator::Jump/BrIf.args`），
`mir::ssa` + `mir::cfg` 用有序容器并排序 phi 放置点、`handle_jump_args` 的实参与块参数顺序
对齐——`HashSet` 迭代顺序会让同一份源码跨进程生成不同字节码，golden 会假失败。新增 MIR
指令要同步 `mir_inst_defs`/`mir_inst_uses`（及 `_mut` helpers）、`Display`、`codegen` match
与对应 bytecode `Opcode`。

**SSA 的两个坑**（不要改回去）：
- `MirBuilder` 在终结符后自动封块（丢弃后续死指令）；`mir::ssa` 先 `compact_reachable`
  删不可达块，再在 MIR 上插入 phi / 重命名，避免给同一条边追加重复实参。
- phi 放置点必须满足「变量在块入口是活的」（pruned SSA，按 live-in 剪枝）；
  `handle_jump_args` 找不到前驱版本时要明确报错，不能静默丢实参。

### 寄存器分配与调用约定（32 寄存器 + 寄存器传参）

本项目是嵌入式字节码引擎，**不做 AOT/Cranelift**；保留寄存器分配与 reg+stack 混合模式是
为了解释执行性能（不退回纯栈帧），不是为 AOT 预留抽象。

`src/compiler/regalloc.rs` 直接消费 `MirFunction` + `mir::cfg::MirBlockLayout` 计算 liveness。
契约（文件头有完整不变量）：每个变量在生成期间有稳定栈槽，不同变量按 live interval 复用槽位
（`slot_ranges` = 活跃区间 + def 点 + 目标块参数在前驱终结符处的边复制约束；`begin_instruction`
同步 MIR 索引）；死 def/未知临时共享最后一个 scratch 槽。槽位仍是跨块权威值；寄存器只是块内
加速副本。块入口 `begin_block()` 清空 `reg_set`，块出口 `spill_all_bound()` 只把**仍活跃**的
绑定值落栈（死亡绑定不再 spill，避免覆盖已复用槽位），phi 由 `store_jump_args` 每条边写槽并
`invalidate` 旧副本——单趟按布局顺序的 codegen 无法知道真正走的是哪条前驱，编译期 `reg_set`
在块入口不可信。`alloc` 返回**按序**的
`Vec<Action>`（先 Spill 被驱逐者、再 Restore 目标），`codegen.emit_actions` 必须全部发射；
同一条 IR 指令内已生成的操作数寄存器进入 `locked`，驱逐与固定寄存器分配都不得抢占。
活跃区间用逐块后向存活扫描构造精确 `ranges`，按 `ranges` 判重叠。**块参数在块入口定义：
块参数可以从 `live_out` 流向 successor，但计算 `live_in` 时要从 `cur` 移除**——不要把块参数
从本块的 `live_out` 删掉（否则块参数活跃区间与块内临时值会重叠、栈槽复用会破坏循环变量；
回归见 `repeat`/`match` 测试与 `copy_prop`）。

**寄存器文件与 ABI（32 个通用寄存器）**：

- `Register::general()` = R0..R31（32 个）；`Register::allocatable()` = R0 + R9..R31（24 个），
  `MirCodegen` 只用分配池；`Rsp`/`Rbp` 是栈寻址伪寄存器。
- `R0` = `RETURN_REGISTER`，同时是 `CallEx`/`CallNative`/`CallMethod` 的 callable/receiver
  寄存器：调用前把 callable/receiver 装入 R0，被调函数把返回值写回 R0。`Return` 无值写
  `Primitive::Null`，顶层 `Ret` 从 R0 取结果、`Halt` 返回 null。
- **实参寄存器 R1..R8**（`ARG_REGISTERS`，`ARG_REGISTER_COUNT = 8`），**不参与寄存器分配**，
  因此调用点装载实参/被调函数 `LoadArg` 搬运实参时不会覆盖尚未读取的其他实参。
  `arg[i]`（i<8）在 `ARG_REGISTERS[i]`；超过 8 个的实参由调用方**逆序 Push** 到数据栈
  （arg[8] 位于 `rsp-1`，arg[i] 位于 `rsp-1-(i-8)`），被调函数 `LoadArg`/`State::call_arg`
  走溢出栈路径；调用方只对溢出个数发 `SubC rsp -= overflow`。
- **四类调用序列**（`gen_call`/`gen_call_ex`/`gen_call_native`/`gen_method_call`）共用：
  1. `emit_call_args`：装载溢出实参（逆序 Push）与 R1..R8 实参（Mov；`unlock_operand_register`
     只解除 `locked`、保留寄存器绑定，避免同一值作为多个实参/callable 时重复读取旧栈槽）；
  2. `load_callable_into_r0`（间接/native/method）：若 callable 已在 R0 只处理绑定；否则先
     `spill_return_register()` 腾出 R0 再搬到 R0；
  3. `spill_live_registers_for_call()`：把**调用后仍活跃**的寄存器绑定写回固定栈槽并清空
     `reg_set`；死亡绑定直接丢弃。`Call*` 破坏全部通用寄存器，因此不再 Push/Pop 备份；
  4. 发 `Call*`（`Call` 操作数 = 函数 id；`CallEx`/`CallNative` 操作数 = argc；
     `CallMethod` 操作数 = method_key, argc）；溢出实参才 `SubC`；
  5. `gen_operand_def(result)` + `Mov result, R0`（result 直接在 R0 时省略）。
- 调用点不再用 `Push/Pop` 备份寄存器、也不再为前 8 个实参发 `SubC`；`Push/Pop` 仍用于
  闭包捕获、枚举字段、溢出实参等栈传递。
- `CallEx`/`CallNative`/`CallMethod` 的字节码操作数分别改为 `[argc]`、`[argc]`、
  `[method_key, argc]`；callable/receiver 固定走 R0。`CallEx` 既支持脚本函数值（开帧，
  校验 `param_count`），也支持原生函数值（直接调用并读 R1..R8/溢出栈实参）。
- 脚本函数对象携带 `param_count`（`Module.param_counts`）；`CallEx` 与 `call_value` 缺参/
  多参统一返回 `InvalidArgumentCount`。内建高阶方法经 `VM::callback_args` 按脚本回调声明
  参数个数截断多余实参（`|x|` 不接收索引、`|x,i|` 接收），缺参仍报错；`pcall`/宿主显式
  调用不走适配。回调的调用/恢复由 `resume_continuation` 驱动（见异步章节「调用帧/续体」），
  没有 `call_callback`。
- 宿主重入：`VM::call_value` → `invoke_script_sync` 保存调用方寄存器/栈/PC，把旧寄存器压栈
  作为 GC 根，再按同一 ABI 装载溢出实参、写入 R1..R8 后开帧；`open_cont_callback` 打开脚本
  回调帧前同样装载寄存器/溢出实参。
- **验证器**：函数入口按 `Module.param_counts` 预置 R1..R8 中前 `min(param_count, 8)` 个为已写；
  `Call` 期望的实参寄存器个数取目标函数 `param_counts`，`CallEx`/`CallNative` 取 `operands[0]`
  的 argc，`CallMethod` 取 `operands[1]` 的 argc；callable/receiver 读 R0；`Call*` 之后仍只
  重新定义 R0。`LoadArg` 不再有专用字节码，codegen 生成 `Mov dst, R1+i`（溢出实参走栈槽）。

**MIR 优化 pass**：`copy_prop` 传播纯 `Move { dst, src }`（仅当 `dst` 不是函数/块参数；链式解析
需先收集全部原始映射再统一解析，不能按块文本顺序边收集边解析），改写指令/终结符全部使用点
并删除被传播的 Move；`const_fold`/`cfg_simplify`/`dce` 保持既有顺序。新增 MIR 指令/操作数
位置要同步 `mir_inst_uses`/`mir_inst_operands_mut` 等 helper。

异常处理（`try/catch/finally`）仍暂缓；若将来引入，handler 入口复用「清空 reg_set + 从栈槽
Restore」。

### 运行时：单栈 + 显式帧

`src/runtime/vm.rs::State` 只有一个数据栈：`data_stack: Box<[Value]>`（值、局部槽、溢出实参、
闭包捕获/枚举字段的 Push 临时值、宿主重入时的寄存器快照都在其中；`Value` 是 `Clone` 枚举
（不是 `Copy`），数据栈**放堆上**，否则 VM 移动一次要在栈上拷 ~100KB）
+ `registers: [Value; 32]` + `frames: Vec<Frame>` + `rsp/rbp/pc`。独立的 `ctrl_stack` 与
`PushC/PopC/MovC` 指令已删除，控制信息收进 `Frame { return_pc, base }`。

`open_frame(callee_pc)` 保存返回地址、令 `rbp = rsp`（局部槽基址；溢出实参之上）并跳到被调函数；
`close_frame()` 一次回退 `rsp`/`rbp`/`pc`，返回 `false` 表示已是最外层。不变量：`rbp` 只在
开帧写，退帧时由帧派生。`Operand::Stack(offset)` 是 `[rbp+offset]`：局部槽在正偏移（函数入口
`AddC rsp += stack_size`）；前 8 个实参在 R1..R8，仅第 9 个及之后的溢出实参在负偏移
`[rbp-1-(i-8)]`，由被调函数 `LoadArg`（codegen 生成栈槽 Mov）或 `State::call_arg` 读取。
`AddC/SubC` 只操作 rsp 且已做越界检查。调用方 cleanup：仅溢出实参发 `SubC rsp -= overflow`；
无 Push/Pop 备份（调用前由 `spill_live_after_and_clear` 把活跃值落回固定栈槽），最后
`Mov result, R0`。

`VM::run` 循环开头包含 **GC 安全点** 与 **三档护栏** 检查（step/timeout/memory，间隔
`GUARD_CHECK_INTERVAL=1024`）。主循环把 `guard_steps`/`next_guard_check` 放在局部变量里
（每条指令只做寄存器自增/比较），在检查点、可能进入宿主/native 代码的 `CallNative`/
`CallMethod`/`CallEx` 执行前后、以及所有返回路径同步回 `self`；`run_sync_until_depth` 仍用
`tick_guard()` 读写 `self` 上的同一份全局计数，重入不会重置步数/超时预算。内存护栏统计从 VM 根
可达对象的真实字节（`Slot` + `Object::payload_bytes()`：容器容量、键、字符串、`Enumerator`
快照、闭包捕获等），而不是只数对象个数。`Value::Object(Gc<Object>)` 直接持有 GC 句柄。

**GC 契约（必须遵守，详见 `docs/GC-DESIGN.md`）**：
- `Gc` 无 `Drop`、无引用计数，释放完全由 `Heap::collect` 控制
- `Gc` **不得活过**所属 `Heap`/`VM`，随 VM 析构整片释放
- 分配显式接收 `&mut Heap`（`vm.heap.alloc()` 或 `vm.new_xxx()`）
- 只有分配需要接触堆，`Gc::borrow` 直接解引用
- `Trace` 精确根协议：`VMRoots` 枚举 `data_stack[0..rsp]` / `registers` / 全局对象 /
  函数缓存 / env 物化值 / `Root` 守卫 / `continuations` 续体值；VM 只有单一 `State` + 一个
  续体栈（`Continuation::Pcall`/`Array`），没有任务表（`HostAwaitable` 不是 GC 对象，不参与 Trace）
- 迭代器快照（`for x in arr { arr.clear(); ... }`）由 `Enumerator` 自身 Trace；数组高阶
  回调的快照元素、谓词、累加器与中间结果保存在 `VM.continuations` 续体里，由 `VMRoots`/
  `heap_live_bytes` 作为 GC 根追踪直到操作完成（`Frame.callback` 标记回调帧）
- 根扫描精确到**活跃槽**：每个 `Frame` 记录入口 `AddC rsp += n` 的 `stack_size`（主程序用
  `State.main_stack_size`），`Module.live_slots[pc]`（来自 `slot_ranges`：活跃区间 + def 点 +
  边复制约束，且块出口 spill 的 pc 也映射到终结符索引）标出该帧 pc 处需要保活的局部槽；GC
  只扫描各帧局部窗口内的活跃槽 + 窗口之外的实参/寄存器备份/临时 push 区域 + `registers` +
  帧闭包 + 全局/函数缓存/env/根守卫。顶层 `Ret`/`Halt` 完成后清空 `registers`/`rsp`/`frames`，
  避免返回值/旧局部继续当根。死亡局部槽不再长期保活大对象（`tests/system/gc_observability.rs`）
- **可观测与配置**：`VM::gc_collect()` 显式回收、`VM::gc_stats() -> GcStats`（live_objects /
  live_bytes / slot_bytes / 阈值 / collections / allocations / roots）、`VM::with_gc_threshold` /
  `Limits::with_gc_threshold` / `Script::with_gc_threshold` 配置触发阈值；根守卫可命名
  （`VM::root_named` / `Root::name` / `VM::root_names`）
- `HostObject` 的字段 getter/setter 与方法实参/返回值都是 `OwnedValue`，宿主数据里不出现
  属于 VM 的 `Gc`；VM 在 `PropGet` / `PropSet` / 宿主方法边界做快照与物化

### 性能实现要点（保持语义的优化）

- **指令选择/字节码体积**：MIR 定义位置统一走 `alloc_def`（不先 Restore 旧值）；`emit_mov` 跳过
  `dst == src` 自拷贝；`copy_prop` 删除纯 Move 并做跨块链式解析（见上）。
- **常量/函数/实参**：`bytecode::Constant::String` 直接持有 `Arc<str>`（`load_const`/属性名克隆
  句柄不分配）；VM 构造时按 `FunctionId` 建平铺入口/参数表（超过 64K 函数回退 `BTreeMap`）；
  `Call`/`CallEx`/`CallMethod`/`CallNative` 的 loader 避免每次调用分配小 `Vec`（`CallArgs`
  栈上缓冲 ≤4 个实参）。
- **调用约定**：32 寄存器 + R1..R8 传参 + 溢出栈；调用点只把调用后仍活跃的绑定落槽，不再
  Push/Pop 备份（见寄存器分配章节）。
- **护栏**：主循环局部计数（见运行时章节）；`tick_guard` 快路径 `#[inline]`，慢路径
  `#[cold]`/`#[inline(never)]`。
- **基准**：`cargo bench --bench vm_benchmark` 分组 compile/startup/steady/gc/host；手工对比
  Lua 的临时 harness 不入库（WSL 环境噪声大，跨实现比较应交替运行取中位数）。不追求
  LuaJIT/Cranelift 级性能；CPU 密集脚本的进一步优化方向是减少字节码/值搬运与表/GC 成本，
  而不是引入 AOT。

### 零名字分派与验证器

**方法调用**：方法名在**语义分析**阶段解析成 `runtime::vm::builtin::BuiltinMethod` id，
解析不到是编译错误（`ErrKind::UnknownMethod`）。MIR 指令是 `MirInstKind::CallMethod`
（方法名不进 IR / 常量池），字节码 `call_method` 的操作数携带**方法 id**，VM 按 id 取静态
`NativeSpec` 直接调用——运行期没有任何名字匹配。新增内建方法要同时改
`builtin.rs` 的 `BuiltinMethod` 枚举、`BUILTIN_METHODS` 静态表与对应 spec 实现。

**原生函数**：`NativeFunctionObject` 分两种——`Builtin(&'static NativeSpec)`（内建，零名字
分派）与 `Host { callable }`（宿主注册的闭包）。闭包带捕获状态，无法表示成
`&'static NativeSpec`，因此宿主函数保留一条 trait 分派路径；`Callable`/`Function` 的
`&mut self` 已改为 `&self`，以便用 `Rc` 共享。

**MIR / 字节码验证器**：`mir::verify_mir` 在 MIR 层检查支配性、终结符使用、phi / 调用参数、
函数 / 常量引用、Effects（含**下界**：分配必须 `may_gc`、调用必须 `may_throw+may_gc`、`Await`
必须完整 `SUSPEND` 等，见 `required_effects`）、flags、`LoadArg` 只能在入口块且 index 合法、
入口块无前驱/无块参数、边实参满足顺序写槽安全（`j >= i` 防并行复制覆盖）；`src/compiler/verifier.rs`
的 `verify(&Module)` 从**主程序与所有函数入口**做数据流遍历：栈高一致、寄存器活跃按入边取交、
跳转不跨函数、函数体内部坏指令同样被拦截、`Call*` 视为破坏全部通用寄存器（只重新定义 R0）。
两者都在 `compile_inner` 里接上了，CLI 是 `examples/verify.rs`；公共入口 `Module::verify()`、
`Script::from_module`、`VM::try_new` 都会先验证。`mir::ssa` 会在不可达块裁剪、phi/pruned SSA、
边实参缺失时明确报错。**改动 codegen / SSA 时要保证验证器不报新的错**。

### 异步模型（HostAwaitable + Resolver，无 feature 分叉）

**没有 `async` cargo feature**，也没有语言层 Promise、脚本 `spawn`、`TaskTable` 或内部任务调度器；
一个 VM 同一时刻只有一个活动 `State`（需要并行脚本时由 host 创建多个 VM/Session）。

- **脚本 `await` 只接受 host 提供的 opaque `HostAwaitable`**（`Value::HostAwaitable`，内部是
  `Arc<Mutex<..>>` 状态机；不是 GC 对象、不参与 Trace）。`await` 普通值 / 已消费 awaitable /
  被取消 awaitable 分别返回 `InvalidAwaitable` / `AwaitableConsumed` / `AwaitableCancelled`。
- **host 异步函数**用 `Environment::define_async_host` / `with_async_host` 注册：闭包在 VM
  线程上收到 `&mut HostContext` 与 owned 实参（`HostArg`：标量 / `String` / `Vec` / map /
  `OwnedValue`；不接收裸 `Value`，避免把 `Gc` 带进 host future）。闭包通过
  `HostContext::create_awaitable()` 拿到 `(HostAwaitable, Resolver)`，把 awaitable 返回给脚本，
  把 `Resolver` 带到自己的 executor / 线程；完成后 `resolve(OwnedValue)` /
  `reject(RuntimeError)` / `cancel()`，未解析即 drop 等价于取消（会唤醒等待者）。
  `Resolver` 非 `Clone`（one-shot）；状态与 waker 在同一把锁下检查 / 登记 / 转换，wake 在锁外。
  `HostAwaitable` 不持有 VM 指针，VM 销毁后 Resolver 仍可安全写终态；host future 只处理 owned
  数据，**不再需要 `vm.root`**。
- **执行入口**：
  - `VM::poll_run(&mut self, cx, PollBudget)` —— 宿主调度入口；每次最多执行 `budget.steps`
    条脚本指令，预算耗尽 `cx.waker().wake_by_ref()` 后返回 `Pending`；等待未完成 awaitable 时
    登记 `cx.waker()` 并返回 `Pending`（不 self-wake）；完成后返回 `Ready(Ok(Option<OwnedValue>))`，
    之后再次 poll 报错。
  - `VM::run_async()` / `Script::run()` / `Interpreter::eval_async` —— `poll_run` 的 `Future`
    包装，返回 `Option<OwnedValue>`。
  - `VM::run_blocking()` / `Script::run_blocking()` —— 同步循环，不 poll host future；遇到
    pending awaitable 返回 `CannotSuspend` 错误（已 resolve 的 awaitable 正常物化）。
  - `VM::run()` / `VM::call_value()` —— 低层同步接口，返回裸 `Value`（调用方必须保持 VM 存活）。
- **调用帧/续体（P1-E）**：`pcall` 与数组 `map/filter/find/find_index/for_each/every/some/reduce`
  不再经 `call_value` 的 Rust 递归回调脚本；它们由 VM 续体栈 `VM.continuations`
  （`Continuation::Pcall` / `Continuation::Array`）驱动：调用点保存 `CallerState{pc,rsp,rbp,depth}`，
  压入续体后通过 `State::open_callback_frame` 打开 `Frame{callback:true}`；回调 `Ret` 后
  `resume_continuation` 继续下一个回调或写回结果到 R0 并跳到调用指令下一条。错误由
  `handle_error` 从内到外展开续体：`Pcall` 捕获成 `[false, message]`，数组高阶方法丢弃续体继续
  冒泡；`Session`/`VM` 的 `call_value` 仍保留 `invoke_script_sync -> run_sync_until_depth`
  用于宿主同步重入（`cont_base` 隔离本层续体，错误不会误触发外层 pcall），`MAX_NATIVE_CALL_DEPTH`
  只约束这种宿主重入与宿主 `call_value(pcall)` 回退。旧的回调 `call_callback`/数组 builtin 同步
  实现/`call_pcall` 已删除，`NativeSpec` 表项只是方法名/arity 占位。续体里的快照元素、谓词、
  累加器与中间结果都是 GC 根（`VMRoots`/`heap_live_bytes` 追踪）。
- **回调内的 `await`**：脚本回调现在运行在 VM 帧上，但仍不能挂起整个内建调用；回调里 await
  已就绪 awaitable 可以完成（物化后继续），await pending awaitable 返回 `CannotSuspend`
  （消息指明 native callback），`poll_run` 路径同样转成该错误（由外层 `pcall` 捕获或向上抛）。
- **护栏与栈**：主循环与 `run_sync_until_depth` 共享 `guard_steps`/阈值，回调内部指令同样计入
  step/timeout/memory；递归深度由数据栈/帧上限（`STACK_MAX`）保护，不再依赖 Rust 栈深度。
- **错误**：`InvalidAwaitable { got }`、`AwaitableConsumed`、`AwaitableCancelled`、
  `CannotSuspend { message }`；host `reject` 原样携带 owned `RuntimeError`（不含 `Gc`）。
- **宿主驱动会话 `Session`**：拥有一个 VM + `Arc<Module>`；`Session::new(module, env)` 会先验证，
  `Session::from_script(script)` 接管 `Script` 的模块/环境/护栏。`Session::poll(cx, PollBudget)` /
  `run().await` / `run_blocking()` 驱动主脚本（跨多次 poll 保持状态）；`call_function(name, args)`
  按 `Module.function_names` 调用脚本具名函数（实参/返回值都是 `OwnedValue`，参数个数严格检查），
  `get_global` / `set_global` 读写宿主全局（`Environment` 变量，脚本 `load_env` 可见；函数型全局
  不能快照，返回错误）。**单活动约束**：`poll` 返回 `Pending` 期间（`is_pending()`）拒绝
  `call_function`（`InvalidOperation`），必须驱动到 `Ready`；`Session` 无任务表/调度器，host
  async 函数的 `Resolver` 由 tokio 任务或手动线程驱动（适配参考见 `tests/system/host_driven.rs`）。
- **栈占用是硬约束**：tokio 工作线程默认 2MB 栈。`State.data_stack` 必须是 `Box<[Value]>`（堆上），
  **不能**内联回 `State`——否则移动一次 VM 就要在栈上拷 ~100KB。`tests/system/stack_usage.rs`
  把 128KB 预算钉死；回调递归走续体循环，深递归由 `STACK_MAX` 数据栈/帧上限返回
  `StackOverflow`，不再依赖 Rust 栈深度；`MAX_NATIVE_CALL_DEPTH = 128` 只限制宿主
  `call_value` 重入（含宿主 `call_value(pcall)` 回退），`tests/system/call_frames.rs` 覆盖小栈深回调。
- **`VM` 必须保持 `Send`**（`Gc<T>` 实现 `Send` 但**不**实现 `Sync`；字符串用 `Arc<str>`；
  迭代器必须 `+ Send`；`HostAwaitable`/`Resolver` 是 `Arc<Mutex<..>>`，`Resolver` 可跨线程移动）。
  网关场景要求脚本 future 能交给 `tokio::spawn`。

### Rust 集成与标准库

两条互补的 Rust 集成路径：

| 需求 | 机制 | 位置 |
|---|---|---|
| **数据**（struct ↔ 脚本） | serde 桥接：字段映射，字段名按 serde 规则；默认开启 | `runtime::serde_bridge` |
| **行为**（struct 的方法） | 宿主对象：字段读写直接落到宿主数据 | `runtime::host` |

- `Value` 与 `OwnedValue` 实现 `Serialize`，**不实现** `Deserialize`（反序列化要造堆对象，
  而 `Deserialize` 手上没有 VM）。`from_value` 是脚本值 → Rust 结构体的**直通**反序列化，
  不经过 `serde_json::Value` 中转；只有确实是 JSON 边界时才走 `json_to_value` /
  `value_to_json`（`Value`）或 `OwnedValue::to_json`（宿主侧 owned 结果）。`to_value` /
  `from_value` 是低层 VM 绑定接口，宿主优先用 `insert_serde` / `run_blocking_serde`。
- 宿主对象的数据放在 `Arc<Mutex<..>>` 里，因此可 `Clone`、克隆体共享同一份数据，
  脚本改了字段宿主立刻能看到。字段 getter/setter 与方法实参 / 返回值都走 `OwnedValue`
  （VM 在调用边界做快照 / 物化，宿主数据里不会出现属于某个 VM 的 `Gc`）；宿主读回修改用
  `HostObject::with_data`。
- 方法名在**编译期**校验：环境登记了宿主提供的方法名；运行期按**接收者**的方法表分派。
  字节码里方法键非负是内建方法 id（零名字分派），负数是宿主方法。
- 环境在 VM **之前**就存在（编译期要先知道有哪些宿主变量名），而堆在 VM 构造时才诞生：
  owned 数据与延迟值（`insert_host` / `insert_host_object` / `insert_serde`）都在 VM 首次
  执行前由 `VM::ensure_prepared` 物化。
- **跨 VM 边界的返回值**：`Value` / `Gc` 只在 VM 内部有效。安全入口
  （`Interpreter::eval`、`Script::run_blocking`/`run`）在 VM 销毁前把结果快照成
  `OwnedValue`（深拷贝、无 `Gc`）；需要 Rust 类型时用 `run_blocking_as::<T>` /
  `run_blocking_serde::<T>` 在 VM 存活期间完成转换。低层 `VM::run` / `VM::call_value`
  仍返回裸 `Value`，调用方必须保证 VM 存活（例如拿到脚本返回的闭包后立即回调）。
  宿主注入 `Environment` 只接受 `OwnedValue`（`Value` 不再是 `Into<OwnedValue>`，
  避免把别的 VM 的 `Gc` 带进来）；`RuntimeError::Thrown` 携带 `OwnedValue`。

**脚本标准库**：`Environment::new()` 安装全局函数（数值 / 字符串 / 类型 / JSON 等）与内建
方法（见 `src/runtime/vm/stdlib.rs` 与 `src/runtime/vm/builtin.rs`）。`json_parse(text)` /
`json_stringify(value)` 无需任何 feature；JSON 对象解析为脚本对象（点号访问字段），数组
解析为脚本数组。`serde_json` 是必需依赖。

### 错误边界与未实现特性

`Error` 只有 `Compile(CompileError)` 与 `Runtime(RuntimeError)` 两层；`Error` 实现
`Display + std::error::Error`，运行期错误的 `source()` 返回内部 `RuntimeError`（编译错误因
`CompileError<'i>` 借用源码、非 `'static`，`source()` 返回 `None`）。编译期错误由 `ErrorKind`
分类，语义层 `ErrKind::Unsupported` 明确拒绝 `?` 表达式（语法可解析，但 lowering / MIR /
字节码 / VM 均未实现，避免落到 `unimplemented!`），VM 未支持 opcode 返回
`RuntimeError::internal`。enum 声明已实现：单元 / 元组 / 具名字段变体、`match` 穷尽性、
`MakeEnum` / `TypeTag` / `EnumField` opcode 与 `EnumObject`，测试见
`tests/feature/match_and_enums.rs`。`try/catch/finally/throw`
在 grammar 里只是保留字，**没有语法、AST、lowering 或 VM 实现**。异常处理方案调研结论
（推荐 Exception Region 静态区域表、不搬 biujs 的 `seh_stack`）已存档，用户明确「暂时不开工」。
**AOT/Cranelift 已按用户裁决放弃**：本项目只做可嵌入的字节码 VM 引擎，不保留 `mir/aot.rs`、
Cranelift 占位或为 AOT 预留的抽象；除非用户改口，不要重新引入 AOT 后端或相关占位。

`CompileError` 对外暴露 `kind()`（`CompileErrorKind`：parse / type / semantic / verify / limit）、
`line()`、`col()`、`span_text()`、`detail()`；`Script::run_blocking` / `Script::run` 原样透传
`RuntimeError`（不包成 `Internal`，所以具体错误变体只能通过 `inner()`/`into_inner()` 取得）。

**诊断与源码位置**：AST lowering 把节点 `Span` 写进 `MirInst.span`（进入节点设置、子节点返回后
恢复父区间，保证父操作不被最后子表达式覆盖）；codegen 记录 `span_map`（指令起点 pc → 源码
区间），`compile_inner` 用 `Module::with_source` 附加源码与行表。`Module::location(pc)` 按
`function_at_pc(pc)`（`symtab` 入口最近前驱，主程序为 `None`）限定函数范围后查最近 span，
返回 `SourceLocation { pc, function, line, col, span }`；函数入口 prologue 继承首条指令的 span。
运行期错误在 VM 循环最内层包装为 `RuntimeError::Located { error, trace }`（已包装则不再重复）：
`trace` 是 `RuntimeTrace { location, frames }`，`frames` 最内层在前，调用点取 `Frame.return_pc - 1`。
`RuntimeError::trace()/inner()/into_inner()` 用于取位置/原始错误；`Display` 打印原始消息、
`at 函数 at line/col (pc)` 与多帧 `stack:`。`pcall`/`error_value` 对脚本暴露的错误值会剥掉
位置包装（`Thrown` 仍物化为脚本值，其余转消息字符串），保持脚本语义不变。
`Module::verify()` 校验字节码（主程序 + 所有函数体、寄存器数据流取交、调用破坏通用寄存器、
栈高度）；宿主自行构造 `Module` 时用 `Script::from_module` / `VM::try_new`（二者都会先校验），
低层 `VM::new` 不重复校验。

**语言语义约定（P1-G）**：
- 复合赋值 `op=` 在 AST 中保留为 `AssignExpression { object, op: Some(op), value }`（parser 不再
  展开成 `Assign + Binary` 的两次求值）；semantic 允许标识符/属性/索引三种 lvalue，lowering
  对目标对象/索引只求值一次、读旧值→求右值→写回，结果值为新值；普通 `=` 仍只允许标识符
  （属性/索引 `=` 在 parser 降为 `PropertySet`/`IndexSet`）。golden 脚本不含复合赋值。
- 数组切片在 VM `MakeSlice` 中分配**新数组**（`VM::make_slice_value`；`Object::make_slice`/
  `Value::make_slice` 已移除），字符串切片保持子串；越界 `IndexOutOfBounds`，`start > end`
  为 `InvalidOperation(MakeSlice)`。
- 整数算术全部 checked（`+ - * / %`、一元 `-`、`abs`），溢出/除零/取余零/`i64::MIN / -1` 返回
  `RuntimeError::Overflow`；浮点遵循 IEEE 754（inf/NaN 允许，NaN 大小比较报 `InvalidOperation`）；
  `Char` 大小比较按 Unicode 标量值（`compare_values` 与 `equal_values` 策略一致）。静态类型
  仍严格（`int`/`float` 不隐式互转；`type_system.rs` 固定该策略），`Any` 动态值走运行期规则。
- TypeChecker 补盲区：`check_closure` 检查参数/闭包体（保存/恢复返回类型上下文）；`check_index_get`/
  `check_index_set`/`check_call_method` 检查全部子表达式（元素/返回类型仍为 `Any`，接收者错误
  维持运行期 `MissingMethod`）；`check_for_statement` 给循环变量建独立作用域；复合赋值复用
  `check_binary_types` 推导结果类型并检查可写回。`for` 循环变量在 semantic/lowering/typechecker
  三层都不泄漏。
- 闭包捕获语义明确为**按值捕获**（创建时快照，堆对象/容器共享 Gc 身份）；见 README 语义约定。

**编译期静态资源上限**（`src/compiler/limits.rs`，超出返回 `ErrorKind::Limit`）：源码 ≤ 1MB、
词法括号嵌套深度（`(` `[` `{`，跳过字符串/字符/注释）≤ 128、解析后 AST 深度 ≤ 256。
解析前的检查用于防止 pest 在 debug 构建下的大栈帧绕过其原生栈守卫把 2MB 线程打爆；
AST 深度检查拦截 `a + b + ...`、`else if` 链、`f()()()` 等不增加括号深度的长链。

## 测试体系

按**组件**划分，每个组件是独立 Cargo 测试 target（`tests/<组件名>/main.rs`），共用辅助代码
在 `tests/support/mod.rs`（放子目录因此不会被 Cargo 当独立 target；各组件用
`#[path = "../support/mod.rs"] mod support;` 引入）。详见 `docs/TESTING.md`。

| 组件 | target | 目录 | 职责 |
|---|---|---|---|
| 冒烟 | `smoke` | `tests/smoke/` | 核心功能面是否还在，秒级 |
| 特性 | `feature` | `tests/feature/` | 单语言特性语义：基础类型 / 控制流 / 函数 / 运算符 / 结构体 / 类型系统 / match / 内建方法 / 异步 / 嵌入 / 一致性（`consistency`） |
| 系统 | `system` | `tests/system/` | 全链路：`pipeline` / `embedding` / `error_boundary` / `stdlib` / `host_interop` / `serde_interop` / `gateway_flow` / `gc_roots` / `gc_observability` / `host_driven` / `call_frames` / `sandbox` / `owned_value` / `stack_usage` |
| 正确性 | `correctness` | `tests/correctness/` | 产物不变量、确定性、参考对照、语义、`verifier`、`robustness`（确定性 fuzz-lite） |
| 回归 | `regression` | `tests/regression/` | `abi` / `regalloc` / `stack` / `send` / `bytecode_golden` |
| 性能 | `performance` | `tests/performance/` | 负载精确性与步数 / 超时 / 内存护栏 |

`src/unit_tests.rs` 按模块分组测 crate 内可见的纯函数（用 `#[path]` 挂在 `compiler` 模块下，
因为 `mir`/`ast`/`symbol` 是私有子模块，不要为此放宽生产代码可见性）；`vm.rs`/`regalloc.rs`
内的模块内测试覆盖私有状态；`tests/golden/bytecode/` 下 8 份快照防止编译产物非确定性变化。

断言深度递进：冒烟只看「值对不对」，特性深入类型规则与边界值，正确性/回归直接检查产物
结构与架构契约，性能断言**精确数值**（不是耗时，因此无 CI 抖动）。

## 仓库约定

- 文档事实只在 `AGENTS.md` 维护一份；专题见 `docs/README.md`，历史见 `docs/archive/`。
- 契约变更（GC / 寄存器 / 验证器 / 测试组件）需同步更新 `AGENTS.md` 与对应专题文档。
- 文本文件以 **LF** 行尾存储；Windows 上 git 自动换行转换会让工作区显示为 CRLF，提交时再
  转回 LF，因此新写文件用 LF（编辑已被转换的现有文件时保持工作区行尾，避免整文件 diff 噪声）。
  golden `.txt` 同为 LF，测试读取时会归一化行尾。
- CI（`.github/workflows/rust.yml`）有 `cargo build`、`cargo fmt -- --check`、
  `cargo clippy --all-targets -- -D warnings`、分层 `cargo test --test <组件>`、`cargo test --lib`、
  `cargo test --features serde --all-targets`、`cargo test --no-default-features`、
  `tests/system/gc_roots.rs` 的 debug + release GC stress、基线比较、golden 与栈预算检查；
  `msrv` 作业在 Rust 1.88 上跑 build/lib/smoke；`nightly-advisory` 作业以 `continue-on-error`
  跑 Miri（`cargo miri test --lib`）与 ASan GC stress（advisory，非合并门槛）；fuzz 目标见
  `fuzz/fuzz_targets/compile_and_run.rs`（cargo-fuzz，需 nightly），无外部依赖的确定性 fuzz-lite
  回归是 `tests/correctness/robustness.rs`；没有 bench 步骤（benchmark 手动运行，见
  `docs/TESTING.md` 的 5 组基准）。
- `Cargo.lock` 已纳入版本控制，依赖变更需一并提交。
- 用户偏好「修复好一处，提交一次代码」；提交无需 push。
