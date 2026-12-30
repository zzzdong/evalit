# evalit 全项目审查报告（2026-12-29）

> 审查基线：`18c1e7b`（审查开始前的 HEAD）。审查期间落地的修复提交：`df50bb7`（首轮崩溃/验证器/
> 并行复制）、`0eaba98`（本报告）、`cf612b8`（H4–H6/H8）、`b980d84`（H2）、`28ace8b` + `fc8cc3d`
> （H3 闭包调用与环境函数路径）、`8186fd3`（H1/H10）、`502aebd`（H9）、`bde09fa`（H7）。
> 文档目的：给下一阶段重构提供一份**完整、可执行**的问题清单与改造路线图；本报告区分
> 「本次已修复」与「尚未修复 / 需要重构」两类，未修复项包含精确位置、影响和验收建议。
> §3 的高优先级 H1–H10 已在后续提交中全部处理（状态见 §2.1），剩余中/低优先级事项保留在
> §4–§6 作为下一阶段重构输入。

---

## 0. 摘要

evalit 目前是一个约 4.7 万行的可嵌入字节码脚本引擎（edition 2024）。整体骨架已经成形：
pest 语法 → 语义/类型检查 → AST 直接 lower 到 MIR → SSA + 若干 MIR pass → 寄存器分配 +
bytecode codegen → 字节码验证器 → 单数据栈 VM + 精确分块 GC；宿主侧有 `Script`、
`Session`、`Environment`、`OwnedValue`、`serde` 桥接与异步 `HostAwaitable/Resolver`。

总体评价：

- **强项**：单一 MIR 主线、显式寄存器/栈 ABI、精确根协议 GC、明确的验证器入口、
  较完整的测试分层（lib / smoke / feature / system / correctness / regression / performance）。
- **主要风险**：审查中发现了多类会直接导致**宿主 panic、合法程序编译失败或静默错误结果**
  的问题；其中一批低级但高收益的问题已在 `df50bb7` 修复。剩余高优先级问题集中在
  **所有权/生命周期边界（`Root`/`Value`/`Gc`）、环境变量写入、闭包捕获 lowering、
  类型检查缺口、SSA 部分定义、验证器栈操作数、以及公共 API 边界与内部类型泄漏**。
- **设计债**：MIR/bytecode 的操作数遍历、CFG 分析、诊断构造存在多份手写重复且已出现漂移；
  `MirType`/`MakeMap` 等死代码；公共 API 暴露了私有模块类型；文档与实现有若干不一致
  （`Script` 的 `Sync`/重复执行、JSON feature gating、NaN 真值等）。

本次审查在补丁 `df50bb7` 中修复的问题（详见 §2）：包含式切片越界 panic、内建方法缺参
panic、数组搜索值语义、`sort` 非全序、数字格式化、NaN 真值、表键浮点溢出、零参宿主
闭包实参、`Session` pending、内存限制 GC 阈值、字节码验证器 `FieldSet`/立即数校验、
以及最重要的 **MIR codegen 并行复制与 `BrIf` 双分支写槽错误**。当前测试基线为 **574 条**
（原 573 条 + 新增并行复制/切片回归 1 条；见 §5 测试变更），全绿，`clippy -D warnings`
与 `fmt --check` 通过。

---

## 1. 审查范围、方法与基线

### 1.1 范围

审查覆盖仓库全部 `src/`（编译前端、MIR/后端、运行时/GC、对象层、宿主 API、标准库）、
`tests/`、`benches/`、`examples/`、`fuzz/`、`docs/`、CI 配置与仓库约定。按职责拆成四块并行
走查，并对可复现问题做了实际编译/运行验证：

| 模块 | 主要文件 | 审查重点 |
|---|---|---|
| 编译前端 | `src/compiler/ast*`、`parser.rs`、`semantic.rs`、`typing.rs`、`lowering.rs`、`limits.rs` | 作用域/闭包捕获、类型规则、资源上限、诊断 |
| MIR/后端 | `src/bytecode.rs`、`src/compiler/mir/*`、`regalloc.rs`、`verifier.rs`、`compiler.rs` | SSA、pass、验证器、寄存器 ABI、并行复制 |
| VM/运行时 | `src/runtime/vm.rs`、`vm/{builtin,stdlib,native,gc,root}.rs` | 值语义、错误路径、GC 根/安全点、续体、异步、内建方法 |
| 对象/宿主 | `src/runtime/{object*,owned,host,serde_bridge,convert,environment,awaitable,json}.rs`、`script.rs`、`session.rs`、`interpreter.rs`、`error.rs` | API 边界、所有权、serde 桥接、文档一致性 |

### 1.2 当前验证基线

```text
cargo test --all-targets --no-fail-fast   # 574 passed（lib 176 / smoke 38 / feature 154 / correctness 24 + 2 ignored / regression 40 / performance 13 / system 129）
cargo clippy --all-targets -- -D warnings # 通过
cargo fmt -- --check                      # 通过
```

审查开始时基线为 573 条全绿（`docs/test-baseline.jsonl` 对应 2026-12-22）。本次在
`tests/feature/consistency.rs` 新增 1 条并行复制回归测试（`parallel_copy_swap_loop_compiles_and_runs`），
并在既有测试内追加断言，因此通过数变为 574；同时刷新了 8 份字节码 golden 快照中的 4 份
（并行复制改用 `Push/Pop` 与 `BrIf` 跳板导致字节码序列变化，属于有意的破坏性变更）。

### 1.3 复现示例（审查期间实际验证）

```rust
// 1) 合法 swap 循环：审查前 df50bb7 之前编译失败
let a = 1; let b = 2; let i = 0;
while i < 3 { let t = a; a = b; b = t; i += 1; }
return a * 10 + b;
// 审查前: MIR verify: edge 2 -> 1 writes value 11 ... parallel-copy conflict

// 2) 运行时 panic（审查前直接打崩宿主）
"abc".slice();
"abc"[..=3];
```

---

## 2. 本次已落地的修复（`df50bb7`）

| # | 严重度 | 问题 | 位置 | 修复与验证 |
|---|---|---|---|---|
| 1 | 高 | **包含式切片 `end == len` 越界 panic**：`"abc"[..=3]` 在 `chars[start..end]` 触发 Rust slice panic；数组则静默截断 | `src/runtime/object/range.rs:get_range` | 新增 `inclusive_end`：要求 `0 <= end < len`，`end+1` 溢出/超界统一返回 `IndexOutOfBounds`；`consistency.rs` 追加 3 条回归断言 |
| 2 | 高 | **可选参数内建方法缺参 panic**：`NativeSpec.length == 0` 被当作“不检查”，但 `pad_start/pad_end/slice/substring/index_of/last_index_of/fill` 无条件访问 `args[0]` | `src/runtime/vm/native.rs`、`src/runtime/vm/builtin.rs` | `NativeSpec` 增加 `min_args` / `max_args: Option<usize>` 与 `function_range`；`check_arity` 同时校验下界/上界；`splice` 保持 1..∞；`tests/feature/native.rs` 回归脚本覆盖 8 个缺参调用 |
| 3 | 高 | **`BrIf` 在分支前同时写两边的 phi 实参**：若两个目标块参数槽复用同一栈槽，走一条边会拿到另一条边的值 | `src/compiler/mir/codegen.rs:emit_mir_terminator` | `BrIf` 改为 `BrIf cond -> true_edge/false_edge`，每条边在独立跳板内完成写槽后 `Jump` 真实目标；`emit_patched_jump` 统一回填跳转偏移 |
| 4 | 高 | **并行复制冲突使合法 `swap` 循环编译失败**：`CopyProp` 传播后回边实参变成 `[p1, p0]`，MIR 验证器 `EdgeParallelCopyConflict` 拒绝 | `src/compiler/mir/codegen.rs:store_jump_args`、`src/compiler/mir/verify.rs` | `store_jump_args` 改为并行复制：实参先求值 `Push`，再逆序 `Pop` 到参数槽（净栈高 0、无 GC 安全点）；移除 MIR 侧冲突限制与错误变体，更新验证器单测；`consistency.rs` 增加 swap 循环与条件汇合回归 |
| 5 | 中 | **数组 `index_of/last_index_of/includes` 只按字符串匹配**：`[1,2].includes(1)` 报类型错误，`["1"].includes(1)` 反而 true | `src/runtime/vm/builtin.rs` | 数组路径不再强制转字符串，改用 VM 的 `equal_values` 值语义；字符串路径仍要求字符串参数；`native.rs` 追加回归 |
| 6 | 中 | **`sort` 比较器不是全序**：NaN/跨类型返回 `Equal`，可能违背传递性并触发 `sort_by` panic | `src/runtime/vm/builtin.rs:value_cmp` | 按值种类分档（Null/Bool/Number/Char/String/Object/Awaitable），数字使用 `total_cmp` 并按 type-rank 打破平局，形成确定全序 |
| 7 | 中 | **`to_exponential` 输出错误**（只追加字面 `e`）；`to_fixed(0)` 对 Int 输出 `"5."` | `src/runtime/vm/builtin.rs` | 改为真实科学计数法 `format!("{:.prec$e}")`，Int 先转 `f64`；`to_fixed(0)` 对整数返回 `"N"`；更新测试为精确值 `"1e3"` / `"1.23e3"` |
| 8 | 中 | **NaN 真值语义与文档/JS 相反**：文档写明 `NaN` 为假，实现却为真，单测注释也写反 | `src/runtime/value.rs`、`src/runtime/owned.rs` | 改为 `!f.is_nan() && *f != 0.0`，同步 `OwnedValue` 与单测 |
| 9 | 中 | **`TableKey` 把 `2^63` 浮点键饱和成 `i64::MAX`** 与整数键冲突 | `src/runtime/object/tableobject.rs` | 使用排他上界 `[i64::MIN as f64, 2^63)` + `fract()==0` 才转 Int |
| 10 | 中 | **零参宿主闭包忽略多余实参**，与其他 arity 严格校验不一致 | `src/runtime/object/function.rs:Callable<()>` | 非空 args 直接返回 `InvalidArgumentCount(0, n)` |
| 11 | 中 | **`Session::run_blocking` 在 `CannotSuspend` 后清除 pending**，破坏单活动重入保护 | `src/session.rs:run_blocking` | 仅当结果不是 `CannotSuspend` 才置 false；`host_driven.rs` 回归改为断言仍 pending 且 `call_function` 被拒 |
| 12 | 中 | **低内存限制未调低 GC 阈值**：`with_memory_limit(64KB)` 仍按默认 1MB 阈值触发 GC | `src/runtime/vm/gc.rs:set_min_collect_threshold` | 新下限低于当前阈值时同步下调 `next_gc_threshold` 并重算 `gc_pending` |
| 13 | 高 | **字节码验证器 `FieldSet` 读操作数错误**：把 packed 立即数当 value 读取，漏检未初始化寄存器 | `src/compiler/verifier.rs:read_operands` | 拆开 `MakeStructField`（`[0],[2]`）与 `FieldSet`（`[0],[1]`） |
| 14 | 高 | **验证器对畸形立即数会 panic 或放行负数**：`stack_delta` 直接 `as_immd()`；负的 argc 在 VM 转 `usize` 后巨量预分配；负 `AddC` 使 `frame_size` 下溢 | `src/compiler/verifier.rs`、`src/runtime/vm.rs` | `stack_delta` 改用 `expect_immd`；`check_operand_bounds` 校验 `AddC/SubC` 增量非负、`MakeFuncObj/MakeEnum` 计数非负、`CallEx/CallNative/CallMethod` argc 在 `0..=STACK_MAX`；VM `AddC/SubC` 防御负增量，`take_call_args` 限制 `argc <= STACK_MAX`，`CallNative/CallMethod` 拒绝负 argc |

**破坏性 / 行为变更清单**（按仓库「早期允许破坏性变更」执行）：

1. 字节码 golden 其中 4 份（`branch_in_loop`、`if_phi`、`loop_carried`、`nested_loops`）发生字节码序列变化：
   phi 交接由 `Mov` 改为 `Push/Pop`，`BrIf` 多出边跳板；8 份 golden 已通过 `EVALIT_UPDATE_GOLDEN=1` 统一刷新
   （其余 4 份内容未变）。
2. `NaN` 真值由 true 改为 false（与文档/JS 语义一致）。
3. `to_exponential` 输出真实指数格式；`to_fixed(0)` 对整数不再有尾点。
4. `Session::run_blocking` 返回 `CannotSuspend` 后 `is_pending()` 保持 true。
5. 内建可选参数方法缺参从 Rust panic 变成 `InvalidArgumentCount`；零参宿主闭包多传实参从忽略变成报错。
6. 数组搜索方法由“转字符串比较”改为值语义；`sort` 对不同类型元素改为确定全序。
7. `AGENTS.md` 同步更新了并行复制、`BrIf` 跳板与字节码验证器立即数/`FieldSet` 契约。

### 2.1 高优先级 H1–H10 后续处理状态

| 项 | 状态 | 提交 | 处理概要 |
|---|---|---|---|
| H1 `Root` 生命周期/线程安全 | 已处理 | `8186fd3` | 移除 `Root::value()` 访问器，守卫只做保活订阅（保留跨线程 drop），无法在 VM 销毁后从 `Root` 取出 `Gc`；新增 VM 先销毁后 drop Root 测试 |
| H2 环境变量赋值静默丢失 | 已处理 | `b980d84` | 新增 `MirInstKind::StoreEnv` / `Opcode::StoreEnv`，lowering 区分局部/捕获与环境绑定（遮蔽优先），VM 同步 `env_slots` 与 `env` 快照；新增 Session/闭包写环境变量测试 |
| H3 外层闭包/捕获函数调用 | 已处理 | `28ace8b`、`fc8cc3d` | `lower_call` 补外层捕获发现并区分函数项符号与局部遮蔽；`MirModule.closure_functions` 标记捕获函数，捕获具名函数走闭包间接调用；前向裸引用捕获函数给编译错误；新增外层闭包/转发/互递归测试 |
| H4 `FromValue/ToValue for Value` 泄漏 `Gc` | 已处理 | `cf612b8` | 移除两个 impl；`Value` 不能再经 `eval::<Value>`/跨 VM `to_value` 逃逸，文档明确跨边界走 `OwnedValue` |
| H5 `from_value` 环/深度栈溢出 | 已处理 | `cf612b8` | 反序列化前 `validate_value_graph` 检查环与 128 层深度上限，返回 `RangeError`；新增环数组/129 层嵌套回归 |
| H6 验证器 `Operand::Stack` 范围 | 已处理 | `cf612b8` | 入口 `AddC` 推导帧大小，校验正偏移 `< frame_size`、负偏移仅允许溢出实参 `Mov` 源且 `-(param_count-8)..<0`，新增 `InvalidStackSlot` 与回归测试 |
| H7 SSA 部分路径未定义 | 已处理 | `bde09fa` | 重命名前必定义分析（must 分析顶元素向下收敛），部分定义给明确 `MirSsaError`；新增部分定义 MIR 单测 |
| H8 `compile_module`/codegen 状态/main id | 已处理 | `cf612b8` | `compile_module` 先 `verify_mir`；`generate_function` 每次清空状态；main 不再映射 bytecode `FunctionId`（`Option`），同名函数重复在 codegen 报错；新增 codegen 负例/复用测试 |
| H9 `pcall` 作为值/回调查无 stub | 已处理 | `502aebd` | `NativeSpec` 的 pcall 入口改调 `VM::pcall_host_sync`，覆盖 `pcall(pcall, f)`、`[...].map(pcall)`；脚本直接 pcall 仍走续体；新增回归测试 |
| H10 GC 标记 panic 留下 `Marked` | 已处理 | `8186fd3` | `Heap::collect` 预检存活槽位 `RefCell` 可变借用，命中时保持 `gc_pending` 直接延后；`try_borrow_live` 改 `try_borrow`；新增借用中回收测试 |

验证基线更新：上述提交后 `cargo test --all-targets` 共 595 条通过（lib 183 / smoke 38 /
feature 157 / correctness 24（+2 ignored）/ regression 40 / performance 13 / system 140），
`clippy -D warnings`、`fmt --check` 通过；`cargo test --no-default-features --lib` 也通过。

### 2.2 中优先级后续修复（本轮续做）

| 提交 | 主题与内容 |
|---|---|
| `6a7c917` | 类型检查补口：数组/Map 字面量、切片边界、Any 被调者实参；算术收紧为同型数值 + `String + String`；重复函数/参数/for 绑定报错；块内嵌套 `fn` 明确拒绝；or-pattern 1024 候选预算；AST 深度 off-by-one 修正 |
| `a843992` | MIR 操作数遍历统一（`visit_operand` 访问全部操作数，ssa 函数引用收集复用统一遍历）；删除重复 CFG 实现并修复 `cfg::compute_reachable/compute_dominators` 非稠密块 id 假设；MIR verifier 拒绝 function.params 与指令/块参数别名；ConstFold 只传播纯 Move；PassManager 每 pass 整模块验证一次；`invoke_script_sync` 预检栈空间；`with_limits` 全量替换 + reset 阈值 |
| `3a437c0` | `json_to_value/value_to_json` 无条件公开并补 128 层深度检查；导出 `NativeSpec`/`NativeCall`/`EnvVariable`/`Gc`/`Callable`/`Root`，修正 `register_native!` 公开路径；serde `u64/u128` 与 JSON 超 `i64` 整数显式报错；`Script` 文档同步真实 `Send`/消费语义；`make_field` 去 debug panic |
| `b0293fa` | `Tuple` 在 `Value::as_array`/迭代/serde 序列化与反序列化/JSON 导出统一按序列处理；异步宿主函数宏补齐 15 参，与同步 `Callable` 对齐 |
| `7dc5025`、`4d6947c` | 删除死代码 `MirType`/`MirConstant::Byte`/`MakeMap`/`function_symbols`；`MirPass::run_fn` 移除未用 `func_index`；GC `Slot` 对象改 `RefCell<Option<Box<Object>>>` 惰性分配/释放 |
| `54d24c3` | GC 独立 `mark_epoch` + `catch_unwind` panic guard（panic 时保持 `gc_pending`、清空 worklist、重算存活计数，槽位不落 `Marked`）；清除阶段改用 `try_borrow`/`try_borrow_mut`；新增 MIR `ConstCompact` 常量池压缩 pass（死常量与未引用字符串不再进入字节码池）；`Script` 全部 `run*` 改为 `&self` 并可重复执行（异步入口内部克隆返回 `Send + 'static` future） |

验证基线更新（`54d24c3` 后）：`./tools/run-tests.sh lib,smoke,feature,system,correctness,regression,performance` 共 600 条通过（lib 187 / smoke 13 / feature 157 / system 141 / correctness 38 / regression 40 / performance 24 执行，另有 2 条 ignored），`docs/test-baseline.jsonl` 已刷新；`cargo clippy --all-targets -- -D warnings`、`cargo fmt --check`、`cargo test --no-default-features --lib` 均通过。

---

## 3. 高优先级问题 H1–H10（详细描述与验收参考，均已在 §2.1 处理）

> 本节保留问题细节、位置与验收建议，作为回归护栏与后续重构参考；H1–H10 的修复状态与提交
> 见 §2.1（部分采用「明确编译/运行错误」而非实现新特性，例如前向引用捕获函数）。

### H1. `Root` 的生命周期与线程安全缺少类型约束（Soundness / UAF）

- 位置：`src/runtime/vm/root.rs:44-100`、`src/runtime/vm.rs:1016-1022`、`src/runtime/gc.rs:44-49`
- 问题：`Root` 不借用 `VM`，只持有 `Gc<Object>` + `Arc<Mutex<RootStack>>`；`VM` 销毁后
  `root.value()` 仍返回带悬垂 `Gc` 的 `Value`。`Gc: Send` 使 `Root` 可跨线程发送，而堆和
  `RefCell` 留在原线程，跨线程调用 `value()`/`borrow()` 属于数据竞争/UB。
- 现状约束：测试 `tests/system/gc_observability.rs::root_guard_can_be_dropped_on_another_thread`
  要求 `Root` 可跨线程 **drop**（只操作 Mutex 中的根集合）。
- 建议方向：
  1. 拆出 `RootGuard` 与“可读取的借用视图”：`Root` 用 `PhantomData<&'vm VM>` 或带
     `HeapId` 的 token 绑定所属堆，跨线程只允许 move/drop 守卫本身，禁止跨线程 `value()`；
     或提供 `Root::detach()` 返回仅负责释放的 `RootToken`。
  2. `Root::value()` 改为 `unsafe` 或要求持有 `&VM`（`vm.root_value(&root)`），由调用方在
     同一线程/VM 存活期内使用。
  3. 加编译期测试：`Root` 不实现 `Sync`、不能单独跨线程读取；保留跨线程 drop 测试。
- 验收：Miri 下“drop VM 后使用 Root”应无法通过类型系统；跨线程 drop 用例仍过。

### H2. 脚本给环境变量赋值被静默丢弃（Semantics bug）

- 位置：`src/compiler/lowering.rs:1052-1118`（`lower_assign`）、`src/compiler/lowering.rs:1219-1260`
  （`lower_identifier`）、`src/compiler/semantic.rs:98-100`、`src/compiler/typing.rs:495-499`
- 问题：语义/类型层把环境变量登记为符号（类型 `Any`），于是 `x = 1;` / `x += 1` 能通过编译；
  lowering 却每次 `LoadEnv` 得到新的 SSA 值，然后 `builder.assign` 只写到这个 SSA 值，没有
  `StoreEnv` 或写回环境槽，后续读取仍是旧值。VM 也没有 `StoreEnv` opcode。
- 影响：宿主注入 `env.insert("counter", 0)` 后脚本 `counter += 1; return counter;` 恒返回 0，
  且无编译/运行错误，属于静默语义错误。
- 修复方案（二选一，推荐实现写入）：
  - **方案 A（实现全局写入）**：新增 `MirInstKind::StoreEnv { slot, value }` +
    `Opcode::StoreEnv`；`MirModule::intern_env_slot` 复用槽位；lowering 区分局部符号 vs
    环境绑定：环境赋值/复合赋值直接发 `StoreEnv`（复合赋值先 `LoadEnv` 再 binop 再
    `StoreEnv`）。VM 执行时更新 `env_slots` 并同步 `env.symbols` 为 `EnvVariable::Value`
    （让 `Session::get_global` 看到新值），保持 GC 根。同步更新 MIR/bytecode 验证器、
    `Summary` 文档与 `mir_inst_uses/operands_mut/Display`。
  - **方案 B（只读环境变量）**：semantic 层记录 env 绑定并在赋值目标为 env 名字时返回
    `ErrKind::Unsupported("assigning to environment variable")`（或新增错误变体），移除
    lowering 的假写入。必要性：至少不能继续静默成功。
- 验收：脚本写入后 `return x;` 为 1、`Session::get_global("x")` 为 1；局部变量遮蔽 env 名字时
  写局部不写 env；对 `env` 函数名赋值要报错（native 函数不能写成值）。

### H3. 外层闭包/捕获函数在函数体内调用失败（Lowering bug）

- 位置：`src/compiler/lowering.rs:1014-1038`（`lower_call`）、`src/compiler/lowering.rs:1219-1260`
- 问题：`lower_call` 的 `Identifier` 被调者只查 `self.symbols`、顶层函数名、否则
  `load_external_variable`，没有走 `lower_identifier` 的 `outer_symbols` 捕获发现路径。结果：
  - `let h = |x| { return x + 1; }; fn f() { return h(1); }`：捕获发现阶段漏掉 `h`，正式
    lowering 把 `h` 当成环境变量，运行期 `RuntimeError::Internal("undefined variable")`。
  - 同名/前向引用捕获函数走 `CallDirect`（`find_function_by_name`），目标带捕获时开帧
    `closure=None`，`LoadCapture` 报 "load_capture outside a closure frame"。
- 修复方案：
  1. 抽取统一的 `resolve_identifier`（局部符号 → 外层捕获发现 → 环境 → 具名函数），
     `lower_identifier` 与 `lower_call` 共用；调用路径命中捕获时按值走 `make_call`
     （间接调用），不再 `CallDirect`。
  2. 具名函数是否带捕获需要模块级标记（例如 `MirFunctionFlags.has_captures` 或在
     `MirModule` 记录 `closure_functions: BTreeSet<MirFunctionId>`）；对带捕获函数一律
     视为闭包值，不能构造裸 `Value::Function(id)` / `CallDirect`。
  3. 增加回归：外层闭包被内层函数直接调用、跨两层函数捕获传播、递归具名函数带捕获
     （自引用 `LoadCurrentClosure`）。
- 验收：上述脚本返回值正确；`let x = 1; fn g() { return x; } fn f() { return g(); }`
  （`g` 带捕获）不再报 `load_capture outside a closure frame`。

### H4. 宿主值转换可把 `Gc` 带出 VM（Soundness / UAF）

- 位置：`src/runtime/convert.rs:114-124`（`ToValue for Value` / `FromValue for Value`）、
  `src/interpreter.rs`、`src/script.rs:203-222`
- 问题：`eval::<Value>` / `Script::run_blocking_as::<Value>` 在 `VM` 销毁后返回持 `Gc` 的
  `Value`，形成悬垂句柄；`ToValue for Value` 还允许把某 VM 的句柄克隆进另一 VM。
  `FromValue` 的文档「读值不碰堆」也不成立（容器读取依赖 `Gc::borrow`）。
- 修复方案：
  - 移除 `FromValue for Value` 与 `ToValue for Value`（破坏性公共 API 变更）；
  - `eval` / `eval_async` 返回 `OwnedValue`（或提供 `eval_owned` 并把裸 `Value` 入口标注
    `unsafe`/仅限 VM 存活期）；类型化转换基于 owned 快照；
  - 文档更正：所有容器读取都要求 VM 堆存活。
- 验收：编译期无法通过 `eval::<Value>` 拿到跨 VM 的 `Value`；`OwnedValue` 往返测试通过。

### H5. `serde_bridge::from_value` 无环/深度保护，可被脚本栈溢出（DoS / Soundness）

- 位置：`src/runtime/serde_bridge.rs:69-71`、`662-690`（`ValueDeserializer` 递归）、
  `items_of`/`fields_of`；`src/runtime/json.rs`（`json_to_value` 无深度限制）
- 问题：脚本 `let a = []; a.push(a); return a;` 后宿主调用 `from_value::<serde_json::Value>`
  无限递归爆栈；深层但无环的值同样爆栈。`Value::Serialize` 侧已有 128 层与环检测，
  反方向缺失。
- 修复方案：在 `from_value` 入口做一次带 `active: HashSet<Gc<Object>>` + `depth <= 128`
  的值图预检（或用 `Trace` 收集子对象），超限返回 `RuntimeError::RangeError`；`json_to_value`
  增加 `MAX_JSON_DEPTH` 参数校验；`Serialize`/`Deserialize` 共用统一常量。
- 验收：环数组 `from_value::<serde_json::Value>` 返回错误而非进程栈溢出；深嵌套 129 层报错。

### H6. 字节码验证器未校验 `Operand::Stack` 范围

- 状态：本次只补了立即数/argc 校验（H 表中 §2 #14），**栈操作数仍未检查**。
- 位置：`src/compiler/verifier.rs:read_operands/write_operands/traverse`；VM `get_value_from_stack`/
  `set_value_to_stack`（`runtime/vm.rs:3459-3478`）
- 问题：验证器对 `Operand::Stack(offset)` 只保证 VM 的 `0..STACK_MAX` 索引，不保证落在当前
  函数帧窗口内；畸形模块可读写其他帧/未分配槽。负偏移只应出现在 callee 读取溢出实参的
  `Mov dst, [rbp-neg]`，目前也没有约束。
- 修复方案：
  1. 在 `Verifier` 预计算每个函数入口 prologue `AddC rsp, rsp, N` 的帧大小（或在
     `traverse` 里维护当前函数/帧槽窗口）。
  2. 对每条指令的 `Stack(off)`：正偏移要求 `0 <= off < frame_size`；负偏移只允许出现在
     读溢出实参的 `Mov` 源操作数，且 `-(param_count - 8) <= off < 0`。
  3. 补 `traverse` 中操作数种类校验（`AddC/SubC` 必须 Rsp/Rsp/Immd 等），与 VM 分支一致。
- 验收：手工构造 `Mov R0, [rbp+9999]` / `Stack(-1)` 的 Module 验证失败；编译器产物全部仍通过。

### H7. SSA 对“部分路径未定义”的变量处理脆弱

- 位置：`src/compiler/mir/ssa.rs:220-271`（`defs.len() <= 1` 跳过 phi）、`388-486`（重命名）、
  `505-547`（缺前驱版本报错）
- 问题：变量仅在一个分支定义、汇合点使用；或只在部分路径有定义时，SSA 要么在前驱处报
  `phi variable ... has no version in predecessor block`，要么保留旧 id 直到 verifier 报
  `UndefinedValue`；前端不提供“可能未初始化”的明确诊断。
- 修复方案：在 SSA 前增加“定义可达性”检查：对每个使用确认所有到达路径都有定义版本；
  单定义必须支配使用。缺失路径要么由前端报编译错误（明确“变量可能未初始化”），要么在
  phi 实参处生成确定的 `Null`/undef 常量版本（取决于语言语义裁决）。删除
  `determine_phi_nodes` 中与支配前沿放置重复的启发式分支。
- 验收：`let x; if cond { x = 1; } return x;`（当前 `let x;` 已填 null 可能通过）与
  `fn f(a) { if a { let x = 1; } return x; }` 给出清晰编译诊断，而不是 verifier 内部错误。

### H8. `compile_module` 公共入口不复核 MIR，且 `MirCodegen` 状态可跨函数污染

- 位置：`src/compiler/mir/codegen.rs:251`（`generate_function` 未清空状态）、
  `1056`（`compile_module` 未调用 `verify_mir`）、`codegen.rs:1117`（main id 映射）
- 问题：`generate_function` 开头不清空 `codes/debug/spans/live_slots/block_map/patches`，
  同一 `MirCodegen` 第二次调用会把上次数据混入；`compile_module` 作为公共函数不验证 MIR，
  畸形块 id/跳转目标可导致错误块或 panic；`bytecode_function_id` 用 `saturating_sub(1)`
  让 `MirFunctionId(0)`（main）与第一个用户函数 `MirFunctionId(1)` 撞成 `FunctionId(0)`。
- 修复方案：
  1. `compile_module` 开头调用 `verify_mir(module)?`（返回 `CompileError` 风格字符串/错误）。
  2. `generate_function` 开始重置全部状态，或让 codegen 按函数一次性构造（最佳）。
  3. main 不映射成普通 `FunctionId`（用 `Option<FunctionId>` / 枚举），`MirOperand::Function`
     引用 main 时显式报错；同名不同 arity 函数在 `declare_function` 阶段直接报重复定义。
- 验收：连续调用 `generate_function` 结果稳定；手写坏 MIR 返回错误而非 panic。

### H9. `pcall` 作为值/回调时的分派特判不完整

- 位置：`src/runtime/vm.rs:702-704, 2228-2231, 2455-2458, 2631-2633, 2655`、
  `src/runtime/vm/stdlib.rs:266-275`、`src/runtime/vm/builtin.rs:1474-1483`
- 问题：`pcall` 在 `call_value`/`CallNative`/`CallEx` 等少数入口按 `spec.name == "pcall"`
  拦截；`start_pcall` 的 `Kind::Native` 分支和 `open_cont_callback` 的 `Native` 分支直接
  `nf.call`，于是 `pcall(pcall, f)` 或 `[...].map(pcall)` 落到占位 stub，返回
  `internal: pcall must be driven by the VM continuation driver`。
- 修复方案：把 pcall 变成可调用对象的一等 kind（或统一 `invoke_callable` 驱动入口），
  所有 native 调用路径共享同一分发/续体驱动逻辑，删除占位 stub；明确嵌套 pcall 的语义
  与栈/续体隔离。
- 验收：`pcall(pcall, || { return 1; })` 返回 `[true, [true, 1]]`（或明确的规范语义）；
  `[f].map(pcall)` 不返回内部 stub 错误。

### H10. GC 在标记过程中 panic 会遗留 `Marked` 状态

- 位置：`src/runtime/vm/gc.rs:388-435, 480-489`
- 问题：标记循环先 `state = Marked`，再 `slot.cell.borrow().trace(...)`；若对象正被
  `borrow_mut` 持有（例如宿主在持有 `Gc` 可变借用时调用 `vm.gc_collect()`），`borrow()`
  panic，堆里遗留 `Marked` 槽。下一次 GC 的 `Gc::trace` 只把 `Live` 当可达，`Marked`
  根不再展开，清除阶段又把 `Marked -> Live`，导致父对象存活而子对象被回收，后续访问即
  悬垂引用。
- 修复方案：把“标记位”与分配状态分离（独立 mark epoch/bitmap），`collect` 开始/结束清理
  标记；或用 panic 安全守卫（`catch_unwind`/Drop guard）在 panic 时恢复所有 `Marked` 为
  `Live`/清理；同时禁止在 `RefCell` 借用期间调用公开 `gc_collect`（文档/调试断言）。
- 验收：构造 `borrow_mut` + `gc_collect` 的 panic 场景后捕获 panic，再 GC/访问对象不产生
  悬垂子对象（Miri/ASan 回归）。

---

## 4. 中优先级问题（正确性、类型系统、公共 API、性能）

### 4.1 编译前端 / 类型系统

| 问题 | 位置 | 说明与建议 |
|---|---|---|
| **数组字面量元素不参与类型检查** | `src/compiler/typing.rs:775-778`（`check_array` 空实现） | `[1 + true]`、`["a" - "b"]`、`[f(1,2,3)]` 运行期才报错。遍历 `arr.0` 调用 `check_expression`（可决定元素统一为 Any）。 |
| **Map 字面量跳过所有子表达式** | `src/compiler/typing.rs:732` | `{"a": 1 + true}` 编译通过；`TableExpression` 却检查子表达式。新增 `check_map` 检查全部 key/value。 |
| **`Any` 可调用值的实参完全不检查；arity 错误提前返回** | `src/compiler/typing.rs:1751-1792` | `let f = anyValue; f(1 + true)` 漏检；实参个数不匹配时也不再检查实参内部错误。先统一检查所有实参类型，再按签名/Any 分支返回。 |
| **切片边界表达式不检查** | `src/compiler/typing.rs:811-819` | `"abc"[1 + true:2]` 漏检；检查 `range.node.begin/end` 并校验整数类型（或 Any）。 |
| **算术类型规则过宽** | `src/compiler/typing.rs:1571-1622` | 仅要求 `lhs_type == rhs_type`：`true + false`、`"a" - "b"`、`Struct + Struct` 均通过。建议 `Add` 允许数值同型与 String+String；`Sub/Mul/Div/Rem` 仅允许同型数值；其余报 `TypeMismatch`。 |
| **重复函数/参数定义不诊断且 arity 重载解析不一致** | `typing.rs:282-310, 661-668`；`lowering.rs:96-98, 1368-1373`；`mir/module.rs:235-267` | 重复 `fn f` 静默覆盖（struct/enum 却报 `DuplicateName`）；重复参数 `fn f(a: int, a: string)` 接受；`declare_function` 按 (name,param_count) 去重导致同名不同 arity 产生两个函数，而 `find_function_by_name`/`function_names` 取第一个/覆盖。统一在 `decl_type`/`declare_function` 报重复名/重复参数；若支持重载则需完整按 arity 解析。 |
| **`for`/函数/闭包参数重复绑定未查重** | `semantic.rs:235-262,318-320,823-825`；`typing.rs:602-621,661-668,801-803` | `for (a, a) in xs` 静默后者生效；match 的 `collect_pattern_bindings` 已严格查重。抽共享绑定收集函数统一报 `InvalidPattern`。 |
| **嵌套函数项半支持（块内 `fn`）** | `semantic.rs:310-330,378-389`；`typing.rs:648-654`；`lowering.rs:199-205` | lowering 支持块内函数声明，但 semantic/typing 不把函数名插入作用域，`{ fn f() {} f(); }` 在语义阶段报未定义。明确二选一：显式拒绝块内函数并返回 `Unsupported`，或完整支持局部函数签名/作用域。 |
| **or-pattern 穷尽性展开指数爆炸** | `src/compiler/typing.rs:1296, 1822-1907` | `(0|1, 0|1, ...)` 笛卡尔积克隆整棵模式树，25 项即 2^25 行，可绕开括号/AST 深度上限拖死编译。给展开设硬预算（如 1024 行/替代数）超限返回编译错误，或改惰性/BDD 穷尽性分析。 |
| **AST 深度检查层级少算 1** | `src/compiler/limits.rs:155-174,218-222,272-275,325-336` | 多处 `block_ok(..., depth)` 应为 `child`；当前被括号深度 128 兜底，但与 `check_depth` 语义不一致。统一传 `child` 并校准常量/补测试。 |
| **诊断风格不统一** | `semantic.rs:55,795-807`；`typing.rs:28-31,960-964,985-993,1612-1622,1555` | 未定义变量两套文案/错误类别；`UnknownMethod` 把可用方法列表拼进方法名并指向最后实参（AST 缺 method span）；`UnresovledType` 拼写错误；`TypeMismatch` 用 `{:?}` 暴露 `Type::Struct(TypeId(0))`。实现 `Display for Type`、统一错误变体与文案、为方法名字符串补 span。 |

### 4.2 MIR / 验证器 / 寄存器分配

| 问题 | 位置 | 说明与建议 |
|---|---|---|
| **操作数遍历/CFG 分析多份手写重复且已漂移** | `mir/inst.rs:709-1029`；`mir/ssa.rs:647-761`（`collect_function_operand_refs` 漏 `FieldGet/FieldSet`）；`mir/cfg.rs`、`verify.rs:728-807`、`pass/cfg_simplify.rs:199-283` 各写可达/支配/重编号 | 统一 `inst.rs` 提供 `for_each_operand`/use-def 迭代器，`mir_inst_uses/_operands_mut`/flags/verifier/ssa 共用；删 ssa 手工 match；`verify`/`cfg_simplify` 复用 `cfg::{compute_reachable,compute_dominators,compact_reachable}`。 |
| **MIR verifier 对 `function.params` 别名过宽** | `mir/verify.rs:532-549,684-685` | `if value_defs.contains_key(param) { continue; }` 允许参数与任意已有定义（块参数/任意指令结果）别名；`ValueDef::FunctionParam(_) => Ok(())` 不校验定义位置。要求参数必须对应入口块 `LoadArg {index:i}` 的 dst，否则报重复定义/非法参数。 |
| **Pass 管线冗余与验证开销** | `mir/pass/mod.rs:36-58,98-158` | `func_index` 四个 pass 全未用；`verify_after_each` 每函数跑一次全模块验证，复杂度膨胀；固定点 10 轮未收敛仍当成功。改为每 pass 全部函数处理完验证一次；移除 `_func_index`；固定点未收敛暴露 `converged: bool`/报错。 |
| **Builder 封块后静默丢指令/终结符** | `mir/builder.rs:79-106,67-69,45-49` | 终结符后继续 emit 静默 return，值 id 已分配但无定义，最后只剩 verifier 错误；`current_block` expect panic；`alloc` 在 sealed 状态仍消耗 id。改成明确状态机返回 `Result`/debug_assert，删除未用 label 参数。 |
| **ConstFold 对非纯 Move 也做常量传播** | `mir/pass/const_fold.rs:82-86` | 与 `copy_prop` 的 pure/effects 检查不一致；只对 `effects.is_pure && !may_throw && !may_gc && !may_suspend` 记录常量。常量池跨 pass 只增不减，可在流水线末尾做一次 compaction。 |
| **`MirCodegen` 复位与 `func_index` 同 H8** | `codegen.rs:251,1056` | 见 H8。 |
| **死抽象/只写不读字段** | `mir/module.rs:20-23,53-112,166-179`；`mir/inst.rs:336-338`；`compiler.rs:305-319` | `MirConstant::Byte`、整段 `MirType`（`#[allow(dead_code)]`）、`MakeMap`（lowering 从不生成）、`MirFunctionFlags` 除 `has_await` 外无消费者、`function_symbols` 写入后无人读取。删除或接线到实际语义（flags 至少参与验证/优化决策）。 |

### 4.3 VM / 运行时 / GC

| 问题 | 位置 | 说明与建议 |
|---|---|---|
| **`invoke_script_sync` 准备阶段失败破坏调用方现场** | `runtime/vm.rs:755-777` | 先 push 保存寄存器/溢出实参并写 R1..R8，这些步骤直接 `?`；栈不足在开帧前返回错误但 `rsp`/寄存器未恢复。先做总栈空间预检查，或把准备与恢复都放进同一 guard/closure；理想是减少寄存器快照占用。 |
| **`Root` 生命周期** | 见 H1 |  |
| **GC 分配与分块遍历开销** | `runtime/vm/gc.rs:223-260,347-375,388-435` | `Chunk::new` 预分配 4096 个 `Object::Ordinary` 盒；`alloc` 需要看 `allocate` 实现在多 chunk 时的扫描/复用策略（当前 free_list 已有改进，但新 chunk 仍大量默认分配）；清除遍历全槽且不回收空 chunk。改为 `Option`/惰性槽对象、维护可用 chunk 游标/空闲槽池、GC 后回收全空 chunk。 |
| **`live_stack_indices` / `heap_live_bytes` 高频分配** | `runtime/vm.rs:1298-1372,3114-3172` | 每次检查/GC 建 `BTreeSet+Vec`，对每个栈槽再扫全部 frame 窗口；`heap_live_bytes` 每对象分配 `children` Vec。用排序区间/差分标记扫描栈窗口，复用 visited/worklist，`Trace` 直接追加共享 worklist。 |
| **`with_limits` 覆盖语义不一致** | `runtime/vm.rs:273-320` | `step_limit`/`gc_stress` 无条件覆盖，`timeout/memory/gc_threshold` 只在 `Some` 时覆盖，旧 deadline/内存限制/阈值残留。明确为全量替换（`None` 清除 deadline/memory 并重置 GC 阈值），或改名 merge + 文档化。 |
| **`with_memory_limit` 阈值已有修复，但 `Limits` 重建路径需统一** | `runtime/vm.rs:288-320`、`runtime/vm/gc.rs:440` | 本次修复了 `set_min_collect_threshold` 下调；`with_limits` 传 `memory_limit_bytes` 时也走它，但 `gc_threshold_bytes=None` 时不会重置旧阈值。随 `with_limits` 全量语义一起处理。 |
| **内建方法其他边界** | `builtin.rs:1665-1740,1857-1930` | `to_precision` 实际按小数位而非有效数字；`fill`/`splice` 的负 start/end 语义需用测试钉死；`sort` 的稳定/全序已有改进但跨类型排序规则应写入 README。 |

### 4.4 公共 API / 宿主集成 / 文档一致性

| 问题 | 位置 | 说明与建议 |
|---|---|---|
| **公共 API 泄漏未导出内部类型，宏路径不可用** | `lib.rs:83-87`；`runtime/environment.rs:119-129,282-287,335-341`；`runtime/vm/native.rs:37-48,217-235`；`runtime/value.rs:95-100` | `Environment::define_builtin_function` 参数 `&'static NativeSpec` 但 `NativeSpec` 未从 crate root 导出；`register_native!` 展开引用私有 `$crate::runtime::vm::native::NativeSpec`，下游无法使用；`get/values` 返回未导出 `EnvVariable`；`Value::as_object` 暴露未导出 `Gc`/`ArrayObject`。明确公共面：导出 `NativeSpec`/`NativeCall`/`EnvVariable`/`Gc`（或把低层 API 内部化），宏改用公开路径。 |
| **`Script` 文档称 `Send + Sync` 且可重复执行，实际非 `Sync` 且 `run*` 消费 `self`** | `script.rs:68-72,83-85,181-248` | `Environment` 含 `Value`（`Gc` 非 `Sync`），`Script` 只 `Send`；`run_blocking`/`run` 都 move self，需手动 `clone()`。二选一：把 `Value` 移出 `Environment`（使其与 `Script` 真正 `Send+Sync`）并把执行改 `&self`/共享模块；或修正文档并加 compile-fail/`assert_send` 测试。 |
| **异步宿主函数只展开到 4 参** | `runtime/awaitable.rs:440-444` vs `object/function.rs:110-125` | 同步 `Callable` 支持 15 参，异步宏 `A0..A3`；补到 15 或文档明确限制并加编译期测试。 |
| **`Tuple` 半套支持** | `value.rs:110-119`；`serde_bridge.rs:643-651,675-686`；`object.rs:937-966`；`owned.rs:133-138` | `len/index_get/to_owned_value/OwnedValue::as_array` 支持 Tuple，但 `Value::as_array`、`items_of`、`deserialize_any`、`make_iterator`、JSON 不支持。统一为序列语义或移除 `TupleObject`/`OwnedValue::Tuple` 映射为 Array。 |
| **JSON 公共边界被错误绑到 `serde` feature；`json_to_value` 无深度限制** | `runtime/json.rs:3-5,12,29-60`；`runtime.rs:23-24`；`lib.rs:88-89` | 文档称 JSON 不依赖 serde，但 `json_to_value`/`value_to_json` 只在 feature 下导出；`json_to_value` 对深树可栈溢出。无条件导出（只 gate `to_value/from_value`）；加深度校验；`parse/stringify` 的非法输入从 `Internal` 改用户级 `InvalidOperation`。 |
| **`u64`/`u128` 超 `i64` 静默退化 f64** | `serde_bridge.rs:119-150`；`json.rs:33-39` | 超出可精确范围时返回明确 `RuntimeError`，或引入 `UInt(u64)`/大整数表示；不要静默丢精度且与 `i128` 策略不一致。 |
| **`OwnedValue::is_empty` 对非容器返回 true，与 `Value::len` 不一致** | `owned.rs:171-188`；`value.rs:297-325` | `OwnedValue::Int(1).is_empty()` 为 true；`Value::len` 不支持 `Ordinary/Struct/Enum`，`OwnedValue::len` 支持。改 `is_empty -> Result/Option`，统一边界长度语义。 |
| **`StructObject::make_field` 封闭 struct debug panic / release 丢字段** | `runtime/object/structobject.rs:218-224` | 返回 `Result` 并在调用处传播；封闭 struct 遇到 `make_field` 明确报字段未声明错误。 |
| **`Value::from_constant` 未用 heap、`Value::as_array` 克隆** | `value.rs:56-60,110-119` | 次要 API 清理。 |
| **`TableKey` 已修浮点边界，仍建议补 `-0.0`/超大浮点键测试** | `object/tableobject.rs:30-45` | `-0.0` 与 `0` 在 `PartialEq` 下相等但键表示不同（Float(-0.0) vs Int(0)），需确认键相等语义；补测试。 |

### 4.5 标准库 / 文档 / 死代码

- 死代码/重复配置：`grammar.pest:90-96`（`switch/case` 无 parser 消费者）、`parser.rs:112/115`
  重复注册 `try_operator`、`parser.rs:695` 的 `identifier|literal` 分支可能掉入
  `parse_atom` 的 `unreachable!`、`typing.rs:770-773` 的 `check_tuple`（语义层永拒 Tuple）、
  `lowering.rs:1402-1439` 注释掉的旧 `SymbolNode/SymbolTable` 实现、`compiler/mir/module.rs`
  的 `MirType`/`Byte`、`MakeMap`。清理时注意 golden 与 MIR Display 输出。
- `TODO.md` 中「按需语义模块」（`IndexedElements`、`FrameCompletion+EhRegion+SehStack`、
  generator 快照）与当前实现无冲突，但异常处理调研结论已明确不搬 `seh_stack`；重构时不要
  重新引入旧方案。
- 文档：`README` 的测试通过率/数量（573）与本次新增测试后的 574 需在下次 `gen_doc_numbers`
  刷新；`AGENTS.md` 已同步本次 codegen/verifier 契约。

---

## 5. 重构路线图（下一步建议顺序）

> 目标：在继续加语言特性前，先把**所有权/生命周期边界**与**编译器错误的确定性**收紧；
> 每一步独立提交、带回归测试，优先保证宿主不可被脚本打崩（no panic/no UB/no 栈溢出）。

### 阶段 A（P0：Soundness 与静默错误，建议立即排期）

> 状态：A1–A6 的实质修复已完成（`8186fd3`/`b980d84`/`28ace8b`/`fc8cc3d`/`cf612b8`/`bde09fa`/`502aebd`/`54d24c3`）：
> A1 保留 Arc 守卫与跨线程 drop 契约（未引入 `Root<'vm>` lifetime）；A6 在 `54d24c3` 补上
> 独立 mark epoch 与 `catch_unwind` panic guard（`invoke_script_sync` 栈预检 + 失败恢复已在
> `a843992` 完成）；A5 的同名重载诊断由语义层重复函数名拒绝提供（`MirModule::declare_function`
> 本身仍按同名同参去重）。后续可在这些契约上继续深化设计（例如 `Root` 引入 lifetime/heap token、
> `StoreEnv` 的多 VM/宿主隔离语义、SSA 部分定义的 undef/Null 版本策略），但下一阶段可直接进入 B/C。

1. **A1 收紧 `Root`/`Value`/`Gc` 生命周期边界**（H1、H4）——**部分完成**：已删除
   `FromValue/ToValue for Value` 与 `Root::value()`，`eval` 返回 `OwnedValue`；保留无生命周期的
   Arc 守卫（可跨线程 drop，仅保活不提供取值）。`Root<'vm>`/`RootToken` 属可选深化项。
   - 引入 `Root<'vm>`/`RootToken`、禁止跨线程读取；移除 `FromValue/ToValue for Value`，
     `eval` 返回 `OwnedValue`；更新文档、测试与 examples。
   - 验收：`cargo test --all-targets`（按新 API 修测试）；Miri `--lib` + `gc_roots`。
2. **A2 serde/JSON 环形与深度防御**（H5、§4.4）
   - `from_value` 预检 + `json_to_value` depth + 无条件公开 JSON API（若决定保持 feature
     gating 则修正文档与测试矩阵）。
   - 验收：环数组、129 层嵌套返回 `RangeError/InvalidOperation`，不栈溢出。
3. **A3 环境变量写入语义**（H2）
   - 推荐新增 `StoreEnv` 指令（MIR/bytecode/VM/验证器/Display 全链路），或至少编译期拒绝；
     同步 `Session::get_global` 可见性；补变量遮蔽测试。
4. **A4 闭包/捕获 lowering 修正**（H3）
   - 统一 identifier/call 解析，加 `has_captures` 标记，禁止 `CallDirect` 捕获函数。
5. **A5 验证器与 codegen 入口防御**（H6、H8，已完成部分见 §2）
   - `Stack` 帧窗口、操作数种类、`compile_module` verify、`generate_function` 状态复位、
     main/function id 映射、同名重载诊断。
6. **A6 GC panic 安全与 `invoke_script_sync` 恢复**（H10、§4.3）
   - 独立 mark epoch/panic guard；同步调用现场恢复；测试 + Miri/ASan。

### 阶段 B（P1：编译器前端与 MIR 清理）

1. **B1 类型检查补口**（§4.1）——**已完成**（`6a7c917`）：数组/Map/切片/call args/算术规则；
   与语言裁决同步更新 `README`/`AGENTS`/type_system 测试。注意这会拒绝一批以前漏检的程序（breaking）。
2. **B2 声明与模式诊断**——**部分完成**（`6a7c917`）：重复函数/参数/for 绑定、嵌套函数策略、
   or-pattern 预算、AST 深度 off-by-one 已做；`Type` 错误文案仍用 `{:?}`，统一 Display 与
   错误变体/span 未做。
3. **B3 SSA 部分定义与 MIR verifier 参数别名**（H7、§4.2）——**已完成**（`bde09fa`、`a843992`）。
4. **B4 去重 MIR 基础设施**——**已完成**（`a843992`）：统一 operand 遍历/CFG 分析，删 `ssa`
   手工 match 与 `cfg_simplify` 复制；`mir_inst_constants_mut` 在 `54d24c3` 补齐常量引用遍历。
5. **B5 pass 管线整理**——**已完成**：`func_index` 已删、每 pass 整模块 verify、ConstFold 只传播
   纯 Move；`const_compact`（`54d24c3`）回收死常量并重编号（MIR 常量池压缩；字节码池在 codegen
   按实际 String 常量构建）。固定点收敛已由 `run_to_fixed_point` 提供。
6. **B6 死代码清理**——**部分完成**（`7dc5025`/`4d6947c`）：`MirType`/`MakeMap`/`MirConstant::Byte`/
   `function_symbols` 已删；`uses_host`/`uses_environment_lookup` flags 仍只写不用，parser/grammar/
   lowering 死分支（如 `lowering.rs` 的 `unimplemented!` 分支、未消费 grammar 规则）未清理。

### 阶段 C（P2：API 表面与性能）

1. **C1 公共 API 整理**——**已完成**：导出/内部化、`register_native!` 路径（`3a437c0`）、
   `Script` 真正共享执行 / `&self` 可重复执行（`54d24c3`）、async 宿主 15 参、Tuple 统一、
   `OwnedValue` 长度/空语义、`u64` 溢出策略（`b0293fa`）。
2. **C2 GC/栈扫描性能**——**部分完成**：惰性槽对象（`7dc5025`）已完成；空闲 chunk 复用/截断、
   合并栈窗口扫描、复用 visited/worklist 仍未做（配合 benchmark `vm_benchmark` 与 treap 做
   劣化断言）。
3. **C3 `pcall` 一等化**（H9）与剩余标准库边界——**部分完成**：`pcall` 已完成（`502aebd`）；
   `to_precision` 语义（当前为定点小数位格式化而非有效数字）、`-0.0` 键区分、错误类别统一、
   `global_object`/`Continuation::Pcall` 无用字段清理仍未做。
4. **C4 文档与基线**——**已完成**：`docs/test-baseline.jsonl`、`README` 通过率（600 条）、
   `docs/TODO.md`、`docs/TESTING.md` 已刷新；`AGENTS.md` 已同步 GC/常量压缩/Script 契约。

---

## 6. 建议新增回归测试清单

- `tests/feature/consistency.rs`：已含本次切片边界与并行复制；后续加 env 赋值/读取、
  外层闭包调用、`let` 分支部分定义、`pcall(pcall, ...)`。
- `tests/feature/type_system.rs`：数组/Map/切片/call(args)/bool+bool/`"a"-"b"`/
  重复函数参数/or-pattern 深度预算（超限报编译错误）。
- `tests/feature/native.rs`：已有缺参/数组值搜索/格式化回归；后续加 `sort` NaN/跨类型、
  `to_precision`、`-0.0` 键、`fill/splice` 负区间。
- `tests/correctness/verifier.rs`：手工畸形 Module（`Stack` 越界、负 `AddC`、负 argc、
  `FieldSet` 读未写寄存器、`MakeEnum` 负 count）必须返回 `VerifyError` 而不是 panic。
- `tests/system/gc_observability.rs`：GC panic 恢复；低内存限制触发 GC（`with_memory_limit(64*1024)`
  分配垃圾时应 `collections > 0`）。
- `tests/system/host_driven.rs`：已更新 pending 约束；后续加 `run_blocking` 后继续 poll 完成。
- `tests/system/serde_interop.rs`：环数组/超深嵌套 `from_value` 错误；JSON API 在
  `--no-default-features` 下可用（若采纳无条件导出）。
- `tests/regression/`：新增 MIR/bytecode 验证器负例；golden 变更需在 PR 中说明原因。

---

## 7. 复现与验证命令

```bash
# 全量回归（当前基线）
cargo test --all-targets --no-fail-fast
cargo test --no-default-features
cargo test --features serde --all-targets
cargo clippy --all-targets -- -D warnings
cargo fmt -- --check

# 本次修复的手工复现
cargo run --example verify -- /tmp/swap.ev   # 需要合法 swap 脚本，见 §1.3
cargo test --test feature consistency
cargo test --test feature native
cargo test --test system host_driven
cargo run --example verify -- <脚本> --dump
```

补充验证建议（CI advisory 已有，重构阶段应定期跑）：
`cargo +nightly miri test --lib`（重点 `runtime::vm::gc::tests`）、ASan `gc_roots`、
`cargo test --test regression bytecode_golden`（更新 golden 后必须重新跑一次普通模式）。

---

## 8. 文件锚点速查

| 主题 | 位置 |
|---|---|
| 编译流水线 | `src/compiler.rs::compile_inner` |
| MIR 定义/操作数遍历 | `src/compiler/mir/{inst,module,builder,cfg,ssa,verify}.rs`、`pass/*` |
| 寄存器分配 / codegen | `src/compiler/regalloc.rs`、`src/compiler/mir/codegen.rs` |
| 字节码验证器 | `src/compiler/verifier.rs`（本次修复见 §2 #13/#14） |
| VM 主循环/帧/续体 | `src/runtime/vm.rs` |
| 内建方法 / 标准库 | `src/runtime/vm/{builtin,stdlib,native}.rs` |
| GC/根守卫 | `src/runtime/vm/{gc,root}.rs`、文档 `docs/GC-DESIGN.md` |
| 宿主 API | `src/runtime/{environment,owned,convert,host,serde_bridge,awaitable,json}.rs`、`src/script.rs`、`src/session.rs` |
| 类型系统 | `src/compiler/typing.rs`、`src/compiler/semantic.rs`、`src/compiler/lowering.rs` |
| 契约与约定 | `AGENTS.md`（唯一事实源）、`docs/TODO.md`、`docs/REFACTOR-LOG.md` |
