> **已归档（2026-12-21）**：文中「单一 MIR 主线已落地」的 rev2 描述已在归档前同步至 `AGENTS.md` 编译流水线章节；下文 HIR/SSA 迁移草案仅为历史记录，其中旧 IR 与桥接步骤已被实现取代。AOT 现状见 `docs/AOT-CRANELIFT-DRAFT.md`。

# evalit MIR 重构设计文档

> 状态：**单一 MIR 主线已落地（rev2, 2026-12-21）**
>
> 当前实现（覆盖下文历史草案中的 Step 1–4）：
> ```text
> parser → AST → semantic/typecheck
>   → ASTLower(MirBuilder) 直接构造 MirModule（唯一 IR）
>   → mir::ssa（MIR 上支配树版本化 / block params phi / 边实参 / 参数 / flags）
>   → verify_mir → optimize_mir（const_fold / cfg_simplify / dce 固定点）
>       ├→ mir::codegen（MirCodegen 直接消费 MIR → bytecode::Module → 字节码 verifier → VM）
>       └→ mir::aot（Cranelift 预留：AotCapabilities / validate_aot_subset / AotBackend）
> ```
> 迁移结果：
> - **已删除**旧 HIR/SSA IR（`compiler/ir.rs`、`compiler/ir/*`，含 `IrUnit`/`ControlFlowGraph`/`Instruction`/`SSABuilder`）、旧 bytecode `compiler/codegen.rs`、MIR→legacy 桥接 `mir/legacy.rs` 与旧 `lower_ir_unit` / `verify_phi_arguments`。
> - **bytecode 后端没有自己的第二套 IR**：新增 `mir::cfg` 仅做 MIR 的 CFG 分析与块布局；`RegAlloc` 直接消费 `MirFunction` 计算 liveness；`MirCodegen` 直接遍历 MIR 生成字节码；`Module.debug_instructions` 存 MIR 文本调试信息。
> - `MirBuilder` 在终结符后自动封块；`mir::ssa` 先裁剪不可达块，再在 MIR 上做 pruned SSA，边实参缺失明确报错。
> - MIR 操作数 `MirOperand` 支持 SSA 值 / 内联常量 / 函数引用；静态名字（环境变量名、属性名、字段名、struct/enum 标签、trap 消息、宿主方法名）使用 `MirConstantId`。Trap 只保留终结符形态。
> - Cranelift 预留入口为 `src/compiler/mir/aot.rs`：只做能力集校验与 `AotBackend`/`CraneliftBackend` 接口占位，不引入 `cranelift-*` 依赖；未来直接消费 MIR 降 CLIF，不复用 regalloc/bytecode 约定。
> - bytecode golden 已因上游 MIR 优化与死指令裁剪有意更新；全集回归（含 serde / no-default-features / GC stress）通过。
> - 已知保留项：`MirType` 仍仅作模型占位（v0 动态语义保守），SourceSpan 暂为 `None`。
>
> 说明：下文第 1 节起是早期从 HIR/SSA→MIR 迁移的设计草案，其中关于旧 IR 与桥接的步骤已被上面 rev2 的实现取代；后端无关的 MIR 规范、效果/优化安全规则与验收标准仍然有效。
>
> 目标：在脚本前端与 bytecode / Cranelift 两个后端之间使用后端无关的 MIR
> 适用范围：编译器中端重构 + bytecode 后端 + Cranelift AOT 后端接入
> 最后更新：2026-12-21

---

## 0. 文档目的与交接说明

这份文档用于让接手者独立完成一版 **MIR 实验实现**，并最终能够：

1. 把现有 `ASTLower → IrUnit(SSA) → Codegen(bytecode)` 拆成：
   ```text
   ASTLower → HIR/SSA → MIR → MIR optimize ─┬→ bytecode backend
                                             └→ Cranelift backend
   ```
2. 保证 bytecode 语义、确定性、golden、GC 压力、护栏测试全部不回退；
3. 为 Cranelift AOT 提供一个后端无关、带效果标注、可做类型特化的输入。

阅读顺序建议：

1. 第 1 节了解当前代码边界与约束；
2. 第 2–4 节确定 MIR 设计；
3. 第 5–6 节实现 HIR→MIR 与 MIR pass；
4. 第 7 节做 bytecode 后端迁移（先保证解释器不回退）；
5. 第 8 节做 Cranelift 实验后端；
6. 第 9–13 节按迁移步骤、测试策略和验收标准推进。

**重要原则：先做可验证的 MIR 数据模型和 lossless 桥接，再做优化和 Cranelift。不要一开始同时重写所有 codegen。**

---

## 1. 背景与现状分析

### 1.1 当前编译流水线

入口在 `src/compiler.rs::compile_inner`：

```text
parse_file
  → TypeContext::check_type_def
  → SemanticAnalyzer::analyze_program
  → TypeChecker::check_program
  → ASTLower::lower_program → IrUnit
  → SSABuilder::convert_to_ssa (主 CFG + 每个函数 CFG)
  → verify_phi_arguments
  → Codegen::generate_code (主 CFG + 每个函数 CFG)
  → 拼装 bytecode::Module
  → verifier::verify
```

关键类型：

- `src/compiler/ir.rs`：`IrUnit`、`IrFunction`、`FuncSignature`
- `src/compiler/ir/instruction.rs`：`Instruction`、`Value`、`Variable`、`BlockId`、`MethodTarget`
- `src/compiler/ir/cfg.rs`：`ControlFlowGraph`、`Block`、`ControlFlowGraph::emit`
- `src/compiler/ir/ssabuilder.rs`：`SSABuilder::convert_to_ssa`
- `src/compiler/codegen.rs`：`Codegen::generate_code`，逐条 `Instruction` 翻译成 `Bytecode`
- `src/compiler/regalloc.rs`：固定栈槽 + 块内寄存器缓存 + 块边界 spill/restore
- `src/bytecode.rs`：`Module`、`Opcode`、`Operand`、`Register`、`FunctionId`、`ConstantId`

### 1.2 当前 IR 已经具备的部分

当前 IR 经过 `SSABuilder` 后已经具备：

- SSA 变量；
- CFG 块；
- 用 **block params** 表达 phi（`Block.params` + `Jump/BrIf.args`）；
- 显式终结符：`Return`、`Jump`、`BrIf`、`Halt`、`Trap`；
- 函数/闭包/环境加载、动态对象操作、迭代、await 等语义表达；
- 与 bytecode 的映射已经经过现有测试验证。

这部分适合作为 **HIR/SSA IR** 保留。

### 1.3 当前 IR 与 bytecode 的耦合点（需要解除）

| 耦合物 | 位置 | 影响 |
|---|---|---|
| `UnaryOp`/`BinaryOp` 直接携带 `bytecode::Opcode` | `ir/instruction.rs` | MIR 会被字节码指令集绑死 |
| `Value::Constant`、`Value::Function`、`to_operand()` | `ir/instruction.rs` | 依赖 `ConstantId`/`FunctionId`/bytecode `Operand` |
| `MethodTarget::Builtin(BuiltinMethod)` | `ir/instruction.rs` | 依赖 VM 的 builtin 方法枚举与 id 布局 |
| `CallNative` / `LoadEnv` 等 runtime 调用语义直接进 IR | `ir/instruction.rs` | 后端边界不清晰 |
| `Codegen` 解构每个 `Instruction` 直接生成 `Bytecode` | `codegen.rs` | 无法换后端 |
| `RegAlloc::arrange(&ControlFlowGraph, &BlockLayout)` | `regalloc.rs` | 直接消费旧 `Instruction` 和 `Instruction::defined_and_used_vars()` |
| `debug_instructions` 保存 `Instruction` 供 dump | `bytecode.rs` / `codegen.rs` | debug 信息也应成为 MIR 元数据 |
| `MakeClosure` capture 通过栈参数传递 | `codegen.rs` | 后端 ABI 细节混在语义 IR 中 |

结论：**不能直接把当前 `Instruction` 改名成 MIR**。需要新增一层真正后端无关的 MIR。

### 1.4 必须保持的现有约束

实现 MIR 过程中必须遵守：

- **确定性**：仓库明确要求跨进程编译产物确定性；`HashMap`/`HashSet` 迭代顺序不得进入 MIR id、块布局、pass 结果、constant 顺序。优先 `BTreeMap`/`BTreeSet`，或显式排序。
- **bytecode golden**：`tests/golden/bytecode/` 有 8 份快照；`tests/regression/bytecode_golden.rs` 会比对。MIR→bytecode 若改变布局/常量顺序，必须明确是有意变更并走 `EVALIT_UPDATE_GOLDEN=1`，先用差分验证语义。
- **GC 精确根**：`EVALIT_GC_STRESS=1` 必须通过；不能漏 root。
- **栈预算**：`tests/system/stack_usage.rs` 钉死 128KB 栈预算；不要破坏 `State.data_stack` 堆上分配、不要增加大栈上临时数组。
- **Send future**：`VM::run_async` 必须保持 `Send`。
- **结构体/枚举/Table/Spawn/Pcall** 等新语义必须保留，不能为重构裁剪。
- **ADR/历史决策**：
  - 用户已明确保留 `regalloc + reg/stack` 模式，不走 `FrameSlots` 全内存驻留；bytecode 后端继续使用。
  - 暂不实现完整 `try/catch` 异常；`pcall` 目前是 runtime 内建同步保护调用，MIR 需保留其语义边界。
  - 脚本任务调度器已存在（`spawn` + 多 `State` 上下文）；AOT 异步挂起另行处理，不阻塞 MIR 先行。

---

## 2. 目标与非目标

### 2.1 目标

1. 引入 MIR 数据模型：SSA、后端无关、带值类型/类别、效果标记、源位置；
2. 提供 `HIR/SSA → MIR` lowering，语义等价覆盖当前全部语言特性；
3. 提供 MIR verifier；
4. 提供 MIR 级公共优化 pass 管线；
5. bytecode 后端迁移为消费 MIR，同时保留现有 regalloc 不变量；
6. 为 Cranelift 后端提供清晰接入接口（第一阶段仅同步子集即可）；
7. 全过程可增量提交，每一步有测试门槛和回退路径。

### 2.2 非目标（本轮实验实现不做）

- 不同时重写前端 parser / semantic / typing；
- 不把现有 `regalloc.rs` 改成 Cranelift 寄存器分配（Cranelift 自管）；
- 不在 v0 实现 native AOT 的完整 async/await/协程状态机；
- 不要求第一版 MIR pass 达到生产级优化器；能正确 folding/DCE/CFG simplify 即可；
- 不实现异常 `try/catch` 语法；
- 不改变脚本语言语义（除非明确的 bug 修复）。

### 2.3 v0 实验实现推荐范围

建议第一版目标：

```text
HIR/SSA → MIR → MIR verifier/Display
                 ├→ MIR → legacy IR round-trip bridge → 现有 bytecode codegen（验证无损）
                 └→ MIR → 基础 pass（常量折叠 + DCE + CFG 简化）
```

完成无损桥接 + pass 语义安全后，再做 MIR bytecode backend 与 Cranelift backend。

---

## 3. 目标总体架构

```text
AST
 │  parser + semantic + typing
 ▼
HIR / 现有 SSA IR（保持现有语言语义）
 │  HIR 优化（轻量，可选：常量折叠/分支简化）
 ▼
MIR lowering（后端无关化）
 │
 ▼
MIR (SSA CFG)
 │  MIR 优化管线（确定性 pass manager）
 ├─────────────────────────────┐
 ▼                             ▼
bytecode backend               Cranelift backend
(MIR → regalloc → bytecode)    (MIR → CLIF → object → 薄 runtime 链接)
```

对现有 `Compiler` 的建议公开/内部接口：

```rust
// 现有公开 API 不变
pub fn compile(script: &str, env: &Environment) -> Result<Arc<Module>, CompileError<'_>>;

// 新增内部/实验入口
pub(crate) fn compile_to_hir(...) -> Result<IrUnit, ErrorKind>;
pub(crate) fn lower_hir_to_mir(unit: &IrUnit) -> Result<MirModule, ErrorKind>;
pub(crate) fn optimize_mir(module: &mut MirModule) -> Result<(), ErrorKind>;
pub(crate) fn verify_mir(module: &MirModule) -> Result<(), mir::VerifyError>;
```

bytecode 后端重构期间，可保留：

```rust
compile_inner_legacy(...) // 旧 HIR→bytecode 路径，用于差分
compile_inner_mir(...)    // 新 HIR→MIR→bytecode 路径
```

通过环境变量或编译期开关选择路径，直到差分验证完成。

---

## 4. MIR 规范

### 4.1 设计原则

1. **SSA + CFG + block params**：延续现有 phi 表达；
2. **后端无关**：MIR 不出现 `bytecode::Opcode`、`Operand`、`Register`、`Rsp/Rbp`、栈槽偏移、Cranelift 类型；
3. **显式动态语义**：动态对象操作保留为 MIR 操作，由后端决定降为 VM opcode 或 runtime helper；
4. **显式效果**：每条指令/调用带 `may_throw`、`may_gc`、`may_suspend`、`is_pure` 等效果信息；
5. **可优化**：值带 value kind/type 信息；纯标量操作可折叠/特化；动态操作可按效果保守处理；
6. **可追溯**：每条指令保留 `SourceSpan`/调试位置，供运行时错误与 AOT 调试映射；
7. **确定性**：所有集合和 pass 输出顺序确定，避免 `HashMap` 进入语义；
8. **能力可降级**：MIR 可表达 `Await`/`Spawn` 等挂起效果，但后端可以声明不支持并在编译期报明确错误。

### 4.2 模块划分建议

新增：

```text
src/compiler/mir.rs               // 模块导出 + 文档
src/compiler/mir/ids.rs           // MirFunctionId / MirBlockId / MirValueId / MirConstantId
src/compiler/mir/module.rs        // MirModule / MirFunction / MirBlock / MirSignature
src/compiler/mir/inst.rs          // MirInst / MirTerminator / MirBinOp / MirUnaryOp / MirType / Effects
src/compiler/mir/lower.rs         // HIR/SSA -> MIR
src/compiler/mir/verify.rs        // MIR verifier
src/compiler/mir/display.rs       // 稳定文本 dump（测试/golden）
src/compiler/mir/pass/mod.rs      // pass manager
src/compiler/mir/pass/const_fold.rs
src/compiler/mir/pass/dce.rs
src/compiler/mir/pass/cfg_simplify.rs
...
```

bytecode 后端适配：

```text
src/compiler/bytecode_backend/...  // 或保留 codegen.rs 内逐步迁移
```

Cranelift（后续实验）：

```text
src/compiler/aot/...               // 独立模块，不污染 Mir 定义
```

### 4.3 基础 ID 与模块结构

建议类型（示意，名称可调整，但语义保持一致）：

```rust
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct MirFunctionId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct MirBlockId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct MirValueId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct MirConstantId(pub u32);

#[derive(Debug, Clone)]
pub struct MirModule {
    pub functions: Vec<MirFunction>,
    pub constants: Vec<MirConstant>,
    pub main: MirFunctionId,
    /// 命名函数/入口的稳定映射（便于错误信息与 AOT 导出）
    pub function_symbols: BTreeMap<MirFunctionId, String>,
}

#[derive(Debug, Clone)]
pub struct MirFunction {
    pub id: MirFunctionId,
    pub name: Option<String>,
    pub params: Vec<MirValueId>,
    pub value_types: BTreeMap<MirValueId, MirType>,
    pub blocks: Vec<MirBlock>,
    pub entry: MirBlockId,
    pub flags: MirFunctionFlags,
}

#[derive(Debug, Clone)]
pub struct MirBlock {
    pub id: MirBlockId,
    pub params: Vec<MirValueId>,
    pub insts: Vec<MirInst>,
    pub terminator: MirTerminator,
}

#[derive(Debug, Clone, Default)]
pub struct MirFunctionFlags {
    pub has_await: bool,
    pub has_spawn_or_suspend: bool,
    pub uses_host: bool,
    pub uses_environment_lookup: bool,
}
```

**注意**：`MirFunction.blocks` 建议用 `Vec<MirBlock>` 并按 `MirBlockId` 索引，或 `BTreeMap`；但所有输出（Display/snapshot/后端布局）必须按确定顺序。

### 4.4 常量与符号

不要把 `bytecode::Constant` / `ConstantId` 直接作为 MIR 的公共类型。建议 MIR 自己的常量：

```rust
pub enum MirConstant {
    Null,
    Bool(bool),
    Int(i64),
    Float(f64),
    Char(char),
    String(String),          // 或 Arc<str>，但需稳定比较/序列化策略
    // 必要时：Unit、FunctionRef 等，函数引用尽量走 MirInst/符号而不是常量池
}
```

要求：

- 常量去重顺序必须确定（保持首次出现或排序策略，测试快照确认）；
- `f64` 的 NaN/-0.0 位模式需在 `Eq/Hash` 上明确定义（可参考现有 `Primitive` 用 `to_bits()`）；
- 字符串在 MIR 保持拥有内容，AOT runtime 初始化时再转 runtime 字符串对象；
- 命名函数/静态调用用 `MirFunctionId`；动态环境变量使用明确的 `MirSymbol`/字符串常量，不要裸 `Value::Constant` 混用。

### 4.5 值模型与类型

MIR 的 value 是 SSA 定义（参数、块参数、指令结果）。建议区分“静态已知值类别”和“动态值”：

```rust
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum MirType {
    Unit,
    Never,       // Trap / 无返回
    Bool,
    Int,
    Float,
    Char,
    String,
    Array,
    Map,
    Table,
    Struct(String), // 或 TypeId，需确定
    Enum(String),
    Function,
    Dynamic,        // 任意 Value，需要 runtime 检查/分派
    Unknown,        // 类型信息暂缺，优化时按 Dynamic 处理
}
```

实现建议：

- v0 保守：只有明确由 AST/TypeChecker 确定的字面量/表达式给具体类型，其余 `Dynamic`/`Unknown`；
- 不要为了 MIR 重构先重写 TypeChecker；先用保守映射，后续加 type refinement pass；
- `MirValueId` 的每个值都应有一条定义（函数参数/块参数/指令结果），verifier 检查；
- 不要在 MIR 中使用 `bytecode::Primitive` 作为指令操作数类型。

### 4.6 指令集草案

MIR 指令应覆盖当前 `Instruction` 全部语义，但抽象成后端无关操作。建议按语义分组：

```rust
pub struct MirInst {
    pub kind: MirInstKind,
    pub effects: Effects,
    pub span: Option<SourceSpan>,
}

pub struct Effects {
    pub may_throw: bool,
    pub may_gc: bool,
    pub may_suspend: bool,
    pub is_pure: bool,
}
```

```rust
pub enum MirInstKind {
    // ---- 值/环境/闭包 ----
    LoadArg { dst: MirValueId, index: usize },
    LoadConst { dst: MirValueId, constant: MirConstantId },
    LoadEnv { dst: MirValueId, name: MirValueId }, // name 一般是 string const
    LoadCapture { dst: MirValueId, index: usize },
    MakeClosure { dst: MirValueId, func: MirFunctionId, captures: Vec<MirValueId> },

    // ---- 标量/通用算术 ----
    Unary { op: MirUnaryOp, dst: MirValueId, src: MirValueId, kind: ScalarKind },
    Binary { op: MirBinaryOp, dst: MirValueId, lhs: MirValueId, rhs: MirValueId, kind: ScalarKind },

    // ---- 调用 ----
    CallDirect { dst: MirValueId, func: MirFunctionId, args: Vec<MirValueId> },
    CallIndirect { dst: MirValueId, callable: MirValueId, args: Vec<MirValueId> },
    CallNative { dst: MirValueId, func: MirValueId, args: Vec<MirValueId> },
    CallMethod {
        dst: MirValueId,
        object: MirValueId,
        target: MirMethodTarget,
        args: Vec<MirValueId>,
    },

    // ---- 动态对象/结构操作 ----
    PropertyGet { dst: MirValueId, object: MirValueId, property: MirValueId },
    PropertySet { object: MirValueId, property: MirValueId, value: MirValueId },
    IndexGet { dst: MirValueId, object: MirValueId, index: MirValueId },
    IndexSet { object: MirValueId, index: MirValueId, value: MirValueId },

    // ---- 集合/ADT ----
    MakeArray { dst: MirValueId },
    ArrayPush { array: MirValueId, value: MirValueId },
    MakeMap { dst: MirValueId },
    MakeTable { dst: MirValueId },
    MakeSlice { dst: MirValueId, object: MirValueId, range: MirValueId },
    MakeStruct { dst: MirValueId, name: MirValueId },
    MakeStructField { object: MirValueId, field: MirValueId, value: MirValueId },
    MakeEnum { dst: MirValueId, tag: MirValueId, fields: Vec<MirValueId> },
    TypeTag { dst: MirValueId, object: MirValueId },
    EnumField { dst: MirValueId, object: MirValueId, index: usize },
    MakeRange { dst: MirValueId, op: MirRangeOp, begin: Option<MirValueId>, end: Option<MirValueId> },

    // ---- 迭代 ----
    MakeIterator { dst: MirValueId, src: MirValueId },
    IterateNext { item: MirValueId, has_next: MirValueId, iter: MirValueId },

    // ---- 挂起/异步 ----
    Await { dst: MirValueId, promise: MirValueId },
    Trap { message: MirValueId },
}
```

终结符：

```rust
pub enum MirTerminator {
    Jump { target: MirBlockId, args: Vec<MirValueId> },
    BrIf {
        cond: MirValueId,
        true_block: MirBlockId,
        false_block: MirBlockId,
        true_args: Vec<MirValueId>,
        false_args: Vec<MirValueId>,
    },
    Return { value: Option<MirValueId> },
    Trap { message: MirValueId }, // 也可统一放 terminator
    Unreachable,
}
```

设计说明：

- **`MirBinaryOp`/`MirUnaryOp` 独立枚举**：不要直接复用 `bytecode::Opcode`。bytecode 后端再把 `Add` 映射到 `Opcode::Addx` 等；Cranelift 后端可对 `kind == Int` 内联原生加法，否则走 runtime helper。
- **动态操作保留高层语义**：如 `IndexGet`、`MakeTable`、`CallMethod`，让 bytecode 后端直接映射现有 opcode，而 AOT 后端选择 helper 或内联路径。
- **`MirMethodTarget` 也应是 MIR 自己的类型**：例如 `Builtin(BuiltinMethodKey)` / `Host(MirConstantId)`；不要让 MIR 对外直接暴露 `crate::runtime::vm::builtin::BuiltinMethod` 作为唯一表达（可在 lower 阶段解析并映射，保证 MIR 可 display/调试/测试）。
- **`Trap` 位置**：当前 IR `Trap` 是终结符；MIR 中建议归入 terminator；如果某些后端需要把它作为指令，可在 lowering 转换。
- **`Halt`**：主脚本自然结束。MIR 主函数用 `Return{value: None}` 或单独 `Halt` 表示均可；建议主函数 `Return` 表示显式 return，`Halt` 仅作为无返回结束语义或统一成 `Return None`，由 bytecode 后端生成 `Halt` 对应主入口。需在 lowering 规则固定并测试。
- **`Move`**：SSA 后可以减少/消除；但为了 HIR→MIR 1:1 桥接和调试，MIR 可暂时保留 `Move` 或在 lower 阶段消除并验证。
- **`CallNative`**：当前用于调用环境里的 native/builtin 函数（含 `pcall`、`spawn` 等内建）；MIR 保留为调用类别，runtime 解析目标。AOT 后端可把它降为 runtime helper 调用。
- **源位置**：`SourceSpan` 应为 MIR 独立类型或引用现有 AST span，必须支持字节偏移；MIR pass 移动/删除指令时保留原 span，合并新指令时取主导操作数 span 或调用点 span。

### 4.7 当前 `Instruction` → MIR 映射表

这是 HIR→MIR lowering 的检查清单：

| 当前 Instruction | MIR 对应 | 备注/效果 |
|---|---|---|
| `LoadArg { dst, index }` | `LoadArg` | pure |
| `LoadConst { dst, const_id }` | `LoadConst { constant }` | 常量从旧 `Constant` 转 MIR 常量；不透明/对象常量需定义处理 |
| `LoadEnv { dst, name }` | `LoadEnv` | may_throw（未知变量）、may_gc? 读取环境不分配，但宿主 deferred 可能已物化；标 may_throw |
| `LoadCapture` | `LoadCapture` | pure |
| `MakeClosure` | `MakeClosure` | may_gc（分配函数对象） |
| `Move` | `Move` 或消除 | pure |
| `UnaryOp { op, dst, src }` | `Unary { op: MirUnaryOp, ... }` | `Not/Neg/Len`；`Len` may_throw（类型错误） |
| `BinaryOp { op, dst, lhs, rhs }` | `Binary { op: MirBinaryOp, ... }` | 算术/比较/逻辑；除零、类型错误等 may_throw；`kind` 由类型分析/默认 Dynamic |
| `Await { promise, dst }` | `Await` | `may_suspend=true, may_throw=true`（promise 失败）；函数 flags.has_await=true |
| `Call { func, args, result }` | `CallDirect` | 函数 id 静态化；may_throw/may_gc 视被调函数，先保守 true |
| `CallEx { callable, args, result }` | `CallIndirect` | may_throw/may_gc=true |
| `CallNative { func, args, result }` | `CallNative` | 目标仍为 runtime 值；may_throw/may_gc=true |
| `MethodCall { object, target, args, result }` | `CallMethod { target: MirMethodTarget }` | target 从 `MethodTarget` 转换；may_throw/may_gc=true |
| `PropertyGet` | `PropertyGet` | may_throw（host 属性可能失败/缺方法）、may_gc? 保守 true |
| `PropertySet` | `PropertySet` | may_throw=true |
| `IndexGet` | `IndexGet` | may_throw=true |
| `IndexSet` | `IndexSet` | may_throw=true |
| `MakeArray` | `MakeArray` | may_gc=true |
| `ArrayPush` | `ArrayPush` | may_gc=true？追加可能扩容；保守 true；may_throw |
| `MakeMap`/`MakeTable` | `MakeMap`/`MakeTable` | may_gc=true |
| `MakeSlice` | `MakeSlice` | may_throw/may_gc=true |
| `MakeStruct` | `MakeStruct` | may_gc=true |
| `MakeStructField` | `MakeStructField` | may_gc=true? 只写字段；保守 true |
| `MakeEnum` | `MakeEnum` | may_gc=true |
| `TypeTag` | `TypeTag` | pure |
| `EnumField` | `EnumField` | may_throw（越界/类型） |
| `Trap` | terminator `Trap` | may_throw/终止 |
| `MakeIterator` | `MakeIterator` | may_gc=true, may_throw=true（不可迭代） |
| `IterateNext` | `IterateNext` | may_gc? 迭代器可能分配值/元组；保守 true, may_throw |
| `Return` | terminator `Return` | - |
| `BrIf` | terminator `BrIf` | 条件 truthiness 语义保留；条件值 Dynamic/Bool |
| `Jump` | terminator `Jump` | - |
| `Halt` | 主函数终结 `Return{None}`/`Halt` | 统一策略后固定 |
| `MakeRange` | `MakeRange` | may_throw? 范围构造通常不抛；可 pure？保守 may_gc=true（若后续 range 对象分配） |

**规则**：v0 的副作用标记可以**保守**（多标 may_throw/may_gc），后续再精细化；不能少标导致优化器错误消除副作用。

### 4.8 MIR Verifier 规格

`mir::verify` 在 lowering 后、每个 MIR pass 后、以及后端消费前运行。至少检查：

1. 主函数 id 存在；函数 id 唯一；函数表的 `functions[id]` 与 id 一致；
2. 每个函数有合法 entry block；每个 block id 有效且唯一；
3. 所有 `MirValueId` 定义唯一（函数参数、block 参数、指令 dst），且使用处有定义；
4. SSA 支配性：定义支配所有使用（可复用/参考 `SSABuilder` 的支配关系，或在 MIR 自己实现）；
5. block params 与每条前向边（Jump/BrIf args）数量一致；没有已淘汰的幽灵前驱边；
6. 每条 path 以 terminator 结尾；不会写出第二个 terminator；
7. `MirType` 基本一致性（如 Condition 应为 Bool/Dynamic/Unknown；静态 Int 算术类型合法）；
8. 指令引用的 `MirConstantId`、`MirFunctionId`、block id 都在范围内；
9. `Effects` 合法：`is_pure=true` 时不得同时 `may_throw/may_gc/may_suspend` 为 true（可定义约束）；
10. `has_await` / `has_spawn_or_suspend` flags 与函数体内 `Await` 等一致（或至少不漏报）；
11. 常量值中 NaN/float 不违反 MIR 自己的 Eq/Ord 规则；
12. 函数调用参数数量与目标函数签名（若 MIR 保留签名的参数个数）一致；
13. 所有 span/metadata 的引用仍在函数/模块范围内。

错误类型独立 `MirVerifyError`，映射到 `ErrorKind::Verify("MIR: ...")`；错误信息需包含函数名/block id/处理方便定位。

---

## 5. HIR/SSA → MIR Lowering 设计

### 5.1 输入输出边界

输入：已经 `SSABuilder::convert_to_ssa()` 的 `IrUnit`（主 CFG + 每个 `IrFunction` CFG）。  
输出：`MirModule`（主函数 + 每个函数）。

不要依赖旧 `Module` / bytecode 常量池；MIR lowering 直接从 `IrUnit.constants` 和 `Instruction` 构造自己的常量与函数表。

### 5.2 映射策略

- **值映射**：每个旧 `Value::Variable(v)` 映射到唯一 `MirValueId`；旧 `Value::Primitive(p)` 映射为 MIR 常量或内联常量；旧 `Value::Constant(id)` 映射为 MIR 常量 id；旧 `Value::Function(id)` 映射 `MirFunctionId`；旧 `Value::Block(id)` 映射 `MirBlockId`。
- **变量表**：为每个函数维护 `BTreeMap<Variable, MirValueId>`；块参数也要在当前 block 内建立参数映射（旧 SSA 的 block params 是 `Variable`）。
- **块参数**：旧 `Block.params()` → MIR block params；`Jump { dst, args }` / `BrIf { true_blk, false_blk, true_args, false_args }` 转换为对应 MIR terminator args。arg 顺序必须严格保持一致（这是旧 SSA phi 的正确性基础）。
- **主 CFG**：映射为 `MirFunction`（主脚本入口），保留 `Halt`/`Return` 语义；`FunctionId` 的 id 编号映射到 `MirFunctionId`，确保 existing `symtab` 的偏移无关，AOT 导出函数表稳定。
- **常量**：
  - 旧 `Constant` 中可能含 `Primitive`、字符串等，转成 `MirConstant`；
  - 如果旧常量池有对象/特殊常量（见 `src/bytecode.rs::Constant` 定义），必须显式列出转换规则或拆分到特殊 runtime 初始化；
  - 字符串/浮点 NaN 的特殊处理见 4.4。
- **环境/宿主**：`LoadEnv` 保持按名查找语义；MIR 中 name 作为 `MirValueId`（字符串常量）或 `MirSymbol`。MIR verifier 检查 name 是 string const 或 Dynamic 合法。
- **方法调用**：
  - 旧 `MethodTarget::Builtin(m)` → `MirMethodTarget::Builtin(MirBuiltinMethod)`（或稳定 `u32` key）；
  - 旧 `MethodTarget::Host(ConstantId)` → `MirMethodTarget::Host(MirConstantId)`；
  - 保证 MIR 不直接依赖 bytecode `ConstantId`/`BuiltinMethod` 布局；可在 `mir::lower` 做一层映射表，bytecode backend 再映射回原 id。
- **闭包 capture**：保持顺序和 index；`MakeClosure` 的 captures 列表在 MIR 中是 `Vec<MirValueId>`；`LoadCapture.index` 直接保留。
- **Call/CallEx/CallNative/MethodCall**：参数与 result 顺序不变；`Call { func: Value::Function(id), ... }` 可以降为 `CallDirect`；如果 func 是其他 Value 且确实动态可调用，保持 `CallIndirect`/`CallNative` 区分需按 lowering 现状精确定义（不要改变现有分派行为）。
- **`UnaryOp`/`BinaryOp`**：把 bytecode `Opcode` 转成 MIR `MirUnaryOp`/`MirBinaryOp`；无法识别的 opcode 在 v0 直接返回编译错误（或保留 `MirRawOp` 过渡，但不建议长期）。
- **效果标记**：按 4.7 表生成；v0 保守标记；若旧 IR 无法知道精确效果则 `may_throw/may_gc/may_suspend` 按操作类型设 true。
- **源 span**：旧 HIR 当前很多指令本身不带 span（需要从 AST lowering 补传或从 `Lowering` 上下文记录当前表达式 span）。v0 优先保留已有可得的 span；缺失用 `None` 并在后续补充；不能伪造错误位置。

### 5.3 无损桥接（实验关键）

为了快速验证 MIR lowering 不丢语义，先实现一个实验用的：

```text
MIR → legacy IrUnit → existing bytecode Codegen → Module
```

要求：

- 对全部现有测试脚本，`legacy pipeline` 与 `MIR bridge pipeline` 产生的运行结果/错误类别一致；
- 可以比较调试 dump（block/inst 数量、常量语义）但不必要求字节码 byte-for-byte 一致，直到真正迁移 bytecode backend；
- 该桥接只为过渡，不要把逆向 lowering 变成永久架构依赖。

---

## 6. MIR 优化管线

### 6.1 Pass 管理

Pass manager 要求：

- 显式固定顺序；
- 每个 pass 只修改函数/模块，返回 `Changed(bool)`；
- 每轮 pass 后可选运行 MIR verifier（debug/测试模式全开；release 可配置）；
- 固定点 pass（如 DCE/CFG simplify）设置最大迭代次数，避免 bug 死循环；
- 所有遍历/集合使用确定性顺序（`BTreeMap`/`BTreeSet`/Vec 索引）。

建议首版顺序：

```text
1. normalize / copy cleanup
2. constant folding & algebraic simplify
3. SCCP（可选，首版可简化为局部常量传播）
4. copy propagation / coalescing（可选）
5. CFG simplify（不可达块、空块、分支简化）
6. DCE
7. repeat 2–6 to fixed point (bounded)
```

### 6.2 各 pass 的语义安全规则

#### 常量折叠

只折叠：

- 纯标量整数/浮点/布尔/字符/字符串比较与算术；
- 无错误风险的操作（如 `1 + 2`）；
- **必须保留原语义错误**：如整数除零、溢出处理、浮点 NaN/Inf 规则、负数/类型错误不能折叠成不同结果。

不折叠：

- 可能触发 runtime 错误、分配、GC、`pcall` 边界、`await` 的操作；
- 动态类型不确定的 `Binary`；除非 `kind` 明确为静态标量且语义已定义。

#### 代数化简

- `x + 0`、`x * 1` 等只有在静态类型/语义确保不会改变错误（如浮点 -0.0、NaN、字符串拼接、动态重载等）时才能做；
- 首版建议只做最保守的标量规则，或先不做。

#### Copy propagation / coalescing

- `Move dst, src` 可缩短使用链，但必须保持 block param/phi 的前向边数量和顺序；
- 如果删除 `Move`，确保 `defined_and_used` 计算和后端/verifier 一致。

#### DCE

- 删除无副作用且结果未被使用的值指令；
- 判定依据 `Effects`：`is_pure && !may_throw && !may_gc && !may_suspend` 且无用户；
- 保留 terminator、分支条件依赖、trap/guard、函数入口/block params 所需；
- DCE 后重新计算 `defined_and_used` / Liveness；保持值 id 的确定性（可保留空洞，不重编号以免破坏调试/差分；或不影响输出的重编号需稳定）。

#### CFG simplify

- 删除不可达 block；
- 合并只有一个前驱且无参数的块（小心 block params 的实参重写）；
- 简化恒真/恒假分支；
- 不能破坏 `BrIf` 两条边的 block args 对称性；
- 首版不急着做复杂 jump threading。

#### CSE / LICM / Inlining（后续）

- CSE 只对 `is_pure` 且确定性操作；
- LICM 不能跨 `may_throw/may_gc/may_suspend`；
- Inlining 要保留调用方求值顺序和错误边界；不能跨 `pcall` 边界；`await` 函数不建议在 v0 内联；
- 跨函数优化需要全局/模块 pass 管理器；v0 只做单函数内优化。

### 6.3 观察到的语义约束

- 当前脚本对 `Null`/truthiness/动态类型有运行时规则；MIR 优化不得把动态值错误当静态标量；
- `pcall` 目前是 native 内建、内部使用 VM 重入调用；在 MIR 层面它表现为 `CallNative` 等调用，优化器必须把它当作有副作用/错误捕获边界；
- `spawn` 也是 native 内建，当前创建脚本任务；MIR 中可能只是 `CallNative` 到环境函数，优化器同样保守处理，不能删除或随便移动；
- `await` 是 `may_suspend` 指令，所有 CFG/GC/内联优化必须把它当屏障；
- `step_limit/timeout/memory_limit` 的护栏目前由 VM 执行循环插入；AOT 后端后续要按 MIR 循环/调用插入 runtime tick，MIR 优化不能删除循环回边检查（后续在 MIR 或 AOT lowering 显式生成 guard 指令/效果）。

---

## 7. Bytecode 后端迁移设计

### 7.1 目标

bytecode 后端仍输出现有 `Module`/`Bytecode`/`Opcode`，由现有 VM 执行，行为与测试不回归。

不变量必须保持（参见 `src/compiler/regalloc.rs` 文件头）：

1. 每个变量一个固定栈槽；
2. 寄存器只是块内副本，块入口清空，块出口 `spill_all_bound`；
3. 块参数交接由 block 边写栈槽 + `invalidate` 完成；
4. `alloc` 返回动作列表按序发射；
5. 同一条指令内已分配操作数寄存器进入 `locked`；
6. 无专用 `Rv`，`RETURN_REGISTER = R0`；调用点 `spill_return_register`，`alloc_def` 避免 Restore 覆盖 R0；
7. 四类调用序列（`gen_call`/`gen_call_ex`/`gen_call_native`/`gen_prop_call`）保持正确栈清理。

### 7.2 迁移方式

推荐两段式：

#### 阶段 A：MIR → legacy `ControlFlowGraph/Instruction` 桥接（让 MIR 进入测试）

实现 `mir_to_legacy(unit)`：

- 把 MIR 的值/块/指令映射回旧 `Instruction`；
- 保持块参数与跳转实参；
- 标量/动态操作语义无损；
- 用于验证 MIR lowering/opt 的语义等价；
- 之后旧桥接可以删除。

#### 阶段 B：bytecode backend 直接消费 MIR

需要重构：

- **MIR Liveness / RegAlloc**
  - 当前 `RegAlloc::arrange(&ControlFlowGraph, &BlockLayout)` 直接依赖旧 `Instruction::defined_and_used_vars()`；
  - 抽出 `MachineCfg`/`MirRegAllocInput` 接口或让 regalloc 接收 MIR 函数：
    - `block.params()`
    - `block.instructions()`（MIR）
    - `inst.defined_and_used()`（MIR 实现）
    - 终止符也提供 defs/uses（旧 `Instruction::Jump/BrIf` 提供 args 使用；MIR 同样处理）
  - 或者保留旧 `Instruction` 结构作为字节码内部表示，把 MIR→legacy lowering 作为正式 bytecode backend 的入口（如果旧 Instruction 的语义已足够稳定，第二选择工程成本更低，但 MIR 优化必须发生在转换之前）。
  - 推荐：**长期直接消费 MIR；短期可先沿用 MIR→legacy 转换后复用现有 codegen**，以降低一次性重构风险。

- **MIR → Opcode 映射**
  - `MirUnaryOp/MirBinaryOp` → 现有 `Opcode`；
  - `CallDirect`/`CallIndirect`/`CallNative`/`CallMethod` → 现有四类调用序列；
  - `MakeRange` → `RangeFrom/RangeTo/RangeInclusive` 等；
  - `PropertyGet/Set`、`IndexGet/Set`、`MakeIterator/IterateNext` 等按当前 `codegen.rs` 分支迁移；
  - `Trap` → `Opcode::Trap`；
  - `MirTerminator::Return/Jump/BrIf/Unreachable` → 对应字节码终止指令，保持 patch 机制与 block layout。

- **常量池映射**
  - MIR 常量 → `bytecode::Constant` 插入到 `Module.constants`；顺序固定；
  - 函数符号偏移 `symtab` 仍按主代码后函数顺序；MIR function ids 与旧 `FunctionId` 对应关系在 lowering 时固定。

- **debug 信息**
  - `Module.debug_instructions: BTreeMap<usize, Instruction>` 目前用于 dump/调试；迁移后可以改为存放 MIR 指令或单独提供 debug 结构，但不要破坏 `Module::Display` 和 golden 测试的预期格式（除非明确更新）。

- **验证**
  - 字节码 `verifier::verify` 仍必须通过；
  - 可新增 MIR verifier 在 codegen 前检查。

### 7.3 过渡期开关

建议在 `Compiler` 加内部策略（不改变公开 API）：

```rust
enum BackendPath {
    Legacy,     // 旧 HIR→bytecode
    MirBridge,  // HIR→MIR→legacy→bytecode（验证 MIR lower）
    MirBytecode,// HIR→MIR→MIR bytecode backend
}
```

通过 `#[cfg(test)]` 或环境变量选择，默认值在完成差分后切到新路径。要求：

- 现有测试默认路径不能失败；
- 双路径差分测试对错误结果、返回值、GC 压力下行为一致；
- 最终删除 Legacy 路径时统一更新 golden 并保留确定性测试。

---

## 8. Cranelift AOT 实验后端接口设计

详细 AOT 分析见 `docs/AOT-CRANELIFT-DRAFT.md`，这里给出 MIR 接口约束。

### 8.1 后端输入要求

Cranelift 后端只接受满足能力的 MIR 函数：

- v0 同步子集：不包含 `Await`、任务挂起相关 runtime 调用；
- 支持：标量算术/比较、CFG/block params、直接/间接/宿主调用、闭包、结构体/枚举/Table/Array/字符串、`pcall`（按错误状态约定）；
- 若函数 `flags.has_await || flags.has_suspend_or_task`，AOT v0 直接返回清晰编译错误 `UnsupportedAotFeature`，或由上层策略回退到 bytecode VM。

### 8.2 MIR → CLIF 映射原则

- 标量 `MirType::Int/Float/Bool` 的纯操作：直接 CLIF 指令（可内联）；
- `MirType::Dynamic` / 对象操作：`extern "C"` runtime helper 调用；
- 块参数 → CLIF block params；`Jump/BrIf args` → 对应 jump/brif 的 block 参数；
- `CallDirect` → native 函数直接调用（具体 ABI 由 AOT 后端定义）；
- `CallIndirect`/`CallNative`/`CallMethod` → runtime 分派 helper；
- `MakeClosure`/`LoadCapture`/闭包调用 → 静态函数表 + runtime closure 对象/环境；
- `Return` → 返回 `RtCallStatus` + `RtValue`（错误状态显式返回）；`Throw`/`Trap` → error status；
- `may_gc` 调用/分配点 → 按 MIR liveness 将存活 `MirValue` 写入 runtime frame root slots；GC 在其间可运行；
- 循环 backedge/调用点插入 runtime `tick` guard（可按构建配置控制），保持 step/timeout 语义或明确关闭；
- 源 span 映射到 native debug/error 表（v0 可先不做，至少保留 MIR span 为后续准备）。

### 8.3 ABI 契约（MIR 层只定义语义，不定义字面 ABI）

MIR 不写：

- `RtValue` 的具体 tag/布局；
- frame root slot 的具体地址；
- helper 函数名。

但 MIR 必须提供足够信息让 AOT 后端决定：

- 每个值是否可能是 GC 对象（类型/`may_gc`/liveness）；
- 每个 call/await/trap 的效果；
- 源位置；
- 函数签名/参数个数（闭包/直接调用）。

建议 AOT 后端先做 `RtValue = tag + payload`（或先采用 runtime slot index 模式），具体见 AOT 草案文档。

### 8.4 Cranelift 工具链试点

- 先 `cranelift-jit` 验证 `MIR → CLIF`、block args、helper 调用、错误返回；
- 再 `cranelift-object` 输出目标 object，用 `cc` 链接 Rust runtime/host 生成 exe；
- 先只支持单一平台/单一目标（如 Linux x86_64 或 Windows x86_64），再扩展。

---

## 9. 代码修改清单（建议拆分 PR/提交）

### 9.1 新增文件

- `src/compiler/mir.rs`（或 `src/compiler/mir/mod.rs` 视模块结构）
- `src/compiler/mir/ids.rs`
- `src/compiler/mir/module.rs`
- `src/compiler/mir/inst.rs`
- `src/compiler/mir/lower.rs`
- `src/compiler/mir/verify.rs`
- `src/compiler/mir/display.rs`
- `src/compiler/mir/pass/*.rs`
- `tests/` 新增 MIR 单测/差分测试（可放 `src/compiler/unit_tests.rs` 或新测试 target；优先复用现有测试体系）

### 9.2 修改文件

- `src/compiler.rs`：流水线接入 `compile_to_hir` / `lower_hir_to_mir` / `optimize_mir` / backend 选择；编译错误 `ErrorKind` 增加 MIR verify 映射（如有必要）；
- `src/compiler/ir/*`：保留为 HIR/SSA；只做必要的接口导出（不要为了 MIR 破坏旧测试）；
- `src/compiler/codegen.rs` / `src/compiler/regalloc.rs`：在 MIR bytecode backend 阶段重构；
- `src/bytecode.rs`：若加 `Module` debug/映射字段需谨慎保持公开 API 与 golden；
- `src/compiler/verifier.rs`：保持字节码验证；新增 MIR verifier 独立模块；
- `src/unit_tests.rs`：补 MIR pass/lower/verifier 单测。

### 9.3 不要做的事

- 不要在 MIR 中直接复用 `bytecode::Opcode` 作为指令枚举；
- 不要在 MIR 定义 `Register`/`StackSlot` 等后端寄存器概念；
- 不要先把全部优化做满再验证语义；
- 不要默认修改 golden；必须按流程先差分再更新；
- 不要删除旧 bytecode 路径，直到新路径全量验证通过。

---

## 10. 分阶段实施计划（可逐步提交）

### Step 0：基线确认

- 跑通当前全量：
  ```bash
  cargo test --all-targets --no-fail-fast
  cargo test --features serde --all-targets --no-fail-fast
  cargo test --no-default-features --all-targets --no-fail-fast
  EVALIT_GC_STRESS=1 cargo test --test feature
  ```
- 记录基线；确认 git clean。

### Step 1：MIR 数据结构 + Display + Verifier

交付：

- `MirModule/MirFunction/MirBlock/MirInst/MirTerminator/MirType/Effects`
- 稳定的 MIR `Display`（用于 snapshot/调试）
- 独立 MIR verifier 及单测（构造合法/非法 MIR 用例）
- `ErrorKind`/`MirVerifyError` 映射

验收：

- `cargo test --lib` 通过；
- verifier 测出：未定义值、块参数数量不匹配、缺 terminator、非法函数/块/常量引用；
- 不触碰现有编译路径。

### Step 2：HIR/SSA → MIR lowering + 无损桥接

交付：

- 全量 lowering；
- `MIR → legacy IrUnit` 桥接（实验用途）；
- lowering/桥接单测：覆盖现有 `Instruction` 各变体；
- 双路径差分：相同脚本，旧路径与 MIR 桥接路径结果/错误一致。

验收：

- 全部现有 smoke/feature/system/correctness 测试在 MIR 桥接路径通过（至少测试范围内）；
- 不需要更新 golden；
- dump/Display 稳定且可读。

### Step 3：首个 MIR pass + pass manager

交付：

- 常量折叠（纯标量安全规则）、DCE、CFG simplify；
- 每个 pass 后的 MIR verifier；
- 固定点上限与确定性测试；
- 差分测试：优化前后语义一致。

验收：

- 现有全量测试通过（MIR bridge 路径）；
- 明确测试：带副作用调用、`pcall`、`await`、除零/错误、block params 的用例不被错误优化；
- 重复编译产物/Display 稳定。

### Step 4：bytecode backend 迁移

交付：

- MIR → regalloc/codegen 接口；
- 或先稳定 `MIR → legacy IR → Codegen`，但优化已在 MIR 完成；
- 双路径差分（旧 HIR→bytecode vs MIR→bytecode）。

验收：

- 全量测试通过；
- 若字节码布局有意变化：记录差异、更新 `tests/golden/bytecode/`，确保确定性测试通过；
- regalloc 契约测试（`tests/regression/regalloc.rs`、`abi.rs`、`stack.rs`）通过；
- `EVALIT_GC_STRESS=1` 通过。

### Step 5：Cranelift 同步子集原型

交付：

- `MirModule → CLIF`（标量/CFG/block params/直接调用/部分 runtime helper）；
- JIT 或 object 输出原型；
- `pcall`/error status 设计最小验证；
- 差分测试：AOT 结果与 VM 结果对照（同步子集脚本）。

验收：

- 目标脚本集（数值/控制流/函数/数组/结构体基础）结果一致；
- GC root slots/safepoint 在 `EVALIT_GC_STRESS` 等价场景下不悬挂；
- 文档记录不支持特性与错误信息。

### Step 6：Cranelift object + 单 exe 链接 + 宿主 harness 实验

交付：

- `cranelift-object` 生成 object；
- 最小 host harness 链接 Rust runtime；
- 单 exe 运行固定脚本；
- 明确 host 绑定/Environment 初始化方式。

验收：

- 生成的单 exe 在目标平台运行并返回预期结果；
- 失败场景返回非零/清晰错误而非 panic；
- 记录二进制大小/链接要求/跨平台限制。

---

## 11. 测试计划

### 11.1 MIR 单元测试

- ID/常量去重确定性；
- Display 稳定输出；
- verifier 每个错误分支的正反例；
- 每个 pass 的语义保持小用例；
- lowering 每个 `Instruction` 变体的映射测试；
- MIR→legacy 桥接 round-trip 语义测试。

### 11.2 跨路径差分测试

对同一脚本分别执行：

- 旧路径 HIR→bytecode；
- MIR bridge → bytecode；
- 后续 MIR → bytecode / MIR → Cranelift。

比较：

- 返回值 `Value` 语义（注意 `Gc` 对象按语义/结构比较，不直接比指针）；
- 错误类型/错误消息关键内容；
- 变量/对象副作用结果；
- 执行顺序（宿主函数记录调用顺序的脚本）；
- `pcall` 捕获值；
- 异步任务结果/顺序。

### 11.3 现有测试门槛

每次提交至少：

```bash
cargo test --test smoke
cargo test --test feature
cargo test --lib
cargo test --test correctness
```

阶段性：

```bash
cargo test --all-targets --no-fail-fast
cargo test --features serde --all-targets --no-fail-fast
cargo test --no-default-features --all-targets --no-fail-fast
EVALIT_GC_STRESS=1 cargo test --test feature
EVALIT_GC_STRESS=1 cargo test --test system
```

### 11.4 特殊回归

- `tests/correctness/determinism.rs`：重复编译一致；
- `tests/regression/bytecode_golden.rs`：golden 变化需有意更新；
- `tests/regression/regalloc.rs`、`abi.rs`、`stack.rs`：寄存器/栈契约；
- `tests/system/stack_usage.rs`：128KB 栈预算；
- `tests/performance/`：数值 workload/护栏（确保索引/顺序不抖动）。

---

## 12. 风险与开放问题

| 风险/问题 | 说明 | 建议 |
|---|---|---|
| MIR 抽象层次选错 | 太高只是旧 IR 改名，太低两个后端都吃力 | 保持语义操作 + 效果；动态操作留给后端/helper 选择 |
| 类型信息不足 | 现有 TypeChecker 有 `Any`，数组无元素类型 | v0 保守 `Dynamic/Unknown`；后续加 guards/type refinement，不阻塞重构 |
| `Arc<str>` 与 GC | MIR 常量/runtime 字符串所有权 | MIR 常量用自有 String；AOT runtime 另定策略 |
| `pcall` 边界 | 当前是 native 重入调用，优化易误删/移动 | 标记 `may_throw`/调用有副作用；跨 pcall 不优化；AOT 错误状态显式 |
| `spawn`/`await` | 目前是 runtime 内建/挂起指令 | MIR 保留 `Await` 效果与函数 flags；AOT v0 拒绝或 fallback；后续 continuation 化 |
| 字节码 golden 变化 | 新后端 reorder/常量顺序 | 先保持旧路径；差分后再显式更新 golden |
| regalloc 重构风险 | 现有固定栈槽契约很关键 | 先保留旧 regalloc 通过 bridge；逐步引入 MIR 接口测试 |
| MIR pass 破坏副作用 | 动态 getter/宿主/错误 | 所有动态操作保守标记；pass 只对 pure 操作优化；固定点测试 |
| 系数/值类型映射 | MIR 需要不依赖旧 `Instruction`/`bytecode::Opcode` | 新定义 `MirUnaryOp`/`MirBinaryOp`/`MirMethodTarget`；仅后端映射回旧 opcode |
| AOT 与当前任务调度器 | 当前 `spawn` 多上下文调度，AOT 尚无 continuation | AOT v0 明确同步子集；文档记录 fallback 范围 |
| open question: 是否保留 HIR 优化 | 是否要单独 HIR pass | v0 先集中在 MIR；HIR 只做轻量规范化 |

---

## 13. 交接验收清单（Definition of Done for 实验版）

接手者在提交实验版前应能勾选：

- [ ] `src/compiler/mir` 存在，MIR 类型/Display/verifier 独立可用；
- [ ] 所有当前 `Instruction` 变体有 lowering 规则和测试覆盖清单；
- [ ] `MIR → legacy → bytecode` 无损桥接通过现有 feature/smoke/system 测试；
- [ ] MIR verifier 正反例单测齐全；
- [ ] 基础 MIR pass（常量折叠/DCE/CFG simplify）有副作用/错误/pcall/await 安全测试；
- [ ] 双路径差分测试覆盖常见脚本；
- [ ] 确定性：重复运行 MIR dump/编译结果稳定；
- [ ] 若迁移 bytecode backend：regalloc/ABI/stack/golden/determinism 测试通过，golden 更新理由已说明；
- [ ] 若实现 Cranelift 原型：明确支持/不支持特性列表，不支持的脚本给出清晰编译错误；
- [ ] 文档更新：本文件、`docs/TODO.md`（如适用）、必要的 `AGENTS.md` 入口说明同步。

### 推荐第一步提交范围

如希望低风险起步，第一笔提交只做：

1. `src/compiler/mir/{ids,module,inst,display,verify}.rs`
2. `src/compiler/mir/lower.rs`（HIR→MIR）
3. `src/compiler/mir/verify.rs`
4. 单测：MIR verifier、lowering 映射、Display snapshot
5. 不接入 `compile_inner`，或只加测试内部入口

第二笔提交再做 `MIR → legacy IrUnit` 桥接和双路径差分测试。这样可避免一开始同时改动 `codegen.rs`/`regalloc.rs` 导致难以定位回归。
