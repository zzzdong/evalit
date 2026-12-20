//! HIR/SSA (`IrUnit`) → MIR (`MirModule`) lowering。
//!
//! 现有编译流水线在 `SSABuilder::convert_to_ssa` 后产出 `IrUnit`（主 CFG +
//! 每个函数一个 CFG），本模块把它降成后端无关的 `MirModule`。
//!
//! 设计要点：
//! - 每个 CFG 的 `Variable` 编号独立，因此按函数维护 `Variable → MirValueId`
//!   映射表（`BTreeMap` 保证确定性）。
//! - 块参数（旧 SSA 的 phi 参数）映射为 MIR block params，`Jump`/`BrIf` 的
//!   实参顺序严格保持。
//! - 旧 `Value::Primitive` 转为 MIR 常量；旧 `Value::Constant`（bytecode
//!   常量池）转为 MIR 常量 id；`Value::Function`/`Value::Block` 按数字 id
//!   映射到 `MirFunctionId`/`MirBlockId`。
//! - 源位置：旧 IR 指令本身不带 span，v0 暂时置 `None`，后续再从 AST
//!   lowering 补传；不伪造位置。
//! - 默认**不**接入 `compile_inner`，现有字节码路径不受影响。供测试
//!   和双路径差分直接调用。

use std::collections::BTreeMap;

use crate::bytecode::{Constant, Opcode, Primitive};
use crate::compiler::ir::{
    BlockId, ControlFlowGraph, Instruction, Value, instruction::Variable,
};
use crate::compiler::ir::instruction::MethodTarget;

use super::ids::{MirBlockId, MirConstantId, MirFunctionId, MirValueId};
use super::inst::{Effects, MirBinaryOp, MirInst, MirInstKind, MirMethodTarget as MirMethodTargetDef, MirRangeOp, MirTerminator, MirUnaryOp, SourceSpan};
use super::module::{MirBlock as MirBlockDef, MirConstant, MirFunction, MirFunctionFlags, MirModule, MirSignature};
use super::verify::verify_mir;

/// Lowering 上下文：按函数维护值映射与常量映射。
struct LowerCtx {
    /// 旧 Variable → 新 MirValueId（当前函数内）。
    var_map: BTreeMap<Variable, MirValueId>,
    /// 下一个 MirValueId 编号。
    next_value: u32,
    /// 旧 ConstantId(u32) → 新 MirConstantId（按模块）。
    const_map: BTreeMap<u32, MirConstantId>,
    /// 下一个 MirConstantId 编号。
    next_constant: u32,
}

/// 把 `Value` 解析为 MIR 常量 id（Primitive 在线构造常量，ConstantId 查表）。
fn constant_for_value(
    ctx: &mut LowerCtx,
    module: &mut MirModule,
    ir_constants: &[Constant],
    value: &Value,
) -> MirConstantId {
    match value {
        Value::Primitive(prim) => {
            let mir_const = match prim {
                Primitive::Null => MirConstant::Null,
                Primitive::Boolean(b) => MirConstant::Bool(*b),
                Primitive::Byte(b) => MirConstant::Int(*b as i64),
                Primitive::Integer(i) => MirConstant::Int(*i),
                Primitive::Float(f) => MirConstant::Float(f.to_bits()),
                Primitive::Char(c) => MirConstant::Char(*c),
            };
            let id = MirConstantId::new(ctx.next_constant);
            ctx.next_constant += 1;
            module.constants.push(mir_const);
            id
        }
        Value::Constant(const_id) => {
            if let Some(&mapped) = ctx.const_map.get(&(const_id.as_usize() as u32)) {
                return mapped;
            }
            let ir_const = &ir_constants[const_id.as_usize()];
            let mir_const = MirConstant::from(ir_const);
            let id = MirConstantId::new(ctx.next_constant);
            ctx.next_constant += 1;
            module.constants.push(mir_const);
            ctx.const_map.insert(const_id.as_usize() as u32, id);
            id
        }
        other => panic!("constant_for_value: expected primitive or constant, got {other:?}"),
    }
}

/// 把任意 `Value` 解析为 `MirValueId`（只处理 Variable，其余 panic）。
fn value_id(ctx: &LowerCtx, value: &Value) -> MirValueId {
    match value {
        Value::Variable(var) => *ctx
            .var_map
            .get(var)
            .unwrap_or_else(|| panic!("lower: undefined variable {var:?}")),
        other => panic!("lower: expected variable, got {other:?}"),
    }
}

/// 为当前函数分配一个新的 MirValueId 并记录 Variable 映射。
fn alloc_value(ctx: &mut LowerCtx, var: Variable) -> MirValueId {
    let id = MirValueId::new(ctx.next_value);
    ctx.next_value += 1;
    ctx.var_map.insert(var, id);
    id
}

/// 把单个 IrFunction（或主 CFG）降成 MirFunction。
///
/// 注意：`cfg.blocks()` 的每个块的 `instructions()` 最后一条是终结符
///（Jump/BrIf/Return/Halt/Trap），因此主循环只处理除最后一条外的指令，
/// 终结符由 `lower_terminator` 单独处理。
fn lower_function(
    ctx: &mut LowerCtx,
    module: &mut MirModule,
    ir_constants: &[Constant],
    func_map: &BTreeMap<u32, u32>,
    func_id: MirFunctionId,
    name: Option<String>,
    ir_func_signature_param_count: usize,
    cfg: &ControlFlowGraph,
    entry: BlockId,
) -> MirFunction {
    let mut blocks: Vec<MirBlockDef> = Vec::with_capacity(cfg.blocks().len());
    let mut mir_blocks: BTreeMap<BlockId, MirBlockId> = BTreeMap::new();

    // 第一遍：创建块、分配块参数 MirValueId。
    for block in cfg.blocks() {
        let mir_block_id = MirBlockId::new(block.id().as_usize() as u32);
        mir_blocks.insert(block.id(), mir_block_id);

        let mir_params: Vec<MirValueId> = block
            .params()
            .iter()
            .copied()
            .map(|var| alloc_value(ctx, var))
            .collect();

        blocks.push(MirBlockDef {
            id: mir_block_id,
            params: mir_params,
            insts: Vec::new(),
            terminator: MirTerminator::Unreachable, // 占位，第二遍填充
        });
    }

    // 第二遍：降指令与终结符。
    for block in cfg.blocks() {
        let mir_block_id = mir_blocks[&block.id()];
        let mir_block = blocks
            .iter_mut()
            .find(|b| b.id == mir_block_id)
            .expect("block not found");

        let instructions = block.instructions();
        let len = instructions.len();

        // 非终止指令：除了最后一条（终结符）之外的全部。
        for inst in instructions.iter().take(len.saturating_sub(1)) {
            lower_inst(ctx, module, ir_constants, func_map, &mut mir_block.insts, inst);
        }

        // 终结符。
        if len == 0 {
            // 空块：不应发生，但防御性处理。
            mir_block.terminator = MirTerminator::Unreachable;
        } else {
            mir_block.terminator = lower_terminator(
                ctx,
                &instructions[len - 1],
                &mir_blocks,
            );
        }
    }

    // 函数参数：按签名的 param_count 分配占位 MirValueId。
    // 实际值由 entry 块的 LoadArg 指令重新定义（保持 SSA 单一定义）；
    // 这里只占位，使 `params` 长度与签名一致。
    let params: Vec<MirValueId> = (0..ir_func_signature_param_count)
        .map(|_| {
            let id = MirValueId::new(ctx.next_value);
            ctx.next_value += 1;
            id
        })
        .collect();

    MirFunction {
        id: func_id,
        name: name.clone(),
        signature: MirSignature {
            name,
            param_count: ir_func_signature_param_count,
        },
        params,
        blocks,
        entry: MirBlockId::new(entry.as_usize() as u32),
        flags: MirFunctionFlags::default(),
    }
}

/// 降单条非终止指令。
fn lower_inst(
    ctx: &mut LowerCtx,
    module: &mut MirModule,
    ir_constants: &[Constant],
    func_map: &BTreeMap<u32, u32>,
    insts: &mut Vec<MirInst>,
    inst: &Instruction,
) {
    let span: Option<SourceSpan> = None;
    let (kind, effects) = match inst {
        Instruction::LoadArg { dst, index } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            (
                MirInstKind::LoadArg {
                    dst: mir_dst,
                    index: *index,
                },
                Effects::PURE,
            )
        }
        Instruction::LoadConst { dst, const_id } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            let mir_const_id = constant_for_value(ctx, module, ir_constants, const_id);
            (
                MirInstKind::LoadConst {
                    dst: mir_dst,
                    constant: mir_const_id,
                },
                Effects::PURE,
            )
        }
        Instruction::LoadEnv { dst, name } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            let mir_name_id = constant_for_value(ctx, module, ir_constants, name);
            (
                MirInstKind::LoadEnv {
                    dst: mir_dst,
                    name: mir_name_id,
                },
                Effects {
                    may_throw: true,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::LoadCapture { dst, index } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            (
                MirInstKind::LoadCapture {
                    dst: mir_dst,
                    index: *index,
                },
                Effects::PURE,
            )
        }
        Instruction::MakeClosure { dst, func, captures } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            let new_func_id = *func_map
                .get(&(func.as_usize() as u32))
                .unwrap_or_else(|| panic!("unknown function id {}", func.as_usize()));
            let mir_captures: Vec<MirValueId> = captures.iter().map(|v| value_id(ctx, v)).collect();
            (
                MirInstKind::MakeClosure {
                    dst: mir_dst,
                    func: MirFunctionId::new(new_func_id),
                    captures: mir_captures,
                },
                Effects::GC,
            )
        }
        Instruction::Move { dst, src } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            let mir_src = value_id(ctx, src);
            (
                MirInstKind::Move { dst: mir_dst, src: mir_src },
                Effects::PURE,
            )
        }
        Instruction::UnaryOp { op, dst, src } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            let mir_src = value_id(ctx, src);
            let mir_op = ir_opcode_to_unary(*op);
            (
                MirInstKind::Unary {
                    op: mir_op,
                    dst: mir_dst,
                    src: mir_src,
                },
                Effects {
                    may_throw: true,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::BinaryOp { op, dst, lhs, rhs } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            let mir_lhs = value_id(ctx, lhs);
            let mir_rhs = value_id(ctx, rhs);
            let mir_op = ir_opcode_to_binary(*op);
            let may_throw = matches!(
                *op,
                Opcode::Divx | Opcode::Remx | Opcode::Equal | Opcode::NotEqual
            );
            (
                MirInstKind::Binary {
                    op: mir_op,
                    dst: mir_dst,
                    lhs: mir_lhs,
                    rhs: mir_rhs,
                },
                Effects {
                    may_throw,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::Await { promise, dst } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            let mir_promise = value_id(ctx, promise);
            (
                MirInstKind::Await {
                    promise: mir_promise,
                    dst: mir_dst,
                },
                Effects {
                    may_suspend: true,
                    may_throw: true,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::Call { func, args, result } => {
            let mir_dst = alloc_value(ctx, result.to_variable());
            let mir_func = match func {
                Value::Function(fid) => {
                    let new_id = *func_map
                        .get(&(fid.as_usize() as u32))
                        .unwrap_or_else(|| panic!("unknown function id {}", fid.as_usize()));
                    MirFunctionId::new(new_id)
                }
                other => panic!("Call func must be Function, got {other:?}"),
            };
            let mir_args: Vec<MirValueId> = args.iter().map(|v| value_id(ctx, v)).collect();
            (
                MirInstKind::CallDirect {
                    dst: mir_dst,
                    func: mir_func,
                    args: mir_args,
                },
                Effects {
                    may_throw: true,
                    may_gc: true,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::CallEx { callable, args, result } => {
            let mir_dst = alloc_value(ctx, result.to_variable());
            let mir_callable = value_id(ctx, callable);
            let mir_args: Vec<MirValueId> = args.iter().map(|v| value_id(ctx, v)).collect();
            (
                MirInstKind::CallIndirect {
                    dst: mir_dst,
                    callable: mir_callable,
                    args: mir_args,
                },
                Effects {
                    may_throw: true,
                    may_gc: true,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::CallNative { func, args, result } => {
            let mir_dst = alloc_value(ctx, result.to_variable());
            let mir_func = value_id(ctx, func);
            let mir_args: Vec<MirValueId> = args.iter().map(|v| value_id(ctx, v)).collect();
            (
                MirInstKind::CallNative {
                    dst: mir_dst,
                    func: mir_func,
                    args: mir_args,
                },
                Effects {
                    may_throw: true,
                    may_gc: true,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::MethodCall {
            object,
            target,
            args,
            result,
        } => {
            let mir_dst = alloc_value(ctx, result.to_variable());
            let mir_object = value_id(ctx, object);
            let mir_args: Vec<MirValueId> = args.iter().map(|v| value_id(ctx, v)).collect();
            let mir_target = match target {
                MethodTarget::Builtin(m) => MirMethodTargetDef::Builtin(m.as_usize() as u32),
                MethodTarget::Host(cid) => MirMethodTargetDef::Host(MirConstantId::new(cid.as_usize() as u32)),
            };
            (
                MirInstKind::CallMethod {
                    dst: mir_dst,
                    object: mir_object,
                    target: mir_target,
                    args: mir_args,
                },
                Effects {
                    may_throw: true,
                    may_gc: true,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::PropertyGet { dst, object, property } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            let mir_object = value_id(ctx, object);
            let mir_property = value_id(ctx, property);
            (
                MirInstKind::PropertyGet {
                    dst: mir_dst,
                    object: mir_object,
                    property: mir_property,
                },
                Effects {
                    may_throw: true,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::PropertySet {
            object,
            property,
            value,
        } => {
            let mir_object = value_id(ctx, object);
            let mir_property = value_id(ctx, property);
            let mir_value = value_id(ctx, value);
            (
                MirInstKind::PropertySet {
                    object: mir_object,
                    property: mir_property,
                    value: mir_value,
                },
                Effects {
                    may_throw: true,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::IndexGet { dst, object, index } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            let mir_object = value_id(ctx, object);
            let mir_index = value_id(ctx, index);
            (
                MirInstKind::IndexGet {
                    dst: mir_dst,
                    object: mir_object,
                    index: mir_index,
                },
                Effects {
                    may_throw: true,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::IndexSet {
            object,
            index,
            value,
        } => {
            let mir_object = value_id(ctx, object);
            let mir_index = value_id(ctx, index);
            let mir_value = value_id(ctx, value);
            (
                MirInstKind::IndexSet {
                    object: mir_object,
                    index: mir_index,
                    value: mir_value,
                },
                Effects {
                    may_throw: true,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::MakeArray { dst } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            (
                MirInstKind::MakeArray { dst: mir_dst },
                Effects::GC,
            )
        }
        Instruction::ArrayPush { array, value } => {
            let mir_array = value_id(ctx, array);
            let mir_value = value_id(ctx, value);
            (
                MirInstKind::ArrayPush {
                    array: mir_array,
                    value: mir_value,
                },
                Effects::GC,
            )
        }
        Instruction::MakeMap { dst } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            (
                MirInstKind::MakeMap { dst: mir_dst },
                Effects::GC,
            )
        }
        Instruction::MakeTable { dst } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            (
                MirInstKind::MakeTable { dst: mir_dst },
                Effects::GC,
            )
        }
        Instruction::MakeSlice { dst, object, range } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            let mir_object = value_id(ctx, object);
            let mir_range = value_id(ctx, range);
            (
                MirInstKind::MakeSlice {
                    dst: mir_dst,
                    object: mir_object,
                    range: mir_range,
                },
                Effects {
                    may_throw: true,
                    may_gc: true,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::MakeStruct { dst, name } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            let mir_name = constant_for_value(ctx, module, ir_constants, name);
            (
                MirInstKind::MakeStruct {
                    dst: mir_dst,
                    name: mir_name,
                },
                Effects::GC,
            )
        }
        Instruction::MakeStructField {
            object,
            field,
            value,
        } => {
            let mir_object = value_id(ctx, object);
            let mir_field = value_id(ctx, field);
            let mir_value = value_id(ctx, value);
            (
                MirInstKind::MakeStructField {
                    object: mir_object,
                    field: mir_field,
                    value: mir_value,
                },
                Effects::GC,
            )
        }
        Instruction::MakeEnum { dst, tag, fields } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            let mir_tag = constant_for_value(ctx, module, ir_constants, tag);
            let mir_fields: Vec<MirValueId> = fields.iter().map(|v| value_id(ctx, v)).collect();
            (
                MirInstKind::MakeEnum {
                    dst: mir_dst,
                    tag: mir_tag,
                    fields: mir_fields,
                },
                Effects::GC,
            )
        }
        Instruction::TypeTag { dst, object } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            let mir_object = value_id(ctx, object);
            (
                MirInstKind::TypeTag {
                    dst: mir_dst,
                    object: mir_object,
                },
                Effects::PURE,
            )
        }
        Instruction::EnumField { dst, object, index } => {
            let mir_dst = alloc_value(ctx, dst.to_variable());
            let mir_object = value_id(ctx, object);
            (
                MirInstKind::EnumField {
                    dst: mir_dst,
                    object: mir_object,
                    index: *index,
                },
                Effects {
                    may_throw: true,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::Trap { message } => {
            let mir_message = value_id(ctx, message);
            (
                MirInstKind::Trap { message: mir_message },
                Effects {
                    may_throw: true,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::MakeIterator { src: iter, dst: result } => {
            let mir_dst = alloc_value(ctx, result.to_variable());
            let mir_iter = value_id(ctx, iter);
            (
                MirInstKind::MakeIterator {
                    dst: mir_dst,
                    src: mir_iter,
                },
                Effects {
                    may_throw: true,
                    may_gc: true,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::IterateNext {
            iter,
            item,
            has_next,
        } => {
            let mir_item = alloc_value(ctx, item.to_variable());
            let mir_has_next = alloc_value(ctx, has_next.to_variable());
            let mir_iter = value_id(ctx, iter);
            (
                MirInstKind::IterateNext {
                    item: mir_item,
                    has_next: mir_has_next,
                    iter: mir_iter,
                },
                Effects {
                    may_throw: true,
                    may_gc: true,
                    is_pure: false, ..Effects::PURE
                },
            )
        }
        Instruction::MakeRange {
            op,
            begin,
            end,
            result,
        } => {
            let mir_dst = alloc_value(ctx, result.to_variable());
            let mir_begin = begin.as_ref().map(|v| value_id(ctx, v));
            let mir_end = end.as_ref().map(|v| value_id(ctx, v));
            let mir_op = ir_opcode_to_range(*op);
            (
                MirInstKind::MakeRange {
                    dst: mir_dst,
                    op: mir_op,
                    begin: mir_begin,
                    end: mir_end,
                },
                Effects::GC,
            )
        }
        Instruction::Return { .. }
        | Instruction::Jump { .. }
        | Instruction::BrIf { .. }
        | Instruction::Halt => {
            panic!("lower_inst: terminator should be handled by lower_terminator, got {inst:?}")
        }
    };

    insts.push(MirInst {
        kind,
        effects,
        span,
    });
}

/// 降终结符。
fn lower_terminator(
    ctx: &LowerCtx,
    inst: &Instruction,
    mir_blocks: &BTreeMap<BlockId, MirBlockId>,
) -> MirTerminator {
    match inst {
        Instruction::Return { value } => {
            let mir_value = value.as_ref().map(|v| value_id(ctx, v));
            MirTerminator::Return { value: mir_value }
        }
        Instruction::Jump { dst, args } => {
            let mir_target = mir_blocks[&dst.to_block()];
            let mir_args: Vec<MirValueId> = args.iter().map(|v| value_id(ctx, v)).collect();
            MirTerminator::Jump {
                target: mir_target,
                args: mir_args,
            }
        }
        Instruction::BrIf {
            condition,
            true_blk,
            false_blk,
            true_args,
            false_args,
        } => {
            let mir_cond = value_id(ctx, condition);
            let mir_true = mir_blocks[&true_blk.to_block()];
            let mir_false = mir_blocks[&false_blk.to_block()];
            let mir_true_args: Vec<MirValueId> =
                true_args.iter().map(|v| value_id(ctx, v)).collect();
            let mir_false_args: Vec<MirValueId> =
                false_args.iter().map(|v| value_id(ctx, v)).collect();
            MirTerminator::BrIf {
                cond: mir_cond,
                true_block: mir_true,
                false_block: mir_false,
                true_args: mir_true_args,
                false_args: mir_false_args,
            }
        }
        Instruction::Halt => MirTerminator::Return { value: None },
        Instruction::Trap { message } => {
            let mir_message = value_id(ctx, message);
            MirTerminator::Trap { message: mir_message }
        }
        other => panic!("lower_terminator: unexpected terminator {other:?}"),
    }
}

/// 把 bytecode::Opcode 映射到 MIR 单目运算。
fn ir_opcode_to_unary(op: Opcode) -> MirUnaryOp {
    match op {
        Opcode::Not => MirUnaryOp::Not,
        Opcode::Neg => MirUnaryOp::Neg,
        Opcode::Len => MirUnaryOp::Len,
        other => panic!("ir_opcode_to_unary: unsupported opcode {other:?}"),
    }
}

/// 把 bytecode::Opcode 映射到 MIR 二元运算。
fn ir_opcode_to_binary(op: Opcode) -> MirBinaryOp {
    match op {
        Opcode::Addx => MirBinaryOp::Add,
        Opcode::Subx => MirBinaryOp::Sub,
        Opcode::Mulx => MirBinaryOp::Mul,
        Opcode::Divx => MirBinaryOp::Div,
        Opcode::Remx => MirBinaryOp::Rem,
        Opcode::And => MirBinaryOp::And,
        Opcode::Or => MirBinaryOp::Or,
        Opcode::Less => MirBinaryOp::Less,
        Opcode::LessEqual => MirBinaryOp::LessEqual,
        Opcode::Greater => MirBinaryOp::Greater,
        Opcode::GreaterEqual => MirBinaryOp::GreaterEqual,
        Opcode::Equal => MirBinaryOp::Equal,
        Opcode::NotEqual => MirBinaryOp::NotEqual,
        other => panic!("ir_opcode_to_binary: unsupported opcode {other:?}"),
    }
}

/// 把 bytecode::Opcode 映射到 MIR 范围操作。
fn ir_opcode_to_range(op: Opcode) -> MirRangeOp {
    match op {
        Opcode::Range => MirRangeOp::Range,
        Opcode::RangeInclusive => MirRangeOp::RangeInclusive,
        Opcode::RangeFrom => MirRangeOp::RangeFrom,
        Opcode::RangeTo => MirRangeOp::RangeTo,
        Opcode::RangeToInclusive => MirRangeOp::RangeToInclusive,
        Opcode::RangeFull => MirRangeOp::RangeFull,
        other => panic!("ir_opcode_to_range: unsupported opcode {other:?}"),
    }
}

/// 把 `IrUnit`（主 CFG + 每个函数 CFG）降成 `MirModule`。
///
/// 主 CFG 映射为模块的 `main` 函数；每个 `IrFunction` 映射为一个普通函数。
/// 返回的 `MirModule` 可直接送入 `verify_mir` 或后续的 MIR pass。
pub fn lower_ir_unit(unit: &crate::compiler::ir::IrUnit) -> MirModule {
    let mut module = MirModule::new();
    let mut ctx = LowerCtx {
        var_map: BTreeMap::new(),
        next_value: 0,
        const_map: BTreeMap::new(),
        next_constant: 0,
    };

    // 常量池先搬运：旧常量池只含 String，按顺序复制，保证 id 一致。
    for ir_const in &unit.constants {
        let mir_const = MirConstant::from(ir_const);
        let id = MirConstantId::new(ctx.next_constant);
        ctx.next_constant += 1;
        module.constants.push(mir_const);
        ctx.const_map.insert(
            // 旧 ConstantId 的 as_u32 等于其在 unit.constants 中的索引。
            // 这里用索引作为旧 id。
            ctx.const_map.len() as u32,
            id,
        );
    }

    // 旧 FunctionId → 新 MirFunctionId 的映射（main 占 id 0，函数从 1 开始）。
    let func_map: BTreeMap<u32, u32> = unit
        .functions
        .iter()
        .enumerate()
        .map(|(i, ir_func)| (ir_func.id.as_usize() as u32, i as u32 + 1))
        .collect();

    // 主 CFG → main 函数。
    let main_cfg = &unit.control_flow_graph;
    let main_entry = main_cfg.entry().expect("main CFG must have entry");
    let main_func = lower_function(
        &mut ctx,
        &mut module,
        &unit.constants,
        &func_map,
        MirFunctionId::new(0),
        Some("main".to_string()),
        0,
        main_cfg,
        main_entry,
    );
    module.main = main_func.id;
    module.function_symbols.insert(main_func.id, "main".to_string());
    module.functions.push(main_func);

    // 每个 IrFunction → 普通函数。（main 已占 id 0，函数 id 从 1 开始。）
    for (i, ir_func) in unit.functions.iter().enumerate() {
        let func_id = MirFunctionId::new(i as u32 + 1);
        let name = Some(ir_func.signature.name.to_string());
        let param_count = ir_func.signature.params.len();
        let func = lower_function(
            &mut ctx,
            &mut module,
            &unit.constants,
            &func_map,
            func_id,
            name,
            param_count,
            &ir_func.control_flow_graph,
            ir_func
                .control_flow_graph
                .entry()
                .expect("function CFG must have entry"),
        );
        if let Some(ref n) = func.name {
            module.function_symbols.insert(func.id, n.clone());
        }
        module.functions.push(func);
    }

    // 验证生成的 MIR。
    if let Err(e) = verify_mir(&module) {
        panic!("MIR lowering produced invalid module: {e}");
    }

    module
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::bytecode::Constant;
    use crate::compiler::ir::{
        builder::{FunctionBuilder, InstBuilder, IrBuilder},
        IrUnit, Name,
    };

    /// 构造一个最小的 IrUnit：主脚本直接 halt。
    fn minimal_unit() -> IrUnit {
        let mut unit = IrUnit::new();
        let builder: &mut dyn InstBuilder = &mut IrBuilder::new(&mut unit);
        let entry = builder.create_block(Name::new("entry"));
        builder.switch_to_block(entry);
        builder.set_entry(entry);
        builder.make_halt();
        unit
    }

    #[test]
    fn lower_minimal_unit() {
        let unit = minimal_unit();
        let module = lower_ir_unit(&unit);
        assert_eq!(module.functions.len(), 1);
        assert_eq!(module.main.as_u32(), 0);
        let main_fn = &module.functions[0];
        assert_eq!(main_fn.blocks.len(), 1);
        match &main_fn.blocks[0].terminator {
            MirTerminator::Return { value: None } => {}
            other => panic!("expected Return None, got {other:?}"),
        }
    }

    #[test]
    fn lower_load_const_and_return() {
        let mut unit = IrUnit::new();
        let builder: &mut dyn InstBuilder = &mut IrBuilder::new(&mut unit);
        let entry = builder.create_block(Name::new("entry"));
        builder.switch_to_block(entry);
        builder.set_entry(entry);

        // %0 = load_const "hello"; return %0
        let const_value = builder.make_constant(Constant::from("hello"));
        let dst = builder.alloc();
        builder.emit(Instruction::LoadConst {
            dst,
            const_id: const_value,
        });
        builder.return_(Some(dst));

        let module = lower_ir_unit(&unit);
        let main_fn = &module.functions[0];
        let block = &main_fn.blocks[0];
        assert_eq!(block.insts.len(), 1);
        match &block.insts[0].kind {
            MirInstKind::LoadConst { constant, .. } => {
                assert_eq!(
                    module.constants[constant.as_usize()],
                    MirConstant::String("hello".into())
                );
            }
            other => panic!("expected LoadConst, got {other:?}"),
        }
        match &block.terminator {
            MirTerminator::Return { value: Some(v) } => {
                assert!(*v != MirValueId::new(999));
            }
            other => panic!("expected Return Some, got {other:?}"),
        }
    }

    #[test]
    fn lower_function_with_call() {
        let mut unit = IrUnit::new();

        // 声明一个函数 f()，主脚本调用它。
        let fid = {
            let sig = crate::compiler::ir::FuncSignature::new(Name::new("f"), Vec::new());
            let fid = unit.declare_function(sig.clone());
            let mut func = crate::compiler::ir::IrFunction::new(fid, sig);
            let mut func_builder = FunctionBuilder::new(&mut unit, &mut func);
            let f_entry = func_builder.create_block(Name::new("f_entry"));
            func_builder.switch_to_block(f_entry);
            func_builder.set_entry(f_entry);
            func_builder.return_(None);
            unit.define_function(fid, func);
            fid
        };

        // 主脚本：call f(); halt
        let builder: &mut dyn InstBuilder = &mut IrBuilder::new(&mut unit);
        let entry = builder.create_block(Name::new("main_entry"));
        builder.switch_to_block(entry);
        builder.set_entry(entry);
        let result = builder.alloc();
        builder.emit(Instruction::Call {
            func: Value::Function(fid),
            args: vec![],
            result,
        });
        builder.return_(Some(result));

        let module = lower_ir_unit(&unit);
        assert_eq!(module.functions.len(), 2);
        let main_fn = &module.functions[0];
        match &main_fn.blocks[0].insts[0].kind {
            MirInstKind::CallDirect { func, args, .. } => {
                assert_eq!(*func, MirFunctionId::new(1));
                assert!(args.is_empty());
            }
            other => panic!("expected CallDirect, got {other:?}"),
        }
    }
}
