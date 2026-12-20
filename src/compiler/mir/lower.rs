//! HIR/SSA (`IrUnit`) → MIR (`MirModule`) lowering。
//!
//! 现有编译流水线在 `SSABuilder::convert_to_ssa` 后产出 `IrUnit`（主 CFG +
//! 每个函数一个 CFG），本模块把它降成后端无关的 `MirModule`。
//!
//! 设计要点：
//! - 每个 CFG 的变量编号即 SSA 变量编号；MIR 的 `MirValueId` 直接复用
//!   `Variable` 编号，保证寄存器分配/栈槽顺序与旧路径一致。
//! - 旧 IR 的内联操作数（`Primitive` / `Constant` / `Function`）映射为
//!   `MirOperand`，不额外生成物化指令。
//! - 名字类操作数（环境变量名、属性名、字段名、结构体/枚举标签、trap
//!   消息、宿主方法名）统一映射为 `MirConstantId`。
//! - 块参数、`Jump`/`BrIf` 实参顺序严格保持；块 id 保持稠密且等于下标。
//! - 不支持的输入返回错误，不在 lowering 内部 panic。

use std::collections::{BTreeMap, BTreeSet};
use std::fmt;

use crate::bytecode::{Opcode, Primitive};
use crate::compiler::ir::instruction::{MethodTarget, Variable};
use crate::compiler::ir::{BlockId, ControlFlowGraph, Instruction, IrUnit, Value};

use super::ids::{MirBlockId, MirConstantId, MirFunctionId, MirValueId};
use super::inst::{
    Effects, MirBinaryOp, MirInst, MirInstKind, MirMethodTarget as MirMethodTargetDef, MirOperand,
    MirRangeOp, MirTerminator, MirUnaryOp,
};
use super::module::{
    MirBlock, MirConstant, MirFunction, MirFunctionFlags, MirModule, MirSignature,
};
use super::verify::verify_mir;

/// MIR lowering 错误。
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MirLowerError {
    pub message: String,
}

impl MirLowerError {
    fn new(message: impl Into<String>) -> Self {
        Self {
            message: message.into(),
        }
    }
}

impl fmt::Display for MirLowerError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.message)
    }
}

impl std::error::Error for MirLowerError {}

fn primitive_to_constant(primitive: &Primitive) -> MirConstant {
    match primitive {
        Primitive::Null => MirConstant::Null,
        Primitive::Boolean(b) => MirConstant::Bool(*b),
        Primitive::Byte(b) => MirConstant::Byte(*b),
        Primitive::Integer(i) => MirConstant::Int(*i),
        Primitive::Float(f) => MirConstant::Float(f.to_bits()),
        Primitive::Char(c) => MirConstant::Char(*c),
    }
}

/// Lowering 上下文：模块可变引用（用于常量池常驻化）+ 旧 id 映射表。
struct LowerCtx<'a> {
    module: &'a mut MirModule,
    /// 旧 `ConstantId`（bytecode 常量池下标）→ MIR 常量 id。
    const_map: &'a BTreeMap<u32, MirConstantId>,
    /// 旧 `FunctionId` → `MirFunctionId`。
    func_map: &'a BTreeMap<u32, MirFunctionId>,
}

impl<'a> LowerCtx<'a> {
    fn constant_id(&self, old_id: u32) -> Result<MirConstantId, MirLowerError> {
        self.const_map
            .get(&old_id)
            .copied()
            .ok_or_else(|| MirLowerError::new(format!("unknown constant id {old_id}")))
    }

    fn function_id(&self, old_id: u32) -> Result<MirFunctionId, MirLowerError> {
        self.func_map
            .get(&old_id)
            .copied()
            .ok_or_else(|| MirLowerError::new(format!("unknown function id {old_id}")))
    }

    fn name_constant_id(&mut self, value: &Value) -> Result<MirConstantId, MirLowerError> {
        match value {
            Value::Constant(id) => self.constant_id(id.as_usize() as u32),
            Value::Primitive(primitive) => Ok(self
                .module
                .intern_constant(primitive_to_constant(primitive))),
            other => Err(MirLowerError::new(format!(
                "expected name constant, got {other:?}"
            ))),
        }
    }

    fn load_const_id(&mut self, value: &Value) -> Result<MirConstantId, MirLowerError> {
        match value {
            Value::Constant(id) => self.constant_id(id.as_usize() as u32),
            Value::Primitive(primitive) => Ok(self
                .module
                .intern_constant(primitive_to_constant(primitive))),
            other => Err(MirLowerError::new(format!(
                "expected constant id, got {other:?}"
            ))),
        }
    }

    fn operand(&mut self, value: &Value) -> Result<MirOperand, MirLowerError> {
        match value {
            Value::Variable(var) => Ok(MirOperand::Value(MirValueId::new(var.as_usize() as u32))),
            Value::Primitive(primitive) => Ok(MirOperand::Constant(
                self.module
                    .intern_constant(primitive_to_constant(primitive)),
            )),
            Value::Constant(id) => Ok(MirOperand::Constant(
                self.constant_id(id.as_usize() as u32)?,
            )),
            Value::Function(id) => Ok(MirOperand::Function(
                self.function_id(id.as_usize() as u32)?,
            )),
            Value::Block(id) => Err(MirLowerError::new(format!(
                "unexpected block operand {id:?}"
            ))),
        }
    }

    fn operands(&mut self, values: &[Value]) -> Result<Vec<MirOperand>, MirLowerError> {
        values.iter().map(|value| self.operand(value)).collect()
    }
}

/// 降单个 CFG 为 `MirFunction`。
fn lower_function(
    ctx: &mut LowerCtx<'_>,
    func_id: MirFunctionId,
    name: Option<String>,
    param_count: usize,
    entry: BlockId,
    cfg: &ControlFlowGraph,
) -> Result<MirFunction, MirLowerError> {
    // 第一遍：创建块、建立块 id 映射与块参数（MirValueId 复用 Variable 编号）。
    let mut mir_blocks: Vec<MirBlock> = Vec::with_capacity(cfg.blocks().len());
    let mut block_map: BTreeMap<BlockId, MirBlockId> = BTreeMap::new();
    for (index, block) in cfg.blocks().iter().enumerate() {
        if block.id().as_usize() != index {
            return Err(MirLowerError::new(format!(
                "block id {} is not dense at index {index}",
                block.id().as_usize()
            )));
        }
        let mir_id = MirBlockId::new(index as u32);
        block_map.insert(block.id(), mir_id);
        let params = block
            .params()
            .iter()
            .map(|var| MirValueId::new(var.as_usize() as u32))
            .collect();
        mir_blocks.push(MirBlock {
            id: mir_id,
            params,
            insts: Vec::new(),
            terminator: MirTerminator::Unreachable,
        });
    }

    let entry_mir = *block_map
        .get(&entry)
        .ok_or_else(|| MirLowerError::new(format!("entry block {entry:?} not found")))?;

    // 第二遍：降指令与终结符。
    //
    // 旧 lowering 不会在 `return` 后立即 seal 块，因此同一个块的指令列表里
    // 可能出现「第一个终结符后面还有死代码（如 `return` 后的 `jump merge` /
    // `halt`）」。块只能从入口进入，字节码层到达首个终结符后也不会再顺序
    // 落到后续指令，因此这里取首个终结符作为块终结符并丢弃其后的死指令，
    // 保持运行时语义不变。
    for (index, block) in cfg.blocks().iter().enumerate() {
        let instructions = block.instructions();
        let mut terminator = None;
        for inst in instructions {
            if is_block_terminator(inst) {
                terminator = Some(inst);
                break;
            }
            mir_blocks[index].insts.push(lower_inst(ctx, inst)?);
        }
        mir_blocks[index].terminator = match terminator {
            Some(inst) => lower_terminator(ctx, inst, &block_map)?,
            None => MirTerminator::Unreachable,
        };
    }

    // 函数参数：按 entry 块中的 LoadArg 指令建立映射。
    let mut arg_values: BTreeMap<usize, MirValueId> = BTreeMap::new();
    let entry_insts = cfg
        .blocks()
        .get(entry.as_usize())
        .map(|block| block.instructions())
        .unwrap_or(&[]);
    for inst in entry_insts {
        if let Instruction::LoadArg { dst, index } = inst {
            let dst_var: Variable = match dst {
                Value::Variable(var) => *var,
                other => {
                    return Err(MirLowerError::new(format!(
                        "LoadArg dst must be a variable, got {other:?}"
                    )));
                }
            };
            arg_values
                .entry(*index)
                .or_insert(MirValueId::new(dst_var.as_usize() as u32));
        }
    }
    let mut params = Vec::with_capacity(param_count);
    for index in 0..param_count {
        let value = arg_values.get(&index).copied().ok_or_else(|| {
            MirLowerError::new(format!(
                "function {func_id} parameter {index} has no LoadArg in entry block"
            ))
        })?;
        params.push(value);
    }

    let flags = compute_local_flags(&mir_blocks);

    Ok(MirFunction {
        id: func_id,
        name: name.clone(),
        signature: MirSignature { name, param_count },
        params,
        blocks: mir_blocks,
        entry: entry_mir,
        flags,
    })
}

fn is_block_terminator(inst: &Instruction) -> bool {
    matches!(
        inst,
        Instruction::Return { .. }
            | Instruction::Jump { .. }
            | Instruction::BrIf { .. }
            | Instruction::Halt
            | Instruction::Trap { .. }
    )
}

fn compute_local_flags(blocks: &[MirBlock]) -> MirFunctionFlags {
    let mut flags = MirFunctionFlags::default();
    for block in blocks {
        for inst in &block.insts {
            match &inst.kind {
                MirInstKind::Await { .. } => {
                    flags.has_await = true;
                    flags.has_spawn_or_suspend = true;
                }
                MirInstKind::LoadEnv { .. } => {
                    flags.uses_host = true;
                    flags.uses_environment_lookup = true;
                }
                MirInstKind::CallNative { .. } => {
                    flags.has_spawn_or_suspend = true;
                    flags.uses_host = true;
                }
                MirInstKind::CallMethod {
                    target: MirMethodTargetDef::Host(_),
                    ..
                } => {
                    flags.uses_host = true;
                }
                _ => {}
            }
        }
    }
    flags
}

/// 跨函数传播效果 flags（保守：只要被引用函数带 await/spawn，本函数也标记）。
fn propagate_function_flags(module: &mut MirModule) {
    let mut iter = 0usize;
    loop {
        iter += 1;
        let mut changed = false;
        let flags_snapshot: BTreeMap<MirFunctionId, MirFunctionFlags> = module
            .functions
            .iter()
            .map(|f| (f.id, f.flags.clone()))
            .collect();

        for function in module.functions.iter_mut() {
            let mut referenced: BTreeSet<MirFunctionId> = BTreeSet::new();
            for block in &function.blocks {
                for inst in &block.insts {
                    match &inst.kind {
                        MirInstKind::CallDirect { func, .. } => {
                            referenced.insert(*func);
                        }
                        MirInstKind::MakeClosure { func, .. } => {
                            referenced.insert(*func);
                        }
                        _ => {}
                    }
                    for operand in inst_operands(inst) {
                        if let Some(func) = operand_function_ref(operand) {
                            referenced.insert(func);
                        }
                    }
                }
                for operand in terminator_operands(&block.terminator) {
                    if let Some(func) = operand_function_ref(operand) {
                        referenced.insert(func);
                    }
                }
            }
            for func_id in referenced {
                if let Some(target) = flags_snapshot.get(&func_id) {
                    if target.has_await && !function.flags.has_await {
                        function.flags.has_await = true;
                        changed = true;
                    }
                    if target.has_spawn_or_suspend && !function.flags.has_spawn_or_suspend {
                        function.flags.has_spawn_or_suspend = true;
                        changed = true;
                    }
                    if target.uses_host && !function.flags.uses_host {
                        function.flags.uses_host = true;
                        changed = true;
                    }
                    if target.uses_environment_lookup && !function.flags.uses_environment_lookup {
                        function.flags.uses_environment_lookup = true;
                        changed = true;
                    }
                }
            }
        }

        if !changed || iter >= 64 {
            break;
        }
    }
}

fn operand_function_ref(operand: &MirOperand) -> Option<MirFunctionId> {
    match operand {
        MirOperand::Function(func) => Some(*func),
        _ => None,
    }
}

fn inst_operands(inst: &MirInst) -> Vec<&MirOperand> {
    let mut operands = Vec::new();
    match &inst.kind {
        MirInstKind::MakeClosure { captures, .. } => operands.extend(captures),
        MirInstKind::Move { src, .. } => operands.push(src),
        MirInstKind::Unary { src, .. } => operands.push(src),
        MirInstKind::Binary { lhs, rhs, .. } => {
            operands.push(lhs);
            operands.push(rhs);
        }
        MirInstKind::Await { promise, .. } => operands.push(promise),
        MirInstKind::CallDirect { args, .. } => operands.extend(args),
        MirInstKind::CallIndirect { callable, args, .. } => {
            operands.push(callable);
            operands.extend(args);
        }
        MirInstKind::CallNative { func, args, .. } => {
            operands.push(func);
            operands.extend(args);
        }
        MirInstKind::CallMethod { object, args, .. } => {
            operands.push(object);
            operands.extend(args);
        }
        MirInstKind::PropertyGet { object, .. } => operands.push(object),
        MirInstKind::PropertySet { object, value, .. } => {
            operands.push(object);
            operands.push(value);
        }
        MirInstKind::IndexGet { object, index, .. } => {
            operands.push(object);
            operands.push(index);
        }
        MirInstKind::IndexSet {
            object,
            index,
            value,
        } => {
            operands.push(object);
            operands.push(index);
            operands.push(value);
        }
        MirInstKind::ArrayPush { array, value } => {
            operands.push(array);
            operands.push(value);
        }
        MirInstKind::MakeSlice { object, range, .. } => {
            operands.push(object);
            operands.push(range);
        }
        MirInstKind::MakeStructField { object, value, .. } => {
            operands.push(object);
            operands.push(value);
        }
        MirInstKind::MakeEnum { fields, .. } => operands.extend(fields),
        MirInstKind::TypeTag { object, .. } => operands.push(object),
        MirInstKind::EnumField { object, .. } => operands.push(object),
        MirInstKind::MakeRange { begin, end, .. } => {
            if let Some(begin) = begin {
                operands.push(begin);
            }
            if let Some(end) = end {
                operands.push(end);
            }
        }
        MirInstKind::MakeIterator { src, .. } => operands.push(src),
        MirInstKind::IterateNext { iter, .. } => operands.push(iter),
        _ => {}
    }
    operands
}

fn terminator_operands(terminator: &MirTerminator) -> Vec<&MirOperand> {
    let mut operands = Vec::new();
    match terminator {
        MirTerminator::Jump { args, .. } => operands.extend(args),
        MirTerminator::BrIf {
            cond,
            true_args,
            false_args,
            ..
        } => {
            operands.push(cond);
            operands.extend(true_args);
            operands.extend(false_args);
        }
        MirTerminator::Return { value } => {
            if let Some(value) = value {
                operands.push(value);
            }
        }
        _ => {}
    }
    operands
}

/// 降单条非终止指令。
fn lower_inst(ctx: &mut LowerCtx<'_>, inst: &Instruction) -> Result<MirInst, MirLowerError> {
    let (kind, effects) = match inst {
        Instruction::LoadArg { dst, index } => {
            let mir_dst = dst_value_id(dst)?;
            (
                MirInstKind::LoadArg {
                    dst: mir_dst,
                    index: *index,
                },
                Effects::PURE,
            )
        }
        Instruction::LoadConst { dst, const_id } => {
            let mir_dst = dst_value_id(dst)?;
            let mir_constant = ctx.load_const_id(const_id)?;
            (
                MirInstKind::LoadConst {
                    dst: mir_dst,
                    constant: mir_constant,
                },
                Effects::PURE,
            )
        }
        Instruction::LoadEnv { dst, name } => {
            let mir_dst = dst_value_id(dst)?;
            let mir_name = ctx.name_constant_id(name)?;
            (
                MirInstKind::LoadEnv {
                    dst: mir_dst,
                    name: mir_name,
                },
                Effects {
                    may_throw: true,
                    is_pure: false,
                    ..Effects::PURE
                },
            )
        }
        Instruction::LoadCapture { dst, index } => {
            let mir_dst = dst_value_id(dst)?;
            (
                MirInstKind::LoadCapture {
                    dst: mir_dst,
                    index: *index,
                },
                Effects::PURE,
            )
        }
        Instruction::MakeClosure {
            dst,
            func,
            captures,
        } => {
            let mir_dst = dst_value_id(dst)?;
            let mir_func = ctx.function_id(func.as_usize() as u32)?;
            let mir_captures = ctx.operands(captures)?;
            (
                MirInstKind::MakeClosure {
                    dst: mir_dst,
                    func: mir_func,
                    captures: mir_captures,
                },
                Effects::GC,
            )
        }
        Instruction::Move { dst, src } => {
            let mir_dst = dst_value_id(dst)?;
            let mir_src = ctx.operand(src)?;
            (
                MirInstKind::Move {
                    dst: mir_dst,
                    src: mir_src,
                },
                Effects::PURE,
            )
        }
        Instruction::UnaryOp { op, dst, src } => {
            let mir_dst = dst_value_id(dst)?;
            let mir_src = ctx.operand(src)?;
            let mir_op = ir_opcode_to_unary(*op)?;
            (
                MirInstKind::Unary {
                    op: mir_op,
                    dst: mir_dst,
                    src: mir_src,
                },
                Effects::THROW,
            )
        }
        Instruction::BinaryOp { op, dst, lhs, rhs } => {
            let mir_dst = dst_value_id(dst)?;
            let mir_lhs = ctx.operand(lhs)?;
            let mir_rhs = ctx.operand(rhs)?;
            let mir_op = ir_opcode_to_binary(*op)?;
            (
                MirInstKind::Binary {
                    op: mir_op,
                    dst: mir_dst,
                    lhs: mir_lhs,
                    rhs: mir_rhs,
                },
                // 动态类型/NaN/非法对象都可能抛错；保守标记。
                Effects::THROW,
            )
        }
        Instruction::Await { promise, dst } => {
            let mir_dst = dst_value_id(dst)?;
            let mir_promise = ctx.operand(promise)?;
            (
                MirInstKind::Await {
                    promise: mir_promise,
                    dst: mir_dst,
                },
                Effects::SUSPEND,
            )
        }
        Instruction::Call { func, args, result } => {
            let mir_dst = dst_value_id(result)?;
            let mir_func = match func {
                Value::Function(fid) => ctx.function_id(fid.as_usize() as u32)?,
                other => {
                    return Err(MirLowerError::new(format!(
                        "Call func must be Function, got {other:?}"
                    )));
                }
            };
            let mir_args = ctx.operands(args)?;
            (
                MirInstKind::CallDirect {
                    dst: mir_dst,
                    func: mir_func,
                    args: mir_args,
                },
                Effects::MAY_THROW_AND_GC,
            )
        }
        Instruction::CallEx {
            callable,
            args,
            result,
        } => {
            let mir_dst = dst_value_id(result)?;
            let mir_callable = ctx.operand(callable)?;
            let mir_args = ctx.operands(args)?;
            (
                MirInstKind::CallIndirect {
                    dst: mir_dst,
                    callable: mir_callable,
                    args: mir_args,
                },
                Effects::MAY_THROW_AND_GC,
            )
        }
        Instruction::CallNative { func, args, result } => {
            let mir_dst = dst_value_id(result)?;
            let mir_func = ctx.operand(func)?;
            let mir_args = ctx.operands(args)?;
            (
                MirInstKind::CallNative {
                    dst: mir_dst,
                    func: mir_func,
                    args: mir_args,
                },
                Effects::MAY_THROW_AND_GC,
            )
        }
        Instruction::MethodCall {
            object,
            target,
            args,
            result,
        } => {
            let mir_dst = dst_value_id(result)?;
            let mir_object = ctx.operand(object)?;
            let mir_args = ctx.operands(args)?;
            let mir_target = match target {
                MethodTarget::Builtin(method) => {
                    MirMethodTargetDef::Builtin(method.as_usize() as u32)
                }
                MethodTarget::Host(cid) => {
                    MirMethodTargetDef::Host(ctx.constant_id(cid.as_usize() as u32)?)
                }
            };
            (
                MirInstKind::CallMethod {
                    dst: mir_dst,
                    object: mir_object,
                    target: mir_target,
                    args: mir_args,
                },
                Effects::MAY_THROW_AND_GC,
            )
        }
        Instruction::PropertyGet {
            dst,
            object,
            property,
        } => {
            let mir_dst = dst_value_id(dst)?;
            let mir_object = ctx.operand(object)?;
            let mir_property = ctx.name_constant_id(property)?;
            (
                MirInstKind::PropertyGet {
                    dst: mir_dst,
                    object: mir_object,
                    property: mir_property,
                },
                Effects::MAY_THROW_AND_GC,
            )
        }
        Instruction::PropertySet {
            object,
            property,
            value,
        } => {
            let mir_object = ctx.operand(object)?;
            let mir_property = ctx.name_constant_id(property)?;
            let mir_value = ctx.operand(value)?;
            (
                MirInstKind::PropertySet {
                    object: mir_object,
                    property: mir_property,
                    value: mir_value,
                },
                Effects::MAY_THROW_AND_GC,
            )
        }
        Instruction::IndexGet { dst, object, index } => {
            let mir_dst = dst_value_id(dst)?;
            let mir_object = ctx.operand(object)?;
            let mir_index = ctx.operand(index)?;
            (
                MirInstKind::IndexGet {
                    dst: mir_dst,
                    object: mir_object,
                    index: mir_index,
                },
                Effects::MAY_THROW_AND_GC,
            )
        }
        Instruction::IndexSet {
            object,
            index,
            value,
        } => {
            let mir_object = ctx.operand(object)?;
            let mir_index = ctx.operand(index)?;
            let mir_value = ctx.operand(value)?;
            (
                MirInstKind::IndexSet {
                    object: mir_object,
                    index: mir_index,
                    value: mir_value,
                },
                Effects::MAY_THROW_AND_GC,
            )
        }
        Instruction::MakeArray { dst } => {
            let mir_dst = dst_value_id(dst)?;
            (MirInstKind::MakeArray { dst: mir_dst }, Effects::GC)
        }
        Instruction::ArrayPush { array, value } => {
            let mir_array = ctx.operand(array)?;
            let mir_value = ctx.operand(value)?;
            (
                MirInstKind::ArrayPush {
                    array: mir_array,
                    value: mir_value,
                },
                Effects::THROW,
            )
        }
        Instruction::MakeMap { dst } => {
            let mir_dst = dst_value_id(dst)?;
            (MirInstKind::MakeMap { dst: mir_dst }, Effects::GC)
        }
        Instruction::MakeTable { dst } => {
            let mir_dst = dst_value_id(dst)?;
            (MirInstKind::MakeTable { dst: mir_dst }, Effects::GC)
        }
        Instruction::MakeSlice { dst, object, range } => {
            let mir_dst = dst_value_id(dst)?;
            let mir_object = ctx.operand(object)?;
            let mir_range = ctx.operand(range)?;
            (
                MirInstKind::MakeSlice {
                    dst: mir_dst,
                    object: mir_object,
                    range: mir_range,
                },
                Effects::MAY_THROW_AND_GC,
            )
        }
        Instruction::MakeStruct { dst, name } => {
            let mir_dst = dst_value_id(dst)?;
            let mir_name = ctx.name_constant_id(name)?;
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
            let mir_object = ctx.operand(object)?;
            let mir_field = ctx.name_constant_id(field)?;
            let mir_value = ctx.operand(value)?;
            (
                MirInstKind::MakeStructField {
                    object: mir_object,
                    field: mir_field,
                    value: mir_value,
                },
                Effects::THROW,
            )
        }
        Instruction::MakeEnum { dst, tag, fields } => {
            let mir_dst = dst_value_id(dst)?;
            let mir_tag = ctx.name_constant_id(tag)?;
            let mir_fields = ctx.operands(fields)?;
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
            let mir_dst = dst_value_id(dst)?;
            let mir_object = ctx.operand(object)?;
            (
                MirInstKind::TypeTag {
                    dst: mir_dst,
                    object: mir_object,
                },
                Effects::PURE,
            )
        }
        Instruction::EnumField { dst, object, index } => {
            let mir_dst = dst_value_id(dst)?;
            let mir_object = ctx.operand(object)?;
            (
                MirInstKind::EnumField {
                    dst: mir_dst,
                    object: mir_object,
                    index: *index,
                },
                Effects::THROW,
            )
        }
        Instruction::Trap { message } => {
            let mir_message = ctx.name_constant_id(message)?;
            (
                MirInstKind::Trap {
                    message: mir_message,
                },
                Effects::THROW,
            )
        }
        Instruction::MakeIterator {
            src: iter,
            dst: result,
        } => {
            let mir_dst = dst_value_id(result)?;
            let mir_src = ctx.operand(iter)?;
            (
                MirInstKind::MakeIterator {
                    dst: mir_dst,
                    src: mir_src,
                },
                Effects::MAY_THROW_AND_GC,
            )
        }
        Instruction::IterateNext {
            iter,
            item,
            has_next,
        } => {
            let mir_item = dst_value_id(item)?;
            let mir_has_next = dst_value_id(has_next)?;
            let mir_iter = ctx.operand(iter)?;
            (
                MirInstKind::IterateNext {
                    item: mir_item,
                    has_next: mir_has_next,
                    iter: mir_iter,
                },
                Effects::MAY_THROW_AND_GC,
            )
        }
        Instruction::MakeRange {
            op,
            begin,
            end,
            result,
        } => {
            let mir_dst = dst_value_id(result)?;
            let mir_begin = begin.as_ref().map(|v| ctx.operand(v)).transpose()?;
            let mir_end = end.as_ref().map(|v| ctx.operand(v)).transpose()?;
            let mir_op = ir_opcode_to_range(*op)?;
            (
                MirInstKind::MakeRange {
                    dst: mir_dst,
                    op: mir_op,
                    begin: mir_begin,
                    end: mir_end,
                },
                Effects::MAY_THROW_AND_GC,
            )
        }
        Instruction::Return { .. }
        | Instruction::Jump { .. }
        | Instruction::BrIf { .. }
        | Instruction::Halt => {
            return Err(MirLowerError::new(format!(
                "terminator appeared before block end: {inst:?}"
            )));
        }
    };

    Ok(MirInst {
        kind,
        effects,
        span: None,
    })
}

fn dst_value_id(value: &Value) -> Result<MirValueId, MirLowerError> {
    match value {
        Value::Variable(var) => Ok(MirValueId::new(var.as_usize() as u32)),
        other => Err(MirLowerError::new(format!(
            "instruction destination must be a variable, got {other:?}"
        ))),
    }
}

/// 降终结符。
fn lower_terminator(
    ctx: &mut LowerCtx<'_>,
    inst: &Instruction,
    block_map: &BTreeMap<BlockId, MirBlockId>,
) -> Result<MirTerminator, MirLowerError> {
    match inst {
        Instruction::Return { value } => {
            let mir_value = value.as_ref().map(|v| ctx.operand(v)).transpose()?;
            Ok(MirTerminator::Return { value: mir_value })
        }
        Instruction::Jump { dst, args } => {
            let mir_target = *block_map
                .get(&dst.to_block())
                .ok_or_else(|| MirLowerError::new(format!("unknown jump target {dst:?}")))?;
            let mir_args = ctx.operands(args)?;
            Ok(MirTerminator::Jump {
                target: mir_target,
                args: mir_args,
            })
        }
        Instruction::BrIf {
            condition,
            true_blk,
            false_blk,
            true_args,
            false_args,
        } => {
            let mir_cond = ctx.operand(condition)?;
            let mir_true = *block_map
                .get(&true_blk.to_block())
                .ok_or_else(|| MirLowerError::new("unknown BrIf true target"))?;
            let mir_false = *block_map
                .get(&false_blk.to_block())
                .ok_or_else(|| MirLowerError::new("unknown BrIf false target"))?;
            let mir_true_args = ctx.operands(true_args)?;
            let mir_false_args = ctx.operands(false_args)?;
            Ok(MirTerminator::BrIf {
                cond: mir_cond,
                true_block: mir_true,
                false_block: mir_false,
                true_args: mir_true_args,
                false_args: mir_false_args,
            })
        }
        Instruction::Halt => Ok(MirTerminator::Halt),
        Instruction::Trap { message } => {
            let mir_message = ctx.name_constant_id(message)?;
            Ok(MirTerminator::Trap {
                message: mir_message,
            })
        }
        other => Err(MirLowerError::new(format!(
            "unexpected block terminator: {other:?}"
        ))),
    }
}

/// 把 bytecode::Opcode 映射到 MIR 单目运算。
fn ir_opcode_to_unary(op: Opcode) -> Result<MirUnaryOp, MirLowerError> {
    match op {
        Opcode::Not => Ok(MirUnaryOp::Not),
        Opcode::Neg => Ok(MirUnaryOp::Neg),
        Opcode::Len => Ok(MirUnaryOp::Len),
        other => Err(MirLowerError::new(format!(
            "unsupported unary opcode {other:?}"
        ))),
    }
}

/// 把 bytecode::Opcode 映射到 MIR 二元运算。
fn ir_opcode_to_binary(op: Opcode) -> Result<MirBinaryOp, MirLowerError> {
    match op {
        Opcode::Addx => Ok(MirBinaryOp::Add),
        Opcode::Subx => Ok(MirBinaryOp::Sub),
        Opcode::Mulx => Ok(MirBinaryOp::Mul),
        Opcode::Divx => Ok(MirBinaryOp::Div),
        Opcode::Remx => Ok(MirBinaryOp::Rem),
        Opcode::And => Ok(MirBinaryOp::And),
        Opcode::Or => Ok(MirBinaryOp::Or),
        Opcode::Less => Ok(MirBinaryOp::Less),
        Opcode::LessEqual => Ok(MirBinaryOp::LessEqual),
        Opcode::Greater => Ok(MirBinaryOp::Greater),
        Opcode::GreaterEqual => Ok(MirBinaryOp::GreaterEqual),
        Opcode::Equal => Ok(MirBinaryOp::Equal),
        Opcode::NotEqual => Ok(MirBinaryOp::NotEqual),
        other => Err(MirLowerError::new(format!(
            "unsupported binary opcode {other:?}"
        ))),
    }
}

/// 把 bytecode::Opcode 映射到 MIR 范围操作。
fn ir_opcode_to_range(op: Opcode) -> Result<MirRangeOp, MirLowerError> {
    match op {
        Opcode::Range => Ok(MirRangeOp::Range),
        Opcode::RangeInclusive => Ok(MirRangeOp::RangeInclusive),
        Opcode::RangeFrom => Ok(MirRangeOp::RangeFrom),
        Opcode::RangeTo => Ok(MirRangeOp::RangeTo),
        Opcode::RangeToInclusive => Ok(MirRangeOp::RangeToInclusive),
        Opcode::RangeFull => Ok(MirRangeOp::RangeFull),
        other => Err(MirLowerError::new(format!(
            "unsupported range opcode {other:?}"
        ))),
    }
}

fn lower_ir_function(
    ctx: &mut LowerCtx<'_>,
    func_id: MirFunctionId,
    name: Option<String>,
    param_count: usize,
    entry: BlockId,
    cfg: &ControlFlowGraph,
) -> Result<MirFunction, MirLowerError> {
    lower_function(ctx, func_id, name, param_count, entry, cfg)
}

/// 把 `IrUnit`（主 CFG + 每个函数 CFG）降成 `MirModule`。
///
/// 主 CFG 映射为模块的 `main` 函数（id 0）；第 i 个 `IrFunction` 映射为
/// `MirFunctionId(i + 1)`。旧常量池里的 String 常量按原顺序成为 MIR 常量池
/// 前缀，内联原始值常量追加在后；字节码后端只把 String 常量放进
/// bytecode 常量池，因此原有常量池顺序保持不变。
pub fn lower_ir_unit(unit: &IrUnit) -> Result<MirModule, MirLowerError> {
    let mut module = MirModule::new();
    let mut const_map: BTreeMap<u32, MirConstantId> = BTreeMap::new();

    for (index, ir_const) in unit.constants.iter().enumerate() {
        let mir_const = MirConstant::from(ir_const);
        let id = module.intern_constant(mir_const);
        const_map.insert(index as u32, id);
    }

    let mut func_map: BTreeMap<u32, MirFunctionId> = BTreeMap::new();
    for (index, ir_func) in unit.functions.iter().enumerate() {
        func_map.insert(
            ir_func.id.as_usize() as u32,
            MirFunctionId::new(index as u32 + 1),
        );
    }

    let (main_func, functions) = {
        let mut ctx = LowerCtx {
            module: &mut module,
            const_map: &const_map,
            func_map: &func_map,
        };

        // 主 CFG → main 函数。
        let main_cfg = &unit.control_flow_graph;
        let main_entry = main_cfg
            .entry()
            .ok_or_else(|| MirLowerError::new("main CFG must have entry"))?;
        let main_func = lower_ir_function(
            &mut ctx,
            MirFunctionId::new(0),
            Some("main".to_string()),
            0,
            main_entry,
            main_cfg,
        )?;

        // 每个 IrFunction → 普通函数。
        let mut functions = Vec::with_capacity(unit.functions.len());
        for (index, ir_func) in unit.functions.iter().enumerate() {
            let func_id = MirFunctionId::new(index as u32 + 1);
            let name = Some(ir_func.signature.name.to_string());
            let param_count = ir_func.signature.params.len();
            let entry = ir_func
                .control_flow_graph
                .entry()
                .ok_or_else(|| MirLowerError::new(format!("function {func_id} has no entry")))?;
            let func = lower_ir_function(
                &mut ctx,
                func_id,
                name,
                param_count,
                entry,
                &ir_func.control_flow_graph,
            )?;
            functions.push(func);
        }
        (main_func, functions)
    };

    module.main = main_func.id;
    module
        .function_symbols
        .insert(main_func.id, "main".to_string());
    module.functions.push(main_func);
    for func in functions {
        if let Some(ref name) = func.name {
            module.function_symbols.insert(func.id, name.clone());
        }
        module.functions.push(func);
    }

    propagate_function_flags(&mut module);

    verify_mir(&module).map_err(|e| MirLowerError::new(format!("MIR verifier: {e}")))?;

    Ok(module)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::bytecode::Constant;
    use crate::compiler::ir::builder::{FunctionBuilder, InstBuilder, IrBuilder};
    use crate::compiler::ir::{Instruction, IrFunction, IrUnit, Name, Value};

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
        let module = lower_ir_unit(&unit).unwrap();
        assert_eq!(module.functions.len(), 1);
        assert_eq!(module.main.as_u32(), 0);
        let main_fn = &module.functions[0];
        assert_eq!(main_fn.blocks.len(), 1);
        match &main_fn.blocks[0].terminator {
            MirTerminator::Halt => {}
            other => panic!("expected Halt, got {other:?}"),
        }
    }

    #[test]
    fn lower_load_const_and_return() {
        let mut unit = IrUnit::new();
        let builder: &mut dyn InstBuilder = &mut IrBuilder::new(&mut unit);
        let entry = builder.create_block(Name::new("entry"));
        builder.switch_to_block(entry);
        builder.set_entry(entry);

        let const_value = builder.make_constant(Constant::from("hello"));
        let dst = builder.alloc();
        builder.emit(Instruction::LoadConst {
            dst,
            const_id: const_value,
        });
        builder.return_(Some(dst));

        let module = lower_ir_unit(&unit).unwrap();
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
            MirTerminator::Return {
                value: Some(operand),
            } => {
                assert!(matches!(operand, MirOperand::Value(_)));
            }
            other => panic!("expected Return Some, got {other:?}"),
        }
    }

    #[test]
    fn lower_function_with_call() {
        let mut unit = IrUnit::new();

        let fid = {
            let sig = crate::compiler::ir::FuncSignature::new(Name::new("f"), Vec::new());
            let fid = unit.declare_function(sig.clone());
            let mut func = IrFunction::new(fid, sig);
            let mut func_builder = FunctionBuilder::new(&mut unit, &mut func);
            let f_entry = func_builder.create_block(Name::new("f_entry"));
            func_builder.switch_to_block(f_entry);
            func_builder.set_entry(f_entry);
            func_builder.return_(None);
            unit.define_function(fid, func);
            fid
        };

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

        let module = lower_ir_unit(&unit).unwrap();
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

    #[test]
    fn lower_static_names_and_function_operands() {
        let mut unit = IrUnit::new();
        let prop = unit.make_constant(Constant::from("prop"));
        let prop_value = Value::Constant(prop);

        let fid = {
            let sig = crate::compiler::ir::FuncSignature::new(Name::new("f"), Vec::new());
            let fid = unit.declare_function(sig.clone());
            let mut func = IrFunction::new(fid, sig);
            let mut func_builder = FunctionBuilder::new(&mut unit, &mut func);
            let entry = func_builder.create_block(Name::new("f_entry"));
            func_builder.switch_to_block(entry);
            func_builder.set_entry(entry);
            func_builder.return_(None);
            unit.define_function(fid, func);
            fid
        };

        let builder: &mut dyn InstBuilder = &mut IrBuilder::new(&mut unit);
        let entry = builder.create_block(Name::new("main"));
        builder.switch_to_block(entry);
        builder.set_entry(entry);
        let get = builder.alloc();
        builder.emit(Instruction::PropertyGet {
            dst: get,
            object: Value::Primitive(Primitive::Null),
            property: prop_value,
        });
        let moved = builder.alloc();
        builder.emit(Instruction::Move {
            dst: moved,
            src: Value::Function(fid),
        });
        builder.make_halt();

        let module = lower_ir_unit(&unit).unwrap();
        let block = &module.functions[0].blocks[0];
        match &block.insts[0].kind {
            MirInstKind::PropertyGet { property, .. } => {
                assert_eq!(
                    module.constants[property.as_usize()],
                    MirConstant::String("prop".into())
                );
            }
            other => panic!("expected PropertyGet, got {other:?}"),
        }
        match &block.insts[1].kind {
            MirInstKind::Move { src, .. } => {
                assert!(matches!(src, MirOperand::Function(id) if *id == MirFunctionId::new(1)));
            }
            other => panic!("expected Move of function ref, got {other:?}"),
        }
    }

    #[test]
    fn lower_inline_primitive_operands() {
        let mut unit = IrUnit::new();
        let builder: &mut dyn InstBuilder = &mut IrBuilder::new(&mut unit);
        let entry = builder.create_block(Name::new("entry"));
        builder.switch_to_block(entry);
        builder.set_entry(entry);
        let dst = builder.alloc();
        builder.emit(Instruction::BinaryOp {
            op: Opcode::Addx,
            dst,
            lhs: Value::Primitive(Primitive::Integer(1)),
            rhs: Value::Primitive(Primitive::Integer(2)),
        });
        builder.return_(Some(Value::Primitive(Primitive::Integer(3))));

        let module = lower_ir_unit(&unit).unwrap();
        let block = &module.functions[0].blocks[0];
        match &block.insts[0].kind {
            MirInstKind::Binary { lhs, rhs, .. } => {
                assert!(matches!(lhs, MirOperand::Constant(_)));
                assert!(matches!(rhs, MirOperand::Constant(_)));
            }
            other => panic!("expected Binary, got {other:?}"),
        }
        match &block.terminator {
            MirTerminator::Return {
                value: Some(operand),
            } => {
                assert!(matches!(operand, MirOperand::Constant(_)));
            }
            other => panic!("expected Return Some, got {other:?}"),
        }
    }
}
