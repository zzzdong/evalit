//! MIR → legacy IR (`IrUnit`) 桥接（过渡/差分用途）。
//!
//! 将 `MirModule` 转换回旧的 `IrUnit`（`ControlFlowGraph` + `Instruction`），
//! 用于与旧 `Codegen` 做双路径差分验证。正式编译主线走 `mir::codegen`。
//!
//! 约定：MIR 函数 id 与旧 `FunctionId` 的关系为
//! - main 固定为 `MirFunctionId(0)`；
//! - 第 i 个普通函数为 `MirFunctionId(i + 1)`，对应旧 `FunctionId(i)`。

use std::collections::BTreeMap;
use std::sync::Arc;

use crate::bytecode::{Constant, ConstantId, FunctionId, Primitive};
use crate::compiler::ir::cfg::ControlFlowGraph;
use crate::compiler::ir::instruction::{BlockId, Instruction, MethodTarget, Variable};
use crate::compiler::ir::{FuncParam, FuncSignature, IrFunction, IrUnit, Name, Value};
use crate::runtime::vm::builtin::BuiltinMethod;

use super::ids::*;
use super::inst::*;
use super::module::*;

/// MIR 函数 id → 旧 bytecode `FunctionId`。
fn mir_function_id_to_legacy(id: MirFunctionId) -> FunctionId {
    FunctionId::new(id.as_u32().saturating_sub(1))
}

pub(crate) struct BridgeCtx<'a> {
    pub(crate) module: &'a MirModule,
    pub(crate) const_map: &'a BTreeMap<u32, ConstantId>,
}

impl<'a> BridgeCtx<'a> {
    pub(crate) fn constant_id(&self, id: MirConstantId) -> Result<ConstantId, String> {
        self.const_map
            .get(&id.as_u32())
            .copied()
            .ok_or_else(|| format!("MIR constant {id} is not a string constant"))
    }

    pub(crate) fn legacy_value(&self, operand: &MirOperand) -> Result<Value, String> {
        match operand {
            MirOperand::Value(v) => Ok(Value::Variable(Variable::new(v.as_usize()))),
            MirOperand::Function(func) => Ok(Value::Function(mir_function_id_to_legacy(*func))),
            MirOperand::Constant(constant) => {
                let Some(value) = self.module.constants.get(constant.as_usize()) else {
                    return Err(format!("constant id {constant} out of range"));
                };
                match value {
                    MirConstant::String(_) => Ok(Value::Constant(self.constant_id(*constant)?)),
                    other => Ok(Value::Primitive(mir_constant_to_primitive(other)?)),
                }
            }
        }
    }

    pub(crate) fn name_value(&self, constant: MirConstantId) -> Result<Value, String> {
        Ok(Value::Constant(self.constant_id(constant)?))
    }
}

fn mir_constant_to_primitive(constant: &MirConstant) -> Result<Primitive, String> {
    match constant {
        MirConstant::Null => Ok(Primitive::Null),
        MirConstant::Bool(b) => Ok(Primitive::Boolean(*b)),
        MirConstant::Byte(b) => Ok(Primitive::Byte(*b)),
        MirConstant::Int(i) => Ok(Primitive::Integer(*i)),
        MirConstant::Float(bits) => Ok(Primitive::Float(f64::from_bits(*bits))),
        MirConstant::Char(c) => Ok(Primitive::Char(*c)),
        MirConstant::String(_) => Err("expected primitive constant, got String".into()),
    }
}

/// 将 `MirModule` 转换为 `IrUnit`。
#[allow(dead_code)]
pub fn mir_to_legacy(module: &MirModule) -> Result<IrUnit, String> {
    let mut unit = IrUnit::new();

    // 常量池映射：MirConstantId → ConstantId（仅搬运 String 常量）。
    let mut const_map: BTreeMap<u32, ConstantId> = BTreeMap::new();
    for (index, mir_const) in module.constants.iter().enumerate() {
        if let MirConstant::String(s) = mir_const {
            let constant = Constant::String(Arc::new(s.clone()));
            let const_id = unit.make_constant(constant);
            const_map.insert(index as u32, const_id);
        }
    }

    let main_func = module
        .get_function(module.main)
        .ok_or_else(|| "MIR module has no main function".to_string())?;
    let main_id = main_func.id.as_u32();
    let mut function_id_map: BTreeMap<MirFunctionId, FunctionId> = BTreeMap::new();
    for func in &module.functions {
        if func.id == module.main {
            continue;
        }
        function_id_map.insert(func.id, mir_function_id_to_legacy(func.id));
    }

    let ctx = BridgeCtx {
        module,
        const_map: &const_map,
    };

    unit.control_flow_graph = mir_function_to_cfg(main_func, &ctx)?;
    let _ = main_id;

    for func in &module.functions {
        if func.id == module.main {
            continue;
        }
        let legacy_id = *function_id_map
            .get(&func.id)
            .ok_or_else(|| format!("missing function id mapping for {}", func.id))?;
        let ir_func = mir_function_to_ir_function(func, legacy_id, &ctx)?;
        let legacy_index = ir_func.id.as_usize();
        // 按 legacy id 升序保证与旧 unit.functions 顺序一致。
        if legacy_index == unit.functions.len() {
            unit.functions.push(ir_func);
        } else {
            while unit.functions.len() < legacy_index {
                // 不应出现空洞；占位保持索引一致。
                let placeholder_id = FunctionId::new(unit.functions.len() as u32);
                unit.functions.push(IrFunction::new(
                    placeholder_id,
                    FuncSignature::new(
                        Name::new(format!("__hole{}", placeholder_id.as_usize())),
                        Vec::new(),
                    ),
                ));
            }
            unit.functions[legacy_index] = ir_func;
        }
    }

    Ok(unit)
}

#[allow(dead_code)]
fn mir_function_to_cfg(
    func: &MirFunction,
    ctx: &BridgeCtx<'_>,
) -> Result<ControlFlowGraph, String> {
    let mut cfg = ControlFlowGraph::new();
    let mut block_map: BTreeMap<MirBlockId, BlockId> = BTreeMap::new();

    for block in &func.blocks {
        if block.id.as_usize() != cfg.blocks().len() {
            return Err(format!("block id {} is not dense", block.id));
        }
        let ir_block_id = BlockId::new(block.id.as_usize());
        block_map.insert(block.id, ir_block_id);
        cfg.create_block(Name::new(format!("block{}", block.id.as_u32())));
        let params: Vec<Variable> = block
            .params
            .iter()
            .map(|v| Variable::new(v.as_usize()))
            .collect();
        cfg.set_block_params(ir_block_id, params);
    }

    cfg.set_entry(
        *block_map
            .get(&func.entry)
            .ok_or_else(|| format!("invalid entry block {}", func.entry))?,
    );

    for block in &func.blocks {
        let ir_block_id = block_map[&block.id];
        cfg.switch_to_block(ir_block_id);
        for inst in &block.insts {
            cfg.emit(mir_inst_to_legacy_instruction(inst, ctx)?);
        }
        cfg.emit(mir_terminator_to_legacy_instruction(
            &block.terminator,
            ctx,
        )?);
    }
    Ok(cfg)
}

#[allow(dead_code)]
fn mir_function_to_ir_function(
    func: &MirFunction,
    legacy_id: FunctionId,
    ctx: &BridgeCtx<'_>,
) -> Result<IrFunction, String> {
    let signature = FuncSignature::new(
        func.name
            .clone()
            .unwrap_or_else(|| format!("f{}", legacy_id.as_usize())),
        (0..func.signature.param_count)
            .map(|i| FuncParam::new(format!("p{i}")))
            .collect(),
    );
    let mut ir_func = IrFunction::new(legacy_id, signature);
    let mut block_map: BTreeMap<MirBlockId, BlockId> = BTreeMap::new();
    for block in &func.blocks {
        if block.id.as_usize() != ir_func.control_flow_graph.blocks().len() {
            return Err(format!("block id {} is not dense", block.id));
        }
        let ir_block_id = BlockId::new(block.id.as_usize());
        block_map.insert(block.id, ir_block_id);
        ir_func
            .control_flow_graph
            .create_block(Name::new(format!("block{}", block.id.as_u32())));
        let params: Vec<Variable> = block
            .params
            .iter()
            .map(|v| Variable::new(v.as_usize()))
            .collect();
        ir_func
            .control_flow_graph
            .set_block_params(ir_block_id, params);
    }
    ir_func.control_flow_graph.set_entry(
        *block_map
            .get(&func.entry)
            .ok_or_else(|| format!("invalid entry block {}", func.entry))?,
    );
    for block in &func.blocks {
        let ir_block_id = block_map[&block.id];
        ir_func.control_flow_graph.switch_to_block(ir_block_id);
        for inst in &block.insts {
            ir_func
                .control_flow_graph
                .emit(mir_inst_to_legacy_instruction(inst, ctx)?);
        }
        ir_func
            .control_flow_graph
            .emit(mir_terminator_to_legacy_instruction(
                &block.terminator,
                ctx,
            )?);
    }
    Ok(ir_func)
}

fn value_of(v: MirValueId) -> Value {
    Value::Variable(Variable::new(v.as_usize()))
}

pub(crate) fn mir_inst_to_legacy_instruction(
    inst: &MirInst,
    ctx: &BridgeCtx<'_>,
) -> Result<Instruction, String> {
    let instruction = match &inst.kind {
        MirInstKind::LoadArg { dst, index } => Instruction::LoadArg {
            dst: value_of(*dst),
            index: *index,
        },
        MirInstKind::LoadConst { dst, constant } => {
            let dst_value = value_of(*dst);
            match ctx.module.constants.get(constant.as_usize()) {
                Some(MirConstant::String(_)) => Instruction::LoadConst {
                    dst: dst_value,
                    const_id: Value::Constant(ctx.constant_id(*constant)?),
                },
                Some(other) => Instruction::Move {
                    dst: dst_value,
                    src: Value::Primitive(mir_constant_to_primitive(other)?),
                },
                None => return Err(format!("constant id {constant} out of range")),
            }
        }
        MirInstKind::LoadEnv { dst, name } => Instruction::LoadEnv {
            dst: value_of(*dst),
            name: ctx.name_value(*name)?,
        },
        MirInstKind::LoadCapture { dst, index } => Instruction::LoadCapture {
            dst: value_of(*dst),
            index: *index,
        },
        MirInstKind::MakeClosure {
            dst,
            func,
            captures,
        } => Instruction::MakeClosure {
            dst: value_of(*dst),
            func: mir_function_id_to_legacy(*func),
            captures: captures
                .iter()
                .map(|op| ctx.legacy_value(op))
                .collect::<Result<Vec<_>, _>>()?,
        },
        MirInstKind::Move { dst, src } => Instruction::Move {
            dst: value_of(*dst),
            src: ctx.legacy_value(src)?,
        },
        MirInstKind::Unary { op, dst, src } => Instruction::UnaryOp {
            op: mir_unary_op_to_legacy(*op),
            dst: value_of(*dst),
            src: ctx.legacy_value(src)?,
        },
        MirInstKind::Binary { op, dst, lhs, rhs } => Instruction::BinaryOp {
            op: mir_binary_op_to_legacy(*op),
            dst: value_of(*dst),
            lhs: ctx.legacy_value(lhs)?,
            rhs: ctx.legacy_value(rhs)?,
        },
        MirInstKind::Await { promise, dst } => Instruction::Await {
            promise: ctx.legacy_value(promise)?,
            dst: value_of(*dst),
        },
        MirInstKind::CallDirect { dst, func, args } => Instruction::Call {
            func: Value::Function(mir_function_id_to_legacy(*func)),
            args: args
                .iter()
                .map(|op| ctx.legacy_value(op))
                .collect::<Result<Vec<_>, _>>()?,
            result: value_of(*dst),
        },
        MirInstKind::CallIndirect {
            dst,
            callable,
            args,
        } => Instruction::CallEx {
            callable: ctx.legacy_value(callable)?,
            args: args
                .iter()
                .map(|op| ctx.legacy_value(op))
                .collect::<Result<Vec<_>, _>>()?,
            result: value_of(*dst),
        },
        MirInstKind::CallNative { dst, func, args } => Instruction::CallNative {
            func: ctx.legacy_value(func)?,
            args: args
                .iter()
                .map(|op| ctx.legacy_value(op))
                .collect::<Result<Vec<_>, _>>()?,
            result: value_of(*dst),
        },
        MirInstKind::CallMethod {
            dst,
            object,
            target,
            args,
        } => Instruction::MethodCall {
            object: ctx.legacy_value(object)?,
            target: mir_method_target_to_legacy(target, ctx)?,
            args: args
                .iter()
                .map(|op| ctx.legacy_value(op))
                .collect::<Result<Vec<_>, _>>()?,
            result: value_of(*dst),
        },
        MirInstKind::PropertyGet {
            dst,
            object,
            property,
        } => Instruction::PropertyGet {
            dst: value_of(*dst),
            object: ctx.legacy_value(object)?,
            property: ctx.name_value(*property)?,
        },
        MirInstKind::PropertySet {
            object,
            property,
            value,
        } => Instruction::PropertySet {
            object: ctx.legacy_value(object)?,
            property: ctx.name_value(*property)?,
            value: ctx.legacy_value(value)?,
        },
        MirInstKind::IndexGet { dst, object, index } => Instruction::IndexGet {
            dst: value_of(*dst),
            object: ctx.legacy_value(object)?,
            index: ctx.legacy_value(index)?,
        },
        MirInstKind::IndexSet {
            object,
            index,
            value,
        } => Instruction::IndexSet {
            object: ctx.legacy_value(object)?,
            index: ctx.legacy_value(index)?,
            value: ctx.legacy_value(value)?,
        },
        MirInstKind::MakeArray { dst } => Instruction::MakeArray {
            dst: value_of(*dst),
        },
        MirInstKind::ArrayPush { array, value } => Instruction::ArrayPush {
            array: ctx.legacy_value(array)?,
            value: ctx.legacy_value(value)?,
        },
        MirInstKind::MakeMap { dst } => Instruction::MakeMap {
            dst: value_of(*dst),
        },
        MirInstKind::MakeTable { dst } => Instruction::MakeTable {
            dst: value_of(*dst),
        },
        MirInstKind::MakeSlice { dst, object, range } => Instruction::MakeSlice {
            dst: value_of(*dst),
            object: ctx.legacy_value(object)?,
            range: ctx.legacy_value(range)?,
        },
        MirInstKind::MakeStruct { dst, name } => Instruction::MakeStruct {
            dst: value_of(*dst),
            name: ctx.name_value(*name)?,
        },
        MirInstKind::MakeStructField {
            object,
            field,
            value,
        } => Instruction::MakeStructField {
            object: ctx.legacy_value(object)?,
            field: ctx.name_value(*field)?,
            value: ctx.legacy_value(value)?,
        },
        MirInstKind::MakeEnum { dst, tag, fields } => Instruction::MakeEnum {
            dst: value_of(*dst),
            tag: ctx.name_value(*tag)?,
            fields: fields
                .iter()
                .map(|op| ctx.legacy_value(op))
                .collect::<Result<Vec<_>, _>>()?,
        },
        MirInstKind::TypeTag { dst, object } => Instruction::TypeTag {
            dst: value_of(*dst),
            object: ctx.legacy_value(object)?,
        },
        MirInstKind::EnumField { dst, object, index } => Instruction::EnumField {
            dst: value_of(*dst),
            object: ctx.legacy_value(object)?,
            index: *index,
        },
        MirInstKind::MakeRange {
            dst,
            op,
            begin,
            end,
        } => Instruction::MakeRange {
            op: mir_range_op_to_legacy(*op),
            begin: begin.as_ref().map(|op| ctx.legacy_value(op)).transpose()?,
            end: end.as_ref().map(|op| ctx.legacy_value(op)).transpose()?,
            result: value_of(*dst),
        },
        MirInstKind::MakeIterator { dst, src } => Instruction::MakeIterator {
            src: ctx.legacy_value(src)?,
            dst: value_of(*dst),
        },
        MirInstKind::IterateNext {
            item,
            has_next,
            iter,
        } => Instruction::IterateNext {
            iter: ctx.legacy_value(iter)?,
            item: value_of(*item),
            has_next: value_of(*has_next),
        },
        MirInstKind::Trap { message } => Instruction::Trap {
            message: ctx.name_value(*message)?,
        },
    };
    Ok(instruction)
}

pub(crate) fn mir_terminator_to_legacy_instruction(
    term: &MirTerminator,
    ctx: &BridgeCtx<'_>,
) -> Result<Instruction, String> {
    let instruction = match term {
        MirTerminator::Jump { target, args } => Instruction::Jump {
            dst: Value::Block(BlockId::new(target.as_usize())),
            args: args
                .iter()
                .map(|op| ctx.legacy_value(op))
                .collect::<Result<Vec<_>, _>>()?,
        },
        MirTerminator::BrIf {
            cond,
            true_block,
            false_block,
            true_args,
            false_args,
        } => Instruction::BrIf {
            condition: ctx.legacy_value(cond)?,
            true_blk: Value::Block(BlockId::new(true_block.as_usize())),
            false_blk: Value::Block(BlockId::new(false_block.as_usize())),
            true_args: true_args
                .iter()
                .map(|op| ctx.legacy_value(op))
                .collect::<Result<Vec<_>, _>>()?,
            false_args: false_args
                .iter()
                .map(|op| ctx.legacy_value(op))
                .collect::<Result<Vec<_>, _>>()?,
        },
        MirTerminator::Return { value } => Instruction::Return {
            value: value.as_ref().map(|op| ctx.legacy_value(op)).transpose()?,
        },
        MirTerminator::Halt => Instruction::Halt,
        MirTerminator::Trap { message } => Instruction::Trap {
            message: ctx.name_value(*message)?,
        },
        MirTerminator::Unreachable => Instruction::Return { value: None },
    };
    Ok(instruction)
}

fn mir_unary_op_to_legacy(op: MirUnaryOp) -> crate::bytecode::Opcode {
    match op {
        MirUnaryOp::Not => crate::bytecode::Opcode::Not,
        MirUnaryOp::Neg => crate::bytecode::Opcode::Neg,
        MirUnaryOp::Len => crate::bytecode::Opcode::Len,
    }
}

fn mir_binary_op_to_legacy(op: MirBinaryOp) -> crate::bytecode::Opcode {
    match op {
        MirBinaryOp::Add => crate::bytecode::Opcode::Addx,
        MirBinaryOp::Sub => crate::bytecode::Opcode::Subx,
        MirBinaryOp::Mul => crate::bytecode::Opcode::Mulx,
        MirBinaryOp::Div => crate::bytecode::Opcode::Divx,
        MirBinaryOp::Rem => crate::bytecode::Opcode::Remx,
        MirBinaryOp::And => crate::bytecode::Opcode::And,
        MirBinaryOp::Or => crate::bytecode::Opcode::Or,
        MirBinaryOp::Less => crate::bytecode::Opcode::Less,
        MirBinaryOp::LessEqual => crate::bytecode::Opcode::LessEqual,
        MirBinaryOp::Greater => crate::bytecode::Opcode::Greater,
        MirBinaryOp::GreaterEqual => crate::bytecode::Opcode::GreaterEqual,
        MirBinaryOp::Equal => crate::bytecode::Opcode::Equal,
        MirBinaryOp::NotEqual => crate::bytecode::Opcode::NotEqual,
    }
}

fn mir_range_op_to_legacy(op: MirRangeOp) -> crate::bytecode::Opcode {
    match op {
        MirRangeOp::Range => crate::bytecode::Opcode::Range,
        MirRangeOp::RangeInclusive => crate::bytecode::Opcode::RangeInclusive,
        MirRangeOp::RangeFrom => crate::bytecode::Opcode::RangeFrom,
        MirRangeOp::RangeTo => crate::bytecode::Opcode::RangeTo,
        MirRangeOp::RangeToInclusive => crate::bytecode::Opcode::RangeToInclusive,
        MirRangeOp::RangeFull => crate::bytecode::Opcode::RangeFull,
    }
}

fn mir_method_target_to_legacy(
    target: &MirMethodTarget,
    ctx: &BridgeCtx<'_>,
) -> Result<MethodTarget, String> {
    match target {
        MirMethodTarget::Builtin(id) => {
            let method = BuiltinMethod::from_usize(*id as usize)
                .ok_or_else(|| format!("invalid builtin method id {id}"))?;
            Ok(MethodTarget::Builtin(method))
        }
        MirMethodTarget::Host(const_id) => Ok(MethodTarget::Host(ctx.constant_id(*const_id)?)),
    }
}

#[cfg(test)]
mod tests {
    use super::super::module::{
        MirBlock, MirConstant, MirFunction, MirFunctionFlags, MirModule, MirSignature,
    };
    use super::*;

    fn value(id: u32) -> MirValueId {
        MirValueId::new(id)
    }

    fn mk_block_id(id: u32) -> MirBlockId {
        MirBlockId::new(id)
    }

    fn mk_func_id(id: u32) -> MirFunctionId {
        MirFunctionId::new(id)
    }

    #[test]
    fn mir_to_legacy_minimal() {
        let mut module = MirModule::new();
        let blk = MirBlock {
            id: mk_block_id(0),
            params: vec![],
            insts: vec![],
            terminator: MirTerminator::Return { value: None },
        };
        let func = MirFunction {
            id: mk_func_id(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: 0,
            },
            params: vec![],
            blocks: vec![blk],
            entry: mk_block_id(0),
            flags: MirFunctionFlags::default(),
        };
        module.functions.push(func);
        module.main = mk_func_id(0);

        let unit = mir_to_legacy(&module).unwrap();
        assert_eq!(unit.control_flow_graph.blocks().len(), 1);
        let entry = unit.control_flow_graph.entry().unwrap();
        let block_ref = unit.control_flow_graph.get_block(entry).unwrap();
        assert_eq!(block_ref.instructions().len(), 1);
        match &block_ref.instructions()[0] {
            Instruction::Return { value: None } => {}
            other => panic!("expected Return None, got {other:?}"),
        }
    }

    #[test]
    fn mir_to_legacy_with_call() {
        let mut module = MirModule::new();
        module.constants.push(MirConstant::String("hello".into()));

        let main_blk = MirBlock {
            id: mk_block_id(0),
            params: vec![],
            insts: vec![MirInst {
                kind: MirInstKind::LoadConst {
                    dst: value(0),
                    constant: MirConstantId::new(0),
                },
                effects: Effects::PURE,
                span: None,
            }],
            terminator: MirTerminator::Return {
                value: Some(MirOperand::Value(value(0))),
            },
        };
        let main_func = MirFunction {
            id: mk_func_id(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: 0,
            },
            params: vec![],
            blocks: vec![main_blk],
            entry: mk_block_id(0),
            flags: MirFunctionFlags::default(),
        };
        module.functions.push(main_func);
        module.main = mk_func_id(0);

        let unit = mir_to_legacy(&module).unwrap();
        assert_eq!(unit.constants.len(), 1);
        match &unit.constants[0] {
            Constant::String(s) => assert_eq!(s.as_ref(), "hello"),
        }

        let entry = unit.control_flow_graph.entry().unwrap();
        let block_ref = unit.control_flow_graph.get_block(entry).unwrap();
        assert_eq!(block_ref.instructions().len(), 2);
        match &block_ref.instructions()[0] {
            Instruction::LoadConst { const_id, .. } => {
                assert_eq!(*const_id, Value::Constant(ConstantId::new(0)));
            }
            other => panic!("expected LoadConst, got {other:?}"),
        }
        match &block_ref.instructions()[1] {
            Instruction::Return { value: Some(v) } => assert!(v.is_var()),
            other => panic!("expected Return Some, got {other:?}"),
        }
    }
}
