//! MIR → legacy IR (`IrUnit`) 桥接。
//!
//! 将 `MirModule` 转换回旧的 `IrUnit`（`ControlFlowGraph` + `Instruction`），
//! 以便复用现有的 `Codegen` 和字节码验证器。这是 Step 4 阶段 A 的实现。
//! 桥接之后，可继续走现有的 bytecode 后端，验证 MIR pipeline 的正确性，
//! 而不需要立即重写 codegen。
//!
//! 常量池中只有 `MirConstant::String` 会被搬运（`bytecode::Constant` 目前
//! 仅支持 String）。非字符串常量在 MIR 中应作为 `Value::Primitive` 直接
//! 传播，不应出现在 `LoadConst` 的常量池引用中。

use std::collections::BTreeMap;
use std::sync::Arc;

use crate::bytecode::{Constant, ConstantId, FunctionId, Primitive};
use crate::compiler::ir::{
    FuncSignature, FuncParam, IrFunction, IrUnit, Name, Value,
};
use crate::compiler::ir::cfg::ControlFlowGraph;
use crate::compiler::ir::instruction::{BlockId, Instruction, Variable};
use crate::runtime::vm::builtin::BuiltinMethod;

use super::ids::*;
use super::inst::*;
use super::module::*;

/// 将 `MirModule` 转换为 `IrUnit`。
///
/// 主函数映射为 `IrUnit.control_flow_graph`；其他函数映射为 `IrUnit.functions`。
/// 返回的 `IrUnit` 可直接送入 `SSABuilder`（可选，MIR 已是 SSA）和
/// `Codegen::generate_code`，产出 `Module`。
pub fn mir_to_legacy(module: &MirModule) -> IrUnit {
    let mut unit = IrUnit::new();

    // 常量池映射：MirConstantId(u32) → ConstantId（仅 String 常量）
    let mut const_map: BTreeMap<u32, ConstantId> = BTreeMap::new();
    for (i, mir_const) in module.constants.iter().enumerate() {
        if let MirConstant::String(s) = mir_const {
            let constant = Constant::String(Arc::new(s.clone()));
            let const_id = unit.make_constant(constant);
            const_map.insert(i as u32, const_id);
        }
    }

    // 主函数 → 主 CFG
    let main_func = &module.functions[module.main.as_usize()];
    let main_cfg = mir_function_to_cfg(main_func, &const_map);
    unit.control_flow_graph = main_cfg;

    // 其他函数 → IrFunction
    for (i, func) in module.functions.iter().enumerate() {
        if i == module.main.as_usize() {
            continue;
        }
        let ir_func = mir_function_to_ir_function(func, &const_map);
        unit.functions.push(ir_func);
    }

    unit
}

/// 将单个 `MirFunction` 转换为 `ControlFlowGraph`（用于主函数）。
fn mir_function_to_cfg(
    func: &MirFunction,
    const_map: &BTreeMap<u32, ConstantId>,
) -> ControlFlowGraph {
    let mut cfg = ControlFlowGraph::new();
    let mut block_map: BTreeMap<MirBlockId, BlockId> = BTreeMap::new();
    let mut value_map: BTreeMap<MirValueId, Variable> = BTreeMap::new();

    // 第一遍：创建块、设置块参数
    for block in &func.blocks {
        let ir_block_id = BlockId::new(block.id.as_usize());
        block_map.insert(block.id, ir_block_id);
        cfg.create_block(Name::new(format!("block{}", block.id.as_u32())));

        let params: Vec<Variable> = block
            .params
            .iter()
            .map(|v| {
                let var = Variable::new(v.as_usize());
                value_map.insert(*v, var);
                var
            })
            .collect();
        cfg.set_block_params(ir_block_id, params);
    }

    cfg.set_entry(block_map[&func.entry]);

    // 第二遍：发射指令和终结符
    for block in &func.blocks {
        let ir_block_id = block_map[&block.id];
        cfg.switch_to_block(ir_block_id);

        for inst in &block.insts {
            emit_mir_inst(
                inst,
                const_map,
                &mut value_map,
                &block_map,
                &mut cfg,
            );
        }

        emit_mir_terminator(
            &block.terminator,
            const_map,
            &mut value_map,
            &block_map,
            &mut cfg,
        );
    }

    cfg
}

/// 将单个 `MirFunction` 转换为 `IrFunction`。
fn mir_function_to_ir_function(
    func: &MirFunction,
    const_map: &BTreeMap<u32, ConstantId>,
) -> IrFunction {
    let signature = FuncSignature::new(
        func.name
            .clone()
            .unwrap_or_else(|| format!("f{}", func.id.as_u32())),
        (0..func.params.len())
            .map(|i| FuncParam::new(format!("p{i}")))
            .collect(),
    );
    let func_id = FunctionId::new(func.id.as_u32());
    let mut ir_func = IrFunction::new(func_id, signature);

    let mut block_map: BTreeMap<MirBlockId, BlockId> = BTreeMap::new();
    let mut value_map: BTreeMap<MirValueId, Variable> = BTreeMap::new();

    // 第一遍：创建块、设置块参数
    for block in &func.blocks {
        let ir_block_id = BlockId::new(block.id.as_usize());
        block_map.insert(block.id, ir_block_id);
        ir_func.control_flow_graph.create_block(Name::new(format!(
            "block{}",
            block.id.as_u32()
        )));

        let params: Vec<Variable> = block
            .params
            .iter()
            .map(|v| {
                let var = Variable::new(v.as_usize());
                value_map.insert(*v, var);
                var
            })
            .collect();
        ir_func
            .control_flow_graph
            .set_block_params(ir_block_id, params);
    }

    ir_func
        .control_flow_graph
        .set_entry(block_map[&func.entry]);

    // 第二遍：发射指令和终结符
    for block in &func.blocks {
        let ir_block_id = block_map[&block.id];
        ir_func.control_flow_graph.switch_to_block(ir_block_id);

        for inst in &block.insts {
            emit_mir_inst(
                inst,
                const_map,
                &mut value_map,
                &block_map,
                &mut ir_func.control_flow_graph,
            );
        }

        emit_mir_terminator(
            &block.terminator,
            const_map,
            &mut value_map,
            &block_map,
            &mut ir_func.control_flow_graph,
        );
    }

    ir_func
}

/// 将 MIR 非终止指令转换为 legacy `Instruction`，并发射到 cfg。
fn emit_mir_inst(
    inst: &MirInst,
    const_map: &BTreeMap<u32, ConstantId>,
    value_map: &mut BTreeMap<MirValueId, Variable>,
    block_map: &BTreeMap<MirBlockId, BlockId>,
    cfg: &mut ControlFlowGraph,
) {
    match &inst.kind {
        MirInstKind::LoadArg { dst, index } => {
            let mir_dst = ensure_value(value_map, *dst);
            cfg.emit(Instruction::LoadArg {
                dst: Value::Variable(mir_dst),
                index: *index,
            });
        }
        MirInstKind::LoadConst { dst, constant } => {
            let mir_dst = ensure_value(value_map, *dst);
            let const_id = const_map[&constant.as_u32()];
            eprintln!("DEBUG LoadConst: constant={:?}, const_map={:?}", constant, const_map);
            cfg.emit(Instruction::LoadConst {
                dst: Value::Variable(mir_dst),
                const_id: Value::Constant(const_id),
            });
        }
        MirInstKind::LoadEnv { dst, name } => {
            let mir_dst = ensure_value(value_map, *dst);
            let const_id = const_map[&name.as_u32()];
            cfg.emit(Instruction::LoadEnv {
                dst: Value::Variable(mir_dst),
                name: Value::Constant(const_id),
            });
        }
        MirInstKind::LoadCapture { dst, index } => {
            let mir_dst = ensure_value(value_map, *dst);
            cfg.emit(Instruction::LoadCapture {
                dst: Value::Variable(mir_dst),
                index: *index,
            });
        }
        MirInstKind::MakeClosure { dst, func, captures } => {
            let mir_dst = ensure_value(value_map, *dst);
            let ir_func_id = FunctionId::new(func.as_u32());
            let mir_captures: Vec<Value> = captures
                .iter()
                .map(|v| Value::Variable(value_map[v]))
                .collect();
            cfg.emit(Instruction::MakeClosure {
                dst: Value::Variable(mir_dst),
                func: ir_func_id,
                captures: mir_captures,
            });
        }
        MirInstKind::Move { dst, src } => {
            let mir_dst = ensure_value(value_map, *dst);
            let mir_src = Value::Variable(value_map[src]);
            cfg.emit(Instruction::Move {
                dst: Value::Variable(mir_dst),
                src: mir_src,
            });
        }
        MirInstKind::Unary { op, dst, src } => {
            let mir_dst = ensure_value(value_map, *dst);
            let mir_src = Value::Variable(value_map[src]);
            let ir_op = mir_unary_op_to_legacy(*op);
            cfg.emit(Instruction::UnaryOp {
                op: ir_op,
                dst: Value::Variable(mir_dst),
                src: mir_src,
            });
        }
        MirInstKind::Binary { op, dst, lhs, rhs } => {
            let mir_dst = ensure_value(value_map, *dst);
            let mir_lhs = Value::Variable(value_map[lhs]);
            let mir_rhs = Value::Variable(value_map[rhs]);
            let ir_op = mir_binary_op_to_legacy(*op);
            cfg.emit(Instruction::BinaryOp {
                op: ir_op,
                dst: Value::Variable(mir_dst),
                lhs: mir_lhs,
                rhs: mir_rhs,
            });
        }
        MirInstKind::Await { promise, dst } => {
            let mir_dst = ensure_value(value_map, *dst);
            let mir_promise = Value::Variable(value_map[promise]);
            cfg.emit(Instruction::Await {
                promise: mir_promise,
                dst: Value::Variable(mir_dst),
            });
        }
        MirInstKind::CallDirect { dst, func, args } => {
            let mir_dst = ensure_value(value_map, *dst);
            let ir_func_id = FunctionId::new(func.as_u32());
            let mir_args: Vec<Value> = args
                .iter()
                .map(|v| Value::Variable(value_map[v]))
                .collect();
            cfg.emit(Instruction::Call {
                func: Value::Function(ir_func_id),
                args: mir_args,
                result: Value::Variable(mir_dst),
            });
        }
        MirInstKind::CallIndirect { dst, callable, args } => {
            let mir_dst = ensure_value(value_map, *dst);
            let mir_callable = Value::Variable(value_map[callable]);
            let mir_args: Vec<Value> = args
                .iter()
                .map(|v| Value::Variable(value_map[v]))
                .collect();
            cfg.emit(Instruction::CallEx {
                callable: mir_callable,
                args: mir_args,
                result: Value::Variable(mir_dst),
            });
        }
        MirInstKind::CallNative { dst, func, args } => {
            let mir_dst = ensure_value(value_map, *dst);
            let mir_func = Value::Variable(value_map[func]);
            let mir_args: Vec<Value> = args
                .iter()
                .map(|v| Value::Variable(value_map[v]))
                .collect();
            cfg.emit(Instruction::CallNative {
                func: mir_func,
                args: mir_args,
                result: Value::Variable(mir_dst),
            });
        }
        MirInstKind::CallMethod { dst, object, target, args } => {
            let mir_dst = ensure_value(value_map, *dst);
            let mir_object = Value::Variable(value_map[object]);
            let mir_args: Vec<Value> = args
                .iter()
                .map(|v| Value::Variable(value_map[v]))
                .collect();
            let ir_target = mir_method_target_to_legacy(target, const_map);
            cfg.emit(Instruction::MethodCall {
                object: mir_object,
                target: ir_target,
                args: mir_args,
                result: Value::Variable(mir_dst),
            });
        }
        MirInstKind::PropertyGet { dst, object, property } => {
            let mir_dst = ensure_value(value_map, *dst);
            let mir_object = Value::Variable(value_map[object]);
            let mir_property = Value::Variable(value_map[property]);
            cfg.emit(Instruction::PropertyGet {
                dst: Value::Variable(mir_dst),
                object: mir_object,
                property: mir_property,
            });
        }
        MirInstKind::PropertySet { object, property, value } => {
            let mir_object = Value::Variable(value_map[object]);
            let mir_property = Value::Variable(value_map[property]);
            let mir_value = Value::Variable(value_map[value]);
            cfg.emit(Instruction::PropertySet {
                object: mir_object,
                property: mir_property,
                value: mir_value,
            });
        }
        MirInstKind::IndexGet { dst, object, index } => {
            let mir_dst = ensure_value(value_map, *dst);
            let mir_object = Value::Variable(value_map[object]);
            let mir_index = Value::Variable(value_map[index]);
            cfg.emit(Instruction::IndexGet {
                dst: Value::Variable(mir_dst),
                object: mir_object,
                index: mir_index,
            });
        }
        MirInstKind::IndexSet { object, index, value } => {
            let mir_object = Value::Variable(value_map[object]);
            let mir_index = Value::Variable(value_map[index]);
            let mir_value = Value::Variable(value_map[value]);
            cfg.emit(Instruction::IndexSet {
                object: mir_object,
                index: mir_index,
                value: mir_value,
            });
        }
        MirInstKind::MakeArray { dst } => {
            let mir_dst = ensure_value(value_map, *dst);
            cfg.emit(Instruction::MakeArray {
                dst: Value::Variable(mir_dst),
            });
        }
        MirInstKind::ArrayPush { array, value } => {
            let mir_array = Value::Variable(value_map[array]);
            let mir_value = Value::Variable(value_map[value]);
            cfg.emit(Instruction::ArrayPush {
                array: mir_array,
                value: mir_value,
            });
        }
        MirInstKind::MakeMap { dst } => {
            let mir_dst = ensure_value(value_map, *dst);
            cfg.emit(Instruction::MakeMap {
                dst: Value::Variable(mir_dst),
            });
        }
        MirInstKind::MakeTable { dst } => {
            let mir_dst = ensure_value(value_map, *dst);
            cfg.emit(Instruction::MakeTable {
                dst: Value::Variable(mir_dst),
            });
        }
        MirInstKind::MakeSlice { dst, object, range } => {
            let mir_dst = ensure_value(value_map, *dst);
            let mir_object = Value::Variable(value_map[object]);
            let mir_range = Value::Variable(value_map[range]);
            cfg.emit(Instruction::MakeSlice {
                dst: Value::Variable(mir_dst),
                object: mir_object,
                range: mir_range,
            });
        }
        MirInstKind::MakeStruct { dst, name } => {
            let mir_dst = ensure_value(value_map, *dst);
            let const_id = const_map[&name.as_u32()];
            cfg.emit(Instruction::MakeStruct {
                dst: Value::Variable(mir_dst),
                name: Value::Constant(const_id),
            });
        }
        MirInstKind::MakeStructField { object, field, value } => {
            let mir_object = Value::Variable(value_map[object]);
            let mir_field = Value::Variable(value_map[field]);
            let mir_value = Value::Variable(value_map[value]);
            cfg.emit(Instruction::MakeStructField {
                object: mir_object,
                field: mir_field,
                value: mir_value,
            });
        }
        MirInstKind::MakeEnum { dst, tag, fields } => {
            let mir_dst = ensure_value(value_map, *dst);
            let const_id = const_map[&tag.as_u32()];
            let mir_fields: Vec<Value> = fields
                .iter()
                .map(|v| Value::Variable(value_map[v]))
                .collect();
            cfg.emit(Instruction::MakeEnum {
                dst: Value::Variable(mir_dst),
                tag: Value::Constant(const_id),
                fields: mir_fields,
            });
        }
        MirInstKind::TypeTag { dst, object } => {
            let mir_dst = ensure_value(value_map, *dst);
            let mir_object = Value::Variable(value_map[object]);
            cfg.emit(Instruction::TypeTag {
                dst: Value::Variable(mir_dst),
                object: mir_object,
            });
        }
        MirInstKind::EnumField { dst, object, index } => {
            let mir_dst = ensure_value(value_map, *dst);
            let mir_object = Value::Variable(value_map[object]);
            cfg.emit(Instruction::EnumField {
                dst: Value::Variable(mir_dst),
                object: mir_object,
                index: *index,
            });
        }
        MirInstKind::MakeRange { dst, op, begin, end } => {
            let mir_dst = ensure_value(value_map, *dst);
            let ir_op = mir_range_op_to_legacy(*op);
            let mir_begin = begin.as_ref().map(|v| Value::Variable(value_map[v]));
            let mir_end = end.as_ref().map(|v| Value::Variable(value_map[v]));
            cfg.emit(Instruction::MakeRange {
                op: ir_op,
                begin: mir_begin,
                end: mir_end,
                result: Value::Variable(mir_dst),
            });
        }
        MirInstKind::MakeIterator { dst, src } => {
            let mir_dst = ensure_value(value_map, *dst);
            let mir_src = Value::Variable(value_map[src]);
            cfg.emit(Instruction::MakeIterator {
                src: mir_src,
                dst: Value::Variable(mir_dst),
            });
        }
        MirInstKind::IterateNext { item, has_next, iter } => {
            let mir_item = ensure_value(value_map, *item);
            let mir_has_next = ensure_value(value_map, *has_next);
            let mir_iter = Value::Variable(value_map[iter]);
            cfg.emit(Instruction::IterateNext {
                iter: mir_iter,
                item: Value::Variable(mir_item),
                has_next: Value::Variable(mir_has_next),
            });
        }
        MirInstKind::Trap { message } => {
            let mir_message = Value::Variable(value_map[message]);
            cfg.emit(Instruction::Trap {
                message: mir_message,
            });
        }
    }
}

/// 将 MIR 终结符转换为 legacy `Instruction`，并发射到 cfg。
fn emit_mir_terminator(
    term: &MirTerminator,
    const_map: &BTreeMap<u32, ConstantId>,
    value_map: &mut BTreeMap<MirValueId, Variable>,
    block_map: &BTreeMap<MirBlockId, BlockId>,
    cfg: &mut ControlFlowGraph,
) {
    match term {
        MirTerminator::Jump { target, args } => {
            let mir_target = block_map[target];
            let mir_args: Vec<Value> = args
                .iter()
                .map(|v| Value::Variable(value_map[v]))
                .collect();
            cfg.emit(Instruction::Jump {
                dst: Value::Block(mir_target),
                args: mir_args,
            });
        }
        MirTerminator::BrIf {
            cond,
            true_block,
            false_block,
            true_args,
            false_args,
        } => {
            let mir_cond = Value::Variable(value_map[cond]);
            let mir_true = block_map[true_block];
            let mir_false = block_map[false_block];
            let mir_true_args: Vec<Value> = true_args
                .iter()
                .map(|v| Value::Variable(value_map[v]))
                .collect();
            let mir_false_args: Vec<Value> = false_args
                .iter()
                .map(|v| Value::Variable(value_map[v]))
                .collect();
            cfg.emit(Instruction::BrIf {
                condition: mir_cond,
                true_blk: Value::Block(mir_true),
                false_blk: Value::Block(mir_false),
                true_args: mir_true_args,
                false_args: mir_false_args,
            });
        }
        MirTerminator::Return { value } => {
            let mir_value = value.as_ref().map(|v| Value::Variable(value_map[v]));
            cfg.emit(Instruction::Return { value: mir_value });
        }
        MirTerminator::Trap { message } => {
            let mir_message = Value::Variable(value_map[message]);
            cfg.emit(Instruction::Trap {
                message: mir_message,
            });
        }
        MirTerminator::Unreachable => {
            cfg.emit(Instruction::Trap {
                message: Value::Primitive(Primitive::Null),
            });
        }
    }
}

/// 确保 `MirValueId` 在 `value_map` 中有对应的 `Variable`，若没有则新建一个。
/// MIR 是 SSA 形式，每个值先定义后使用，因此对操作数（src）直接查表，
/// 对定义（dst）若不存在则新建。
fn ensure_value(
    value_map: &mut BTreeMap<MirValueId, Variable>,
    v: MirValueId,
) -> Variable {
    if let Some(&var) = value_map.get(&v) {
        var
    } else {
        let var = Variable::new(v.as_usize());
        value_map.insert(v, var);
        var
    }
}

/// 将 `MirValueId` 转换为 legacy `Value::Variable`（操作数必须已定义）。
fn value_to_legacy(
    value_map: &BTreeMap<MirValueId, Variable>,
    v: MirValueId,
) -> Value {
    Value::Variable(value_map[&v])
}

/// `MirUnaryOp` → legacy `Opcode`.
fn mir_unary_op_to_legacy(op: MirUnaryOp) -> crate::bytecode::Opcode {
    match op {
        MirUnaryOp::Not => crate::bytecode::Opcode::Not,
        MirUnaryOp::Neg => crate::bytecode::Opcode::Neg,
        MirUnaryOp::Len => crate::bytecode::Opcode::Len,
    }
}

/// `MirBinaryOp` → legacy `Opcode`.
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

/// `MirRangeOp` → legacy `Opcode`.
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

/// `MirMethodTarget` → legacy `MethodTarget`.
fn mir_method_target_to_legacy(
    target: &MirMethodTarget,
    const_map: &BTreeMap<u32, ConstantId>,
) -> crate::compiler::ir::instruction::MethodTarget {
    match target {
        MirMethodTarget::Builtin(id) => {
            let method = BuiltinMethod::from_usize(*id as usize)
                .unwrap_or_else(|| panic!("invalid builtin method id {id}"));
            crate::compiler::ir::instruction::MethodTarget::Builtin(method)
        }
        MirMethodTarget::Host(const_id) => {
            let legacy_const_id = const_map[&const_id.as_u32()];
            crate::compiler::ir::instruction::MethodTarget::Host(legacy_const_id)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use super::super::ids::*;
    use super::super::inst::*;
    use super::super::module::{MirBlock, MirConstant, MirFunction, MirFunctionFlags, MirModule, MirSignature};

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

        let unit = mir_to_legacy(&module);
        // 主 CFG 应该有一个块，以 Return 结束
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

        // 主脚本：%0 = load_const "hello"; return %0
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
            terminator: MirTerminator::Return { value: Some(value(0)) },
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

        let unit = mir_to_legacy(&module);
        assert_eq!(unit.constants.len(), 1);
        match &unit.constants[0] {
            Constant::String(s) => assert_eq!(s.as_ref(), "hello"),
            other => panic!("expected String constant, got {other:?}"),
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
            Instruction::Return { value: Some(v) } => {
                assert!(v.is_var());
            }
            other => panic!("expected Return Some, got {other:?}"),
        }
    }
}
