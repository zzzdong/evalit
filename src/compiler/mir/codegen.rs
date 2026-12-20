//! MIR 直接消费的 bytecode 后端（新编译主线）。
//!
//! `MirCodegen` 直接从 `MirFunction` 生成 `Vec<Bytecode>`，不再经过 legacy
//! `Instruction`。寄存器分配仍复用 `RegAlloc`（通过构建一份临时
//! `ControlFlowGraph` 供 `arrange` 计算 liveness，Variable 编号与
//! `MirValueId` 编号一致），保持现有 regalloc 契约不变：
//! - 每个变量一个固定栈槽；寄存器只是块内副本；
//! - 块入口 `begin_block()` 清空，块出口 `spill_all_bound()` 全量落栈；
//! - phi 由 `store_jump_args` 每条边写槽 + `invalidate` 完成；
//! - `alloc` 返回按序动作，全部发射；
//! - 同一条指令内已生成的操作数寄存器进入 `locked`。
//!
//! 字节码布局/指令选择与旧 `Codegen` 逐条对齐，以保证 golden 快照与
//! regalloc/ABI 契约不因后端迁移而变化。

use std::collections::BTreeMap;
use std::sync::Arc;

use crate::bytecode::{
    Bytecode, Constant, ConstantId, FunctionId, Module, Opcode, Operand, Primitive,
    RETURN_REGISTER, Register,
};
use crate::compiler::ir::Name;
use crate::compiler::ir::cfg::{BlockLayout, ControlFlowGraph};
use crate::compiler::ir::instruction::{BlockId, Instruction, Variable};
use crate::compiler::regalloc::{Action, RegAlloc};

use super::ids::*;
use super::inst::{MirInst, MirInstKind, MirMethodTarget, MirOperand, MirRangeOp, MirTerminator};
use super::legacy::{
    BridgeCtx, mir_inst_to_legacy_instruction, mir_terminator_to_legacy_instruction,
};
use super::module::{MirConstant, MirFunction, MirModule};

/// MIR 函数 id → 旧 bytecode `FunctionId`。
///
/// 约定：main 固定为 `MirFunctionId(0)`；第 i 个普通函数为
/// `MirFunctionId(i + 1)`，对应旧 `FunctionId(i)`。
pub fn bytecode_function_id(id: MirFunctionId) -> FunctionId {
    FunctionId::new(id.as_u32().saturating_sub(1))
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

/// MIR 直接消费的 bytecode 后端。
pub struct MirCodegen {
    reg_alloc: RegAlloc,
    codes: Vec<Bytecode>,
    /// block id (as usize as isize) → pc
    block_map: BTreeMap<isize, isize>,
    /// 本条 IR 指令已经生成的操作数寄存器，分配器驱逐时必须跳过。
    locked: Vec<Register>,
    /// 待回填的跳转偏移闭包（目标块可能尚未生成，须延后 patch）。
    patches: Vec<Box<dyn Fn(&mut Self)>>,
    /// pc → legacy Instruction（仅用于 Module::Display 调试信息）。
    debug: BTreeMap<usize, Instruction>,
}

impl MirCodegen {
    pub fn new(registers: &[Register]) -> Self {
        Self {
            reg_alloc: RegAlloc::new(registers),
            codes: Vec::new(),
            block_map: BTreeMap::new(),
            locked: Vec::new(),
            patches: Vec::new(),
            debug: BTreeMap::new(),
        }
    }

    pub fn debug_insts(&self) -> &BTreeMap<usize, Instruction> {
        &self.debug
    }

    /// 发射分配器给出的**全部**动作，顺序不能变：先 Spill 后 Restore。
    fn emit_actions(&mut self, actions: &[Action]) {
        for action in actions {
            match *action {
                Action::Restore { stack, register } => {
                    self.codes.push(Bytecode::double(
                        Opcode::Mov,
                        register.into(),
                        Operand::Stack(stack as isize),
                    ));
                }
                Action::Spill { register, stack } => {
                    self.codes.push(Bytecode::double(
                        Opcode::Mov,
                        Operand::Stack(stack as isize),
                        register.into(),
                    ));
                }
            }
        }
    }

    /// 调用前：R0 是 ABI 返回值寄存器且 caller-clobbered，先把它上面可能存在的
    /// 活跃值写回固定栈槽并解绑，调用方之后从槽 Restore，不会丢值。
    fn spill_return_register(&mut self) {
        if let Some(action) = self.reg_alloc.spill_return_register() {
            self.emit_actions(&[action]);
        }
    }

    fn constant_operand(
        &self,
        constant: MirConstantId,
        ctx: &BridgeCtx<'_>,
    ) -> Result<Operand, String> {
        let const_id = *ctx
            .const_map
            .get(&constant.as_u32())
            .ok_or_else(|| format!("MIR constant {constant} is not a bytecode string constant"))?;
        Ok(Operand::new_immd(const_id.as_isize()))
    }

    fn gen_const_operand(
        &self,
        constant: MirConstantId,
        ctx: &BridgeCtx<'_>,
    ) -> Result<Operand, String> {
        let Some(value) = ctx.module.constants.get(constant.as_usize()) else {
            return Err(format!("constant id {constant} out of range"));
        };
        if !matches!(value, MirConstant::String(_)) {
            return Err(format!("constant {constant} must be a string name"));
        }
        self.constant_operand(constant, ctx)
    }

    /// 操作数：与旧 `Codegen::gen_operand` 对齐。SSA 变量走 RegAlloc；
    /// 内联常量直接生成立即数/原始值；函数引用生成 Symbol。
    fn gen_operand(
        &mut self,
        operand: &MirOperand,
        ctx: &BridgeCtx<'_>,
    ) -> Result<Operand, String> {
        match operand {
            MirOperand::Value(v) => {
                let var = Variable::new(v.as_usize());
                let (register, actions) = self.reg_alloc.alloc(var, &self.locked);
                self.emit_actions(&actions);
                self.locked.push(register);
                Ok(Operand::new_register(register))
            }
            MirOperand::Constant(constant) => {
                let value = ctx
                    .module
                    .constants
                    .get(constant.as_usize())
                    .ok_or_else(|| format!("constant id {constant} out of range"))?;
                match value {
                    MirConstant::String(_) => self.constant_operand(*constant, ctx),
                    other => Ok(Operand::new_primitive(mir_constant_to_primitive(other)?)),
                }
            }
            MirOperand::Function(func) => Ok(Operand::new_symbol(
                bytecode_function_id(*func).as_usize() as u32,
            )),
        }
    }

    /// 定义位置：与旧 `Codegen::gen_operand_def` 对齐。只有调用结果需要
    /// 避免 Restore 抢先覆写 R0；其他定义仍走 `gen_operand` 保持字节码一致。
    fn gen_operand_def(&mut self, value: MirValueId) -> Result<Operand, String> {
        let var = Variable::new(value.as_usize());
        let (register, actions) = self.reg_alloc.alloc_def(var, &self.locked);
        self.emit_actions(&actions);
        self.locked.push(register);
        Ok(Operand::new_register(register))
    }

    fn gen_value_operand(
        &mut self,
        value: MirValueId,
        ctx: &BridgeCtx<'_>,
    ) -> Result<Operand, String> {
        self.gen_operand(&MirOperand::Value(value), ctx)
    }

    /// 每条边把实参写进目标块参数的固定栈槽，并作废参数在寄存器里的旧副本。
    /// 顺序必须与旧 `Codegen::store_jump_args` 一致（逐个生成操作数）。
    fn store_jump_args(
        &mut self,
        params: &[MirValueId],
        args: &[MirOperand],
        ctx: &BridgeCtx<'_>,
    ) -> Result<(), String> {
        for (param, arg) in params.iter().zip(args.iter()) {
            let arg_op = self.gen_operand(arg, ctx)?;
            let param_var = Variable::new(param.as_usize());
            let slot = self.reg_alloc.stack_slot(param_var);
            self.codes.push(Bytecode::double(
                Opcode::Mov,
                Operand::Stack(slot as isize),
                arg_op,
            ));
            self.reg_alloc.invalidate(param_var);
        }
        Ok(())
    }

    /// 构建临时 CFG（仅供 regalloc 计算 liveness，不参与字节码生成）。
    fn build_temp_cfg(
        &mut self,
        func: &MirFunction,
        ctx: &BridgeCtx<'_>,
    ) -> Result<ControlFlowGraph, String> {
        let mut cfg = ControlFlowGraph::new();
        for block in &func.blocks {
            let created = cfg.create_block(Name::new(format!("block{}", block.id.as_u32())));
            if created.as_usize() != block.id.as_usize() {
                return Err(format!(
                    "MIR block id {} is not dense (got {created:?})",
                    block.id
                ));
            }
            let params: Vec<Variable> = block
                .params
                .iter()
                .map(|v| Variable::new(v.as_usize()))
                .collect();
            cfg.set_block_params(created, params);
        }
        cfg.set_entry(BlockId::new(func.entry.as_usize()));

        for block in &func.blocks {
            let ir_block_id = BlockId::new(block.id.as_usize());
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

    /// 从单个 `MirFunction` 生成 bytecode 指令流（对应旧 Codegen 的
    /// `generate_code`：入口 AddC 帧分配 + 块布局 + 指令选择 + patch）。
    pub fn generate_function(
        &mut self,
        func: &MirFunction,
        module: &MirModule,
        const_map: &BTreeMap<u32, ConstantId>,
    ) -> Result<Vec<Bytecode>, String> {
        let ctx = BridgeCtx { module, const_map };
        let temp_cfg = self.build_temp_cfg(func, &ctx)?;
        let layout: BlockLayout = temp_cfg.loop_root_reverse_postorder_layout2();
        self.reg_alloc.arrange(&temp_cfg, &layout);

        // alloc stack frame: rsp = rsp + stack_size
        let frame_pos = self.codes.len();
        self.patches.push(Box::new(move |this: &mut Self| {
            this.codes[frame_pos].operands[2] =
                Operand::new_immd(this.reg_alloc.stack_size() as isize)
        }));
        self.codes.push(Bytecode::triple(
            Opcode::AddC,
            Operand::Register(Register::Rsp),
            Operand::Register(Register::Rsp),
            Operand::new_immd(0),
        ));

        for block in layout.iter(&temp_cfg) {
            let block_id = block.id().as_usize() as isize;
            self.block_map.insert(block_id, self.codes.len() as isize);
            self.reg_alloc.begin_block();

            let mir_block = func
                .blocks
                .get(block.id().as_usize())
                .ok_or_else(|| format!("block id {} out of range", block.id()))?;

            for inst in &mir_block.insts {
                self.locked.clear();
                let legacy = mir_inst_to_legacy_instruction(inst, &ctx)?;
                self.debug.insert(self.codes.len(), legacy);
                self.emit_mir_inst(inst, &ctx)?;
            }

            // 块出口：先清 locked，然后把绑定值全部写回固定栈槽；
            // 顺序与旧 Codegen 处理最后一条（终结符）指令一致。
            self.locked.clear();
            let actions = self.reg_alloc.spill_all_bound();
            self.emit_actions(&actions);
            let legacy_term = mir_terminator_to_legacy_instruction(&mir_block.terminator, &ctx)?;
            self.debug.insert(self.codes.len(), legacy_term);
            self.emit_mir_terminator(&mir_block.terminator, func, &ctx)?;
        }

        let patches = std::mem::take(&mut self.patches);
        for patch in patches {
            patch(self);
        }

        // 无出口的循环（如 `loop {}`）经 CFG 简化后末尾可能是一条 Jump/BrIf；
        // 字节码验证器要求每个函数区间最后一条指令是终止指令，这里补一条
        // 不可达兜底终止指令，保持运行时语义不变。
        let needs_fallback = !matches!(
            self.codes.last().map(|inst| inst.opcode),
            Some(Opcode::Ret | Opcode::Halt | Opcode::Trap)
        );
        if needs_fallback {
            if func.id == module.main {
                self.codes.push(Bytecode::empty(Opcode::Halt));
            } else {
                self.codes.push(Bytecode::double(
                    Opcode::Mov,
                    RETURN_REGISTER.into(),
                    Operand::new_primitive(Primitive::Null),
                ));
                self.codes.push(Bytecode::empty(Opcode::Ret));
            }
        }

        Ok(std::mem::take(&mut self.codes))
    }

    fn emit_mir_inst(&mut self, inst: &MirInst, ctx: &BridgeCtx<'_>) -> Result<(), String> {
        match &inst.kind {
            MirInstKind::LoadArg { dst, index } => {
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                let stack = self.reg_alloc.load_arg(*index);
                self.codes.push(Bytecode::double(
                    Opcode::Mov,
                    dst_op,
                    Operand::new_stack(stack),
                ));
            }
            MirInstKind::LoadConst { dst, constant } => {
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                let value = ctx
                    .module
                    .constants
                    .get(constant.as_usize())
                    .ok_or_else(|| format!("constant id {constant} out of range"))?;
                match value {
                    MirConstant::String(_) => {
                        let const_op = self.constant_operand(*constant, ctx)?;
                        self.codes
                            .push(Bytecode::double(Opcode::LoadConst, dst_op, const_op));
                    }
                    other => {
                        let prim = mir_constant_to_primitive(other)?;
                        self.codes.push(Bytecode::double(
                            Opcode::Mov,
                            dst_op,
                            Operand::new_primitive(prim),
                        ));
                    }
                }
            }
            MirInstKind::LoadEnv { dst, name } => {
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                let name_op = self.gen_const_operand(*name, ctx)?;
                self.codes
                    .push(Bytecode::double(Opcode::LoadEnv, dst_op, name_op));
            }
            MirInstKind::LoadCapture { dst, index } => {
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                self.codes.push(Bytecode::double(
                    Opcode::LoadCapture,
                    dst_op,
                    Operand::new_immd(*index as isize),
                ));
            }
            MirInstKind::MakeClosure {
                dst,
                func,
                captures,
            } => {
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                for capture in captures.iter().rev() {
                    let value = self.gen_operand(capture, ctx)?;
                    self.codes.push(Bytecode::single(Opcode::Push, value));
                }
                self.codes.push(Bytecode::triple(
                    Opcode::MakeFuncObj,
                    dst_op,
                    Operand::new_immd(bytecode_function_id(*func).as_isize()),
                    Operand::new_immd(captures.len() as isize),
                ));
            }
            MirInstKind::Move { dst, src } => {
                let src_op = self.gen_operand(src, ctx)?;
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                self.codes
                    .push(Bytecode::double(Opcode::Mov, dst_op, src_op));
            }
            MirInstKind::Unary { op, dst, src } => {
                let src_op = self.gen_operand(src, ctx)?;
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                let opcode = mir_unary_op_to_opcode(*op);
                self.codes.push(Bytecode::double(opcode, dst_op, src_op));
            }
            MirInstKind::Binary { op, dst, lhs, rhs } => {
                let src1 = self.gen_operand(lhs, ctx)?;
                let src2 = self.gen_operand(rhs, ctx)?;
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                let opcode = mir_binary_op_to_opcode(*op);
                self.codes
                    .push(Bytecode::triple(opcode, dst_op, src1, src2));
            }
            MirInstKind::Await { promise, dst } => {
                let promise_op = self.gen_operand(promise, ctx)?;
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                self.codes
                    .push(Bytecode::double(Opcode::Await, dst_op, promise_op));
            }
            MirInstKind::CallDirect { dst, func, args } => {
                self.gen_call(*func, args, *dst, ctx)?;
            }
            MirInstKind::CallIndirect {
                dst,
                callable,
                args,
            } => {
                self.gen_call_ex(callable, args, *dst, ctx)?;
            }
            MirInstKind::CallNative { dst, func, args } => {
                self.gen_call_native(func, args, *dst, ctx)?;
            }
            MirInstKind::CallMethod {
                dst,
                object,
                target,
                args,
            } => {
                self.gen_method_call(object, target, args, *dst, ctx)?;
            }
            MirInstKind::PropertyGet {
                dst,
                object,
                property,
            } => {
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                let object_op = self.gen_operand(object, ctx)?;
                let property_op = self.gen_const_operand(*property, ctx)?;
                self.codes.push(Bytecode::triple(
                    Opcode::PropGet,
                    dst_op,
                    object_op,
                    property_op,
                ));
            }
            MirInstKind::PropertySet {
                object,
                property,
                value,
            } => {
                let object_op = self.gen_operand(object, ctx)?;
                let property_op = self.gen_const_operand(*property, ctx)?;
                let value_op = self.gen_operand(value, ctx)?;
                self.codes.push(Bytecode::triple(
                    Opcode::PropSet,
                    object_op,
                    property_op,
                    value_op,
                ));
            }
            MirInstKind::IndexGet { dst, object, index } => {
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                let object_op = self.gen_operand(object, ctx)?;
                let index_op = self.gen_operand(index, ctx)?;
                self.codes.push(Bytecode::triple(
                    Opcode::IndexGet,
                    dst_op,
                    object_op,
                    index_op,
                ));
            }
            MirInstKind::IndexSet {
                object,
                index,
                value,
            } => {
                let object_op = self.gen_operand(object, ctx)?;
                let index_op = self.gen_operand(index, ctx)?;
                let value_op = self.gen_operand(value, ctx)?;
                self.codes.push(Bytecode::triple(
                    Opcode::IndexSet,
                    object_op,
                    index_op,
                    value_op,
                ));
            }
            MirInstKind::MakeArray { dst } => {
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                self.codes.push(Bytecode::single(Opcode::MakeArray, dst_op));
            }
            MirInstKind::ArrayPush { array, value } => {
                let array_op = self.gen_operand(array, ctx)?;
                let value_op = self.gen_operand(value, ctx)?;
                self.codes
                    .push(Bytecode::double(Opcode::ArrayPush, array_op, value_op));
            }
            MirInstKind::MakeMap { dst } => {
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                self.codes.push(Bytecode::single(Opcode::MakeMap, dst_op));
            }
            MirInstKind::MakeTable { dst } => {
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                self.codes.push(Bytecode::single(Opcode::MakeTable, dst_op));
            }
            MirInstKind::MakeSlice { dst, object, range } => {
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                let object_op = self.gen_operand(object, ctx)?;
                let range_op = self.gen_operand(range, ctx)?;
                self.codes.push(Bytecode::triple(
                    Opcode::MakeSlice,
                    dst_op,
                    object_op,
                    range_op,
                ));
            }
            MirInstKind::MakeStruct { dst, name } => {
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                let name_op = self.gen_const_operand(*name, ctx)?;
                self.codes
                    .push(Bytecode::double(Opcode::MakeStruct, dst_op, name_op));
            }
            MirInstKind::MakeStructField {
                object,
                field,
                value,
            } => {
                let object_op = self.gen_operand(object, ctx)?;
                let field_op = self.gen_const_operand(*field, ctx)?;
                let value_op = self.gen_operand(value, ctx)?;
                self.codes.push(Bytecode::triple(
                    Opcode::MakeStructField,
                    object_op,
                    field_op,
                    value_op,
                ));
            }
            MirInstKind::MakeEnum { dst, tag, fields } => {
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                for field in fields.iter().rev() {
                    let value = self.gen_operand(field, ctx)?;
                    self.codes.push(Bytecode::single(Opcode::Push, value));
                }
                let tag_op = self.gen_const_operand(*tag, ctx)?;
                self.codes.push(Bytecode::triple(
                    Opcode::MakeEnum,
                    dst_op,
                    tag_op,
                    Operand::new_immd(fields.len() as isize),
                ));
            }
            MirInstKind::TypeTag { dst, object } => {
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                let object_op = self.gen_operand(object, ctx)?;
                self.codes
                    .push(Bytecode::double(Opcode::TypeTag, dst_op, object_op));
            }
            MirInstKind::EnumField { dst, object, index } => {
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                let object_op = self.gen_operand(object, ctx)?;
                self.codes.push(Bytecode::triple(
                    Opcode::EnumField,
                    dst_op,
                    object_op,
                    Operand::new_immd(*index as isize),
                ));
            }
            MirInstKind::MakeRange {
                dst,
                op,
                begin,
                end,
            } => match (begin, end) {
                (Some(begin), Some(end)) => {
                    let src1 = self.gen_operand(begin, ctx)?;
                    let src2 = self.gen_operand(end, ctx)?;
                    let dst_op = self.gen_value_operand(*dst, ctx)?;
                    let opcode = mir_range_op_to_opcode(*op);
                    self.codes
                        .push(Bytecode::triple(opcode, dst_op, src1, src2));
                }
                (Some(begin), None) => {
                    let src1 = self.gen_operand(begin, ctx)?;
                    let dst_op = self.gen_value_operand(*dst, ctx)?;
                    self.codes
                        .push(Bytecode::double(Opcode::RangeFrom, dst_op, src1));
                }
                (None, Some(end)) => {
                    let src1 = self.gen_operand(end, ctx)?;
                    let dst_op = self.gen_value_operand(*dst, ctx)?;
                    let opcode = match op {
                        MirRangeOp::RangeInclusive | MirRangeOp::RangeToInclusive => {
                            Opcode::RangeToInclusive
                        }
                        MirRangeOp::Range | MirRangeOp::RangeTo => Opcode::RangeTo,
                        other => {
                            return Err(format!("invalid range op {other} for ..end"));
                        }
                    };
                    self.codes.push(Bytecode::double(opcode, dst_op, src1));
                }
                (None, None) => {
                    let dst_op = self.gen_value_operand(*dst, ctx)?;
                    self.codes.push(Bytecode::single(Opcode::RangeFull, dst_op));
                }
            },
            MirInstKind::MakeIterator { dst, src } => {
                let src_op = self.gen_operand(src, ctx)?;
                let dst_op = self.gen_value_operand(*dst, ctx)?;
                self.codes
                    .push(Bytecode::double(Opcode::MakeIter, dst_op, src_op));
            }
            MirInstKind::IterateNext {
                item,
                has_next,
                iter,
            } => {
                let src = self.gen_operand(iter, ctx)?;
                let dst_op = self.gen_value_operand(*item, ctx)?;
                let has_next_op = self.gen_value_operand(*has_next, ctx)?;
                self.codes
                    .push(Bytecode::triple(Opcode::IterNext, dst_op, has_next_op, src));
            }
            MirInstKind::Trap { message } => {
                let message_op = self.gen_const_operand(*message, ctx)?;
                self.codes.push(Bytecode::single(Opcode::Trap, message_op));
            }
        }
        Ok(())
    }

    fn emit_mir_terminator(
        &mut self,
        term: &MirTerminator,
        func: &MirFunction,
        ctx: &BridgeCtx<'_>,
    ) -> Result<(), String> {
        match term {
            MirTerminator::Jump { target, args } => {
                let target_params = func
                    .blocks
                    .get(target.as_usize())
                    .ok_or_else(|| format!("jump target block {target} out of range"))?
                    .params
                    .clone();
                self.store_jump_args(&target_params, args, ctx)?;

                let pos = self.codes.len();
                let target_id = target.as_usize() as isize;
                self.patches.push(Box::new(move |this: &mut Self| {
                    let target_pc = this.block_map[&target_id];
                    this.codes[pos].operands[0] = Operand::new_immd(target_pc - pos as isize);
                }));
                self.codes
                    .push(Bytecode::single(Opcode::Jump, Operand::new_immd(0)));
            }
            MirTerminator::BrIf {
                cond,
                true_block,
                false_block,
                true_args,
                false_args,
            } => {
                let true_params = func
                    .blocks
                    .get(true_block.as_usize())
                    .ok_or_else(|| format!("BrIf true target block {true_block} out of range"))?
                    .params
                    .clone();
                let false_params = func
                    .blocks
                    .get(false_block.as_usize())
                    .ok_or_else(|| format!("BrIf false target block {false_block} out of range"))?
                    .params
                    .clone();
                self.store_jump_args(&true_params, true_args, ctx)?;
                self.store_jump_args(&false_params, false_args, ctx)?;

                let cond_op = self.gen_operand(cond, ctx)?;

                let pos = self.codes.len();
                let true_id = true_block.as_usize() as isize;
                let false_id = false_block.as_usize() as isize;
                self.patches.push(Box::new(move |this: &mut Self| {
                    let true_pc = this.block_map[&true_id];
                    this.codes[pos].operands[1] = Operand::new_immd(true_pc - pos as isize);
                    let false_pc = this.block_map[&false_id];
                    this.codes[pos].operands[2] = Operand::new_immd(false_pc - pos as isize);
                }));
                self.codes.push(Bytecode::triple(
                    Opcode::BrIf,
                    cond_op,
                    Operand::new_immd(0),
                    Operand::new_immd(0),
                ));
            }
            MirTerminator::Return { value } => {
                let ret = match value {
                    Some(value) => self.gen_operand(value, ctx)?,
                    None => Operand::new_primitive(Primitive::Null),
                };
                self.codes
                    .push(Bytecode::double(Opcode::Mov, RETURN_REGISTER.into(), ret));
                self.codes.push(Bytecode::empty(Opcode::Ret));
            }
            MirTerminator::Halt => {
                self.codes.push(Bytecode::empty(Opcode::Halt));
            }
            MirTerminator::Trap { message } => {
                let message_op = self.gen_const_operand(*message, ctx)?;
                self.codes.push(Bytecode::single(Opcode::Trap, message_op));
            }
            MirTerminator::Unreachable => {
                self.codes.push(Bytecode::double(
                    Opcode::Mov,
                    RETURN_REGISTER.into(),
                    Operand::new_primitive(Primitive::Null),
                ));
                self.codes.push(Bytecode::empty(Opcode::Ret));
            }
        }
        Ok(())
    }

    // ---------- 调用序列（与旧 Codegen 保持相同 regalloc 契约） ----------

    fn load_args(
        &mut self,
        args: &[MirOperand],
        ctx: &BridgeCtx<'_>,
    ) -> Result<Vec<Operand>, String> {
        args.iter()
            .rev()
            .map(|arg| self.gen_operand(arg, ctx))
            .collect()
    }

    fn push_args(&mut self, ops: &[Operand]) {
        for op in ops {
            self.codes.push(Bytecode::single(Opcode::Push, *op));
        }
    }

    fn gen_call(
        &mut self,
        func: MirFunctionId,
        args: &[MirOperand],
        result: MirValueId,
        ctx: &BridgeCtx<'_>,
    ) -> Result<(), String> {
        let arg_ops = self.load_args(args, ctx)?;

        // 1. Backup used registers（不含 R0）。
        let in_use_registers = self.reg_alloc.in_use_registers();
        for reg in in_use_registers.iter().copied() {
            self.codes.push(Bytecode::single(Opcode::Push, reg.into()));
        }

        // 2. Push arguments onto the stack。
        self.push_args(&arg_ops);

        self.spill_return_register();

        // 3. Call：VM 的 open_frame 建帧，操作数是函数 id 立即数。
        self.codes.push(Bytecode::single(
            Opcode::Call,
            Operand::new_immd(bytecode_function_id(func).as_isize()),
        ));

        // 4. Clean up arguments。
        self.codes.push(Bytecode::triple(
            Opcode::SubC,
            Operand::Register(Register::Rsp),
            Operand::Register(Register::Rsp),
            Operand::new_immd(args.len() as isize),
        ));

        // 5. Restore backed-up registers。
        for reg in in_use_registers.iter().rev().copied() {
            self.codes.push(Bytecode::single(Opcode::Pop, reg.into()));
        }

        // 6. Move return value to destination（alloc_def 避免 Restore 覆写 R0）。
        let result_reg = self.gen_operand_def(result)?;
        self.codes.push(Bytecode::double(
            Opcode::Mov,
            result_reg,
            RETURN_REGISTER.into(),
        ));
        Ok(())
    }

    fn gen_call_ex(
        &mut self,
        callable: &MirOperand,
        args: &[MirOperand],
        result: MirValueId,
        ctx: &BridgeCtx<'_>,
    ) -> Result<(), String> {
        let callable_op = self.gen_operand(callable, ctx)?;
        let arg_ops = self.load_args(args, ctx)?;

        let in_use_registers = self.reg_alloc.in_use_registers();
        for reg in in_use_registers.iter().copied() {
            self.codes.push(Bytecode::single(Opcode::Push, reg.into()));
        }

        self.push_args(&arg_ops);

        self.spill_return_register();

        self.codes
            .push(Bytecode::single(Opcode::CallEx, callable_op));

        self.codes.push(Bytecode::triple(
            Opcode::SubC,
            Operand::Register(Register::Rsp),
            Operand::Register(Register::Rsp),
            Operand::new_immd(args.len() as isize),
        ));

        for reg in in_use_registers.iter().rev().copied() {
            self.codes.push(Bytecode::single(Opcode::Pop, reg.into()));
        }

        let result_reg = self.gen_operand_def(result)?;
        self.codes.push(Bytecode::double(
            Opcode::Mov,
            result_reg,
            RETURN_REGISTER.into(),
        ));
        Ok(())
    }

    fn gen_call_native(
        &mut self,
        func: &MirOperand,
        args: &[MirOperand],
        result: MirValueId,
        ctx: &BridgeCtx<'_>,
    ) -> Result<(), String> {
        let callable_op = self.gen_operand(func, ctx)?;
        let arg_ops = self.load_args(args, ctx)?;

        self.push_args(&arg_ops);

        self.spill_return_register();

        self.codes.push(Bytecode::double(
            Opcode::CallNative,
            callable_op,
            Operand::new_immd(args.len() as isize),
        ));

        self.codes.push(Bytecode::triple(
            Opcode::SubC,
            Operand::Register(Register::Rsp),
            Operand::Register(Register::Rsp),
            Operand::new_immd(args.len() as isize),
        ));

        let result_reg = self.gen_operand_def(result)?;
        self.codes.push(Bytecode::double(
            Opcode::Mov,
            result_reg,
            RETURN_REGISTER.into(),
        ));
        Ok(())
    }

    fn gen_method_call(
        &mut self,
        object: &MirOperand,
        target: &MirMethodTarget,
        args: &[MirOperand],
        result: MirValueId,
        ctx: &BridgeCtx<'_>,
    ) -> Result<(), String> {
        let callable_op = self.gen_operand(object, ctx)?;
        let arg_ops = self.load_args(args, ctx)?;

        self.push_args(&arg_ops);

        self.spill_return_register();

        let method_key = match target {
            MirMethodTarget::Builtin(method) => Operand::new_immd(*method as isize),
            MirMethodTarget::Host(constant) => {
                let const_id = *ctx.const_map.get(&constant.as_u32()).ok_or_else(|| {
                    format!("host method constant {constant} is not a bytecode string constant")
                })?;
                Operand::new_immd(-((const_id.as_usize() as isize) + 1))
            }
        };
        self.codes.push(Bytecode::triple(
            Opcode::CallMethod,
            callable_op,
            method_key,
            Operand::new_immd(args.len() as isize),
        ));

        self.codes.push(Bytecode::triple(
            Opcode::SubC,
            Operand::Register(Register::Rsp),
            Operand::Register(Register::Rsp),
            Operand::new_immd(args.len() as isize),
        ));

        let result_reg = self.gen_operand_def(result)?;
        self.codes.push(Bytecode::double(
            Opcode::Mov,
            result_reg,
            RETURN_REGISTER.into(),
        ));
        Ok(())
    }
}

fn mir_unary_op_to_opcode(op: super::inst::MirUnaryOp) -> Opcode {
    match op {
        super::inst::MirUnaryOp::Not => Opcode::Not,
        super::inst::MirUnaryOp::Neg => Opcode::Neg,
        super::inst::MirUnaryOp::Len => Opcode::Len,
    }
}

fn mir_binary_op_to_opcode(op: super::inst::MirBinaryOp) -> Opcode {
    match op {
        super::inst::MirBinaryOp::Add => Opcode::Addx,
        super::inst::MirBinaryOp::Sub => Opcode::Subx,
        super::inst::MirBinaryOp::Mul => Opcode::Mulx,
        super::inst::MirBinaryOp::Div => Opcode::Divx,
        super::inst::MirBinaryOp::Rem => Opcode::Remx,
        super::inst::MirBinaryOp::And => Opcode::And,
        super::inst::MirBinaryOp::Or => Opcode::Or,
        super::inst::MirBinaryOp::Less => Opcode::Less,
        super::inst::MirBinaryOp::LessEqual => Opcode::LessEqual,
        super::inst::MirBinaryOp::Greater => Opcode::Greater,
        super::inst::MirBinaryOp::GreaterEqual => Opcode::GreaterEqual,
        super::inst::MirBinaryOp::Equal => Opcode::Equal,
        super::inst::MirBinaryOp::NotEqual => Opcode::NotEqual,
    }
}

fn mir_range_op_to_opcode(op: MirRangeOp) -> Opcode {
    match op {
        MirRangeOp::Range => Opcode::Range,
        MirRangeOp::RangeInclusive => Opcode::RangeInclusive,
        MirRangeOp::RangeFrom => Opcode::RangeFrom,
        MirRangeOp::RangeTo => Opcode::RangeTo,
        MirRangeOp::RangeToInclusive => Opcode::RangeToInclusive,
        MirRangeOp::RangeFull => Opcode::RangeFull,
    }
}

/// 把 `MirModule` 完整编译成 `bytecode::Module`（常量池、符号表、指令流、
/// 调试信息）。这是新编译主线的最终产物组装入口。
pub fn compile_module(module: &MirModule) -> Result<Module, String> {
    if module.main.as_u32() != 0 {
        return Err(format!(
            "MIR main function must have id 0, got {}",
            module.main
        ));
    }
    let main_func = module
        .get_function(module.main)
        .ok_or_else(|| "MIR module has no main function".to_string())?;

    // 常量池：仅 String 常量进入 bytecode 常量池（保持原有顺序并去重）。
    let mut constants: Vec<Constant> = Vec::new();
    let mut const_map: BTreeMap<u32, ConstantId> = BTreeMap::new();
    for (index, constant) in module.constants.iter().enumerate() {
        if let MirConstant::String(s) = constant {
            let value = Constant::String(Arc::new(s.clone()));
            let const_id = match constants.iter().position(|c| c == &value) {
                Some(existing) => ConstantId::new(existing as u32),
                None => {
                    let id = ConstantId::new(constants.len() as u32);
                    constants.push(value);
                    id
                }
            };
            const_map.insert(index as u32, const_id);
        }
    }

    let mut instructions: Vec<Bytecode> = Vec::new();
    let mut symtab: BTreeMap<FunctionId, usize> = BTreeMap::new();
    let mut debug_instructions: BTreeMap<usize, Instruction> = BTreeMap::new();

    let mut generate = |func: &MirFunction, offset: usize| -> Result<Vec<Bytecode>, String> {
        let mut codegen = MirCodegen::new(&Register::general());
        let codes = codegen.generate_function(func, module, &const_map)?;
        debug_instructions.extend(
            codegen
                .debug_insts()
                .iter()
                .map(|(pc, inst)| (pc + offset, inst.clone())),
        );
        Ok(codes)
    };

    // 主程序在最前（offset 0）。
    let main_codes = generate(main_func, 0)?;
    let mut offset = main_codes.len();
    instructions.extend(main_codes);

    // 其余函数按 MirFunctionId 升序（即 module.functions 向量顺序）追加。
    for func in &module.functions {
        if func.id == module.main {
            continue;
        }
        let func_offset = offset;
        let codes = generate(func, func_offset)?;
        symtab.insert(bytecode_function_id(func.id), func_offset);
        offset += codes.len();
        instructions.extend(codes);
    }

    Ok(Module {
        name: None,
        constants,
        symtab,
        instructions,
        debug_instructions,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::compiler::ir::IrUnit;
    use crate::compiler::mir::lower::lower_ir_unit;

    #[test]
    fn compile_empty_halt_module() {
        let mut unit = IrUnit::new();
        let builder: &mut dyn crate::compiler::ir::InstBuilder =
            &mut crate::compiler::ir::IrBuilder::new(&mut unit);
        let entry = builder.create_block(Name::new("entry"));
        builder.switch_to_block(entry);
        builder.set_entry(entry);
        builder.make_halt();
        let mir = lower_ir_unit(&unit).unwrap();
        let module = compile_module(&mir).unwrap();
        assert_eq!(module.instructions.len(), 2);
        assert_eq!(module.instructions[0].opcode, Opcode::AddC);
        assert_eq!(module.instructions[1].opcode, Opcode::Halt);
        assert!(module.symtab.is_empty());
    }
}
