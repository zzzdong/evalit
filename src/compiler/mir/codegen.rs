//! MIR 直接消费的 bytecode 后端（新编译主线）。
//!
//! `MirCodegen` 直接从 `MirFunction` 生成 `Vec<Bytecode>`，不再经过任何
//! 二次 IR：块布局与 liveness 由 `mir::cfg` / `RegAlloc` 直接分析 MIR。
//! 保持现有 regalloc 契约不变：
//! - 每个变量在生成期间有稳定栈槽，不同变量按 live interval 复用；
//! - 块入口 `begin_block()` 清空，块出口 `spill_all_bound()` 只把仍活跃的绑定落栈；
//! - phi 由 `store_jump_args` 每条边写槽 + `invalidate` 完成；
//! - `alloc` 返回按序动作，全部发射；
//! - 同一条指令内已生成的操作数寄存器进入 `locked`。
//!
//! 字节码布局/指令选择保持与历史实现一致的栈帧/调用约定，以保证
//! regalloc/ABI 契约稳定。

use std::collections::BTreeMap;
use std::sync::Arc;

use crate::bytecode::{
    Bytecode, Constant, ConstantId, FunctionId, Module, Opcode, Operand, Primitive,
    RETURN_REGISTER, Register,
};
use crate::compiler::regalloc::{Action, RegAlloc};

use super::cfg::MirBlockLayout;
use super::ids::*;
use super::inst::{
    MirInst, MirInstKind, MirMethodTarget, MirOperand, MirRangeOp, MirTerminator, SourceSpan,
};
use super::module::{MirConstant, MirFunction, MirModule};

/// 常量池与 bytecode 常量下标映射视图（非 IR）。
struct MirCodegenCtx<'a> {
    module: &'a MirModule,
    const_map: &'a BTreeMap<u32, ConstantId>,
}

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

/// 待回填跳转偏移的延迟 patch。
type PendingPatch = Box<dyn Fn(&mut MirCodegen)>;

/// MIR 直接消费的 bytecode 后端。
pub struct MirCodegen {
    reg_alloc: RegAlloc,
    codes: Vec<Bytecode>,
    /// block id (as usize as isize) → pc
    block_map: BTreeMap<isize, isize>,
    /// 本条 IR 指令已经生成的操作数寄存器，分配器驱逐时必须跳过。
    locked: Vec<Register>,
    /// 待回填的跳转偏移闭包（目标块可能尚未生成，须延后 patch）。
    patches: Vec<PendingPatch>,
    /// pc → MIR 文本调试信息（用于 Module::Display）。
    debug: BTreeMap<usize, String>,
    /// MIR 指令起点 pc → 源码区间。
    spans: BTreeMap<usize, SourceSpan>,
    /// pc → 该指令处活跃的局部栈槽（GC 按活跃槽扫描；含 helper bytecode 所在范围）。
    live_slots: BTreeMap<usize, Vec<usize>>,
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
            spans: BTreeMap::new(),
            live_slots: BTreeMap::new(),
        }
    }

    pub fn debug_insts(&self) -> &BTreeMap<usize, String> {
        &self.debug
    }

    pub fn spans(&self) -> &BTreeMap<usize, SourceSpan> {
        &self.spans
    }

    pub fn live_slots(&self) -> &BTreeMap<usize, Vec<usize>> {
        &self.live_slots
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

    /// 发射 `Mov`，但跳过 `dst == src` 的自拷贝（运行期可省一次 get+set）。
    fn emit_mov(&mut self, dst: Operand, src: Operand) {
        if dst != src {
            self.codes.push(Bytecode::double(Opcode::Mov, dst, src));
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
        ctx: &MirCodegenCtx<'_>,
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
        ctx: &MirCodegenCtx<'_>,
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
        ctx: &MirCodegenCtx<'_>,
    ) -> Result<Operand, String> {
        match operand {
            MirOperand::Value(v) => {
                let (register, actions) = self.reg_alloc.alloc(*v, &self.locked)?;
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

    /// 定义位置：SSA 变量只在此处被写入，旧值不会被读取，因此统一走
    /// `alloc_def`（不发射无用的 Restore）；调用结果也使用它，避免 Restore
    /// 抢先覆写 R0 里的返回值。读取位置仍走 `gen_operand`。
    fn gen_operand_def(&mut self, value: MirValueId) -> Result<Operand, String> {
        let (register, actions) = self.reg_alloc.alloc_def(value, &self.locked)?;
        self.emit_actions(&actions);
        self.locked.push(register);
        Ok(Operand::new_register(register))
    }

    fn gen_value_operand(&mut self, value: MirValueId) -> Result<Operand, String> {
        self.gen_operand_def(value)
    }

    /// 每条边把实参写进目标块参数的固定栈槽，并作废参数在寄存器里的旧副本。
    /// 顺序必须与旧 `Codegen::store_jump_args` 一致（逐个生成操作数）。
    fn store_jump_args(
        &mut self,
        params: &[MirValueId],
        args: &[MirOperand],
        ctx: &MirCodegenCtx<'_>,
    ) -> Result<(), String> {
        for (param, arg) in params.iter().zip(args.iter()) {
            let arg_op = self.gen_operand(arg, ctx)?;
            let slot = self.reg_alloc.stack_slot(*param);
            self.codes.push(Bytecode::double(
                Opcode::Mov,
                Operand::Stack(slot as isize),
                arg_op,
            ));
            self.reg_alloc.invalidate(*param);
            // 每条边实参写完目标槽后即完成本次使用，后续实参可以驱逐
            // 其源寄存器，避免一条边上的大量 phi 实参耗尽寄存器。
            self.locked.clear();
        }
        Ok(())
    }

    /// 从单个 `MirFunction` 生成 bytecode 指令流（对应旧 Codegen 的
    /// `generate_code`：入口 AddC 帧分配 + 块布局 + 指令选择 + patch）。
    pub fn generate_function(
        &mut self,
        func: &MirFunction,
        module: &MirModule,
        const_map: &BTreeMap<u32, ConstantId>,
    ) -> Result<Vec<Bytecode>, String> {
        let ctx = MirCodegenCtx { module, const_map };
        let layout = MirBlockLayout::from_function(func);
        self.reg_alloc.arrange(func, &layout);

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

        let mut instruction_index = 0usize;
        for mir_block in layout.iter(func) {
            let block_id = mir_block.id.as_usize() as isize;
            self.block_map.insert(block_id, self.codes.len() as isize);
            self.reg_alloc.begin_block();

            for inst in &mir_block.insts {
                self.locked.clear();
                self.reg_alloc.begin_instruction(instruction_index);
                self.debug.insert(self.codes.len(), inst.to_string());
                if let Some(span) = inst.span {
                    self.spans.insert(self.codes.len(), span);
                }
                let start_pc = self.codes.len();
                self.emit_mir_inst(inst, &ctx)?;
                let slots = self.reg_alloc.live_stack_slots(instruction_index);
                for pc in start_pc..self.codes.len() {
                    self.live_slots.insert(pc, slots.clone());
                }
                instruction_index += 1;
            }

            // 块出口：先清 locked，然后把仍活跃的绑定值写回固定栈槽；
            // 死亡绑定不 spill（槽位可能已复用）。终结符占一个索引。
            self.locked.clear();
            self.reg_alloc.begin_instruction(instruction_index);
            let start_pc = self.codes.len();
            let actions = self.reg_alloc.spill_all_bound();
            self.emit_actions(&actions);
            self.debug
                .insert(self.codes.len(), mir_block.terminator.to_string());
            self.emit_mir_terminator(&mir_block.terminator, func, &ctx)?;
            let slots = self.reg_alloc.live_stack_slots(instruction_index);
            for pc in start_pc..self.codes.len() {
                self.live_slots.insert(pc, slots.clone());
            }
            instruction_index += 1;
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

    fn emit_mir_inst(&mut self, inst: &MirInst, ctx: &MirCodegenCtx<'_>) -> Result<(), String> {
        match &inst.kind {
            MirInstKind::LoadArg { dst, index } => {
                let dst_op = self.gen_value_operand(*dst)?;
                let stack = self.reg_alloc.load_arg(*index);
                self.codes.push(Bytecode::double(
                    Opcode::Mov,
                    dst_op,
                    Operand::new_stack(stack),
                ));
            }
            MirInstKind::LoadConst { dst, constant } => {
                let dst_op = self.gen_value_operand(*dst)?;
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
                let dst_op = self.gen_value_operand(*dst)?;
                let name_op = self.gen_const_operand(*name, ctx)?;
                self.codes
                    .push(Bytecode::double(Opcode::LoadEnv, dst_op, name_op));
            }
            MirInstKind::LoadCapture { dst, index } => {
                let dst_op = self.gen_value_operand(*dst)?;
                self.codes.push(Bytecode::double(
                    Opcode::LoadCapture,
                    dst_op,
                    Operand::new_immd(*index as isize),
                ));
            }
            MirInstKind::LoadCurrentClosure { dst } => {
                let dst_op = self.gen_value_operand(*dst)?;
                self.codes
                    .push(Bytecode::single(Opcode::LoadCurrentClosure, dst_op));
            }
            MirInstKind::MakeClosure {
                dst,
                func,
                captures,
            } => {
                for capture in captures.iter().rev() {
                    self.push_value_operand(capture, ctx)?;
                }
                let dst_op = self.gen_value_operand(*dst)?;
                self.codes.push(Bytecode::triple(
                    Opcode::MakeFuncObj,
                    dst_op,
                    Operand::new_immd(bytecode_function_id(*func).as_isize()),
                    Operand::new_immd(captures.len() as isize),
                ));
            }
            MirInstKind::Move { dst, src } => {
                let src_op = self.gen_operand(src, ctx)?;
                let dst_op = self.gen_value_operand(*dst)?;
                self.emit_mov(dst_op, src_op);
            }
            MirInstKind::Unary { op, dst, src } => {
                let src_op = self.gen_operand(src, ctx)?;
                let dst_op = self.gen_value_operand(*dst)?;
                let opcode = mir_unary_op_to_opcode(*op);
                self.codes.push(Bytecode::double(opcode, dst_op, src_op));
            }
            MirInstKind::Binary { op, dst, lhs, rhs } => {
                let src1 = self.gen_operand(lhs, ctx)?;
                let src2 = self.gen_operand(rhs, ctx)?;
                let dst_op = self.gen_value_operand(*dst)?;
                let opcode = mir_binary_op_to_opcode(*op);
                self.codes
                    .push(Bytecode::triple(opcode, dst_op, src1, src2));
            }
            MirInstKind::Await { promise, dst } => {
                let promise_op = self.gen_operand(promise, ctx)?;
                let dst_op = self.gen_value_operand(*dst)?;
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
                let dst_op = self.gen_value_operand(*dst)?;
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
                let dst_op = self.gen_value_operand(*dst)?;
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
                let dst_op = self.gen_value_operand(*dst)?;
                self.codes.push(Bytecode::single(Opcode::MakeArray, dst_op));
            }
            MirInstKind::ArrayPush { array, value } => {
                let array_op = self.gen_operand(array, ctx)?;
                let value_op = self.gen_operand(value, ctx)?;
                self.codes
                    .push(Bytecode::double(Opcode::ArrayPush, array_op, value_op));
            }
            MirInstKind::MakeMap { dst } => {
                let dst_op = self.gen_value_operand(*dst)?;
                self.codes.push(Bytecode::single(Opcode::MakeMap, dst_op));
            }
            MirInstKind::MakeTable { dst } => {
                let dst_op = self.gen_value_operand(*dst)?;
                self.codes.push(Bytecode::single(Opcode::MakeTable, dst_op));
            }
            MirInstKind::MakeSlice { dst, object, range } => {
                let dst_op = self.gen_value_operand(*dst)?;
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
                let dst_op = self.gen_value_operand(*dst)?;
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
                for field in fields.iter().rev() {
                    self.push_value_operand(field, ctx)?;
                }
                let dst_op = self.gen_value_operand(*dst)?;
                let tag_op = self.gen_const_operand(*tag, ctx)?;
                self.codes.push(Bytecode::triple(
                    Opcode::MakeEnum,
                    dst_op,
                    tag_op,
                    Operand::new_immd(fields.len() as isize),
                ));
            }
            MirInstKind::TypeTag { dst, object } => {
                let dst_op = self.gen_value_operand(*dst)?;
                let object_op = self.gen_operand(object, ctx)?;
                self.codes
                    .push(Bytecode::double(Opcode::TypeTag, dst_op, object_op));
            }
            MirInstKind::EnumField { dst, object, index } => {
                let dst_op = self.gen_value_operand(*dst)?;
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
                    let dst_op = self.gen_value_operand(*dst)?;
                    let opcode = mir_range_op_to_opcode(*op);
                    self.codes
                        .push(Bytecode::triple(opcode, dst_op, src1, src2));
                }
                (Some(begin), None) => {
                    let src1 = self.gen_operand(begin, ctx)?;
                    let dst_op = self.gen_value_operand(*dst)?;
                    self.codes
                        .push(Bytecode::double(Opcode::RangeFrom, dst_op, src1));
                }
                (None, Some(end)) => {
                    let src1 = self.gen_operand(end, ctx)?;
                    let dst_op = self.gen_value_operand(*dst)?;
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
                    let dst_op = self.gen_value_operand(*dst)?;
                    self.codes.push(Bytecode::single(Opcode::RangeFull, dst_op));
                }
            },
            MirInstKind::MakeIterator { dst, src } => {
                let src_op = self.gen_operand(src, ctx)?;
                let dst_op = self.gen_value_operand(*dst)?;
                self.codes
                    .push(Bytecode::double(Opcode::MakeIter, dst_op, src_op));
            }
            MirInstKind::IterateNext {
                item,
                has_next,
                iter,
            } => {
                let src = self.gen_operand(iter, ctx)?;
                let dst_op = self.gen_value_operand(*item)?;
                let has_next_op = self.gen_value_operand(*has_next)?;
                self.codes
                    .push(Bytecode::triple(Opcode::IterNext, dst_op, has_next_op, src));
            }
        }
        Ok(())
    }

    fn emit_mir_terminator(
        &mut self,
        term: &MirTerminator,
        func: &MirFunction,
        ctx: &MirCodegenCtx<'_>,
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
                self.emit_mov(RETURN_REGISTER.into(), ret);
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

    /// 操作数已经被 Push/Mov 消费后，把其占用寄存器上的变量写回固定栈槽
    /// 并释放绑定；后续操作数可以复用该寄存器。
    fn release_operand_register(&mut self, operand: Operand) {
        let Operand::Register(register) = operand else {
            return;
        };
        if let Some(action) = self.reg_alloc.release_register_after_use(register) {
            self.emit_actions(&[action]);
        }
        self.locked.retain(|locked| *locked != register);
    }

    /// 调用返回后：若 callable/receiver 绑定在寄存器上且调用后已死亡，丢弃该
    /// 失效绑定，避免后续 `alloc` 把被 Call* 破坏的寄存器值 spill 到复用槽。
    fn discard_operand_binding(&mut self, operand: Operand) {
        if let Operand::Register(register) = operand {
            self.reg_alloc.discard_dead_binding(register);
        }
    }

    /// 逐个生成实参并立即 Push（按逆序，保证 arg0 位于栈顶）。
    ///
    /// 不能先把所有实参都生成到寄存器再统一 Push：参数列表较长时会让
    /// 大量操作数同时占用寄存器。
    fn push_args(&mut self, args: &[MirOperand], ctx: &MirCodegenCtx<'_>) -> Result<(), String> {
        for arg in args.iter().rev() {
            let op = self.gen_operand(arg, ctx)?;
            self.codes.push(Bytecode::single(Opcode::Push, op));
            self.release_operand_register(op);
        }
        Ok(())
    }

    /// 生成一个需要压栈的 MIR 值（闭包捕获、枚举字段等），随后释放寄存器。
    fn push_value_operand(
        &mut self,
        operand: &MirOperand,
        ctx: &MirCodegenCtx<'_>,
    ) -> Result<(), String> {
        let op = self.gen_operand(operand, ctx)?;
        self.codes.push(Bytecode::single(Opcode::Push, op));
        self.release_operand_register(op);
        Ok(())
    }

    fn gen_call(
        &mut self,
        func: MirFunctionId,
        args: &[MirOperand],
        result: MirValueId,
        ctx: &MirCodegenCtx<'_>,
    ) -> Result<(), String> {
        // 1. Backup used registers（不含 R0）。
        let in_use_registers = self.reg_alloc.in_use_registers_live_after();
        for reg in in_use_registers.iter().copied() {
            self.codes.push(Bytecode::single(Opcode::Push, reg.into()));
        }

        // 2. Push arguments onto the stack。
        self.push_args(args, ctx)?;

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
        self.emit_mov(result_reg, RETURN_REGISTER.into());
        Ok(())
    }

    fn gen_call_ex(
        &mut self,
        callable: &MirOperand,
        args: &[MirOperand],
        result: MirValueId,
        ctx: &MirCodegenCtx<'_>,
    ) -> Result<(), String> {
        // 先装填 callable：如果它绑定在某个活跃寄存器上，随后会被计入 backup；
        // 若在 backup 之后才装载，调用会破坏该寄存器而 backup 无法恢复它。
        let callable_op = self.gen_operand(callable, ctx)?;
        let in_use_registers = self.reg_alloc.in_use_registers_live_after();
        for reg in in_use_registers.iter().copied() {
            self.codes.push(Bytecode::single(Opcode::Push, reg.into()));
        }

        self.push_args(args, ctx)?;

        self.spill_return_register();

        self.codes.push(Bytecode::double(
            Opcode::CallEx,
            callable_op,
            Operand::new_immd(args.len() as isize),
        ));

        self.codes.push(Bytecode::triple(
            Opcode::SubC,
            Operand::Register(Register::Rsp),
            Operand::Register(Register::Rsp),
            Operand::new_immd(args.len() as isize),
        ));

        for reg in in_use_registers.iter().rev().copied() {
            self.codes.push(Bytecode::single(Opcode::Pop, reg.into()));
        }
        self.discard_operand_binding(callable_op);

        let result_reg = self.gen_operand_def(result)?;
        self.emit_mov(result_reg, RETURN_REGISTER.into());
        Ok(())
    }

    fn gen_call_native(
        &mut self,
        func: &MirOperand,
        args: &[MirOperand],
        result: MirValueId,
        ctx: &MirCodegenCtx<'_>,
    ) -> Result<(), String> {
        // 原生函数（含宿主函数与内建回调）同样可能改写任意通用寄存器；
        // 先装填 callable（绑定到活跃寄存器的值要进入 backup），再备份、压参、
        // 调用、恢复（与 gen_call / gen_call_ex 一致）。
        let callable_op = self.gen_operand(func, ctx)?;
        let in_use_registers = self.reg_alloc.in_use_registers_live_after();
        for reg in in_use_registers.iter().copied() {
            self.codes.push(Bytecode::single(Opcode::Push, reg.into()));
        }

        self.push_args(args, ctx)?;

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

        for reg in in_use_registers.iter().rev().copied() {
            self.codes.push(Bytecode::single(Opcode::Pop, reg.into()));
        }
        self.discard_operand_binding(callable_op);

        let result_reg = self.gen_operand_def(result)?;
        self.emit_mov(result_reg, RETURN_REGISTER.into());
        Ok(())
    }

    fn gen_method_call(
        &mut self,
        object: &MirOperand,
        target: &MirMethodTarget,
        args: &[MirOperand],
        result: MirValueId,
        ctx: &MirCodegenCtx<'_>,
    ) -> Result<(), String> {
        // 方法体可能回调脚本（map/filter/reduce 等）或进入宿主代码，
        // 活跃寄存器必须在调用前备份、调用后恢复。先装填 receiver，确保
        // 它若绑定在活跃寄存器上也会进入 backup（receiver 常跨调用存活，如循环里的数组）。
        let callable_op = self.gen_operand(object, ctx)?;
        let in_use_registers = self.reg_alloc.in_use_registers_live_after();
        for reg in in_use_registers.iter().copied() {
            self.codes.push(Bytecode::single(Opcode::Push, reg.into()));
        }

        self.push_args(args, ctx)?;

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

        for reg in in_use_registers.iter().rev().copied() {
            self.codes.push(Bytecode::single(Opcode::Pop, reg.into()));
        }
        self.discard_operand_binding(callable_op);

        let result_reg = self.gen_operand_def(result)?;
        self.emit_mov(result_reg, RETURN_REGISTER.into());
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
            let value = Constant::String(Arc::from(s.as_str()));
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
    let mut param_counts: BTreeMap<FunctionId, usize> = BTreeMap::new();
    let mut function_names: BTreeMap<String, FunctionId> = BTreeMap::new();
    let mut debug_instructions: BTreeMap<usize, String> = BTreeMap::new();
    let mut span_map: BTreeMap<usize, SourceSpan> = BTreeMap::new();
    let mut live_slots: BTreeMap<usize, Vec<usize>> = BTreeMap::new();

    type Generated = (
        Vec<Bytecode>,
        BTreeMap<usize, SourceSpan>,
        BTreeMap<usize, Vec<usize>>,
    );
    let mut generate = |func: &MirFunction, offset: usize| -> Result<Generated, String> {
        let mut codegen = MirCodegen::new(&Register::general());
        let codes = codegen.generate_function(func, module, &const_map)?;
        debug_instructions.extend(
            codegen
                .debug_insts()
                .iter()
                .map(|(pc, inst)| (pc + offset, inst.clone())),
        );
        let mut spans: BTreeMap<usize, SourceSpan> = codegen
            .spans()
            .iter()
            .map(|(pc, span)| (pc + offset, *span))
            .collect();
        // 函数入口 prologue（AddC）没有自己的 MIR span：把首条指令的 span 前移到
        // 函数入口，保证入口 pc 也能定位到函数体（而不是落到上一个函数）。
        if let Some((&first_pc, &first_span)) = spans.iter().next()
            && first_pc > offset
        {
            spans.insert(offset, first_span);
        }
        let slots = codegen
            .live_slots()
            .iter()
            .map(|(pc, slots)| (pc + offset, slots.clone()))
            .collect();
        Ok((codes, spans, slots))
    };

    // 主程序在最前（offset 0）。
    let (main_codes, main_spans, main_slots) = generate(main_func, 0)?;
    let mut offset = main_codes.len();
    instructions.extend(main_codes);
    span_map.extend(main_spans);
    live_slots.extend(main_slots);

    // 其余函数按 MirFunctionId 升序（即 module.functions 向量顺序）追加。
    for func in &module.functions {
        if func.id == module.main {
            continue;
        }
        let func_offset = offset;
        let (codes, spans, slots) = generate(func, func_offset)?;
        let bc_id = bytecode_function_id(func.id);
        symtab.insert(bc_id, func_offset);
        param_counts.insert(bc_id, func.signature.param_count);
        if let Some(name) = &func.name {
            function_names.insert(name.clone(), bc_id);
        }
        offset += codes.len();
        instructions.extend(codes);
        span_map.extend(spans);
        live_slots.extend(slots);
    }

    Ok(Module {
        name: None,
        constants,
        symtab,
        param_counts,
        function_names,
        instructions,
        debug_instructions,
        source: None,
        line_starts: Vec::new(),
        span_map,
        live_slots,
    })
}

#[cfg(test)]
mod tests {
    use super::super::inst::MirTerminator;
    use super::super::module::{MirBlock, MirSignature};
    use super::*;

    #[test]
    fn compile_empty_halt_module() {
        let mut module = MirModule::new();
        module.functions.push(MirFunction {
            id: MirFunctionId::new(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: 0,
            },
            params: vec![],
            blocks: vec![MirBlock {
                id: MirBlockId::new(0),
                params: vec![],
                insts: vec![],
                terminator: MirTerminator::Halt,
            }],
            entry: MirBlockId::new(0),
            flags: Default::default(),
        });
        let module = compile_module(&module).unwrap();
        assert_eq!(module.instructions.len(), 2);
        assert_eq!(module.instructions[0].opcode, Opcode::AddC);
        assert_eq!(module.instructions[1].opcode, Opcode::Halt);
        assert!(module.symtab.is_empty());
    }
}
