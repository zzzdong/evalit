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
    ARG_REGISTER_COUNT, ARG_REGISTERS, Bytecode, Constant, ConstantId, FunctionId,
    MAX_STRUCT_FIELDS, MAX_STRUCT_LAYOUTS, Module, Opcode, Operand, Primitive, RETURN_REGISTER,
    Register, StructLayout, encode_field_access,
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
/// 约定：main 固定为 `MirFunctionId(0)`，没有 bytecode `FunctionId`（返回 `None`）；
/// 第 i 个普通函数为 `MirFunctionId(i + 1)`，对应旧 `FunctionId(i)`。
pub fn bytecode_function_id(id: MirFunctionId) -> Option<FunctionId> {
    let raw = id.as_u32();
    if raw == 0 {
        None
    } else {
        Some(FunctionId::new(raw - 1))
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
            MirOperand::Function(func) => {
                if ctx.module.requires_closure(*func) {
                    return Err(format!(
                        "function {func} captures outer variables and must be defined before it is used as a value"
                    ));
                }
                Ok(Operand::new_symbol(
                    bytecode_function_id(*func)
                        .ok_or_else(|| {
                            format!("main function {func} cannot be used as a function value")
                        })?
                        .as_usize() as u32,
                ))
            }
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
    ///
    /// 并行复制语义：先把所有实参依次求值并 Push 到数据栈，再逆序 Pop 到目标
    /// 参数槽，避免 `swap(x, y)` 这类交叉实参按顺序写槽时覆盖尚未读取的源值。
    /// Push/Pop 在终结符内部成对出现（净栈高为 0），中间没有 GC 安全点。
    fn store_jump_args(
        &mut self,
        params: &[MirValueId],
        args: &[MirOperand],
        ctx: &MirCodegenCtx<'_>,
    ) -> Result<(), String> {
        if params.len() != args.len() {
            return Err(format!(
                "jump edge passes {} args for {} target params",
                args.len(),
                params.len()
            ));
        }
        for arg in args {
            let arg_op = self.gen_operand(arg, ctx)?;
            self.codes.push(Bytecode::single(Opcode::Push, arg_op));
            // 实参已压栈；后续实参可驱逐其源寄存器。
            self.locked.clear();
        }
        for param in params.iter().rev() {
            let slot = self.reg_alloc.stack_slot(*param);
            self.codes.push(Bytecode::single(
                Opcode::Pop,
                Operand::new_stack(slot as isize),
            ));
            self.reg_alloc.invalidate(*param);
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
        // 支持同一 MirCodegen 连续生成多个函数：清空上一次的产物与回填状态。
        self.codes.clear();
        self.block_map.clear();
        self.locked.clear();
        self.patches.clear();
        self.debug.clear();
        self.spans.clear();
        self.live_slots.clear();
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
                // 实参寄存器 R1..R8 不参与分配，因此按声明顺序发射 Mov 不会
                // 覆盖尚未读取的其他实参寄存器；超出 8 个的实参走栈溢出槽。
                let src = if *index < ARG_REGISTER_COUNT {
                    Operand::Register(ARG_REGISTERS[*index])
                } else {
                    Operand::new_stack(self.reg_alloc.load_arg(*index))
                };
                self.emit_mov(dst_op, src);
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
            MirInstKind::LoadEnv { dst, slot } => {
                let dst_op = self.gen_value_operand(*dst)?;
                self.codes.push(Bytecode::double(
                    Opcode::LoadEnv,
                    dst_op,
                    Operand::new_immd(*slot as isize),
                ));
            }
            MirInstKind::StoreEnv { slot, value } => {
                let value_op = self.gen_operand(value, ctx)?;
                self.codes.push(Bytecode::double(
                    Opcode::StoreEnv,
                    Operand::new_immd(*slot as isize),
                    value_op,
                ));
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
                    Operand::new_immd(
                        bytecode_function_id(*func)
                            .ok_or_else(|| {
                                format!("main function {func} cannot be captured as a closure")
                            })?
                            .as_isize(),
                    ),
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
            MirInstKind::MakeStruct { dst, layout } => {
                if *layout as usize >= MAX_STRUCT_LAYOUTS {
                    return Err(format!(
                        "struct layout id {layout} exceeds field-access encoding"
                    ));
                }
                let dst_op = self.gen_value_operand(*dst)?;
                self.codes.push(Bytecode::double(
                    Opcode::MakeStruct,
                    dst_op,
                    Operand::new_immd(*layout as isize),
                ));
            }
            MirInstKind::MakeStructField {
                object,
                layout,
                slot,
                value,
            } => {
                let object_op = self.gen_operand(object, ctx)?;
                let packed = field_access_operand(*layout, *slot)?;
                let value_op = self.gen_operand(value, ctx)?;
                self.codes.push(Bytecode::triple(
                    Opcode::MakeStructField,
                    object_op,
                    packed,
                    value_op,
                ));
            }
            MirInstKind::FieldGet {
                dst,
                object,
                layout,
                slot,
            } => {
                let dst_op = self.gen_value_operand(*dst)?;
                let object_op = self.gen_operand(object, ctx)?;
                let packed = field_access_operand(*layout, *slot)?;
                self.codes.push(Bytecode::triple(
                    Opcode::FieldGet,
                    dst_op,
                    object_op,
                    packed,
                ));
            }
            MirInstKind::FieldSet {
                object,
                layout,
                slot,
                value,
            } => {
                let object_op = self.gen_operand(object, ctx)?;
                let value_op = self.gen_operand(value, ctx)?;
                let packed = field_access_operand(*layout, *slot)?;
                self.codes.push(Bytecode::triple(
                    Opcode::FieldSet,
                    object_op,
                    value_op,
                    packed,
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

    /// 发射无条件跳转到指定 MIR 块，并在布局确定后回填相对偏移。
    fn emit_patched_jump(&mut self, target: MirBlockId) {
        let pos = self.codes.len();
        let target_id = target.as_usize() as isize;
        self.patches.push(Box::new(move |this: &mut Self| {
            let target_pc = this.block_map[&target_id];
            this.codes[pos].operands[0] = Operand::new_immd(target_pc - pos as isize);
        }));
        self.codes
            .push(Bytecode::single(Opcode::Jump, Operand::new_immd(0)));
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
                self.emit_patched_jump(*target);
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
                let cond_op = self.gen_operand(cond, ctx)?;

                let br_pos = self.codes.len();
                self.codes.push(Bytecode::triple(
                    Opcode::BrIf,
                    cond_op,
                    Operand::new_immd(0),
                    Operand::new_immd(0),
                ));

                // 两条边的实参写槽必须各自只在对应分支执行：先跳到边跳板，
                // 在跳板里完成并行复制后再 Jump 到真实目标块。
                self.locked.clear();
                self.reg_alloc.begin_block();

                let true_edge_pc = self.codes.len();
                self.store_jump_args(&true_params, true_args, ctx)?;
                self.emit_patched_jump(*true_block);

                self.locked.clear();
                self.reg_alloc.begin_block();
                let false_edge_pc = self.codes.len();
                self.store_jump_args(&false_params, false_args, ctx)?;
                self.emit_patched_jump(*false_block);

                self.patches.push(Box::new(move |this: &mut Self| {
                    this.codes[br_pos].operands[1] =
                        Operand::new_immd(true_edge_pc as isize - br_pos as isize);
                    this.codes[br_pos].operands[2] =
                        Operand::new_immd(false_edge_pc as isize - br_pos as isize);
                }));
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

    // ---------- 调用序列（寄存器传参 ABI） ----------
    //
    // 约定：R0 = 返回值 / callable-receiver；R1..R8 = 实参寄存器；R9..R31 = 分配池。
    // - 实参装载到 R1..R8（不占用分配池）；超出 8 个的实参按逆序 Push 到数据栈
    //   （arg[8] 位于 rsp-1），由 callee 的 LoadArg 溢出路径或 `State::call_arg` 读取；
    // - callable/receiver 在实参之后装入 R0，避免被实参求值/分配覆盖；
    // - 调用前把所有调用后仍活跃的寄存器绑定落回固定栈槽并清空寄存器状态
    //   （`Call*` 破坏全部通用寄存器），不再使用 Push/Pop 备份和 SubC 清参数；
    // - 溢出实参才需要 `SubC rsp -= overflow` 清理。

    /// 操作数已搬运完成：解除本指令内的锁定，但保留寄存器绑定。
    ///
    /// 调用/捕获等序列中同一个值可能作为多个实参或在 callable 位置再次使用；
    /// 立即释放/落槽会让后续 `gen_operand` 读到已复用或未更新的栈槽。绑定保留
    /// 到调用前的 `spill_live_after_and_clear` 或块出口统一处理：仍活跃的值
    /// 落回固定栈槽，死亡值直接丢弃。
    fn unlock_operand_register(&mut self, operand: Operand) {
        if let Operand::Register(register) = operand {
            self.locked.retain(|locked| *locked != register);
        }
    }

    /// 装载调用实参：前 8 个写入 R1..R8，其余逆序 Push 到数据栈；返回溢出个数。
    fn emit_call_args(
        &mut self,
        args: &[MirOperand],
        ctx: &MirCodegenCtx<'_>,
    ) -> Result<usize, String> {
        let overflow = args.len().saturating_sub(ARG_REGISTER_COUNT);
        for arg in args.iter().skip(ARG_REGISTER_COUNT).rev() {
            let op = self.gen_operand(arg, ctx)?;
            self.codes.push(Bytecode::single(Opcode::Push, op));
            self.unlock_operand_register(op);
        }
        for (index, arg) in args.iter().take(ARG_REGISTER_COUNT).enumerate() {
            let op = self.gen_operand(arg, ctx)?;
            let target = Operand::Register(ARG_REGISTERS[index]);
            self.emit_mov(target, op);
            self.unlock_operand_register(op);
        }
        Ok(overflow)
    }

    /// 把 callable/receiver 装入 R0。
    ///
    /// - callable 已绑定在 R0：只需按活跃性处理 R0 绑定（值仍在 R0 中，不移动）；
    /// - 绑定在其他寄存器：先腾出 R0，再把值搬到 R0；
    /// - 未绑定/常量/函数引用：先腾出 R0，再求值并搬到 R0。
    ///
    /// 调用前 `spill_live_registers_for_call` 会处理所有剩余绑定；这里不释放
    /// callable 的原绑定，避免同一值还出现在实参里时读到旧栈槽。
    fn load_callable_into_r0(
        &mut self,
        operand: &MirOperand,
        ctx: &MirCodegenCtx<'_>,
    ) -> Result<(), String> {
        if let MirOperand::Value(value) = operand
            && self.reg_alloc.register_of(*value) == Some(RETURN_REGISTER)
        {
            // 值已经在 R0：spill_return_register 只处理绑定（活跃则落槽），
            // R0 里的值保持不变，供 Call*/CallMethod 使用。
            self.spill_return_register();
            return Ok(());
        }

        if let MirOperand::Value(value) = operand
            && let Some(register) = self.reg_alloc.register_of(*value)
        {
            self.spill_return_register();
            self.emit_mov(
                Operand::Register(RETURN_REGISTER),
                Operand::Register(register),
            );
            self.unlock_operand_register(Operand::Register(register));
            return Ok(());
        }

        self.spill_return_register();
        let op = self.gen_operand(operand, ctx)?;
        if op != Operand::Register(RETURN_REGISTER) {
            self.emit_mov(Operand::Register(RETURN_REGISTER), op);
        }
        self.unlock_operand_register(op);
        Ok(())
    }

    /// 调用前：把所有调用后仍活跃的寄存器绑定落回固定栈槽并清空绑定。
    fn spill_live_registers_for_call(&mut self) {
        self.locked.clear();
        let actions = self.reg_alloc.spill_live_after_and_clear();
        self.emit_actions(&actions);
        self.locked.clear();
    }

    /// 调用返回：清理溢出实参，把 R0 结果写入目标寄存器。
    fn finish_call(&mut self, overflow: usize, result: MirValueId) -> Result<(), String> {
        if overflow > 0 {
            self.codes.push(Bytecode::triple(
                Opcode::SubC,
                Operand::Register(Register::Rsp),
                Operand::Register(Register::Rsp),
                Operand::new_immd(overflow as isize),
            ));
        }
        let result_reg = self.gen_operand_def(result)?;
        self.emit_mov(result_reg, RETURN_REGISTER.into());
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
        self.unlock_operand_register(op);
        Ok(())
    }

    fn gen_call(
        &mut self,
        func: MirFunctionId,
        args: &[MirOperand],
        result: MirValueId,
        ctx: &MirCodegenCtx<'_>,
    ) -> Result<(), String> {
        if ctx.module.requires_closure(func) {
            return Err(format!(
                "function {func} captures outer variables; it must be defined before being called directly"
            ));
        }
        let overflow = self.emit_call_args(args, ctx)?;
        self.spill_live_registers_for_call();
        self.codes.push(Bytecode::single(
            Opcode::Call,
            Operand::new_immd(
                bytecode_function_id(func)
                    .ok_or_else(|| format!("main function {func} cannot be called directly"))?
                    .as_isize(),
            ),
        ));
        self.finish_call(overflow, result)
    }

    fn gen_call_ex(
        &mut self,
        callable: &MirOperand,
        args: &[MirOperand],
        result: MirValueId,
        ctx: &MirCodegenCtx<'_>,
    ) -> Result<(), String> {
        let overflow = self.emit_call_args(args, ctx)?;
        self.load_callable_into_r0(callable, ctx)?;
        self.spill_live_registers_for_call();
        self.codes.push(Bytecode::single(
            Opcode::CallEx,
            Operand::new_immd(args.len() as isize),
        ));
        self.finish_call(overflow, result)
    }

    fn gen_call_native(
        &mut self,
        func: &MirOperand,
        args: &[MirOperand],
        result: MirValueId,
        ctx: &MirCodegenCtx<'_>,
    ) -> Result<(), String> {
        let overflow = self.emit_call_args(args, ctx)?;
        self.load_callable_into_r0(func, ctx)?;
        self.spill_live_registers_for_call();
        self.codes.push(Bytecode::single(
            Opcode::CallNative,
            Operand::new_immd(args.len() as isize),
        ));
        self.finish_call(overflow, result)
    }

    fn gen_method_call(
        &mut self,
        object: &MirOperand,
        target: &MirMethodTarget,
        args: &[MirOperand],
        result: MirValueId,
        ctx: &MirCodegenCtx<'_>,
    ) -> Result<(), String> {
        let overflow = self.emit_call_args(args, ctx)?;
        self.load_callable_into_r0(object, ctx)?;
        self.spill_live_registers_for_call();
        let method_key = match target {
            MirMethodTarget::Builtin(method) => Operand::new_immd(*method as isize),
            MirMethodTarget::Host(constant) => {
                let const_id = *ctx.const_map.get(&constant.as_u32()).ok_or_else(|| {
                    format!("host method constant {constant} is not a bytecode string constant")
                })?;
                Operand::new_immd(-((const_id.as_usize() as isize) + 1))
            }
        };
        self.codes.push(Bytecode::double(
            Opcode::CallMethod,
            method_key,
            Operand::new_immd(args.len() as isize),
        ));
        self.finish_call(overflow, result)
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

/// 校验并打包 `(layout_id, slot)` 为字段访问立即数。
fn field_access_operand(layout: u32, slot: usize) -> Result<Operand, String> {
    if layout as usize >= MAX_STRUCT_LAYOUTS {
        return Err(format!(
            "struct layout id {layout} exceeds packed field-access encoding"
        ));
    }
    if slot >= MAX_STRUCT_FIELDS {
        return Err(format!(
            "struct field slot {slot} exceeds packed field-access encoding"
        ));
    }
    Ok(Operand::new_immd(encode_field_access(layout, slot)))
}

/// 把 `MirModule` 完整编译成 `bytecode::Module`（常量池、符号表、指令流、
/// 调试信息）。这是新编译主线的最终产物组装入口。
pub fn compile_module(module: &MirModule) -> Result<Module, String> {
    super::verify_mir(module).map_err(|error| format!("MIR verify: {error}"))?;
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
        let mut codegen = MirCodegen::new(&Register::allocatable());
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
        let bc_id = bytecode_function_id(func.id)
            .ok_or_else(|| format!("function {} has no bytecode id", func.id))?;
        symtab.insert(bc_id, func_offset);
        param_counts.insert(bc_id, func.signature.param_count);
        if let Some(name) = &func.name {
            if let Some(existing) = function_names.get(name)
                && *existing != bc_id
            {
                return Err(format!(
                    "duplicate script function name `{name}` (bytecode ids {existing} and {bc_id})"
                ));
            }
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
        env_names: module
            .env_names
            .iter()
            .map(|name| Arc::from(name.as_str()))
            .collect(),
        struct_layouts: module
            .struct_layouts
            .iter()
            .enumerate()
            .map(|(id, layout)| StructLayout {
                id: id as u32,
                name: Arc::from(layout.name.as_str()),
                fields: layout
                    .fields
                    .iter()
                    .map(|field| Arc::from(field.as_str()))
                    .collect(),
            })
            .collect(),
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

    #[test]
    fn compile_module_rejects_invalid_mir() {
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
                // 目标块 9 不存在，MIR verifier 必须拒绝，而不是让 codegen panic。
                terminator: MirTerminator::Jump {
                    target: MirBlockId::new(9),
                    args: vec![],
                },
            }],
            entry: MirBlockId::new(0),
            flags: Default::default(),
        });
        assert!(compile_module(&module).is_err());
    }

    #[test]
    fn generate_function_resets_codegen_state_between_functions() {
        let mut module = MirModule::new();
        let main = MirFunction {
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
        };
        let func = MirFunction {
            id: MirFunctionId::new(1),
            name: Some("f".into()),
            signature: MirSignature {
                name: Some("f".into()),
                param_count: 0,
            },
            params: vec![],
            blocks: vec![MirBlock {
                id: MirBlockId::new(0),
                params: vec![],
                insts: vec![],
                terminator: MirTerminator::Return { value: None },
            }],
            entry: MirBlockId::new(0),
            flags: Default::default(),
        };
        module.functions.push(main);
        module.functions.push(func);
        let const_map = BTreeMap::new();
        let mut codegen = MirCodegen::new(&Register::allocatable());
        let first = codegen
            .generate_function(&module.functions[0], &module, &const_map)
            .unwrap();
        assert_eq!(first.len(), 2);
        let second = codegen
            .generate_function(&module.functions[1], &module, &const_map)
            .unwrap();
        assert_eq!(second.len(), 3);
        assert!(second.iter().all(|inst| inst.opcode != Opcode::Halt));
        assert_eq!(codegen.spans().len(), 0);
        assert_eq!(codegen.debug_insts().len(), 1);
    }
}
