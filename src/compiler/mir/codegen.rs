//! MIR 直接消费的 bytecode 后端（Step 4 阶段 B）。
//!
//! `MirCodegen` 直接从 `MirFunction` 生成 `Vec<Bytecode>`，不再经过
//! legacy `Instruction`。寄存器分配仍复用 `RegAlloc`（通过构建一份
//! 临时 `ControlFlowGraph` 供 `arrange` 计算 liveness，Variable 编号与
//! `MirValueId` 编号一一对应），保持现有 regalloc 契约不变：
//! - 每个变量一个固定栈槽；寄存器只是块内副本；
//! - 块入口 `begin_block()` 清空，块出口 `spill_all_bound()` 全量落栈；
//! - phi 由 `store_jump_args` 每条边写槽 + `invalidate` 完成；
//! - `alloc` 返回按序动作，全部发射；
//! - 同一条指令内已生成的操作数寄存器进入 `locked`。
//!
//! 默认**不**接入 `compile_inner`，现有字节码路径不受影响。

use std::collections::BTreeMap;

use crate::bytecode::{Bytecode, ConstantId, FunctionId, Opcode, Operand, Primitive, Register, RETURN_REGISTER};
use crate::compiler::ir::cfg::BlockLayout;
use crate::compiler::ir::instruction::{BlockId, Instruction, Value, Variable};
use crate::compiler::regalloc::{Action, RegAlloc};

use super::ids::*;
use super::inst::{
    MirInst, MirInstKind, MirMethodTarget, MirTerminator,
};
use super::module::{MirConstant, MirFunction};

/// MIR 直接消费的 bytecode 后端。
pub struct MirCodegen {
    reg_alloc: RegAlloc,
    codes: Vec<Bytecode>,
    /// block id (as usize as isize) → pc
    block_map: BTreeMap<isize, isize>,
    /// 本条 MIR 指令已经生成的操作数寄存器，分配器驱逐时必须跳过。
    locked: Vec<Register>,
    /// MIR MirValueId → Variable（本函数内，编号与 MirValueId 一致）。
    value_map: BTreeMap<MirValueId, Variable>,
    /// 待回填的跳转偏移闭包（目标块可能尚未生成，须延后 patch）。
    patches: Vec<Box<dyn Fn(&mut Self)>>,
}

impl MirCodegen {
    pub fn new(registers: &[Register]) -> Self {
        Self {
            reg_alloc: RegAlloc::new(registers),
            codes: Vec::new(),
            block_map: BTreeMap::new(),
            locked: Vec::new(),
            value_map: BTreeMap::new(),
            patches: Vec::new(),
        }
    }

    /// 从单个 `MirFunction` 生成 bytecode 指令流。
    ///
    /// `const_map` 是 MIR 常量池索引 → bytecode `ConstantId` 的映射（仅
    /// String 常量会被搬运，由调用者预先构建）。
    pub fn generate(
        &mut self,
        func: &MirFunction,
        const_map: &BTreeMap<u32, ConstantId>,
    ) -> Vec<Bytecode> {
        // 1. 构建临时 CFG 供 regalloc 计算 liveness。
        let mut temp_cfg = self.build_temp_cfg(func);
        let layout = temp_cfg.loop_root_reverse_postorder_layout2();
        self.reg_alloc.arrange(&temp_cfg, &layout);

        // 2. 逐块生成字节码。
        for block in layout.iter(&temp_cfg) {
            let block_id = block.id().as_usize() as isize;
            self.block_map.insert(block_id, self.codes.len() as isize);

            // 块入口：编译期寄存器状态跨块不可信，全部解绑。
            self.reg_alloc.begin_block();

            // 对应的 MIR 块。
            let mir_block = &func.blocks[block.id().as_usize()];

            // 非终止指令。
            for inst in &mir_block.insts {
                self.locked.clear();
                self.emit_mir_inst(inst, const_map);
            }

            // 终结符前：把当前绑定在寄存器中的值全部写回固定栈槽，
            // 终止符里的跳转实参才能读到最新值。
            let actions = self.reg_alloc.spill_all_bound();
            self.emit_actions(&actions);

            // 终结符。
            self.emit_mir_terminator(&mir_block.terminator, func, const_map);
        }

        // 3. 统一回填跳转偏移。
        // 先把 patches 取出再执行，避免借用冲突。
        let patches = std::mem::take(&mut self.patches);
        for patch in patches {
            patch(self);
        }

        std::mem::take(&mut self.codes)
    }

    /// 构建临时 CFG（仅供 regalloc 计算 liveness，不参与字节码生成）。
    /// Variable 编号与 MirValueId 编号一一对应。
    fn build_temp_cfg(&mut self, func: &MirFunction) -> crate::compiler::ir::cfg::ControlFlowGraph {
        let mut cfg = crate::compiler::ir::cfg::ControlFlowGraph::new();
        let mut block_map: BTreeMap<MirBlockId, BlockId> = BTreeMap::new();
        let mut value_map: BTreeMap<MirValueId, Variable> = BTreeMap::new();

        // 第一遍：创建块、设置块参数。
        for block in &func.blocks {
            let ir_block_id = BlockId::new(block.id.as_usize());
            block_map.insert(block.id, ir_block_id);
            cfg.create_block(crate::compiler::ir::Name::new(format!(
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
            cfg.set_block_params(ir_block_id, params);
        }

        cfg.set_entry(block_map[&func.entry]);

        // 第二遍：emit 所有指令（含终结符），记录 edges 并提供 def/use。
        for block in &func.blocks {
            let ir_block_id = block_map[&block.id];
            cfg.switch_to_block(ir_block_id);

            for inst in &block.insts {
                let legacy = mir_inst_to_legacy_instruction(inst);
                cfg.emit(legacy);
            }
            let legacy_term = mir_terminator_to_legacy_instruction(&block.terminator);
            cfg.emit(legacy_term);
        }

        // 保存 value_map 供后续生成字节码时使用（Variable 编号 = MirValueId 编号）。
        self.value_map = value_map;
        cfg
    }

    /// 发射分配器给出的全部动作，顺序不能变：先 Spill 后 Restore。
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

    /// 每条边把实参写进目标块参数的固定栈槽，并作废参数在寄存器里的旧副本。
    fn store_jump_args(
        &mut self,
        params: &[MirValueId],
        args: &[MirValueId],
    ) {
        // 先把所有 arg_op 算出来（避免与 self.reg_alloc 同时可变借用）。
        let arg_ops: Vec<Operand> = args.iter().map(|arg| self.gen_mir_operand(*arg)).collect();
        for (param, arg_op) in params.iter().zip(arg_ops.into_iter()) {
            let param_var = self.value_map[param];
            let slot = self.reg_alloc.stack_slot(param_var);
            self.codes.push(Bytecode::double(
                Opcode::Mov,
                Operand::Stack(slot as isize),
                arg_op,
            ));
            self.reg_alloc.invalidate(param_var);
        }
    }

    /// 调用前：R0 是 caller-clobbered，先把它上面可能存在的活跃值写回栈槽。
    fn spill_return_register(&mut self) {
        if let Some(action) = self.reg_alloc.spill_return_register() {
            self.emit_actions(&[action]);
        }
    }

    /// 定义位置：分配目标寄存器但不发 Restore（值马上被返回值/运算结果覆盖）。
    fn gen_mir_operand_def(&mut self, v: MirValueId) -> Operand {
        let var = Variable::new(v.as_usize());
        let (register, actions) = self.reg_alloc.alloc_def(var, &self.locked);
        self.emit_actions(&actions);
        self.locked.push(register);
        Operand::new_register(register)
    }

    /// 操作数：分配寄存器并锁定。
    fn gen_mir_operand(&mut self, v: MirValueId) -> Operand {
        let var = Variable::new(v.as_usize());
        let (register, actions) = self.reg_alloc.alloc(var, &self.locked);
        self.emit_actions(&actions);
        self.locked.push(register);
        Operand::new_register(register)
    }

    /// 常量操作数：MirConstantId → bytecode ConstantId（仅 String 被搬运）。
    fn gen_const_operand(&self, constant: MirConstantId, const_map: &BTreeMap<u32, ConstantId>) -> Operand {
        let const_id = const_map[&constant.as_u32()];
        Operand::new_immd(const_id.as_isize())
    }

    // ---------- MIR inst → Bytecode ----------

    fn emit_mir_inst(&mut self, inst: &MirInst, const_map: &BTreeMap<u32, ConstantId>) {
        match &inst.kind {
            MirInstKind::LoadArg { dst, index } => {
                let dst = self.gen_mir_operand_def(*dst);
                let stack = self.reg_alloc.load_arg(*index);
                self.codes.push(Bytecode::double(
                    Opcode::Mov,
                    dst,
                    Operand::new_stack(stack),
                ));
            }
            MirInstKind::LoadConst { dst, constant } => {
                let dst = self.gen_mir_operand_def(*dst);
                let c_op = self.gen_const_operand(*constant, const_map);
                self.codes.push(Bytecode::double(Opcode::LoadConst, dst, c_op));
            }
            MirInstKind::LoadEnv { dst, name } => {
                let dst = self.gen_mir_operand_def(*dst);
                let c_op = self.gen_const_operand(*name, const_map);
                self.codes.push(Bytecode::double(Opcode::LoadEnv, dst, c_op));
            }
            MirInstKind::LoadCapture { dst, index } => {
                let dst = self.gen_mir_operand_def(*dst);
                self.codes.push(Bytecode::double(
                    Opcode::LoadCapture,
                    dst,
                    Operand::new_immd(*index as isize),
                ));
            }
            MirInstKind::MakeClosure { dst, func, captures } => {
                let dst = self.gen_mir_operand_def(*dst);
                // 逆序压栈，VM 依次 pop 后正好得到 capture[0..]。
                for capture in captures.iter().rev() {
                    let value = self.gen_mir_operand(*capture);
                    self.codes.push(Bytecode::single(Opcode::Push, value));
                }
                self.codes.push(Bytecode::triple(
                    Opcode::MakeFuncObj,
                    dst,
                    Operand::new_immd(func.as_usize() as isize),
                    Operand::new_immd(captures.len() as isize),
                ));
            }
            MirInstKind::Move { dst, src } => {
                let src = self.gen_mir_operand(*src);
                let dst = self.gen_mir_operand_def(*dst);
                self.codes.push(Bytecode::double(Opcode::Mov, dst, src));
            }
            MirInstKind::Unary { op, dst, src } => {
                let src = self.gen_mir_operand(*src);
                let dst = self.gen_mir_operand_def(*dst);
                let ir_op = mir_unary_op_to_legacy(*op);
                self.codes.push(Bytecode::double(ir_op, dst, src));
            }
            MirInstKind::Binary { op, dst, lhs, rhs } => {
                let src1 = self.gen_mir_operand(*lhs);
                let src2 = self.gen_mir_operand(*rhs);
                let dst = self.gen_mir_operand_def(*dst);
                let ir_op = mir_binary_op_to_legacy(*op);
                self.codes.push(Bytecode::triple(ir_op, dst, src1, src2));
            }
            MirInstKind::Await { promise, dst } => {
                let promise = self.gen_mir_operand(*promise);
                let dst = self.gen_mir_operand_def(*dst);
                self.codes.push(Bytecode::double(Opcode::Await, dst, promise));
            }
            MirInstKind::CallDirect { dst, func, args } => {
                self.gen_call(func, args, *dst);
            }
            MirInstKind::CallIndirect { callable, args, dst } => {
                self.gen_call_ex(*callable, args, *dst);
            }
            MirInstKind::CallNative { func, args, dst } => {
                self.gen_call_native(*func, args, *dst);
            }
            MirInstKind::CallMethod { object, target, args, dst } => {
                self.gen_method_call(*object, target, args, *dst);
            }
            MirInstKind::PropertyGet { dst, object, property } => {
                let dst = self.gen_mir_operand_def(*dst);
                let object = self.gen_mir_operand(*object);
                let property = self.gen_mir_operand(*property);
                self.codes
                    .push(Bytecode::triple(Opcode::PropGet, dst, object, property));
            }
            MirInstKind::PropertySet { object, property, value } => {
                let object = self.gen_mir_operand(*object);
                let property = self.gen_mir_operand(*property);
                let value = self.gen_mir_operand(*value);
                self.codes
                    .push(Bytecode::triple(Opcode::PropSet, object, property, value));
            }
            MirInstKind::IndexGet { dst, object, index } => {
                let dst = self.gen_mir_operand_def(*dst);
                let object = self.gen_mir_operand(*object);
                let index = self.gen_mir_operand(*index);
                self.codes
                    .push(Bytecode::triple(Opcode::IndexGet, dst, object, index));
            }
            MirInstKind::IndexSet { object, index, value } => {
                let object = self.gen_mir_operand(*object);
                let index = self.gen_mir_operand(*index);
                let value = self.gen_mir_operand(*value);
                self.codes
                    .push(Bytecode::triple(Opcode::IndexSet, object, index, value));
            }
            MirInstKind::MakeArray { dst } => {
                let dst = self.gen_mir_operand_def(*dst);
                self.codes.push(Bytecode::single(Opcode::MakeArray, dst));
            }
            MirInstKind::ArrayPush { array, value } => {
                let array = self.gen_mir_operand(*array);
                let value = self.gen_mir_operand(*value);
                self.codes
                    .push(Bytecode::double(Opcode::ArrayPush, array, value));
            }
            MirInstKind::MakeMap { dst } => {
                let dst = self.gen_mir_operand_def(*dst);
                self.codes.push(Bytecode::single(Opcode::MakeMap, dst));
            }
            MirInstKind::MakeTable { dst } => {
                let dst = self.gen_mir_operand_def(*dst);
                self.codes.push(Bytecode::single(Opcode::MakeTable, dst));
            }
            MirInstKind::MakeSlice { dst, object, range } => {
                let dst = self.gen_mir_operand_def(*dst);
                let object = self.gen_mir_operand(*object);
                let range = self.gen_mir_operand(*range);
                self.codes
                    .push(Bytecode::triple(Opcode::MakeSlice, dst, object, range));
            }
            MirInstKind::MakeStruct { dst, name } => {
                let dst = self.gen_mir_operand_def(*dst);
                let name_op = self.gen_const_operand(*name, const_map);
                self.codes.push(Bytecode::double(Opcode::MakeStruct, dst, name_op));
            }
            MirInstKind::MakeStructField { object, field, value } => {
                let object = self.gen_mir_operand(*object);
                let field = self.gen_mir_operand(*field);
                let value = self.gen_mir_operand(*value);
                self.codes.push(Bytecode::triple(
                    Opcode::MakeStructField,
                    object,
                    field,
                    value,
                ));
            }
            MirInstKind::MakeEnum { dst, tag, fields } => {
                let dst = self.gen_mir_operand_def(*dst);
                // 逆序压栈，VM 依次 pop 得到 fields[0..]。
                for field in fields.iter().rev() {
                    let value = self.gen_mir_operand(*field);
                    self.codes.push(Bytecode::single(Opcode::Push, value));
                }
                let tag_op = self.gen_const_operand(*tag, const_map);
                self.codes.push(Bytecode::triple(
                    Opcode::MakeEnum,
                    dst,
                    tag_op,
                    Operand::new_immd(fields.len() as isize),
                ));
            }
            MirInstKind::TypeTag { dst, object } => {
                let dst = self.gen_mir_operand_def(*dst);
                let object = self.gen_mir_operand(*object);
                self.codes.push(Bytecode::double(Opcode::TypeTag, dst, object));
            }
            MirInstKind::EnumField { dst, object, index } => {
                let dst = self.gen_mir_operand_def(*dst);
                let object = self.gen_mir_operand(*object);
                self.codes.push(Bytecode::triple(
                    Opcode::EnumField,
                    dst,
                    object,
                    Operand::new_immd(*index as isize),
                ));
            }
            MirInstKind::MakeRange { dst, op, begin, end } => {
                let dst = self.gen_mir_operand_def(*dst);
                let ir_op = mir_range_op_to_legacy(*op);
                match (begin, end) {
                    (Some(b), Some(e)) => {
                        let src1 = self.gen_mir_operand(*b);
                        let src2 = self.gen_mir_operand(*e);
                        self.codes.push(Bytecode::triple(ir_op, dst, src1, src2));
                    }
                    (Some(b), None) => {
                        let src1 = self.gen_mir_operand(*b);
                        self.codes.push(Bytecode::double(Opcode::RangeFrom, dst, src1));
                    }
                    (None, Some(e)) => {
                        let src1 = self.gen_mir_operand(*e);
                        match ir_op {
                            Opcode::RangeInclusive => {
                                self.codes.push(Bytecode::double(
                                    Opcode::RangeToInclusive,
                                    dst,
                                    src1,
                                ));
                            }
                            Opcode::Range => {
                                self.codes.push(Bytecode::double(Opcode::RangeTo, dst, src1));
                            }
                            _ => unreachable!("invalid range op"),
                        }
                    }
                    (None, None) => {
                        self.codes.push(Bytecode::single(Opcode::RangeFull, dst));
                    }
                }
            }
            MirInstKind::MakeIterator { dst, src } => {
                let src = self.gen_mir_operand(*src);
                let dst = self.gen_mir_operand_def(*dst);
                self.codes.push(Bytecode::double(Opcode::MakeIter, dst, src));
            }
            MirInstKind::IterateNext { item, has_next, iter } => {
                let src = self.gen_mir_operand(*iter);
                let dst = self.gen_mir_operand_def(*item);
                let has_next = self.gen_mir_operand_def(*has_next);
                self.codes.push(Bytecode::triple(Opcode::IterNext, dst, has_next, src));
            }
            MirInstKind::Trap { message } => {
                let message = self.gen_mir_operand(*message);
                self.codes.push(Bytecode::single(Opcode::Trap, message));
            }
        }
    }

    // ---------- MIR terminator → Bytecode ----------

    fn emit_mir_terminator(
        &mut self,
        term: &MirTerminator,
        func: &MirFunction,
        _const_map: &BTreeMap<u32, ConstantId>,
    ) {
        match term {
            MirTerminator::Jump { target, args } => {
                let target_params: Vec<MirValueId> = func.blocks[target.as_usize()]
                    .params
                    .iter()
                    .copied()
                    .collect();
                self.store_jump_args(&target_params, args);

                let pos = self.codes.len();
                let target_id = target.as_usize() as isize;
                self.patches.push(Box::new(move |this: &mut Self| {
                    let target_pc = this.block_map[&target_id];
                    this.codes[pos].operands[0] =
                        Operand::new_immd(target_pc - pos as isize);
                }));

                self.codes.push(Bytecode::single(Opcode::Jump, Operand::new_immd(0)));
            }
            MirTerminator::BrIf {
                cond,
                true_block,
                false_block,
                true_args,
                false_args,
            } => {
                let true_params: Vec<MirValueId> = func.blocks[true_block.as_usize()]
                    .params
                    .iter()
                    .copied()
                    .collect();
                let false_params: Vec<MirValueId> = func.blocks[false_block.as_usize()]
                    .params
                    .iter()
                    .copied()
                    .collect();
                self.store_jump_args(&true_params, true_args);
                self.store_jump_args(&false_params, false_args);

                let condition = self.gen_mir_operand(*cond);

                let pos = self.codes.len();
                let true_id = true_block.as_usize() as isize;
                let false_id = false_block.as_usize() as isize;
                self.patches.push(Box::new(move |this: &mut Self| {
                    let true_pc = this.block_map[&true_id];
                    this.codes[pos].operands[1] =
                        Operand::new_immd(true_pc - pos as isize);
                    let false_pc = this.block_map[&false_id];
                    this.codes[pos].operands[2] =
                        Operand::new_immd(false_pc - pos as isize);
                }));

                self.codes.push(Bytecode::triple(
                    Opcode::BrIf,
                    condition,
                    Operand::new_immd(0),
                    Operand::new_immd(0),
                ));
            }
            MirTerminator::Return { value } => {
                let ret = match value {
                    Some(v) => self.gen_mir_operand(*v),
                    None => Operand::new_primitive(Primitive::Null),
                };
                self.codes
                    .push(Bytecode::double(Opcode::Mov, RETURN_REGISTER.into(), ret));
                self.codes.push(Bytecode::empty(Opcode::Ret));
            }
            MirTerminator::Trap { message } => {
                let message = self.gen_mir_operand(*message);
                self.codes.push(Bytecode::single(Opcode::Trap, message));
            }
            MirTerminator::Unreachable => {
                self.codes.push(Bytecode::single(
                    Opcode::Trap,
                    Operand::new_primitive(Primitive::Null),
                ));
            }
        }
    }

    // ---------- 调用序列（与 legacy Codegen 保持相同 regalloc 契约） ----------

    fn gen_call(&mut self, func: &MirFunctionId, args: &[MirValueId], result: MirValueId) {
        // 先解析全部实参（逆序，使栈顶为第一个实参）。
        let arg_ops: Vec<Operand> = args.iter().rev().map(|arg| self.gen_mir_operand(*arg)).collect();

        // 1. Backup used registers（不含 R0）。
        let in_use_registers = self.reg_alloc.in_use_registers();
        for reg in in_use_registers.iter().copied() {
            self.codes.push(Bytecode::single(Opcode::Push, reg.into()));
        }

        // 2. Push arguments onto the stack（逆序）。
        for op in arg_ops.iter().rev() {
            self.codes.push(Bytecode::single(Opcode::Push, *op));
        }

        self.spill_return_register();

        // 3. Call：func_id 编码为 symbol。
        self.codes
            .push(Bytecode::single(Opcode::Call, Operand::new_symbol(func.as_usize() as u32)));

        // 4. Clean up arguments。
        self.codes.push(Bytecode::triple(
            Opcode::SubC,
            Operand::Register(Register::Rsp),
            Operand::Register(Register::Rsp),
            Operand::new_immd(args.len() as isize),
        ));

        // 5. Restore backed-up registers（逆序）。
        for reg in in_use_registers.iter().rev().copied() {
            self.codes.push(Bytecode::single(Opcode::Pop, reg.into()));
        }

        // 6. Move return value to destination（alloc_def 避免 Restore 覆写 R0）。
        let result_reg = self.gen_mir_operand_def(result);
        self.codes.push(Bytecode::double(
            Opcode::Mov,
            result_reg,
            RETURN_REGISTER.into(),
        ));
    }

    fn gen_call_ex(&mut self, callable: MirValueId, args: &[MirValueId], result: MirValueId) {
        let callable_op = self.gen_mir_operand(callable);
        let arg_ops: Vec<Operand> = args.iter().rev().map(|arg| self.gen_mir_operand(*arg)).collect();

        let in_use_registers = self.reg_alloc.in_use_registers();
        for reg in in_use_registers.iter().copied() {
            self.codes.push(Bytecode::single(Opcode::Push, reg.into()));
        }

        for op in arg_ops.iter().rev() {
            self.codes.push(Bytecode::single(Opcode::Push, *op));
        }

        self.spill_return_register();

        self.codes.push(Bytecode::single(Opcode::CallEx, callable_op));

        self.codes.push(Bytecode::triple(
            Opcode::SubC,
            Operand::Register(Register::Rsp),
            Operand::Register(Register::Rsp),
            Operand::new_immd(args.len() as isize),
        ));

        for reg in in_use_registers.iter().rev().copied() {
            self.codes.push(Bytecode::single(Opcode::Pop, reg.into()));
        }

        let result_reg = self.gen_mir_operand_def(result);
        self.codes.push(Bytecode::double(
            Opcode::Mov,
            result_reg,
            RETURN_REGISTER.into(),
        ));
    }

    fn gen_call_native(&mut self, func: MirValueId, args: &[MirValueId], result: MirValueId) {
        let callable_op = self.gen_mir_operand(func);
        let arg_ops: Vec<Operand> = args.iter().rev().map(|arg| self.gen_mir_operand(*arg)).collect();

        // store_args：push args（逆序）。
        for op in arg_ops.iter().rev() {
            self.codes.push(Bytecode::single(Opcode::Push, *op));
        }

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

        let result_reg = self.gen_mir_operand_def(result);
        self.codes.push(Bytecode::double(
            Opcode::Mov,
            result_reg,
            RETURN_REGISTER.into(),
        ));
    }

    fn gen_method_call(
        &mut self,
        object: MirValueId,
        target: &MirMethodTarget,
        args: &[MirValueId],
        result: MirValueId,
    ) {
        let callable_op = self.gen_mir_operand(object);
        let arg_ops: Vec<Operand> = args.iter().rev().map(|arg| self.gen_mir_operand(*arg)).collect();

        let in_use_registers = self.reg_alloc.in_use_registers();
        for reg in in_use_registers.iter().copied() {
            self.codes.push(Bytecode::single(Opcode::Push, reg.into()));
        }

        for op in arg_ops.iter().rev() {
            self.codes.push(Bytecode::single(Opcode::Push, *op));
        }

        self.spill_return_register();

        let method_key = match target {
            MirMethodTarget::Builtin(method) => {
                Operand::new_immd(*method as isize)
            }
            MirMethodTarget::Host(cid) => {
                Operand::new_immd(-((cid.as_usize() as isize) + 1))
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

        let result_reg = self.gen_mir_operand_def(result);
        self.codes.push(Bytecode::double(
            Opcode::Mov,
            result_reg,
            RETURN_REGISTER.into(),
        ));
    }
}

// ---------- MIR inst → legacy Instruction（仅供临时 CFG 构建） ----------

fn mir_inst_to_legacy_instruction(inst: &MirInst) -> Instruction {
    use crate::compiler::ir::instruction::MethodTarget;
    use crate::runtime::vm::builtin::BuiltinMethod;

    let value_of = |v: MirValueId| Value::Variable(Variable::new(v.as_usize()));
    let const_of = |c: MirConstantId| Value::Constant(ConstantId::new(c.as_u32()));

    match &inst.kind {
        MirInstKind::LoadArg { dst, index } => Instruction::LoadArg {
            dst: value_of(*dst),
            index: *index,
        },
        MirInstKind::LoadConst { dst, constant } => Instruction::LoadConst {
            dst: value_of(*dst),
            const_id: const_of(*constant),
        },
        MirInstKind::LoadEnv { dst, name } => Instruction::LoadEnv {
            dst: value_of(*dst),
            name: const_of(*name),
        },
        MirInstKind::LoadCapture { dst, index } => Instruction::LoadCapture {
            dst: value_of(*dst),
            index: *index,
        },
        MirInstKind::MakeClosure { dst, func, captures } => Instruction::MakeClosure {
            dst: value_of(*dst),
            func: FunctionId::new(func.as_u32()),
            captures: captures.iter().map(|v| value_of(*v)).collect(),
        },
        MirInstKind::Move { dst, src } => Instruction::Move {
            dst: value_of(*dst),
            src: value_of(*src),
        },
        MirInstKind::Unary { op, dst, src } => Instruction::UnaryOp {
            op: mir_unary_op_to_legacy(*op),
            dst: value_of(*dst),
            src: value_of(*src),
        },
        MirInstKind::Binary { op, dst, lhs, rhs } => Instruction::BinaryOp {
            op: mir_binary_op_to_legacy(*op),
            dst: value_of(*dst),
            lhs: value_of(*lhs),
            rhs: value_of(*rhs),
        },
        MirInstKind::Await { promise, dst } => Instruction::Await {
            promise: value_of(*promise),
            dst: value_of(*dst),
        },
        MirInstKind::CallDirect { dst, func, args } => Instruction::Call {
            func: Value::Function(FunctionId::new(func.as_u32())),
            args: args.iter().map(|v| value_of(*v)).collect(),
            result: value_of(*dst),
        },
        MirInstKind::CallIndirect { callable, args, dst } => Instruction::CallEx {
            callable: value_of(*callable),
            args: args.iter().map(|v| value_of(*v)).collect(),
            result: value_of(*dst),
        },
        MirInstKind::CallNative { func, args, dst } => Instruction::CallNative {
            func: value_of(*func),
            args: args.iter().map(|v| value_of(*v)).collect(),
            result: value_of(*dst),
        },
        MirInstKind::CallMethod { object, target, args, dst } => {
            let ir_target = match target {
                MirMethodTarget::Builtin(id) => {
                    let method = BuiltinMethod::from_usize(*id as usize)
                        .unwrap_or_else(|| panic!("invalid builtin method id {id}"));
                    MethodTarget::Builtin(method)
                }
                MirMethodTarget::Host(cid) => MethodTarget::Host(ConstantId::new(cid.as_u32())),
            };
            Instruction::MethodCall {
                object: value_of(*object),
                target: ir_target,
                args: args.iter().map(|v| value_of(*v)).collect(),
                result: value_of(*dst),
            }
        }
        MirInstKind::PropertyGet { dst, object, property } => Instruction::PropertyGet {
            dst: value_of(*dst),
            object: value_of(*object),
            property: value_of(*property),
        },
        MirInstKind::PropertySet { object, property, value } => Instruction::PropertySet {
            object: value_of(*object),
            property: value_of(*property),
            value: value_of(*value),
        },
        MirInstKind::IndexGet { dst, object, index } => Instruction::IndexGet {
            dst: value_of(*dst),
            object: value_of(*object),
            index: value_of(*index),
        },
        MirInstKind::IndexSet { object, index, value } => Instruction::IndexSet {
            object: value_of(*object),
            index: value_of(*index),
            value: value_of(*value),
        },
        MirInstKind::MakeArray { dst } => Instruction::MakeArray { dst: value_of(*dst) },
        MirInstKind::ArrayPush { array, value } => Instruction::ArrayPush {
            array: value_of(*array),
            value: value_of(*value),
        },
        MirInstKind::MakeMap { dst } => Instruction::MakeMap { dst: value_of(*dst) },
        MirInstKind::MakeTable { dst } => Instruction::MakeTable { dst: value_of(*dst) },
        MirInstKind::MakeSlice { dst, object, range } => Instruction::MakeSlice {
            dst: value_of(*dst),
            object: value_of(*object),
            range: value_of(*range),
        },
        MirInstKind::MakeStruct { dst, name } => Instruction::MakeStruct {
            dst: value_of(*dst),
            name: const_of(*name),
        },
        MirInstKind::MakeStructField { object, field, value } => Instruction::MakeStructField {
            object: value_of(*object),
            field: value_of(*field),
            value: value_of(*value),
        },
        MirInstKind::MakeEnum { dst, tag, fields } => Instruction::MakeEnum {
            dst: value_of(*dst),
            tag: const_of(*tag),
            fields: fields.iter().map(|v| value_of(*v)).collect(),
        },
        MirInstKind::TypeTag { dst, object } => Instruction::TypeTag {
            dst: value_of(*dst),
            object: value_of(*object),
        },
        MirInstKind::EnumField { dst, object, index } => Instruction::EnumField {
            dst: value_of(*dst),
            object: value_of(*object),
            index: *index,
        },
        MirInstKind::MakeRange { dst, op, begin, end } => Instruction::MakeRange {
            op: mir_range_op_to_legacy(*op),
            begin: begin.as_ref().map(|v| value_of(*v)),
            end: end.as_ref().map(|v| value_of(*v)),
            result: value_of(*dst),
        },
        MirInstKind::MakeIterator { src, dst } => Instruction::MakeIterator {
            src: value_of(*src),
            dst: value_of(*dst),
        },
        MirInstKind::IterateNext { iter, item, has_next } => Instruction::IterateNext {
            iter: value_of(*iter),
            item: value_of(*item),
            has_next: value_of(*has_next),
        },
        MirInstKind::Trap { message } => Instruction::Trap {
            message: value_of(*message),
        },
    }
}

/// MIR terminator → legacy Instruction（仅供临时 CFG 构建）。
fn mir_terminator_to_legacy_instruction(term: &MirTerminator) -> Instruction {
    use crate::bytecode::{ConstantId, Primitive};

    let value_of = |v: MirValueId| Value::Variable(Variable::new(v.as_usize()));

    match term {
        MirTerminator::Jump { target, args } => Instruction::Jump {
            dst: Value::Block(BlockId::new(target.as_usize())),
            args: args.iter().map(|v| value_of(*v)).collect(),
        },
        MirTerminator::BrIf {
            cond,
            true_block,
            false_block,
            true_args,
            false_args,
        } => Instruction::BrIf {
            condition: value_of(*cond),
            true_blk: Value::Block(BlockId::new(true_block.as_usize())),
            false_blk: Value::Block(BlockId::new(false_block.as_usize())),
            true_args: true_args.iter().map(|v| value_of(*v)).collect(),
            false_args: false_args.iter().map(|v| value_of(*v)).collect(),
        },
        MirTerminator::Return { value } => Instruction::Return {
            value: value.as_ref().map(|v| value_of(*v)),
        },
        MirTerminator::Trap { message } => Instruction::Trap {
            message: value_of(*message),
        },
        MirTerminator::Unreachable => Instruction::Trap {
            message: Value::Primitive(Primitive::Null),
        },
    }
}

/// `MirUnaryOp` → legacy `Opcode`.
fn mir_unary_op_to_legacy(op: super::inst::MirUnaryOp) -> Opcode {
    match op {
        super::inst::MirUnaryOp::Not => Opcode::Not,
        super::inst::MirUnaryOp::Neg => Opcode::Neg,
        super::inst::MirUnaryOp::Len => Opcode::Len,
    }
}

/// `MirBinaryOp` → legacy `Opcode`.
fn mir_binary_op_to_legacy(op: super::inst::MirBinaryOp) -> Opcode {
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

/// `MirRangeOp` → legacy `Opcode`.
fn mir_range_op_to_legacy(op: super::inst::MirRangeOp) -> Opcode {
    match op {
        super::inst::MirRangeOp::Range => Opcode::Range,
        super::inst::MirRangeOp::RangeInclusive => Opcode::RangeInclusive,
        super::inst::MirRangeOp::RangeFrom => Opcode::RangeFrom,
        super::inst::MirRangeOp::RangeTo => Opcode::RangeTo,
        super::inst::MirRangeOp::RangeToInclusive => Opcode::RangeToInclusive,
        super::inst::MirRangeOp::RangeFull => Opcode::RangeFull,
    }
}
