//! MIR 前端 builder：AST lowering 直接构造 MIR（SSA 构造前的块/值形态）。
//!
//! 这不是第二套 IR：块、指令、终结符、操作数全部是 MIR 数据结构。
//! AST lowering 期间的变量用 `MirValueId` 表示（允许重复赋值）；随后
//! `mir::ssa` 在 MIR 上完成版本化与 block params 插入。

use std::collections::BTreeSet;

use super::ids::{MirBlockId, MirConstantId, MirFunctionId, MirValueId};
use super::inst::{
    Effects, MirBinaryOp, MirInst, MirInstKind, MirMethodTarget, MirOperand, MirRangeOp,
    MirTerminator, MirUnaryOp, SourceSpan,
};
use super::module::{MirBlock, MirConstant, MirFunction, MirModule};

/// 前端 builder 的构造状态（绑定到某个 MirBuilder 实例）。
#[derive(Debug, Default)]
pub struct BuilderState {
    current: Option<MirBlockId>,
    sealed: BTreeSet<MirBlockId>,
    next_value: u32,
    /// 当前 AST 节点的源码区间；`emit_inst` 把它贴到新 MIR 指令上。
    span: Option<SourceSpan>,
}

/// AST lowering 依赖的 MIR builder 接口。
pub trait InstBuilder {
    fn module(&self) -> &MirModule;
    fn module_mut(&mut self) -> &mut MirModule;
    #[allow(dead_code)]
    fn function(&self) -> &MirFunction;
    fn function_mut(&mut self) -> &mut MirFunction;
    fn state(&self) -> &BuilderState;
    fn state_mut(&mut self) -> &mut BuilderState;

    /// 设置/读取当前源码区间（lowering 在进入节点时设置、子节点返回后恢复父区间）。
    fn set_span(&mut self, span: Option<SourceSpan>) {
        self.state_mut().span = span;
    }

    fn current_span(&self) -> Option<SourceSpan> {
        self.state().span
    }

    fn alloc(&mut self) -> MirOperand {
        let id = MirValueId::new(self.state().next_value);
        self.state_mut().next_value += 1;
        MirOperand::Value(id)
    }

    fn create_block(&mut self, _label: &str) -> MirBlockId {
        let func = self.function_mut();
        let id = MirBlockId::new(func.blocks.len() as u32);
        func.blocks.push(MirBlock {
            id,
            params: Vec::new(),
            insts: Vec::new(),
            terminator: MirTerminator::Unreachable,
        });
        id
    }

    fn switch_to_block(&mut self, block: MirBlockId) {
        self.state_mut().current = Some(block);
    }

    fn current_block(&self) -> MirBlockId {
        self.state().current.expect("no current block")
    }

    fn set_entry(&mut self, entry: MirBlockId) {
        self.function_mut().entry = entry;
    }

    fn seal_block(&mut self, block: MirBlockId) {
        self.state_mut().sealed.insert(block);
    }

    fn emit_inst(&mut self, kind: MirInstKind, effects: Effects) {
        let Some(current) = self.state().current else {
            return;
        };
        if self.state().sealed.contains(&current) {
            return;
        }
        let span = self.state().span;
        self.function_mut().blocks[current.as_usize()]
            .insts
            .push(MirInst {
                kind,
                effects,
                span,
            });
    }

    fn emit_terminator(&mut self, terminator: MirTerminator) {
        let Some(current) = self.state().current else {
            return;
        };
        if self.state().sealed.contains(&current) {
            return;
        }
        self.function_mut().blocks[current.as_usize()].terminator = terminator;
        // 终结符之后写入同一块的指令均为死代码，自动封块丢弃。
        self.state_mut().sealed.insert(current);
    }

    fn constant_operand(&mut self, constant: MirConstant) -> MirOperand {
        let id = self.module_mut().intern_constant(constant);
        MirOperand::Constant(id)
    }

    fn name_constant(&mut self, name: &str) -> MirConstantId {
        self.module_mut()
            .intern_constant(MirConstant::String(name.to_string()))
    }

    fn load_constant_string(&mut self, value: &str) -> MirOperand {
        let constant = self.name_constant(value);
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::LoadConst {
                dst: operand_value(&dst),
                constant,
            },
            Effects::PURE,
        );
        dst
    }

    fn load_arg(&mut self, index: usize) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::LoadArg {
                dst: operand_value(&dst),
                index,
            },
            Effects::PURE,
        );
        dst
    }

    fn load_capture(&mut self, index: usize) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::LoadCapture {
                dst: operand_value(&dst),
                index,
            },
            Effects::PURE,
        );
        dst
    }

    fn load_current_closure(&mut self) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::LoadCurrentClosure {
                dst: operand_value(&dst),
            },
            Effects::THROW,
        );
        dst
    }

    fn load_external_variable(&mut self, name: String) -> MirOperand {
        let dst = self.alloc();
        let slot = self.module_mut().intern_env_slot(&name);
        self.emit_inst(
            MirInstKind::LoadEnv {
                dst: operand_value(&dst),
                slot,
            },
            Effects::THROW,
        );
        dst
    }

    fn store_external_variable(&mut self, name: String, value: MirOperand) {
        let slot = self.module_mut().intern_env_slot(&name);
        self.emit_inst(MirInstKind::StoreEnv { slot, value }, Effects::SIDE_EFFECT);
    }

    fn make_closure(&mut self, func: MirFunctionId, captures: Vec<MirOperand>) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::MakeClosure {
                dst: operand_value(&dst),
                func,
                captures,
            },
            Effects::GC,
        );
        dst
    }

    fn assign(&mut self, dst: MirOperand, src: MirOperand) {
        self.emit_inst(
            MirInstKind::Move {
                dst: operand_value(&dst),
                src,
            },
            Effects::PURE,
        );
    }

    fn unaryop(&mut self, op: MirUnaryOp, src: MirOperand) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::Unary {
                op,
                dst: operand_value(&dst),
                src,
            },
            Effects::THROW,
        );
        dst
    }

    fn binop(&mut self, op: MirBinaryOp, lhs: MirOperand, rhs: MirOperand) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::Binary {
                op,
                dst: operand_value(&dst),
                lhs,
                rhs,
            },
            Effects::THROW,
        );
        dst
    }

    fn await_promise(&mut self, promise: MirOperand) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::Await {
                promise,
                dst: operand_value(&dst),
            },
            Effects::SUSPEND,
        );
        dst
    }

    fn call_function(&mut self, func: MirFunctionId, args: Vec<MirOperand>) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::CallDirect {
                dst: operand_value(&dst),
                func,
                args,
            },
            Effects::MAY_THROW_AND_GC,
        );
        dst
    }

    fn make_call(&mut self, callable: MirOperand, args: Vec<MirOperand>) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::CallIndirect {
                dst: operand_value(&dst),
                callable,
                args,
            },
            Effects::MAY_THROW_AND_GC,
        );
        dst
    }

    fn make_call_native(&mut self, func: MirOperand, args: Vec<MirOperand>) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::CallNative {
                dst: operand_value(&dst),
                func,
                args,
            },
            Effects::MAY_THROW_AND_GC,
        );
        dst
    }

    fn call_method(
        &mut self,
        object: MirOperand,
        target: MirMethodTarget,
        args: Vec<MirOperand>,
    ) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::CallMethod {
                dst: operand_value(&dst),
                object,
                target,
                args,
            },
            Effects::MAY_THROW_AND_GC,
        );
        dst
    }

    fn get_property(&mut self, object: MirOperand, property: &str) -> MirOperand {
        let dst = self.alloc();
        let property = self.name_constant(property);
        self.emit_inst(
            MirInstKind::PropertyGet {
                dst: operand_value(&dst),
                object,
                property,
            },
            Effects::MAY_THROW_AND_GC,
        );
        dst
    }

    fn set_property(&mut self, object: MirOperand, property: &str, value: MirOperand) {
        let property = self.name_constant(property);
        self.emit_inst(
            MirInstKind::PropertySet {
                object,
                property,
                value,
            },
            Effects::MAY_THROW_AND_GC,
        );
    }

    fn make_iterator(&mut self, src: MirOperand) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::MakeIterator {
                dst: operand_value(&dst),
                src,
            },
            Effects::MAY_THROW_AND_GC,
        );
        dst
    }

    fn iterate_next(&mut self, iter: MirOperand) -> (MirOperand, MirOperand) {
        let item = self.alloc();
        let has_next = self.alloc();
        self.emit_inst(
            MirInstKind::IterateNext {
                item: operand_value(&item),
                has_next: operand_value(&has_next),
                iter,
            },
            Effects::MAY_THROW_AND_GC,
        );
        (item, has_next)
    }

    fn make_range(
        &mut self,
        op: MirRangeOp,
        begin: Option<MirOperand>,
        end: Option<MirOperand>,
    ) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::MakeRange {
                dst: operand_value(&dst),
                op,
                begin,
                end,
            },
            Effects::MAY_THROW_AND_GC,
        );
        dst
    }

    fn make_array(&mut self) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::MakeArray {
                dst: operand_value(&dst),
            },
            Effects::GC,
        );
        dst
    }

    fn array_push(&mut self, array: MirOperand, value: MirOperand) -> MirOperand {
        self.emit_inst(MirInstKind::ArrayPush { array, value }, Effects::THROW);
        array
    }

    fn make_table(&mut self) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::MakeTable {
                dst: operand_value(&dst),
            },
            Effects::GC,
        );
        dst
    }

    fn index_get(&mut self, object: MirOperand, index: MirOperand) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::IndexGet {
                dst: operand_value(&dst),
                object,
                index,
            },
            Effects::MAY_THROW_AND_GC,
        );
        dst
    }

    fn index_set(&mut self, object: MirOperand, index: MirOperand, value: MirOperand) {
        self.emit_inst(
            MirInstKind::IndexSet {
                object,
                index,
                value,
            },
            Effects::MAY_THROW_AND_GC,
        );
    }

    fn make_slice(&mut self, object: MirOperand, range: MirOperand) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::MakeSlice {
                dst: operand_value(&dst),
                object,
                range,
            },
            Effects::MAY_THROW_AND_GC,
        );
        dst
    }

    /// 注册/复用脚本 struct 布局，返回 layout id。
    fn struct_layout(&mut self, name: &str, fields: &[String]) -> u32 {
        self.module_mut().intern_struct_layout(name, fields)
    }

    /// 按固定布局构造 struct：先分配槽位，再按 `(slot, value)` 写入所有字段。
    fn make_struct(&mut self, layout: u32, fields: Vec<(usize, MirOperand)>) -> MirOperand {
        let object = self.alloc();
        self.emit_inst(
            MirInstKind::MakeStruct {
                dst: operand_value(&object),
                layout,
            },
            Effects::GC,
        );
        for (slot, value) in fields {
            self.emit_inst(
                MirInstKind::MakeStructField {
                    object,
                    layout,
                    slot,
                    value,
                },
                Effects::THROW,
            );
        }
        object
    }

    /// 脚本封闭 struct 字段槽读取。
    fn field_get(&mut self, object: MirOperand, layout: u32, slot: usize) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::FieldGet {
                dst: operand_value(&dst),
                object,
                layout,
                slot,
            },
            Effects::THROW,
        );
        dst
    }

    /// 脚本封闭 struct 字段槽写入。
    fn field_set(&mut self, object: MirOperand, layout: u32, slot: usize, value: MirOperand) {
        self.emit_inst(
            MirInstKind::FieldSet {
                object,
                layout,
                slot,
                value,
            },
            Effects::THROW,
        );
    }

    fn make_enum(&mut self, tag: &str, fields: Vec<MirOperand>) -> MirOperand {
        let dst = self.alloc();
        let tag_id = self.name_constant(tag);
        self.emit_inst(
            MirInstKind::MakeEnum {
                dst: operand_value(&dst),
                tag: tag_id,
                fields,
            },
            Effects::GC,
        );
        dst
    }

    fn type_tag(&mut self, object: MirOperand) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::TypeTag {
                dst: operand_value(&dst),
                object,
            },
            Effects::PURE,
        );
        dst
    }

    fn enum_field(&mut self, object: MirOperand, index: usize) -> MirOperand {
        let dst = self.alloc();
        self.emit_inst(
            MirInstKind::EnumField {
                dst: operand_value(&dst),
                object,
                index,
            },
            Effects::THROW,
        );
        dst
    }

    fn jump(&mut self, target: MirBlockId) {
        self.emit_terminator(MirTerminator::Jump {
            target,
            args: Vec::new(),
        });
    }

    fn br_if(&mut self, cond: MirOperand, true_block: MirBlockId, false_block: MirBlockId) {
        self.emit_terminator(MirTerminator::BrIf {
            cond,
            true_block,
            false_block,
            true_args: Vec::new(),
            false_args: Vec::new(),
        });
    }

    fn return_(&mut self, value: Option<MirOperand>) {
        self.emit_terminator(MirTerminator::Return { value });
    }

    fn make_halt(&mut self) {
        self.emit_terminator(MirTerminator::Halt);
    }

    fn trap(&mut self, message: &str) {
        let message = self.name_constant(message);
        self.emit_terminator(MirTerminator::Trap { message });
    }
}

fn operand_value(operand: &MirOperand) -> MirValueId {
    match operand {
        MirOperand::Value(value) => *value,
        other => panic!("expected SSA value operand, got {other:?}"),
    }
}

/// 绑定到 `(&mut MirModule, &mut MirFunction)` 的具体 builder 实现。
pub struct MirBuilder<'long, 'short> {
    module: &'long mut MirModule,
    function: &'short mut MirFunction,
    state: BuilderState,
}

impl<'long, 'short> MirBuilder<'long, 'short> {
    pub fn new(module: &'long mut MirModule, function: &'short mut MirFunction) -> Self {
        Self {
            module,
            function,
            state: BuilderState::default(),
        }
    }
}

impl InstBuilder for MirBuilder<'_, '_> {
    fn module(&self) -> &MirModule {
        self.module
    }

    fn module_mut(&mut self) -> &mut MirModule {
        self.module
    }

    fn function(&self) -> &MirFunction {
        self.function
    }

    fn function_mut(&mut self) -> &mut MirFunction {
        self.function
    }

    fn state(&self) -> &BuilderState {
        &self.state
    }

    fn state_mut(&mut self) -> &mut BuilderState {
        &mut self.state
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn builder_discards_instructions_after_terminator() {
        let mut module = MirModule::new();
        let mut func = MirFunction::new(MirFunctionId::new(0), None, 0);
        {
            let mut builder = MirBuilder::new(&mut module, &mut func);
            let entry = builder.create_block("entry");
            builder.switch_to_block(entry);
            builder.set_entry(entry);
            let value = builder.alloc();
            let one = builder.constant_operand(MirConstant::Int(1));
            builder.assign(value, one);
            builder.jump(entry);
            // 封块后的写入被丢弃
            let dead = builder.alloc();
            let two = builder.constant_operand(MirConstant::Int(2));
            builder.assign(dead, two);
        }
        assert_eq!(func.blocks.len(), 1);
        assert_eq!(func.blocks[0].insts.len(), 1);
        assert!(matches!(
            func.blocks[0].terminator,
            MirTerminator::Jump { .. }
        ));
    }
}
