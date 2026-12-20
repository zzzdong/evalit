//! 死代码消除 pass（DCE）。
//!
//! 规则（见 `docs/MIR-REFACTOR-DESIGN.md` 第 6.2 节）：
//! - 删除无副作用且结果未被使用的值指令；
//! - 判定依据 `Effects`：`is_pure && !may_throw && !may_gc && !may_suspend` 且 dst 无用户；
//! - 保留 terminator、分支条件依赖、trap/guard、函数入口/block params 所需值；
//! - DCE 是固定点 pass：单次运行只做一轮删除，由 PassManager 的
//!   `run_to_fixed_point` 负责反复迭代直到不再变化；
//! - 保持值 id 的确定性（不重编号，可保留空洞）。

use std::collections::BTreeSet;

use super::MirPass;
use super::PassResult;
use crate::compiler::mir::ids::*;
use crate::compiler::mir::inst::{
    mir_inst_dst, mir_inst_uses, mir_terminator_uses, MirInst, MirInstKind, MirTerminator,
};
use crate::compiler::mir::module::*;

pub struct Dce;

impl Dce {
    pub fn new() -> Self {
        Self
    }
}

impl Default for Dce {
    fn default() -> Self {
        Self::new()
    }
}

impl MirPass for Dce {
    fn name(&self) -> &'static str {
        "dce"
    }

    fn run_fn(
        &mut self,
        _func_index: usize,
        func: &mut MirFunction,
        _constants: &mut Vec<MirConstant>,
    ) -> PassResult {
        // 第一步：收集所有被使用的值（作为“活跃”集合）。
        let mut used: BTreeSet<MirValueId> = BTreeSet::new();

        // 函数参数与块参数：由调用方/前驱块提供，视为已使用，不可删除。
        for p in &func.params {
            used.insert(*p);
        }
        for block in &func.blocks {
            for p in &block.params {
                used.insert(*p);
            }
        }

        // 所有非终止指令的操作数。
        for block in &func.blocks {
            for inst in &block.insts {
                for u in mir_inst_uses(inst) {
                    used.insert(u);
                }
            }
        }

        // 终结符使用的值。
        for block in &func.blocks {
            mir_terminator_uses(&block.terminator, &mut used);
        }

        // 第二步：删除符合条件的无用指令。
        let mut changed = PassResult::Unchanged;
        for block in func.blocks.iter_mut() {
            let mut kept = Vec::with_capacity(block.insts.len());
            for inst in block.insts.drain(..) {
                let dst = mir_inst_dst(&inst);
                let deletable = match &dst {
                    Some(d) => {
                        !used.contains(d)
                            && inst.effects.is_pure
                            && !inst.effects.may_throw
                            && !inst.effects.may_gc
                            && !inst.effects.may_suspend
                    }
                    None => false,
                };
                if deletable {
                    changed = PassResult::Changed;
                } else {
                    kept.push(inst);
                }
            }
            block.insts = kept;
        }

        changed
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use super::super::super::ids::*;
    use super::super::super::inst::*;
    use super::super::super::module::*;

    fn value(id: u32) -> MirValueId {
        MirValueId::new(id)
    }

    fn block(id: u32) -> MirBlockId {
        MirBlockId::new(id)
    }

    fn func(id: u32) -> MirFunctionId {
        MirFunctionId::new(id)
    }

    fn make_function_with_blocks(blocks: Vec<MirBlock>) -> MirFunction {
        MirFunction {
            id: func(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: 0,
            },
            params: vec![],
            blocks,
            entry: block(0),
            flags: MirFunctionFlags::default(),
        }
    }

    #[test]
    fn dce_removes_unused_pure_instruction() {
        let block = MirBlock {
            id: block(0),
            params: vec![],
            insts: vec![
                // value(1) = load_const 42，被后续指令使用，保留
                MirInst {
                    kind: MirInstKind::LoadConst {
                        dst: value(1),
                        constant: MirConstantId::new(0),
                    },
                    effects: Effects::PURE,
                    span: None,
                },
                // value(2) = load_const 7，未被任何人使用，且 pure，应被删除
                MirInst {
                    kind: MirInstKind::LoadConst {
                        dst: value(2),
                        constant: MirConstantId::new(1),
                    },
                    effects: Effects::PURE,
                    span: None,
                },
                // value(0) = add value(1), value(1)，使用 value(1)，保留
                MirInst {
                    kind: MirInstKind::Binary {
                        op: MirBinaryOp::Add,
                        dst: value(0),
                        lhs: value(1),
                        rhs: value(1),
                    },
                    effects: Effects::PURE,
                    span: None,
                },
            ],
            terminator: MirTerminator::Return { value: Some(value(0)) },
        };

        let mut module = MirModule::new();
        module.constants.push(MirConstant::Int(42));
        module.constants.push(MirConstant::Int(7));
        module.functions.push(make_function_with_blocks(vec![block]));

        let mut dce = Dce::new();
        let result = dce.run_fn(0, &mut module.functions[0], &mut module.constants);
        assert!(result.changed());

        // 应该只剩下 2 条指令（LoadConst value(1) 和 Binary value(0)）
        assert_eq!(module.functions[0].blocks[0].insts.len(), 2);
        match &module.functions[0].blocks[0].insts[0].kind {
            MirInstKind::LoadConst { dst, .. } => assert_eq!(*dst, value(1)),
            other => panic!("expected LoadConst, got {other:?}"),
        }
    }

    #[test]
    fn dce_keeps_side_effecting_instruction() {
        // make_array 是 GC 操作，即使结果未使用也不应删除
        let block = MirBlock {
            id: block(0),
            params: vec![],
            insts: vec![MirInst {
                kind: MirInstKind::MakeArray { dst: value(0) },
                effects: Effects::GC,
                span: None,
            }],
            terminator: MirTerminator::Return { value: Some(value(0)) },
        };

        let mut module = MirModule::new();
        module.functions.push(make_function_with_blocks(vec![block]));

        let mut dce = Dce::new();
        let result = dce.run_fn(0, &mut module.functions[0], &mut module.constants);
        assert!(!result.changed());
        assert_eq!(module.functions[0].blocks[0].insts.len(), 1);
    }

    #[test]
    fn dce_keeps_instruction_used_by_terminator() {
        // value(0) 被 Return 使用，不应删除
        let block = MirBlock {
            id: block(0),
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

        let mut module = MirModule::new();
        module.constants.push(MirConstant::Int(42));
        module.functions.push(make_function_with_blocks(vec![block]));

        let mut dce = Dce::new();
        let result = dce.run_fn(0, &mut module.functions[0], &mut module.constants);
        assert!(!result.changed());
        assert_eq!(module.functions[0].blocks[0].insts.len(), 1);
    }
}
