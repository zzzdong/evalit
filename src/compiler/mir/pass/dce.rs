//! 死代码消除 pass（DCE）。
//!
//! 规则（见 `docs/MIR-REFACTOR-DESIGN.md` 第 6.2 节）：
//! - 删除无副作用且结果未被使用的值指令；
//! - 判定依据 `Effects`：`is_pure && !may_throw && !may_gc && !may_suspend` 且所有 defs 无用户；
//! - 保留 terminator、分支条件依赖、trap/guard、函数入口/block params 所需值；
//! - 在单次 `run_fn` 内迭代到固定点（有界），保持确定性；
//! - 保持值 id 不变（不重编号）。

use std::collections::BTreeSet;

use super::MirPass;
use super::PassResult;
use crate::compiler::mir::ids::*;
use crate::compiler::mir::inst::{MirInst, mir_inst_defs, mir_inst_uses, mir_terminator_uses};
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
        let mut changed = PassResult::Unchanged;
        // 有界固定点；每轮重新收集使用集合，避免删除链式无用定义遗漏。
        let max_rounds = func.blocks.iter().map(|b| b.insts.len()).sum::<usize>() + 1;
        for _ in 0..max_rounds {
            let mut used: BTreeSet<MirValueId> = BTreeSet::new();

            for p in &func.params {
                used.insert(*p);
            }
            for block in &func.blocks {
                for p in &block.params {
                    used.insert(*p);
                }
                for inst in &block.insts {
                    for u in mir_inst_uses(inst) {
                        used.insert(u);
                    }
                }
                mir_terminator_uses(&block.terminator, &mut used);
            }

            let mut round_changed = false;
            for block in func.blocks.iter_mut() {
                let mut kept: Vec<MirInst> = Vec::with_capacity(block.insts.len());
                for inst in block.insts.drain(..) {
                    let defs = mir_inst_defs(&inst);
                    let removable = !defs.is_empty()
                        && defs.iter().all(|d| !used.contains(d))
                        && inst.effects.is_pure
                        && !inst.effects.may_throw
                        && !inst.effects.may_gc
                        && !inst.effects.may_suspend;
                    if removable {
                        round_changed = true;
                        changed = PassResult::Changed;
                    } else {
                        kept.push(inst);
                    }
                }
                block.insts = kept;
            }
            if !round_changed {
                break;
            }
        }
        changed
    }
}

#[cfg(test)]
mod tests {
    use super::super::super::inst::*;
    use super::*;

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

    fn ret_value(v: MirValueId) -> MirTerminator {
        MirTerminator::Return {
            value: Some(MirOperand::Value(v)),
        }
    }

    #[test]
    fn dce_removes_unused_pure_instruction() {
        let block = MirBlock {
            id: block(0),
            params: vec![],
            insts: vec![
                MirInst {
                    kind: MirInstKind::LoadConst {
                        dst: value(1),
                        constant: MirConstantId::new(0),
                    },
                    effects: Effects::PURE,
                    span: None,
                },
                MirInst {
                    kind: MirInstKind::LoadConst {
                        dst: value(2),
                        constant: MirConstantId::new(1),
                    },
                    effects: Effects::PURE,
                    span: None,
                },
                MirInst {
                    kind: MirInstKind::Binary {
                        op: MirBinaryOp::Add,
                        dst: value(0),
                        lhs: MirOperand::Value(value(1)),
                        rhs: MirOperand::Value(value(1)),
                    },
                    effects: Effects::PURE,
                    span: None,
                },
            ],
            terminator: ret_value(value(0)),
        };

        let mut module = MirModule::new();
        module.constants.push(MirConstant::Int(42));
        module.constants.push(MirConstant::Int(7));
        module
            .functions
            .push(make_function_with_blocks(vec![block]));

        let mut dce = Dce::new();
        let result = dce.run_fn(0, &mut module.functions[0], &mut module.constants);
        assert!(result.changed());
        assert_eq!(module.functions[0].blocks[0].insts.len(), 2);
        match &module.functions[0].blocks[0].insts[0].kind {
            MirInstKind::LoadConst { dst, .. } => assert_eq!(*dst, value(1)),
            other => panic!("expected LoadConst, got {other:?}"),
        }
    }

    #[test]
    fn dce_keeps_side_effecting_instruction() {
        let block = MirBlock {
            id: block(0),
            params: vec![],
            insts: vec![MirInst {
                kind: MirInstKind::MakeArray { dst: value(0) },
                effects: Effects::GC,
                span: None,
            }],
            terminator: ret_value(value(0)),
        };

        let mut module = MirModule::new();
        module
            .functions
            .push(make_function_with_blocks(vec![block]));

        let mut dce = Dce::new();
        let result = dce.run_fn(0, &mut module.functions[0], &mut module.constants);
        assert!(!result.changed());
        assert_eq!(module.functions[0].blocks[0].insts.len(), 1);
    }

    #[test]
    fn dce_keeps_instruction_used_by_terminator() {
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
            terminator: ret_value(value(0)),
        };

        let mut module = MirModule::new();
        module.constants.push(MirConstant::Int(42));
        module
            .functions
            .push(make_function_with_blocks(vec![block]));

        let mut dce = Dce::new();
        let result = dce.run_fn(0, &mut module.functions[0], &mut module.constants);
        assert!(!result.changed());
        assert_eq!(module.functions[0].blocks[0].insts.len(), 1);
    }
}
