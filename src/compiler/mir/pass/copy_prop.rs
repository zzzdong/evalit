//! 复制传播 pass（CopyProp）。
//!
//! 规则：
//! - 仅传播**纯、无副作用**的 `Move { dst, src }`；`dst` 不能是函数参数或块参数；
//! - `src` 可以是 SSA 值、常量或函数引用；链式复制解析到最终操作数；
//! - 重写指令与终结符里的所有使用点，然后删除被传播的 `Move`；
//! - 不重编号值 id；使用确定性遍历顺序。
//!
//! SSA 保证 `src` 的定义支配 `Move`，而 `Move` 支配 `dst` 的所有使用，因此用
//! `src` 替换 `dst` 不会破坏支配关系；`dst` 不是块参数也保证不会把边实参复制
//! 误合并进 phi 定义。后续 DCE/ConstFold 可继续清理被暴露的死代码与常量。

use std::collections::{BTreeMap, BTreeSet};

use super::MirPass;
use super::PassResult;
use crate::compiler::mir::ids::MirValueId;
use crate::compiler::mir::inst::{
    MirInstKind, MirOperand, mir_inst_operands_mut, mir_terminator_operands_mut,
};
use crate::compiler::mir::module::{MirConstant, MirFunction};

pub struct CopyProp;

impl CopyProp {
    pub fn new() -> Self {
        Self
    }
}

impl Default for CopyProp {
    fn default() -> Self {
        Self::new()
    }
}

fn resolve_operand(
    operand: &MirOperand,
    map: &BTreeMap<MirValueId, MirOperand>,
) -> Option<MirOperand> {
    let mut current = operand.clone();
    let mut visited = BTreeSet::new();
    loop {
        match &current {
            MirOperand::Value(value) => {
                if !visited.insert(*value) {
                    // 复制环不是合法 SSA 的产物；放弃传播该链。
                    return None;
                }
                match map.get(value) {
                    Some(next) => current = next.clone(),
                    None => return Some(current),
                }
            }
            _ => return Some(current),
        }
    }
}

fn rewrite_operand(operand: &mut MirOperand, map: &BTreeMap<MirValueId, MirOperand>) {
    if let MirOperand::Value(value) = operand
        && let Some(replacement) = map.get(value)
    {
        *operand = replacement.clone();
    }
}

impl MirPass for CopyProp {
    fn name(&self) -> &'static str {
        "copy_prop"
    }

    fn run_fn(
        &mut self,
        _func_index: usize,
        func: &mut MirFunction,
        _constants: &mut Vec<MirConstant>,
    ) -> PassResult {
        let mut non_copyable: BTreeSet<MirValueId> = func.params.iter().copied().collect();
        for block in &func.blocks {
            non_copyable.extend(block.params.iter().copied());
        }

        // 第一遍：收集所有可传播的复制。块文本顺序不等于支配/求值顺序
        // （例如循环回边目标块可能排在前面），因此必须先收集原始 `dst -> src`
        // 映射，再统一做链式解析，不能边收集边写入已解析结果。
        let mut raw: BTreeMap<MirValueId, MirOperand> = BTreeMap::new();
        for block in &func.blocks {
            for inst in &block.insts {
                let MirInstKind::Move { dst, src } = &inst.kind else {
                    continue;
                };
                if non_copyable.contains(dst)
                    || !inst.effects.is_pure
                    || inst.effects.may_throw
                    || inst.effects.may_gc
                    || inst.effects.may_suspend
                {
                    continue;
                }
                raw.insert(*dst, src.clone());
            }
        }
        if raw.is_empty() {
            return PassResult::Unchanged;
        }

        let mut replacements: BTreeMap<MirValueId, MirOperand> = BTreeMap::new();
        let mut self_moves: BTreeSet<MirValueId> = BTreeSet::new();
        for (&dst, src) in &raw {
            let Some(resolved) = resolve_operand(src, &raw) else {
                // 环：保留这条 Move。
                continue;
            };
            if matches!(&resolved, MirOperand::Value(value) if *value == dst) {
                self_moves.insert(dst);
            } else {
                replacements.insert(dst, resolved);
            }
        }

        if replacements.is_empty() && self_moves.is_empty() {
            return PassResult::Unchanged;
        }

        // 第二遍：重写所有使用点（含终结符边实参），并删除已传播的 Move。
        for block in func.blocks.iter_mut() {
            for inst in block.insts.iter_mut() {
                mir_inst_operands_mut(inst, |operand| rewrite_operand(operand, &replacements));
            }
            mir_terminator_operands_mut(&mut block.terminator, |operand| {
                rewrite_operand(operand, &replacements)
            });

            let mut kept = Vec::with_capacity(block.insts.len());
            for inst in block.insts.drain(..) {
                if let MirInstKind::Move { dst, .. } = &inst.kind
                    && (replacements.contains_key(dst) || self_moves.contains(dst))
                {
                    continue;
                }
                kept.push(inst);
            }
            block.insts = kept;
        }

        PassResult::Changed
    }
}

#[cfg(test)]
mod tests {
    use super::super::super::inst::*;
    use super::*;
    use crate::compiler::mir::ids::*;
    use crate::compiler::mir::module::*;

    fn value(id: u32) -> MirValueId {
        MirValueId::new(id)
    }

    fn block(id: u32) -> MirBlockId {
        MirBlockId::new(id)
    }

    fn func(id: u32) -> MirFunctionId {
        MirFunctionId::new(id)
    }

    fn make_function(blocks: Vec<MirBlock>, params: Vec<MirValueId>) -> MirFunction {
        MirFunction {
            id: func(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: params.len(),
            },
            params,
            blocks,
            entry: block(0),
            flags: MirFunctionFlags::default(),
        }
    }

    fn load_const(dst: MirValueId, constant: u32) -> MirInst {
        MirInst {
            kind: MirInstKind::LoadConst {
                dst,
                constant: MirConstantId::new(constant),
            },
            effects: Effects::PURE,
            span: None,
        }
    }

    fn move_inst(dst: MirValueId, src: MirOperand) -> MirInst {
        MirInst {
            kind: MirInstKind::Move { dst, src },
            effects: Effects::PURE,
            span: None,
        }
    }

    fn ret_value(v: MirValueId) -> MirTerminator {
        MirTerminator::Return {
            value: Some(MirOperand::Value(v)),
        }
    }

    #[test]
    fn propagates_chained_value_copies_and_removes_moves() {
        let block = MirBlock {
            id: block(0),
            params: vec![],
            insts: vec![
                load_const(value(0), 0),
                move_inst(value(1), MirOperand::Value(value(0))),
                move_inst(value(2), MirOperand::Value(value(1))),
                MirInst {
                    kind: MirInstKind::Binary {
                        op: MirBinaryOp::Add,
                        dst: value(3),
                        lhs: MirOperand::Value(value(2)),
                        rhs: MirOperand::Value(value(2)),
                    },
                    effects: Effects::PURE,
                    span: None,
                },
            ],
            terminator: ret_value(value(3)),
        };
        let mut module = MirModule::new();
        module.constants.push(MirConstant::Int(1));
        module.functions.push(make_function(vec![block], vec![]));

        let mut pass = CopyProp::new();
        assert!(
            pass.run_fn(0, &mut module.functions[0], &mut module.constants)
                .changed()
        );
        let insts = &module.functions[0].blocks[0].insts;
        assert_eq!(insts.len(), 2);
        match &insts[1].kind {
            MirInstKind::Binary { lhs, rhs, .. } => {
                assert_eq!(lhs, &MirOperand::Value(value(0)));
                assert_eq!(rhs, &MirOperand::Value(value(0)));
            }
            other => panic!("expected Binary, got {other:?}"),
        }
    }

    #[test]
    fn propagates_inline_constant_operand() {
        let block = MirBlock {
            id: block(0),
            params: vec![],
            insts: vec![
                move_inst(value(0), MirOperand::Constant(MirConstantId::new(0))),
                MirInst {
                    kind: MirInstKind::Binary {
                        op: MirBinaryOp::Add,
                        dst: value(1),
                        lhs: MirOperand::Value(value(0)),
                        rhs: MirOperand::Constant(MirConstantId::new(0)),
                    },
                    effects: Effects::PURE,
                    span: None,
                },
            ],
            terminator: ret_value(value(1)),
        };
        let mut module = MirModule::new();
        module.constants.push(MirConstant::Int(7));
        module.functions.push(make_function(vec![block], vec![]));

        let mut pass = CopyProp::new();
        assert!(
            pass.run_fn(0, &mut module.functions[0], &mut module.constants)
                .changed()
        );
        let insts = &module.functions[0].blocks[0].insts;
        assert_eq!(insts.len(), 1);
        match &insts[0].kind {
            MirInstKind::Binary { lhs, rhs, .. } => {
                assert_eq!(lhs, &MirOperand::Constant(MirConstantId::new(0)));
                assert_eq!(rhs, &MirOperand::Constant(MirConstantId::new(0)));
            }
            other => panic!("expected Binary, got {other:?}"),
        }
    }

    #[test]
    fn rewrites_terminator_block_arguments() {
        let entry = MirBlock {
            id: block(0),
            params: vec![],
            insts: vec![
                load_const(value(0), 0),
                move_inst(value(1), MirOperand::Value(value(0))),
            ],
            terminator: MirTerminator::Jump {
                target: block(1),
                args: vec![MirOperand::Value(value(1))],
            },
        };
        let target = MirBlock {
            id: block(1),
            params: vec![value(2)],
            insts: vec![],
            terminator: ret_value(value(2)),
        };
        let mut module = MirModule::new();
        module.constants.push(MirConstant::Int(3));
        module
            .functions
            .push(make_function(vec![entry, target], vec![]));

        let mut pass = CopyProp::new();
        assert!(
            pass.run_fn(0, &mut module.functions[0], &mut module.constants)
                .changed()
        );
        assert_eq!(module.functions[0].blocks[0].insts.len(), 1);
        match &module.functions[0].blocks[0].terminator {
            MirTerminator::Jump { args, .. } => {
                assert_eq!(args, &vec![MirOperand::Value(value(0))]);
            }
            other => panic!("expected Jump, got {other:?}"),
        }
    }

    #[test]
    fn resolves_chains_across_out_of_order_blocks() {
        // 文本顺序 block1 在 block2 之前，但 block2 支配 block1（block0 -> block2 -> block1）；
        // block1 里的 `33 = move 32` 依赖 block2 里定义的 `32 = move 31`。
        let entry = MirBlock {
            id: block(0),
            params: vec![],
            insts: vec![load_const(value(31), 0)],
            terminator: MirTerminator::Jump {
                target: block(2),
                args: vec![],
            },
        };
        let first = MirBlock {
            id: block(1),
            params: vec![],
            insts: vec![move_inst(value(33), MirOperand::Value(value(32)))],
            terminator: ret_value(value(33)),
        };
        let second = MirBlock {
            id: block(2),
            params: vec![],
            insts: vec![move_inst(value(32), MirOperand::Value(value(31)))],
            terminator: MirTerminator::Jump {
                target: block(1),
                args: vec![],
            },
        };
        let mut module = MirModule::new();
        module.constants.push(MirConstant::Int(9));
        module
            .functions
            .push(make_function(vec![entry, first, second], vec![]));

        let mut pass = CopyProp::new();
        assert!(
            pass.run_fn(0, &mut module.functions[0], &mut module.constants)
                .changed()
        );
        let blocks = &module.functions[0].blocks;
        assert!(blocks[1].insts.is_empty());
        assert!(blocks[2].insts.is_empty());
        match &blocks[1].terminator {
            MirTerminator::Return { value: ret } => {
                assert_eq!(ret, &Some(MirOperand::Value(value(31))));
            }
            other => panic!("expected Return, got {other:?}"),
        }
    }

    #[test]
    fn skips_non_pure_move() {
        let mut inst = move_inst(value(1), MirOperand::Value(value(0)));
        inst.effects = Effects {
            may_throw: true,
            ..Effects::PURE
        };
        let block = MirBlock {
            id: block(0),
            params: vec![],
            insts: vec![load_const(value(0), 0), inst],
            terminator: ret_value(value(1)),
        };
        let mut module = MirModule::new();
        module.constants.push(MirConstant::Int(1));
        module.functions.push(make_function(vec![block], vec![]));

        let mut pass = CopyProp::new();
        assert!(
            !pass
                .run_fn(0, &mut module.functions[0], &mut module.constants)
                .changed()
        );
        assert_eq!(module.functions[0].blocks[0].insts.len(), 2);
    }
}
