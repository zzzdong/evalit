//! CFG 简化 pass（CfgSimplify）。
//!
//! 规则（见 `docs/MIR-REFACTOR-DESIGN.md` 第 6.2 节）：
//! - 删除不可达 block；
//! - 合并只有一个前驱且无参数的块（前驱必须是无条件 `Jump` 到该块，且无实参）；
//! - 简化恒真/恒假分支（cond 是已知布尔常量）；
//! - 不破坏 `BrIf` 两条边的 block args 对称性；
//! - 结构化改动后始终重新编号为稠密 id（`id == index`），两阶段映射避免前向边 panic；
//! - 首版不做复杂 jump threading。

use std::collections::{BTreeMap, BTreeSet, VecDeque};

use super::MirPass;
use super::PassResult;
use crate::compiler::mir::ids::*;
use crate::compiler::mir::inst::*;
use crate::compiler::mir::module::*;

pub struct CfgSimplify;

impl CfgSimplify {
    pub fn new() -> Self {
        Self
    }
}

impl Default for CfgSimplify {
    fn default() -> Self {
        Self::new()
    }
}

impl MirPass for CfgSimplify {
    fn name(&self) -> &'static str {
        "cfg_simplify"
    }

    fn run_fn(
        &mut self,
        _func_index: usize,
        func: &mut MirFunction,
        constants: &mut Vec<MirConstant>,
    ) -> PassResult {
        let mut changed = PassResult::Unchanged;
        let max_rounds = func.blocks.len() * 2 + 4;
        for _ in 0..max_rounds {
            let round = self.simplify_round(func, constants);
            if !round.changed() {
                break;
            }
            changed = PassResult::Changed;
        }
        changed
    }
}

impl CfgSimplify {
    /// 做一轮简化：常量分支简化 → 合并单前驱块 → 删除不可达块并重新编号。
    fn simplify_round(&self, func: &mut MirFunction, constants: &[MirConstant]) -> PassResult {
        let mut changed = false;

        // ------------------------------------------------------------------
        // 1. 常量分支简化：BrIf 的 cond 若是已知布尔常量，替换为单向 Jump。
        // ------------------------------------------------------------------
        for block in func.blocks.iter_mut() {
            let mut bool_consts: BTreeMap<MirValueId, bool> = BTreeMap::new();
            for inst in &block.insts {
                if let MirInstKind::LoadConst { dst, constant } = &inst.kind {
                    if let Some(MirConstant::Bool(b)) = constants.get(constant.as_usize()) {
                        bool_consts.insert(*dst, *b);
                    }
                }
            }
            if let MirTerminator::BrIf {
                cond,
                true_block,
                false_block,
                true_args,
                false_args,
            } = &block.terminator
            {
                if let MirOperand::Value(cond_value) = cond {
                    if let Some(&b) = bool_consts.get(cond_value) {
                        block.terminator = if b {
                            MirTerminator::Jump {
                                target: *true_block,
                                args: true_args.clone(),
                            }
                        } else {
                            MirTerminator::Jump {
                                target: *false_block,
                                args: false_args.clone(),
                            }
                        };
                        changed = true;
                    }
                }
            }
        }

        // ------------------------------------------------------------------
        // 2. 计算前驱集合（同一前驱的 BrIf 双目标指向同块时去重）。
        // ------------------------------------------------------------------
        let block_ids: BTreeSet<MirBlockId> = func.blocks.iter().map(|b| b.id).collect();
        let mut predecessors: BTreeMap<MirBlockId, BTreeSet<MirBlockId>> = BTreeMap::new();
        for &id in &block_ids {
            predecessors.insert(id, BTreeSet::new());
        }
        for block in &func.blocks {
            for target in block.terminator.successors() {
                if let Some(preds) = predecessors.get_mut(&target) {
                    preds.insert(block.id);
                }
            }
        }

        // ------------------------------------------------------------------
        // 3. 合并单前驱、无参数块（前驱必须无实参 Jump 到该块）。
        // ------------------------------------------------------------------
        let merge_candidates: Vec<MirBlockId> = func
            .blocks
            .iter()
            .filter(|b| b.id != func.entry && b.params.is_empty())
            .filter_map(|b| {
                let preds = predecessors.get(&b.id)?;
                if preds.len() != 1 {
                    return None;
                }
                let parent_id = *preds.iter().next()?;
                if parent_id == b.id {
                    return None;
                }
                Some(b.id)
            })
            .filter(|child_id| {
                let Some(parent_id) = predecessors.get(child_id).and_then(|p| p.iter().next())
                else {
                    return false;
                };
                // 注意排除 parent == child（自环）；已经被前面合并的块如果
                // 找不到也不再处理。
                if parent_id == child_id {
                    return false;
                }
                func.blocks.iter().any(|block| {
                    block.id == *parent_id
                        && matches!(
                            &block.terminator,
                            MirTerminator::Jump { target, args }
                                if target == child_id && args.is_empty()
                        )
                })
            })
            .collect();

        for child_id in merge_candidates {
            let Some(child_idx) = func.blocks.iter().position(|b| b.id == child_id) else {
                continue;
            };
            // 动态重找 parent：前面的合并可能把 parent 改成更早的块。
            let Some(parent_idx) = func.blocks.iter().position(|b| {
                b.id != child_id
                    && matches!(
                        &b.terminator,
                        MirTerminator::Jump { target, args }
                            if *target == child_id && args.is_empty()
                    )
            }) else {
                continue;
            };
            // 再次确认 child 的当前前驱只有 parent（防止早先合并引入新前驱）。
            let current_preds: BTreeSet<MirBlockId> = func
                .blocks
                .iter()
                .filter(|block| block.terminator.successors().contains(&child_id))
                .map(|block| block.id)
                .collect();
            if current_preds.len() != 1 || !current_preds.contains(&func.blocks[parent_idx].id) {
                continue;
            }
            let parent_id = func.blocks[parent_idx].id;
            if parent_id == child_id {
                continue;
            }

            let child = func.blocks.remove(child_idx);
            let parent_idx = if child_idx < parent_idx {
                parent_idx - 1
            } else {
                parent_idx
            };
            let parent_block = &mut func.blocks[parent_idx];
            parent_block.insts.extend(child.insts);
            parent_block.terminator = child.terminator;
            changed = true;
        }

        // ------------------------------------------------------------------
        // 4. 删除不可达块并重新编号（两阶段：先构建完整映射再改写跳转）。
        // ------------------------------------------------------------------
        let reachable = self.compute_reachable(func);
        let needs_renumber = reachable.len() != func.blocks.len()
            || func
                .blocks
                .iter()
                .enumerate()
                .any(|(index, block)| block.id.as_u32() as usize != index);

        if needs_renumber {
            let mut sorted_blocks: Vec<MirBlock> = func
                .blocks
                .iter()
                .filter(|b| reachable.contains(&b.id))
                .cloned()
                .collect();
            sorted_blocks.sort_by_key(|b| b.id);

            let mut old_to_new: BTreeMap<MirBlockId, MirBlockId> = BTreeMap::new();
            for (new_index, block) in sorted_blocks.iter().enumerate() {
                old_to_new.insert(block.id, MirBlockId::new(new_index as u32));
            }

            let mut new_blocks: Vec<MirBlock> = Vec::with_capacity(sorted_blocks.len());
            for mut block in sorted_blocks {
                block.id = old_to_new[&block.id];
                match &mut block.terminator {
                    MirTerminator::Jump { target, .. } => {
                        if let Some(&new_target) = old_to_new.get(target) {
                            *target = new_target;
                        }
                    }
                    MirTerminator::BrIf {
                        true_block,
                        false_block,
                        ..
                    } => {
                        if let Some(&new_target) = old_to_new.get(true_block) {
                            *true_block = new_target;
                        }
                        if let Some(&new_target) = old_to_new.get(false_block) {
                            *false_block = new_target;
                        }
                    }
                    _ => {}
                }
                new_blocks.push(block);
            }
            if let Some(&new_entry) = old_to_new.get(&func.entry) {
                func.entry = new_entry;
            }
            func.blocks = new_blocks;
            changed = true;
        }

        if changed {
            PassResult::Changed
        } else {
            PassResult::Unchanged
        }
    }

    /// 从 entry 开始 BFS，计算所有可达块 ID。
    fn compute_reachable(&self, func: &MirFunction) -> BTreeSet<MirBlockId> {
        let mut reachable = BTreeSet::new();
        let mut queue: VecDeque<MirBlockId> = VecDeque::new();
        let block_by_id: BTreeMap<MirBlockId, &MirBlock> =
            func.blocks.iter().map(|b| (b.id, b)).collect();

        if block_by_id.contains_key(&func.entry) {
            reachable.insert(func.entry);
            queue.push_back(func.entry);
        }

        while let Some(id) = queue.pop_front() {
            let Some(block) = block_by_id.get(&id) else {
                continue;
            };
            for target in block.terminator.successors() {
                if block_by_id.contains_key(&target) && reachable.insert(target) {
                    queue.push_back(target);
                }
            }
        }
        reachable
    }
}

#[cfg(test)]
mod tests {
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

    fn make_block(id: u32, insts: Vec<MirInst>, terminator: MirTerminator) -> MirBlock {
        MirBlock {
            id: block(id),
            params: vec![],
            insts,
            terminator,
        }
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
    fn cfg_simplify_constant_branch_true() {
        let constants = vec![MirConstant::Bool(true)];
        let block0 = make_block(
            0,
            vec![MirInst {
                kind: MirInstKind::LoadConst {
                    dst: value(1),
                    constant: MirConstantId::new(0),
                },
                effects: Effects::PURE,
                span: None,
            }],
            MirTerminator::BrIf {
                cond: MirOperand::Value(value(1)),
                true_block: block(1),
                false_block: block(2),
                true_args: vec![],
                false_args: vec![],
            },
        );
        let block1 = make_block(1, vec![], MirTerminator::Return { value: None });
        let block2 = make_block(2, vec![], MirTerminator::Return { value: None });

        let mut func = make_function_with_blocks(vec![block0, block1, block2]);
        let mut simplify = CfgSimplify::new();
        let result = simplify.run_fn(0, &mut func, &mut constants.clone());

        assert!(result.changed());
        assert_eq!(func.blocks.len(), 1);
        assert_eq!(func.blocks[0].id, block(0));
        assert!(matches!(
            func.blocks[0].terminator,
            MirTerminator::Return { .. }
        ));
    }

    #[test]
    fn cfg_simplify_constant_branch_false() {
        let constants = vec![MirConstant::Bool(false)];
        let block0 = make_block(
            0,
            vec![MirInst {
                kind: MirInstKind::LoadConst {
                    dst: value(1),
                    constant: MirConstantId::new(0),
                },
                effects: Effects::PURE,
                span: None,
            }],
            MirTerminator::BrIf {
                cond: MirOperand::Value(value(1)),
                true_block: block(1),
                false_block: block(2),
                true_args: vec![],
                false_args: vec![],
            },
        );
        let block1 = make_block(1, vec![], MirTerminator::Return { value: None });
        let block2 = make_block(2, vec![], MirTerminator::Return { value: None });

        let mut func = make_function_with_blocks(vec![block0, block1, block2]);
        let mut simplify = CfgSimplify::new();
        let result = simplify.run_fn(0, &mut func, &mut constants.clone());
        assert!(result.changed());
        assert_eq!(func.blocks.len(), 1);
        assert_eq!(func.blocks[0].id, block(0));
    }

    #[test]
    fn cfg_simplify_merge_single_pred_block() {
        let block0 = make_block(
            0,
            vec![],
            MirTerminator::Jump {
                target: block(1),
                args: vec![],
            },
        );
        let block1 = make_block(1, vec![], MirTerminator::Return { value: None });

        let mut func = make_function_with_blocks(vec![block0, block1]);
        let mut simplify = CfgSimplify::new();
        let result = simplify.run_fn(0, &mut func, &mut vec![]);
        assert!(result.changed());
        assert_eq!(func.blocks.len(), 1);
        assert_eq!(func.blocks[0].id, block(0));
        assert!(matches!(
            func.blocks[0].terminator,
            MirTerminator::Return { .. }
        ));
    }

    #[test]
    fn cfg_simplify_merge_keeps_dense_block_ids() {
        // 0 -> 1; 1 br_if 2/3；合并 1 到 0 后剩 [0,2,3]，必须重新编号为 [0,1,2]。
        let block0 = make_block(
            0,
            vec![],
            MirTerminator::Jump {
                target: block(1),
                args: vec![],
            },
        );
        let block1 = make_block(
            1,
            vec![],
            MirTerminator::BrIf {
                cond: MirOperand::Value(value(9)),
                true_block: block(2),
                false_block: block(3),
                true_args: vec![],
                false_args: vec![],
            },
        );
        let block2 = make_block(2, vec![], MirTerminator::Return { value: None });
        let block3 = make_block(3, vec![], MirTerminator::Return { value: None });

        let mut func = make_function_with_blocks(vec![block0, block1, block2, block3]);
        let mut simplify = CfgSimplify::new();
        let result = simplify.run_fn(0, &mut func, &mut vec![]);
        assert!(result.changed());
        assert_eq!(func.blocks.len(), 3);
        for (index, b) in func.blocks.iter().enumerate() {
            assert_eq!(b.id.as_usize(), index, "block ids must be dense");
        }
    }

    #[test]
    fn cfg_simplify_renumber_forward_jump_does_not_panic() {
        // 0 br_if 2/3，块 1 不可达被删；2/3 不满足合并条件（parent 终结符是 BrIf），
        // 重编号时要改写指向前向高 id 的分支目标，不能因 old_to_new 未完成 panic。
        let block0 = make_block(
            0,
            vec![],
            MirTerminator::BrIf {
                cond: MirOperand::Value(value(9)),
                true_block: block(2),
                false_block: block(3),
                true_args: vec![],
                false_args: vec![],
            },
        );
        let block1 = make_block(1, vec![], MirTerminator::Return { value: None });
        let block2 = make_block(2, vec![], MirTerminator::Return { value: None });
        let block3 = make_block(3, vec![], MirTerminator::Return { value: None });

        let mut func = make_function_with_blocks(vec![block0, block1, block2, block3]);
        let mut simplify = CfgSimplify::new();
        let result = simplify.run_fn(0, &mut func, &mut vec![]);
        assert!(result.changed());
        assert_eq!(func.blocks.len(), 3);
        for (index, b) in func.blocks.iter().enumerate() {
            assert_eq!(b.id.as_usize(), index);
        }
        match &func.blocks[0].terminator {
            MirTerminator::BrIf {
                true_block,
                false_block,
                ..
            } => {
                assert_eq!(*true_block, block(1));
                assert_eq!(*false_block, block(2));
            }
            other => panic!("expected BrIf, got {other:?}"),
        }
    }

    #[test]
    fn cfg_simplify_remove_unreachable_block() {
        let block0 = make_block(0, vec![], MirTerminator::Return { value: None });
        let block1 = make_block(1, vec![], MirTerminator::Return { value: None });

        let mut func = make_function_with_blocks(vec![block0, block1]);
        let mut simplify = CfgSimplify::new();
        let result = simplify.run_fn(0, &mut func, &mut vec![]);
        assert!(result.changed());
        assert_eq!(func.blocks.len(), 1);
        assert_eq!(func.blocks[0].id, block(0));
        assert_eq!(func.entry, block(0));
    }

    #[test]
    fn cfg_simplify_no_change_on_simple_function() {
        let block0 = make_block(
            0,
            vec![],
            MirTerminator::BrIf {
                cond: MirOperand::Value(value(1)),
                true_block: block(1),
                false_block: block(2),
                true_args: vec![],
                false_args: vec![],
            },
        );
        let block1 = make_block(1, vec![], MirTerminator::Return { value: None });
        let block2 = make_block(2, vec![], MirTerminator::Return { value: None });

        let mut func = make_function_with_blocks(vec![block0, block1, block2]);
        let mut simplify = CfgSimplify::new();
        let result = simplify.run_fn(0, &mut func, &mut vec![]);
        assert!(!result.changed());
    }

    #[test]
    fn cfg_simplify_does_not_merge_entry_block() {
        let block0 = make_block(0, vec![], MirTerminator::Return { value: None });
        let block1 = make_block(
            1,
            vec![],
            MirTerminator::Jump {
                target: block(0),
                args: vec![],
            },
        );
        let mut func = make_function_with_blocks(vec![block0, block1]);
        func.entry = block(0);
        let mut simplify = CfgSimplify::new();
        let result = simplify.run_fn(0, &mut func, &mut vec![]);
        assert!(result.changed());
        assert_eq!(func.blocks.len(), 1);
        assert_eq!(func.blocks[0].id, block(0));
        assert_eq!(func.entry, block(0));
    }

    #[test]
    fn cfg_simplify_unreachable_self_loop_is_removed() {
        // 不可达自环块不应触发 parent == child 的合并路径。
        let block0 = make_block(0, vec![], MirTerminator::Return { value: None });
        let block1 = make_block(
            1,
            vec![],
            MirTerminator::Jump {
                target: block(1),
                args: vec![],
            },
        );
        let mut func = make_function_with_blocks(vec![block0, block1]);
        let mut simplify = CfgSimplify::new();
        let result = simplify.run_fn(0, &mut func, &mut vec![]);
        assert!(result.changed());
        assert_eq!(func.blocks.len(), 1);
        assert!(func.blocks.iter().all(|b| b.id.as_usize() != 1));
    }
}
