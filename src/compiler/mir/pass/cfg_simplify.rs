//! CFG 简化 pass（CfgSimplify）。
//!
//! 规则（见 `docs/MIR-REFACTOR-DESIGN.md` 第 6.2 节）：
//! - 删除不可达 block；
//! - 合并只有一个前驱且无参数的块（前驱必须是无条件 `Jump` 到该块）；
//! - 简化恒真/恒假分支（cond 是已知布尔常量）；
//! - 不破坏 `BrIf` 两条边的 block args 对称性；
//! - 首版不做复杂 jump threading。
//!
//! 本 pass 在 `run_fn` 内部实现固定点循环：每轮做常量分支简化 +
//! 单前驱块合并 + 不可达块删除，直到不再变化。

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

        // 内部固定点：每轮做常量分支简化 + 单前驱块合并 + 不可达块删除。
        loop {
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
    /// 做一轮简化：常量分支简化 → 单前驱块合并 → 不可达块删除/重编号。
    fn simplify_round(
        &self,
        func: &mut MirFunction,
        constants: &[MirConstant],
    ) -> PassResult {
        let mut changed = PassResult::Unchanged;

        // ------------------------------------------------------------------
        // 1. 常量分支简化：BrIf 的 cond 若是已知布尔常量，替换为单向 Jump。
        //    只在块内做常量传播（LoadConst → dst），不跨块。
        // ------------------------------------------------------------------
        for block in func.blocks.iter_mut() {
            let mut bool_consts: BTreeMap<MirValueId, bool> = BTreeMap::new();
            for inst in &block.insts {
                if let MirInstKind::LoadConst { dst, constant } = &inst.kind {
                    if let MirConstant::Bool(b) = &constants[constant.as_usize()] {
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
                if let Some(&b) = bool_consts.get(cond) {
                    let new_term = if b {
                        // 条件恒真：只走 true 分支。
                        MirTerminator::Jump {
                            target: *true_block,
                            args: true_args.clone(),
                        }
                    } else {
                        // 条件恒假：只走 false 分支。
                        MirTerminator::Jump {
                            target: *false_block,
                            args: false_args.clone(),
                        }
                    };
                    block.terminator = new_term;
                    changed = PassResult::Changed;
                }
            }
        }

        // ------------------------------------------------------------------
        // 2. 计算每个块的前驱列表。
        // ------------------------------------------------------------------
        let mut predecessors: BTreeMap<MirBlockId, Vec<MirBlockId>> = BTreeMap::new();
        for block in &func.blocks {
            predecessors.entry(block.id).or_default();
        }
        for block in &func.blocks {
            match &block.terminator {
                MirTerminator::Jump { target, .. } => {
                    predecessors.get_mut(target).unwrap().push(block.id);
                }
                MirTerminator::BrIf {
                    true_block,
                    false_block,
                    ..
                } => {
                    predecessors.get_mut(true_block).unwrap().push(block.id);
                    predecessors.get_mut(false_block).unwrap().push(block.id);
                }
                _ => {}
            }
        }

        // ------------------------------------------------------------------
        // 3. 合并单前驱无参数块。
        //    条件：child 只有一个前驱 parent，child 无参数，
        //          parent 的终结符是 `Jump { target: child }`（无条件跳转）。
        //    不合并 entry 块（作为 child），避免改变函数入口。
        // ------------------------------------------------------------------
        let merge_candidates: Vec<(MirBlockId, MirBlockId)> = func
            .blocks
            .iter()
            .filter(|b| b.id != func.entry && b.params.is_empty())
            .filter_map(|b| {
                let preds = predecessors.get(&b.id)?;
                if preds.len() != 1 {
                    return None;
                }
                let parent_id = preds[0];
                let parent = func.blocks.iter().find(|pb| pb.id == parent_id)?;
                match &parent.terminator {
                    MirTerminator::Jump { target, .. } if *target == b.id => {
                        Some((b.id, parent_id))
                    }
                    _ => None,
                }
            })
            .collect();

        for (child_id, _parent_id) in merge_candidates {
            // 查找子块和父块的索引。
            let child_idx = func
                .blocks
                .iter()
                .position(|b| b.id == child_id)
                .unwrap();
            // 父块是唯一前驱，重新查找（确保索引准确）。
            let parent_idx = func
                .blocks
                .iter()
                .position(|b| {
                    matches!(&b.terminator, MirTerminator::Jump { target, .. }
                        if *target == child_id)
                })
                .unwrap();

            // 先移除子块，再调整父块索引。
            let child = func.blocks.remove(child_idx);
            let parent_idx = if child_idx < parent_idx {
                parent_idx - 1
            } else {
                parent_idx
            };

            // 将子块的指令追加到父块，子块的终结符成为父块的新终结符。
            let parent_block = &mut func.blocks[parent_idx];
            parent_block.insts.extend(child.insts);
            parent_block.terminator = child.terminator;

            changed = PassResult::Changed;
        }

        // ------------------------------------------------------------------
        // 4. 删除不可达块，并重新编号所有块 ID（保持确定性）。
        // ------------------------------------------------------------------
        let reachable = self.compute_reachable(func);
        if reachable.len() != func.blocks.len() {
            let mut old_to_new: BTreeMap<MirBlockId, MirBlockId> = BTreeMap::new();
            let mut new_blocks: Vec<MirBlock> = Vec::new();

            // 按原始顺序（按旧 ID 排序）保留可达块，重新编号。
            let mut sorted_blocks: Vec<&MirBlock> = func
                .blocks
                .iter()
                .filter(|b| reachable.contains(&b.id))
                .collect();
            sorted_blocks.sort_by_key(|b| b.id);

            for (new_index, old_block) in sorted_blocks.into_iter().enumerate() {
                let new_id = MirBlockId::new(new_index as u32);
                old_to_new.insert(old_block.id, new_id);

                let mut new_block = old_block.clone();
                new_block.id = new_id;

                // 更新终结符的跳转目标。
                match &mut new_block.terminator {
                    MirTerminator::Jump { target, .. } => {
                        *target = old_to_new[target];
                    }
                    MirTerminator::BrIf {
                        true_block,
                        false_block,
                        ..
                    } => {
                        *true_block = old_to_new[true_block];
                        *false_block = old_to_new[false_block];
                    }
                    _ => {}
                }

                new_blocks.push(new_block);
            }

            func.entry = old_to_new[&func.entry];
            func.blocks = new_blocks;
            changed = PassResult::Changed;
        }

        changed
    }

    /// 从 entry 开始 BFS，计算所有可达块 ID。
    fn compute_reachable(&self, func: &MirFunction) -> BTreeSet<MirBlockId> {
        let mut reachable = BTreeSet::new();
        let mut queue: VecDeque<MirBlockId> = VecDeque::new();

        queue.push_back(func.entry);
        reachable.insert(func.entry);

        let block_by_id: BTreeMap<MirBlockId, &MirBlock> = func
            .blocks
            .iter()
            .map(|b| (b.id, b))
            .collect();

        while let Some(id) = queue.pop_front() {
            let block = match block_by_id.get(&id) {
                Some(b) => b,
                None => continue,
            };

            match &block.terminator {
                MirTerminator::Jump { target, .. } => {
                    if reachable.insert(*target) {
                        queue.push_back(*target);
                    }
                }
                MirTerminator::BrIf {
                    true_block,
                    false_block,
                    ..
                } => {
                    if reachable.insert(*true_block) {
                        queue.push_back(*true_block);
                    }
                    if reachable.insert(*false_block) {
                        queue.push_back(*false_block);
                    }
                }
                _ => {}
            }
        }

        reachable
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

    fn make_block(
        id: u32,
        insts: Vec<MirInst>,
        terminator: MirTerminator,
    ) -> MirBlock {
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
        // entry: %1 = load_const true; br_if %1, then, else
        // 简化后：entry: jump then
        let module = MirModule::new();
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
                cond: value(1),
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
        let result = simplify.run_fn(0, &mut func, &mut constants.to_vec());

        assert!(result.changed());
        // 常量分支简化：BrIf → Jump(block1)；然后单前驱合并：block1 并入 block0；
        // 最后删除不可达块 block2。最终只剩 block0，终结符为 Return。
        assert_eq!(func.blocks.len(), 1);
        assert_eq!(func.blocks[0].id, block(0));
        match &func.blocks[0].terminator {
            MirTerminator::Return { value: None } => {}
            other => panic!("expected Return None, got {other:?}"),
        }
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
                cond: value(1),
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
        let result = simplify.run_fn(0, &mut func, &mut constants.to_vec());

        assert!(result.changed());
        // 常量分支简化：BrIf → Jump(block2)；然后单前驱合并：block2 并入 block0；
        // 最后删除不可达块 block1。最终只剩 block0，终结符为 Return。
        assert_eq!(func.blocks.len(), 1);
        assert_eq!(func.blocks[0].id, block(0));
        match &func.blocks[0].terminator {
            MirTerminator::Return { value: None } => {}
            other => panic!("expected Return None, got {other:?}"),
        }
    }

    #[test]
    fn cfg_simplify_merge_single_pred_block() {
        // block0: jump block1; block1: return
        // 简化后：block0: return（block1 被合并到 block0）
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
        match &func.blocks[0].terminator {
            MirTerminator::Return { value: None } => {}
            other => panic!("expected Return None, got {other:?}"),
        }
    }

    #[test]
    fn cfg_simplify_remove_unreachable_block() {
        // block0: return; block1: return（不可达，无前驱）
        // 简化后：只剩 block0，重新编号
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
                cond: value(1),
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
        // block0(entry): Return; block1: jump block0（block1 不可达，无前驱）
        // entry 不应被合并；不可达块 block1 会被删除。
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

        // 不可达块 block1 被删除，所以 changed 为 true。
        assert!(result.changed());
        // entry 保留，只剩一个块。
        assert_eq!(func.blocks.len(), 1);
        assert_eq!(func.blocks[0].id, block(0));
        assert_eq!(func.entry, block(0));
    }
}
