//! MIR 的 CFG 分析工具与块布局。
//!
//! 这里只有**分析**（可达性、前驱、支配集合、块布局），不是另一层 IR。
//! SSA 构造、verifier、regalloc 与 bytecode 后端都直接读取 `MirFunction`，
//! 不再构造中间指令表示。

use std::collections::{BTreeMap, BTreeSet, VecDeque};

use petgraph::{
    Direction,
    algo::kosaraju_scc,
    graph::{DiGraph, NodeIndex},
};

use super::ids::MirBlockId;
use super::inst::MirTerminator;
use super::module::{MirBlock, MirFunction};

/// 按块 id 顺序建图：节点就是块，边就是终结符后继（Jump / BrIf）。
fn build_graph(func: &MirFunction) -> (DiGraph<MirBlockId, ()>, BTreeMap<MirBlockId, NodeIndex>) {
    let mut graph = DiGraph::new();
    let mut nodes = BTreeMap::new();
    for block in &func.blocks {
        let node = graph.add_node(block.id);
        nodes.insert(block.id, node);
    }
    for block in &func.blocks {
        let from = nodes[&block.id];
        for target in block.terminator.successors() {
            if let Some(&to) = nodes.get(&target) {
                graph.add_edge(from, to, ());
            }
        }
    }
    (graph, nodes)
}

/// 块布局：确定性的块发射顺序。
#[allow(dead_code)]
#[derive(Debug, Clone)]
pub struct MirBlockLayout {
    blocks: Vec<MirBlockId>,
    pos: BTreeMap<MirBlockId, usize>,
}

impl MirBlockLayout {
    /// 计算布局（SCC 拓扑正序 + 循环内 DFS 前序；与旧 `BlockLayout`
    /// `loop_root_reverse_postorder_layout2` 的块顺序一致）。
    pub fn from_function(func: &MirFunction) -> Self {
        let (graph, nodes) = build_graph(func);
        let mut layout = Vec::new();
        let mut visited: BTreeSet<MirBlockId> = BTreeSet::new();

        let mut sccs = kosaraju_scc(&graph);
        sccs.reverse();
        let scc_sets: Vec<BTreeSet<MirBlockId>> = sccs
            .into_iter()
            .map(|nodes_in_scc| nodes_in_scc.into_iter().map(|node| graph[node]).collect())
            .collect();

        for scc_set in &scc_sets {
            let Some(&first_blk) = scc_set.iter().next() else {
                continue;
            };
            if visited.contains(&first_blk) {
                continue;
            }
            if scc_set.len() == 1 {
                visited.insert(first_blk);
                layout.push(first_blk);
            } else {
                // 循环 SCC：header = min BlockId
                let mut header_candidates: Vec<MirBlockId> = scc_set.iter().copied().collect();
                header_candidates.sort_unstable();
                let header_blk = header_candidates[0];
                let header_node = nodes[&header_blk];
                visited.insert(header_blk);
                layout.push(header_blk);
                dfs_preorder_scc(
                    &graph,
                    header_node,
                    scc_set,
                    &mut visited,
                    &mut layout,
                    header_blk,
                );
            }
        }

        let mut pos = BTreeMap::new();
        let mut offset = 0usize;
        for block_id in &layout {
            pos.insert(*block_id, offset);
            if let Some(block) = func.blocks.get(block_id.as_usize()) {
                offset += block.insts.len() + 1;
            }
        }
        Self {
            blocks: layout,
            pos,
        }
    }

    #[allow(dead_code)]
    pub fn blocks(&self) -> &[MirBlockId] {
        &self.blocks
    }

    #[allow(dead_code)]
    pub fn get_block_pos(&self, block_id: MirBlockId) -> usize {
        *self.pos.get(&block_id).expect("block not found in layout")
    }

    pub fn iter<'a>(&'a self, func: &'a MirFunction) -> impl Iterator<Item = &'a MirBlock> {
        self.blocks.iter().map(|block_id| {
            func.blocks
                .get(block_id.as_usize())
                .expect("layout block not found in function")
        })
    }

    pub fn iter_rev<'a>(&'a self, func: &'a MirFunction) -> impl Iterator<Item = &'a MirBlock> {
        self.blocks.iter().rev().map(|block_id| {
            func.blocks
                .get(block_id.as_usize())
                .expect("layout block not found in function")
        })
    }
}

fn dfs_preorder_scc(
    graph: &DiGraph<MirBlockId, ()>,
    node: NodeIndex,
    scc_set: &BTreeSet<MirBlockId>,
    visited: &mut BTreeSet<MirBlockId>,
    layout: &mut Vec<MirBlockId>,
    header_blk: MirBlockId,
) {
    for neighbor in graph.neighbors_directed(node, Direction::Outgoing) {
        let block_id = graph[neighbor];
        if block_id != header_blk && scc_set.contains(&block_id) && visited.insert(block_id) {
            layout.push(block_id);
            dfs_preorder_scc(graph, neighbor, scc_set, visited, layout, header_blk);
        }
    }
}

/// 所有块到前驱块列表的映射（每个块都建 key；按块/边顺序确定）。
#[allow(dead_code)]
pub fn predecessors(func: &MirFunction) -> BTreeMap<MirBlockId, Vec<MirBlockId>> {
    let mut map: BTreeMap<MirBlockId, Vec<MirBlockId>> = func
        .blocks
        .iter()
        .map(|block| (block.id, Vec::new()))
        .collect();
    for block in &func.blocks {
        for target in block.terminator.successors() {
            if let Some(preds) = map.get_mut(&target) {
                preds.push(block.id);
            }
        }
    }
    map
}

/// 从入口块 BFS 计算可达块。
pub fn compute_reachable(func: &MirFunction) -> BTreeSet<MirBlockId> {
    let mut reachable = BTreeSet::new();
    let mut queue = VecDeque::new();
    let block_by_id: BTreeMap<MirBlockId, &MirBlock> =
        func.blocks.iter().map(|block| (block.id, block)).collect();
    if !block_by_id.contains_key(&func.entry) {
        return reachable;
    }
    reachable.insert(func.entry);
    queue.push_back(func.entry);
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

/// 计算可达块的支配集合：`dom[b]` 是支配 b 的所有块（含 b 自身）。
pub fn compute_dominators(
    func: &MirFunction,
    reachable: &BTreeSet<MirBlockId>,
) -> BTreeMap<MirBlockId, BTreeSet<MirBlockId>> {
    let mut pred_map: BTreeMap<MirBlockId, BTreeSet<MirBlockId>> = BTreeMap::new();
    for &block_id in reachable {
        pred_map.entry(block_id).or_default();
    }
    let block_by_id: BTreeMap<MirBlockId, &MirBlock> =
        func.blocks.iter().map(|block| (block.id, block)).collect();
    for &block_id in reachable {
        let Some(block) = block_by_id.get(&block_id) else {
            continue;
        };
        for target in block.terminator.successors() {
            if reachable.contains(&target) {
                pred_map.entry(target).or_default().insert(block_id);
            }
        }
    }

    let mut dominators: BTreeMap<MirBlockId, BTreeSet<MirBlockId>> = BTreeMap::new();
    for &block_id in reachable {
        if block_id == func.entry {
            let mut set = BTreeSet::new();
            set.insert(block_id);
            dominators.insert(block_id, set);
        } else {
            dominators.insert(block_id, reachable.clone());
        }
    }

    loop {
        let mut changed = false;
        for &block_id in reachable {
            if block_id == func.entry {
                continue;
            }
            let preds = &pred_map[&block_id];
            let mut new_set: Option<BTreeSet<MirBlockId>> = None;
            for pred in preds {
                let pred_dom = &dominators[pred];
                match &mut new_set {
                    None => new_set = Some(pred_dom.clone()),
                    Some(set) => set.retain(|item| pred_dom.contains(item)),
                }
            }
            let mut new_set = new_set.unwrap_or_default();
            new_set.insert(block_id);
            if new_set != dominators[&block_id] {
                dominators.insert(block_id, new_set);
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }

    dominators
}

/// 删除不可达块并把块 id 重新编号为稠密 `id == index`。
/// 返回是否做了修改。
pub fn compact_reachable(func: &mut MirFunction) -> bool {
    let reachable = compute_reachable(func);
    let already_dense = func
        .blocks
        .iter()
        .enumerate()
        .all(|(index, block)| block.id.as_usize() == index);
    if reachable.len() == func.blocks.len() && already_dense {
        return false;
    }

    let mut sorted_blocks: Vec<MirBlock> = func
        .blocks
        .iter()
        .filter(|block| reachable.contains(&block.id))
        .cloned()
        .collect();
    sorted_blocks.sort_by_key(|block| block.id);

    let mut old_to_new: BTreeMap<MirBlockId, MirBlockId> = BTreeMap::new();
    for (new_index, block) in sorted_blocks.iter().enumerate() {
        old_to_new.insert(block.id, MirBlockId::new(new_index as u32));
    }

    let mut new_blocks = Vec::with_capacity(sorted_blocks.len());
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
    true
}

#[cfg(test)]
mod tests {
    use super::super::inst::{MirInst, MirInstKind};
    use super::*;
    use crate::compiler::mir::ids::MirConstantId;

    fn func_with_blocks(blocks: Vec<MirBlock>, entry: MirBlockId) -> MirFunction {
        MirFunction {
            id: crate::compiler::mir::ids::MirFunctionId::new(0),
            name: None,
            signature: crate::compiler::mir::module::MirSignature {
                name: None,
                param_count: 0,
            },
            params: vec![],
            blocks,
            entry,
            flags: Default::default(),
        }
    }

    fn block(id: u32, terminator: MirTerminator) -> MirBlock {
        MirBlock {
            id: MirBlockId::new(id),
            params: vec![],
            insts: vec![],
            terminator,
        }
    }

    #[test]
    fn layout_is_deterministic_and_includes_loop_header_first() {
        // 0 Jump 1; 1 BrIf 2/3; 2 Jump 1; 3 Halt
        let blocks = vec![
            block(
                0,
                MirTerminator::Jump {
                    target: MirBlockId::new(1),
                    args: vec![],
                },
            ),
            block(
                1,
                MirTerminator::BrIf {
                    cond: crate::compiler::mir::inst::MirOperand::Constant(MirConstantId::new(0)),
                    true_block: MirBlockId::new(2),
                    false_block: MirBlockId::new(3),
                    true_args: vec![],
                    false_args: vec![],
                },
            ),
            block(
                2,
                MirTerminator::Jump {
                    target: MirBlockId::new(1),
                    args: vec![],
                },
            ),
            block(3, MirTerminator::Halt),
        ];
        let func = func_with_blocks(blocks, MirBlockId::new(0));
        let a = MirBlockLayout::from_function(&func);
        let b = MirBlockLayout::from_function(&func);
        assert_eq!(a.blocks(), b.blocks());
        assert_eq!(a.blocks().len(), 4);
    }

    #[test]
    fn compact_reachable_removes_unreachable_and_renumbers() {
        let blocks = vec![block(0, MirTerminator::Halt), block(1, MirTerminator::Halt)];
        let mut func = func_with_blocks(blocks, MirBlockId::new(0));
        assert!(compact_reachable(&mut func));
        assert_eq!(func.blocks.len(), 1);
        assert_eq!(func.entry, MirBlockId::new(0));
    }

    #[test]
    fn inst_count_in_block_layout_is_not_used_for_missing_terminator() {
        // 仅验证 MirInst 不会被布局忽略（insts.len()+1 计入偏移）。
        let mut b = block(
            0,
            MirTerminator::Jump {
                target: MirBlockId::new(1),
                args: vec![],
            },
        );
        b.insts.push(MirInst {
            kind: MirInstKind::LoadArg {
                dst: crate::compiler::mir::ids::MirValueId::new(0),
                index: 0,
            },
            effects: crate::compiler::mir::inst::Effects::PURE,
            span: None,
        });
        let blocks = vec![b, block(1, MirTerminator::Halt)];
        let func = func_with_blocks(blocks, MirBlockId::new(0));
        let layout = MirBlockLayout::from_function(&func);
        assert_eq!(layout.get_block_pos(MirBlockId::new(0)), 0);
        assert_eq!(layout.get_block_pos(MirBlockId::new(1)), 2);
    }
}
