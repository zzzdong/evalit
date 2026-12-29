//! MIR 上的 SSA 构造。
//!
//! AST lowering 直接生成 `MirModule` 时变量允许重复赋值（同一 `MirValueId`
//! 多次作为 Move 等指令的 dst）。本 pass 直接在该 MIR 上完成：
//! 1. 删除不可达块并重编号；
//! 2. 计算支配边界，在需要处把 block params 作为 phi 插入；
//! 3. 按支配树做变量版本化（每个定义分配新的 `MirValueId`），改写定义与使用；
//! 4. 为 Jump / BrIf 边追加 phi 实参；
//! 5. 从入口块 LoadArg 收集函数参数 `MirFunction.params`；
//! 6. 计算并跨函数传播函数 flags。
//!
//! 没有独立的 HIR/SSA IR：所有中间结果仍是 `MirModule`。

use std::collections::{BTreeMap, BTreeSet};
use std::fmt;

use super::cfg::{compact_reachable, compute_dominators, compute_reachable};
use super::ids::{MirBlockId, MirFunctionId, MirValueId};
use super::inst::{
    MirInstKind, MirMethodTarget, MirOperand, MirTerminator, mir_inst_defs, mir_inst_defs_mut,
    mir_inst_operands_mut, mir_inst_uses, mir_terminator_operands_mut, mir_terminator_uses_vec,
};
use super::module::{MirFunction, MirFunctionFlags, MirModule};

/// MIR SSA 构造错误。
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MirSsaError {
    pub function: u32,
    pub message: String,
}

impl MirSsaError {
    fn new(function: MirFunctionId, message: impl Into<String>) -> Self {
        Self {
            function: function.as_u32(),
            message: message.into(),
        }
    }
}

impl fmt::Display for MirSsaError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "MIR SSA (function {}): {}", self.function, self.message)
    }
}

impl std::error::Error for MirSsaError {}

#[derive(Debug, Default)]
struct VariableInfo {
    defs: Vec<(MirBlockId, usize)>,
    uses: Vec<(MirBlockId, usize)>,
}

type VersionStack = BTreeMap<MirValueId, Vec<MirValueId>>;
type BlockVarVersions = BTreeMap<MirBlockId, BTreeMap<MirValueId, MirValueId>>;

/// 对模块内每个函数执行 SSA 构造，并计算函数 flags。
pub fn convert_module_to_ssa(module: &mut MirModule) -> Result<(), MirSsaError> {
    for function in module.functions.iter_mut() {
        convert_function_to_ssa(function)?;
    }
    compute_module_flags(module);
    Ok(())
}

/// 对单个 `MirFunction` 执行 SSA 构造。
pub fn convert_function_to_ssa(function: &mut MirFunction) -> Result<(), MirSsaError> {
    if function.blocks.is_empty() {
        return Err(MirSsaError::new(
            function.id,
            "function body has not been defined",
        ));
    }
    // 不可达块不参与 SSA 构造；先删除并重编号为稠密 id（id == index）。
    compact_reachable(function);
    if function.blocks.get(function.entry.as_usize()).is_none() {
        return Err(MirSsaError::new(function.id, "invalid entry block"));
    }

    let block_ids: Vec<MirBlockId> = function.blocks.iter().map(|b| b.id).collect();
    let reachable = compute_reachable(function);
    if reachable.len() != function.blocks.len() {
        return Err(MirSsaError::new(
            function.id,
            "invalid CFG edge to non-existent block",
        ));
    }

    // 唯一前驱列表（BTree 顺序，确定性）。
    let mut preds: BTreeMap<MirBlockId, Vec<MirBlockId>> =
        block_ids.iter().map(|id| (*id, Vec::new())).collect();
    for block in &function.blocks {
        for target in block.terminator.successors() {
            if let Some(list) = preds.get_mut(&target)
                && !list.contains(&block.id)
            {
                list.push(block.id);
            }
        }
    }

    let dominators = compute_dominators(function, &reachable);
    let mut idom: BTreeMap<MirBlockId, Option<MirBlockId>> = BTreeMap::new();
    for &block_id in &block_ids {
        if block_id == function.entry {
            idom.insert(block_id, None);
        } else if let Some(dom) = dominators.get(&block_id) {
            let mut strict: Vec<MirBlockId> =
                dom.iter().filter(|id| **id != block_id).copied().collect();
            strict.sort_by_key(|id| (dominators[id].len(), id.as_u32()));
            idom.insert(block_id, strict.last().copied());
        } else {
            idom.insert(block_id, None);
        }
    }

    let dominance_frontier = compute_dominance_frontier(&block_ids, &preds, &idom);

    // 1. 收集定义/使用。
    let var_info = collect_var_info(function);

    // 1.5. 定义可达性（必定义分析）：任何使用都必须所有到达路径上已定义。
    // 前端 lowering 会给 `let x;` 填 null、按作用域隐藏块内局部变量，因此正常
    // 产物都满足；这里把手写/异常 MIR 的“部分路径未定义”变成明确 SSA 错误，
    // 而不是在重命名/验证阶段留下旧 id 或报缺失前驱版本。
    validate_definite_assignment(function, &block_ids, &preds)?;

    // 2. 确定 phi 放置点并做 pruned SSA 剪枝。
    let mut phi_placements = determine_phi_nodes(&var_info, &dominance_frontier, &preds);
    prune_dead_phi_placements(function, &mut phi_placements);

    // 3. 插入块参数（按原变量 id 升序追加）。
    for (var, blocks) in &phi_placements {
        for block_id in blocks {
            function.blocks[block_id.as_usize()].params.push(*var);
        }
    }

    // 4. 支配树重命名。
    let children = build_dominator_children(&block_ids, &idom);
    let mut next_value = max_value_id(function) + 1;
    let mut stacks: VersionStack = BTreeMap::new();
    let mut block_versions: BlockVarVersions = BTreeMap::new();
    rename_block(
        function,
        function.entry,
        &children,
        &mut stacks,
        &mut block_versions,
        &mut next_value,
    );

    // 5. 为 Jump/BrIf 边追加 phi 实参。
    handle_jump_args(function, &phi_placements, &preds, &block_versions)?;

    // 6. 函数参数从入口块 LoadArg 收集（SSA 版本化后的 dst）。
    let param_count = function.signature.param_count;
    let entry_block = &function.blocks[function.entry.as_usize()];
    let mut arg_map: BTreeMap<usize, MirValueId> = BTreeMap::new();
    for inst in &entry_block.insts {
        if let MirInstKind::LoadArg { dst, index } = &inst.kind {
            arg_map.entry(*index).or_insert(*dst);
        }
    }
    let mut params = Vec::with_capacity(param_count);
    for index in 0..param_count {
        let value = arg_map.get(&index).copied().ok_or_else(|| {
            MirSsaError::new(
                function.id,
                format!("function parameter {index} has no LoadArg in entry block"),
            )
        })?;
        params.push(value);
    }
    function.params = params;

    Ok(())
}

fn compute_dominance_frontier(
    block_ids: &[MirBlockId],
    preds: &BTreeMap<MirBlockId, Vec<MirBlockId>>,
    idom: &BTreeMap<MirBlockId, Option<MirBlockId>>,
) -> BTreeMap<MirBlockId, Vec<MirBlockId>> {
    let mut df: BTreeMap<MirBlockId, Vec<MirBlockId>> = BTreeMap::new();
    for &block_id in block_ids {
        let idom_opt = idom.get(&block_id).copied().flatten();
        for pred in preds.get(&block_id).into_iter().flatten() {
            let mut runner = Some(*pred);
            while runner != idom_opt {
                let Some(current) = runner else {
                    break;
                };
                df.entry(current).or_default().push(block_id);
                runner = idom.get(&current).copied().flatten();
            }
        }
    }
    for list in df.values_mut() {
        list.sort_unstable();
        list.dedup();
    }
    df
}

fn collect_var_info(function: &MirFunction) -> BTreeMap<MirValueId, VariableInfo> {
    let mut map: BTreeMap<MirValueId, VariableInfo> = BTreeMap::new();
    for block in &function.blocks {
        for (idx, inst) in block.insts.iter().enumerate() {
            for def in mir_inst_defs(inst) {
                map.entry(def).or_default().defs.push((block.id, idx));
            }
            for used in mir_inst_uses(inst) {
                map.entry(used).or_default().uses.push((block.id, idx));
            }
        }
        let term_idx = block.insts.len();
        for used in mir_terminator_uses_vec(&block.terminator) {
            map.entry(used).or_default().uses.push((block.id, term_idx));
        }
    }
    map
}

/// 必定义分析（definite assignment / reaching definitions 的 must 版本）。
///
/// 对每个块计算 `in = ∩ out[pred]`（入口块为空，块参数在入口定义），顺序扫描
/// 指令时先检查 uses 再纳入 defs；任何 use 不在 `in ∪ 本块更早 defs` 中说明
/// 某条到达路径没有定义该变量，返回明确错误。
fn validate_definite_assignment(
    function: &MirFunction,
    block_ids: &[MirBlockId],
    preds: &BTreeMap<MirBlockId, Vec<MirBlockId>>,
) -> Result<(), MirSsaError> {
    let empty = BTreeSet::new();
    // must 分析从「所有变量都视为已定义」的顶元素开始向下收敛（入口仍为空），
    // 否则从空集做交集会把循环回边首次迭代前的定义错误地抹掉。
    let mut universe: BTreeSet<MirValueId> = BTreeSet::new();
    for block in &function.blocks {
        universe.extend(block.params.iter().copied());
        for inst in &block.insts {
            for def in mir_inst_defs(inst) {
                universe.insert(def);
            }
        }
    }
    let mut out_defs: BTreeMap<MirBlockId, BTreeSet<MirValueId>> =
        block_ids.iter().map(|id| (*id, universe.clone())).collect();

    loop {
        let mut changed = false;
        for block in &function.blocks {
            let mut in_defs: BTreeSet<MirValueId> = match preds.get(&block.id) {
                Some(list) if !list.is_empty() => out_defs
                    .get(&list[0])
                    .cloned()
                    .unwrap_or_else(|| empty.clone()),
                _ => empty.clone(),
            };
            if let Some(list) = preds.get(&block.id) {
                for pred in list.iter().skip(1) {
                    let pred_out = out_defs.get(pred);
                    in_defs.retain(|value| pred_out.is_some_and(|set| set.contains(value)));
                }
            }
            in_defs.extend(block.params.iter().copied());
            let mut block_out = in_defs;
            for inst in &block.insts {
                for def in mir_inst_defs(inst) {
                    block_out.insert(def);
                }
            }
            if out_defs.get(&block.id) != Some(&block_out) {
                out_defs.insert(block.id, block_out);
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }

    for block in &function.blocks {
        let mut defined: BTreeSet<MirValueId> = match preds.get(&block.id) {
            Some(list) if !list.is_empty() => out_defs
                .get(&list[0])
                .cloned()
                .unwrap_or_else(|| empty.clone()),
            _ => empty.clone(),
        };
        if let Some(list) = preds.get(&block.id) {
            for pred in list.iter().skip(1) {
                let pred_out = out_defs.get(pred);
                defined.retain(|value| pred_out.is_some_and(|set| set.contains(value)));
            }
        }
        defined.extend(block.params.iter().copied());
        for (inst_index, inst) in block.insts.iter().enumerate() {
            for used in mir_inst_uses(inst) {
                if !defined.contains(&used) {
                    return Err(MirSsaError::new(
                        function.id,
                        format!(
                            "value {used} used in block {} instruction {inst_index} is not defined on all paths",
                            block.id.as_u32()
                        ),
                    ));
                }
            }
            for def in mir_inst_defs(inst) {
                defined.insert(def);
            }
        }
        for used in mir_terminator_uses_vec(&block.terminator) {
            if !defined.contains(&used) {
                return Err(MirSsaError::new(
                    function.id,
                    format!(
                        "value {used} used in block {} terminator is not defined on all paths",
                        block.id.as_u32()
                    ),
                ));
            }
        }
    }
    Ok(())
}

fn determine_phi_nodes(
    var_info: &BTreeMap<MirValueId, VariableInfo>,
    dominance_frontier: &BTreeMap<MirBlockId, Vec<MirBlockId>>,
    preds: &BTreeMap<MirBlockId, Vec<MirBlockId>>,
) -> BTreeMap<MirValueId, Vec<MirBlockId>> {
    let mut phi_placements: BTreeMap<MirValueId, Vec<MirBlockId>> = BTreeMap::new();

    for (var, info) in var_info {
        if info.defs.len() <= 1 {
            continue;
        }
        let def_blocks: BTreeSet<MirBlockId> = info.defs.iter().map(|(block, _)| *block).collect();
        let mut worklist: Vec<MirBlockId> = def_blocks.iter().copied().collect();
        let mut visited: BTreeSet<MirBlockId> = BTreeSet::new();

        while let Some(block) = worklist.pop() {
            if let Some(df_blocks) = dominance_frontier.get(&block) {
                for &df_block in df_blocks {
                    if visited.insert(df_block) {
                        worklist.push(df_block);
                        phi_placements.entry(*var).or_default().push(df_block);
                    }
                }
            }
        }

        let use_blocks: BTreeSet<MirBlockId> = info.uses.iter().map(|(block, _)| *block).collect();
        for &use_block in &use_blocks {
            let predecessors = preds.get(&use_block).cloned().unwrap_or_default();
            let preds_with_def = predecessors
                .iter()
                .filter(|&&pred| {
                    def_blocks.contains(&pred)
                        || phi_placements
                            .get(var)
                            .is_some_and(|blocks| blocks.contains(&pred))
                })
                .count();
            if preds_with_def > 1 && !visited.contains(&use_block) {
                visited.insert(use_block);
                phi_placements.entry(*var).or_default().push(use_block);
                worklist.push(use_block);
            }
        }
    }

    for blocks in phi_placements.values_mut() {
        blocks.sort_unstable();
        blocks.dedup();
    }
    phi_placements
}

fn compute_liveness(function: &MirFunction) -> BTreeMap<MirBlockId, BTreeSet<MirValueId>> {
    let mut block_use: BTreeMap<MirBlockId, BTreeSet<MirValueId>> = BTreeMap::new();
    let mut block_def: BTreeMap<MirBlockId, BTreeSet<MirValueId>> = BTreeMap::new();

    for block in &function.blocks {
        let mut used: BTreeSet<MirValueId> = BTreeSet::new();
        let mut defined: BTreeSet<MirValueId> = BTreeSet::new();
        for inst in &block.insts {
            for var in mir_inst_uses(inst) {
                if !defined.contains(&var) {
                    used.insert(var);
                }
            }
            for var in mir_inst_defs(inst) {
                defined.insert(var);
            }
        }
        for var in mir_terminator_uses_vec(&block.terminator) {
            if !defined.contains(&var) {
                used.insert(var);
            }
        }
        block_use.insert(block.id, used);
        block_def.insert(block.id, defined);
    }

    let mut live_in: BTreeMap<MirBlockId, BTreeSet<MirValueId>> = BTreeMap::new();
    loop {
        let mut changed = false;
        for block in &function.blocks {
            let id = block.id;
            let defs = &block_def[&id];
            let mut live_out: BTreeSet<MirValueId> = BTreeSet::new();
            for succ in block.terminator.successors() {
                if let Some(succ_live) = live_in.get(&succ) {
                    for var in succ_live {
                        if !defs.contains(var) {
                            live_out.insert(*var);
                        }
                    }
                }
            }
            let mut new_live_in = block_use[&id].clone();
            for var in live_out {
                if !defs.contains(&var) {
                    new_live_in.insert(var);
                }
            }
            match live_in.get(&id) {
                Some(old) if *old == new_live_in => {}
                _ => {
                    live_in.insert(id, new_live_in);
                    changed = true;
                }
            }
        }
        if !changed {
            break;
        }
    }
    live_in
}

fn prune_dead_phi_placements(
    function: &MirFunction,
    phi_placements: &mut BTreeMap<MirValueId, Vec<MirBlockId>>,
) {
    let live_in = compute_liveness(function);
    for (var, blocks) in phi_placements.iter_mut() {
        blocks.retain(|block| live_in.get(block).is_some_and(|live| live.contains(var)));
    }
    phi_placements.retain(|_, blocks| !blocks.is_empty());
}

fn build_dominator_children(
    block_ids: &[MirBlockId],
    idom: &BTreeMap<MirBlockId, Option<MirBlockId>>,
) -> BTreeMap<MirBlockId, Vec<MirBlockId>> {
    let mut children: BTreeMap<MirBlockId, Vec<MirBlockId>> = BTreeMap::new();
    for &block_id in block_ids {
        if let Some(Some(parent)) = idom.get(&block_id) {
            children.entry(*parent).or_default().push(block_id);
        }
    }
    for list in children.values_mut() {
        list.sort_unstable();
    }
    children
}

fn max_value_id(function: &MirFunction) -> u32 {
    let mut max = 0u32;
    let mut consider = |id: MirValueId| max = max.max(id.as_u32());
    for param in &function.params {
        consider(*param);
    }
    for block in &function.blocks {
        for param in &block.params {
            consider(*param);
        }
        for inst in &block.insts {
            for def in mir_inst_defs(inst) {
                consider(def);
            }
            for used in mir_inst_uses(inst) {
                consider(used);
            }
        }
        for used in mir_terminator_uses_vec(&block.terminator) {
            consider(used);
        }
    }
    max
}

fn rename_block(
    function: &mut MirFunction,
    block_id: MirBlockId,
    children: &BTreeMap<MirBlockId, Vec<MirBlockId>>,
    stacks: &mut VersionStack,
    block_versions: &mut BlockVarVersions,
    next_value: &mut u32,
) {
    let initial_snapshot = stacks.clone();
    let block_idx = block_id.as_usize();

    // 块参数：为每个 phi 参数创建新版本并替换参数引用。
    let mut new_param_versions: BTreeMap<MirValueId, MirValueId> = BTreeMap::new();
    let param_vars: Vec<MirValueId> = function.blocks[block_idx].params.clone();
    for var in &param_vars {
        let new_id = MirValueId::new(*next_value);
        *next_value += 1;
        new_param_versions.insert(*var, new_id);
    }
    for param in function.blocks[block_idx].params.iter_mut() {
        if let Some(new_version) = new_param_versions.get(param) {
            *param = *new_version;
        }
    }
    for (var, new_version) in &new_param_versions {
        stacks.entry(*var).or_default().push(*new_version);
    }

    // 块内指令：定义换新版本，使用替换为栈顶当前版本。
    let mut insts = std::mem::take(&mut function.blocks[block_idx].insts);
    for inst in insts.iter_mut() {
        let defined = mir_inst_defs(inst);
        let mut new_versions: BTreeMap<MirValueId, MirValueId> = BTreeMap::new();
        for var in &defined {
            let new_id = MirValueId::new(*next_value);
            *next_value += 1;
            new_versions.insert(*var, new_id);
        }
        mir_inst_defs_mut(inst, |def| {
            if let Some(new_version) = new_versions.get(def) {
                *def = *new_version;
            }
        });
        mir_inst_operands_mut(inst, |operand| {
            if let MirOperand::Value(value) = operand
                && let Some(current) = stacks.get(value).and_then(|stack| stack.last()).copied()
            {
                *value = current;
            }
        });
        for var in &defined {
            if let Some(new_version) = new_versions.get(var) {
                stacks.entry(*var).or_default().push(*new_version);
            }
        }
    }
    function.blocks[block_idx].insts = insts;

    // 终结符使用。
    let mut terminator = std::mem::replace(
        &mut function.blocks[block_idx].terminator,
        MirTerminator::Unreachable,
    );
    mir_terminator_operands_mut(&mut terminator, |operand| {
        if let MirOperand::Value(value) = operand
            && let Some(current) = stacks.get(value).and_then(|stack| stack.last()).copied()
        {
            *value = current;
        }
    });
    function.blocks[block_idx].terminator = terminator;

    // 记录块出口各变量的当前版本。
    for (var, stack) in stacks.iter() {
        if let Some(&current_version) = stack.last() {
            block_versions
                .entry(block_id)
                .or_default()
                .insert(*var, current_version);
        }
    }

    // 支配树子节点。
    if let Some(child_ids) = children.get(&block_id) {
        for &child in child_ids {
            let child_snapshot = stacks.clone();
            rename_block(
                function,
                child,
                children,
                stacks,
                block_versions,
                next_value,
            );
            *stacks = child_snapshot;
        }
    }
    *stacks = initial_snapshot;
}

fn handle_jump_args(
    function: &mut MirFunction,
    phi_placements: &BTreeMap<MirValueId, Vec<MirBlockId>>,
    preds: &BTreeMap<MirBlockId, Vec<MirBlockId>>,
    block_versions: &BlockVarVersions,
) -> Result<(), MirSsaError> {
    let mut block_phi_vars: BTreeMap<MirBlockId, Vec<MirValueId>> = BTreeMap::new();
    for (var, blocks) in phi_placements {
        for &block_id in blocks {
            block_phi_vars.entry(block_id).or_default().push(*var);
        }
    }
    for vars in block_phi_vars.values_mut() {
        vars.sort_unstable();
        vars.dedup();
    }

    for (block_id, phi_vars) in &block_phi_vars {
        let predecessors = preds.get(block_id).cloned().unwrap_or_default();
        for pred_block_id in predecessors {
            let mut arg_values: Vec<MirOperand> = Vec::with_capacity(phi_vars.len());
            for phi_var in phi_vars {
                let version = block_versions
                    .get(&pred_block_id)
                    .and_then(|vars| vars.get(phi_var))
                    .copied()
                    .ok_or_else(|| {
                        MirSsaError::new(
                            function.id,
                            format!(
                                "phi variable {phi_var} has no version in predecessor block {pred_block_id}"
                            ),
                        )
                    })?;
                arg_values.push(MirOperand::Value(version));
            }

            let pred_block = &mut function.blocks[pred_block_id.as_usize()];
            match &mut pred_block.terminator {
                MirTerminator::Jump { target, args } if *target == *block_id => {
                    args.extend(arg_values);
                }
                MirTerminator::BrIf {
                    true_block,
                    false_block,
                    true_args,
                    false_args,
                    ..
                } => {
                    if *true_block == *block_id {
                        true_args.extend(arg_values.iter().copied());
                    }
                    if *false_block == *block_id {
                        false_args.extend(arg_values);
                    }
                }
                _ => {}
            }
        }
    }
    Ok(())
}

fn compute_module_flags(module: &mut MirModule) {
    let mut flags_map: BTreeMap<MirFunctionId, MirFunctionFlags> = BTreeMap::new();
    for function in &module.functions {
        flags_map.insert(function.id, local_flags(function));
    }

    let mut changed = true;
    while changed {
        changed = false;
        let snapshot = flags_map.clone();
        for function in &module.functions {
            let mut referenced: BTreeSet<MirFunctionId> = BTreeSet::new();
            for block in &function.blocks {
                for inst in &block.insts {
                    match &inst.kind {
                        MirInstKind::CallDirect { func, .. }
                        | MirInstKind::MakeClosure { func, .. } => {
                            referenced.insert(*func);
                        }
                        _ => {}
                    }
                    collect_function_operand_refs(inst, &mut referenced);
                }
                collect_terminator_function_refs(&block.terminator, &mut referenced);
            }
            let entry = flags_map.entry(function.id).or_default();
            for func_id in referenced {
                if let Some(target) = snapshot.get(&func_id) {
                    entry.has_await |= target.has_await;
                    entry.has_spawn_or_suspend |= target.has_spawn_or_suspend;
                    entry.uses_host |= target.uses_host;
                    entry.uses_environment_lookup |= target.uses_environment_lookup;
                }
            }
        }
        for function in &module.functions {
            let new_flags = &flags_map[&function.id];
            if new_flags.has_await != function.flags.has_await
                || new_flags.has_spawn_or_suspend != function.flags.has_spawn_or_suspend
                || new_flags.uses_host != function.flags.uses_host
                || new_flags.uses_environment_lookup != function.flags.uses_environment_lookup
            {
                changed = true;
            }
        }
        if changed {
            for function in module.functions.iter_mut() {
                if let Some(flags) = flags_map.get(&function.id) {
                    function.flags = flags.clone();
                }
            }
        }
    }
    for function in module.functions.iter_mut() {
        if let Some(flags) = flags_map.get(&function.id) {
            function.flags = flags.clone();
        }
    }
}

fn local_flags(function: &MirFunction) -> MirFunctionFlags {
    let mut flags = MirFunctionFlags::default();
    for block in &function.blocks {
        for inst in &block.insts {
            match &inst.kind {
                MirInstKind::Await { .. } => {
                    flags.has_await = true;
                    flags.has_spawn_or_suspend = true;
                }
                MirInstKind::LoadEnv { .. } | MirInstKind::StoreEnv { .. } => {
                    flags.uses_host = true;
                    flags.uses_environment_lookup = true;
                }
                MirInstKind::CallNative { .. } => {
                    flags.uses_host = true;
                    flags.has_spawn_or_suspend = true;
                }
                MirInstKind::CallMethod {
                    target: MirMethodTarget::Host(_),
                    ..
                } => {
                    flags.uses_host = true;
                }
                _ => {}
            }
        }
    }
    flags
}

fn visit_function_ref(operand: &MirOperand, out: &mut BTreeSet<MirFunctionId>) {
    if let MirOperand::Function(func) = operand {
        out.insert(*func);
    }
}

fn collect_function_operand_refs(inst: &super::inst::MirInst, out: &mut BTreeSet<MirFunctionId>) {
    match &inst.kind {
        MirInstKind::MakeClosure { captures, .. } => {
            for operand in captures {
                visit_function_ref(operand, out);
            }
        }
        MirInstKind::StoreEnv { value, .. } => visit_function_ref(value, out),
        MirInstKind::Move { src, .. } => visit_function_ref(src, out),
        MirInstKind::Unary { src, .. } => visit_function_ref(src, out),
        MirInstKind::Binary { lhs, rhs, .. } => {
            visit_function_ref(lhs, out);
            visit_function_ref(rhs, out);
        }
        MirInstKind::Await { promise, .. } => visit_function_ref(promise, out),
        MirInstKind::CallDirect { args, .. } => {
            for operand in args {
                visit_function_ref(operand, out);
            }
        }
        MirInstKind::CallIndirect { callable, args, .. } => {
            visit_function_ref(callable, out);
            for operand in args {
                visit_function_ref(operand, out);
            }
        }
        MirInstKind::CallNative { func, args, .. } => {
            visit_function_ref(func, out);
            for operand in args {
                visit_function_ref(operand, out);
            }
        }
        MirInstKind::CallMethod { object, args, .. } => {
            visit_function_ref(object, out);
            for operand in args {
                visit_function_ref(operand, out);
            }
        }
        MirInstKind::PropertyGet { object, .. } => visit_function_ref(object, out),
        MirInstKind::PropertySet { object, value, .. } => {
            visit_function_ref(object, out);
            visit_function_ref(value, out);
        }
        MirInstKind::IndexGet { object, index, .. } => {
            visit_function_ref(object, out);
            visit_function_ref(index, out);
        }
        MirInstKind::IndexSet {
            object,
            index,
            value,
        } => {
            visit_function_ref(object, out);
            visit_function_ref(index, out);
            visit_function_ref(value, out);
        }
        MirInstKind::ArrayPush { array, value } => {
            visit_function_ref(array, out);
            visit_function_ref(value, out);
        }
        MirInstKind::MakeSlice { object, range, .. } => {
            visit_function_ref(object, out);
            visit_function_ref(range, out);
        }
        MirInstKind::MakeStructField { object, value, .. } => {
            visit_function_ref(object, out);
            visit_function_ref(value, out);
        }
        MirInstKind::MakeEnum { fields, .. } => {
            for operand in fields {
                visit_function_ref(operand, out);
            }
        }
        MirInstKind::TypeTag { object, .. } => visit_function_ref(object, out),
        MirInstKind::EnumField { object, .. } => visit_function_ref(object, out),
        MirInstKind::MakeRange { begin, end, .. } => {
            if let Some(begin) = begin {
                visit_function_ref(begin, out);
            }
            if let Some(end) = end {
                visit_function_ref(end, out);
            }
        }
        MirInstKind::MakeIterator { src, .. } => visit_function_ref(src, out),
        MirInstKind::IterateNext { iter, .. } => visit_function_ref(iter, out),
        _ => {}
    }
}

fn collect_terminator_function_refs(term: &MirTerminator, out: &mut BTreeSet<MirFunctionId>) {
    match term {
        MirTerminator::Jump { args, .. } => {
            for operand in args {
                visit_function_ref(operand, out);
            }
        }
        MirTerminator::BrIf {
            cond,
            true_args,
            false_args,
            ..
        } => {
            visit_function_ref(cond, out);
            for operand in true_args {
                visit_function_ref(operand, out);
            }
            for operand in false_args {
                visit_function_ref(operand, out);
            }
        }
        MirTerminator::Return { value: Some(value) } => {
            visit_function_ref(value, out);
        }
        _ => {}
    }
}

#[cfg(test)]
mod tests {
    use super::super::builder::{InstBuilder, MirBuilder};
    use super::super::inst::MirBinaryOp;
    use super::super::module::MirConstant;
    use super::*;

    #[test]
    fn ssa_renames_reassigned_variable_and_adds_loop_phi() {
        // 构造一个 pre-SSA MIR：entry 定义 x=0；loop header 使用 x 与 i；
        // 循环体 x=x+1 后跳回 header；最终返回 x。
        let mut module = MirModule::new();
        let mut func = MirFunction::new(MirFunctionId::new(0), Some("main".into()), 0);
        {
            let mut builder = MirBuilder::new(&mut module, &mut func);
            let entry = builder.create_block("entry");
            let header = builder.create_block("header");
            let body = builder.create_block("body");
            let exit = builder.create_block("exit");
            builder.set_entry(entry);

            builder.switch_to_block(entry);
            let x0 = builder.alloc();
            let zero = builder.constant_operand(MirConstant::Int(0));
            builder.assign(x0, zero);
            let i0 = builder.alloc();
            let zero2 = builder.constant_operand(MirConstant::Int(0));
            builder.assign(i0, zero2);
            builder.jump(header);

            builder.switch_to_block(header);
            let three = builder.constant_operand(MirConstant::Int(3));
            let cond = builder.binop(MirBinaryOp::Less, i0, three);
            // 下一次 iteration 修改 i 的版本；这里临时使用 i0 做条件（会由 SSA 修正）
            builder.br_if(cond, body, exit);

            builder.switch_to_block(body);
            let one = builder.constant_operand(MirConstant::Int(1));
            let next = builder.binop(MirBinaryOp::Add, x0, one);
            builder.assign(x0, next);
            builder.jump(header);

            builder.switch_to_block(exit);
            builder.return_(Some(x0));
        }
        assert!(convert_function_to_ssa(&mut func).is_ok());
        // 循环汇合点应产生 block params（x 或 i）
        assert!(!func.blocks[1].params.is_empty());
    }

    #[test]
    fn partially_defined_variable_is_reported_as_ssa_error() {
        let mut module = MirModule::new();
        let mut func = MirFunction::new(MirFunctionId::new(0), Some("main".into()), 0);
        let x;
        {
            let mut builder = MirBuilder::new(&mut module, &mut func);
            let entry = builder.create_block("entry");
            let then_block = builder.create_block("then");
            let else_block = builder.create_block("else");
            let merge = builder.create_block("merge");
            builder.set_entry(entry);
            builder.switch_to_block(entry);
            let cond = builder.constant_operand(MirConstant::Bool(true));
            builder.br_if(cond, then_block, else_block);

            builder.switch_to_block(then_block);
            x = builder.alloc();
            let one = builder.constant_operand(MirConstant::Int(1));
            builder.assign(x, one);
            builder.jump(merge);

            builder.switch_to_block(else_block);
            builder.jump(merge);

            builder.switch_to_block(merge);
            builder.return_(Some(x));
        }
        let err = convert_function_to_ssa(&mut func).expect_err("partial definition must fail");
        assert!(
            err.message.contains("not defined on all paths"),
            "unexpected error: {err}"
        );
    }
}
