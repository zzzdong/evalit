use petgraph::{algo::dominators::Dominators, graph::NodeIndex};

use std::collections::{BTreeMap, BTreeSet};

use crate::compiler::ir::instruction::Variable;
use crate::compiler::ir::{BlockId, ControlFlowGraph, Instruction, Value};

/// 变量版本栈，用于SSA重命名
/// 键：原始变量ID，值：版本栈（栈顶是当前活跃版本）
type VersionStack = BTreeMap<Variable, Vec<Variable>>;

/// 记录每个块中每个原始变量的最终版本
/// 用于在重命名后查找正确的变量版本
type BlockVarVersions = BTreeMap<BlockId, BTreeMap<Variable, Variable>>;

#[derive(Debug)]
struct VariableInfo {
    defs: Vec<(BlockId, usize)>, // 写点
    uses: Vec<(BlockId, usize)>, // 读点
}

impl VariableInfo {
    pub fn new() -> Self {
        Self {
            defs: Vec::new(),
            uses: Vec::new(),
        }
    }
}

pub struct SSABuilder<'a> {
    cfg: &'a mut ControlFlowGraph,
    dominators: Dominators<NodeIndex>,
}

impl<'a> SSABuilder<'a> {
    pub fn new(cfg: &'a mut ControlFlowGraph) -> Self {
        let dominators = cfg.dominators();
        Self { cfg, dominators }
    }

    /// 完整的SSA转换流程
    pub fn convert_to_ssa(&mut self) {
        // 1. 收集变量的定义和使用信息
        let var_info = self.collect_var_def_and_use();

        // 2. 计算支配边界
        let dominance_frontier = self.cfg.dominance_frontier(&self.dominators);

        // 3. 确定Phi节点位置
        let mut phi_placements = self.determine_phi_nodes(&var_info, &dominance_frontier);

        // 3.5 剪掉「变量在该块入口已经是死的」的 phi 放置点（pruned SSA）
        self.prune_dead_phi_placements(&mut phi_placements);

        // 4. 添加Phi块参数
        self.add_phi_parameters(&phi_placements);

        // 5. 变量重命名，并记录每个块中每个原始变量的最终版本
        let block_var_versions = self.rename_variables(&var_info);

        // 6. 处理跳转参数（在重命名之后，使用重命名后的变量）
        self.handle_jump_args(&phi_placements, &block_var_versions);
    }

    /// 收集所有变量的定义和使用点
    fn collect_var_def_and_use(&self) -> BTreeMap<Variable, VariableInfo> {
        let mut map = BTreeMap::new();

        for block in self.cfg.blocks() {
            for (idx, inst) in block.instructions().iter().enumerate() {
                let (defined, used) = inst.defined_and_used_vars();

                for var in defined {
                    map.entry(var)
                        .or_insert_with(VariableInfo::new)
                        .defs
                        .push((block.id(), idx));
                }

                for var in used {
                    map.entry(var)
                        .or_insert_with(VariableInfo::new)
                        .uses
                        .push((block.id(), idx));
                }
            }
        }

        map
    }

    /// 计算需要插入Phi节点的位置
    ///
    /// 这里的集合一律用有序容器：`HashSet` 的迭代顺序随进程哈希种子变化，会让
    /// worklist、块参数顺序乃至同一份源码生成的字节码在不同运行间不同。
    fn determine_phi_nodes(
        &self,
        var_info: &BTreeMap<Variable, VariableInfo>,
        dominance_frontier: &BTreeMap<BlockId, Vec<BlockId>>,
    ) -> BTreeMap<Variable, Vec<BlockId>> {
        let mut phi_placements: BTreeMap<Variable, Vec<BlockId>> = BTreeMap::new();

        for (var, info) in var_info {
            if info.defs.len() <= 1 {
                continue;
            }

            // 获取所有定义点所在的块
            let def_blocks: BTreeSet<BlockId> = info.defs.iter().map(|(block, _)| *block).collect();

            // 计算支配边界闭包
            let mut worklist: Vec<BlockId> = def_blocks.iter().copied().collect();
            let mut visited = BTreeSet::new();

            while let Some(block) = worklist.pop() {
                if let Some(df_blocks) = dominance_frontier.get(&block) {
                    for &df_block in df_blocks {
                        if !visited.contains(&df_block) {
                            visited.insert(df_block);
                            worklist.push(df_block);
                            phi_placements.entry(*var).or_default().push(df_block);
                        }
                    }
                }
            }

            // **新增：特别处理汇合块**
            // 获取变量的所有使用点
            let use_blocks: BTreeSet<BlockId> = info.uses.iter().map(|(block, _)| *block).collect();

            // 检查是否有多个定义流向同一个使用块
            for &use_block in &use_blocks {
                // 找到流向该使用块的所有前驱
                let predecessors = self.get_block_predecessors(use_block);

                // 检查哪些前驱块中有该变量的定义
                let preds_with_def: Vec<_> = predecessors
                    .iter()
                    .filter(|&&pred| {
                        def_blocks.contains(&pred)
                            || phi_placements
                                .get(var)
                                .is_some_and(|blocks| blocks.contains(&pred)) // 或者前驱块中有该变量的phi
                    })
                    .collect();

                // 如果有多个不同的定义流向这个使用块，就需要phi
                if preds_with_def.len() > 1 && !visited.contains(&use_block) {
                    visited.insert(use_block);
                    phi_placements.entry(*var).or_default().push(use_block);

                    // 将该使用块加入工作列表，因为它可能影响下游
                    worklist.push(use_block);
                }
            }
        }

        // 块参数顺序也钉死：phi 放置点按 BlockId 排序，不再受遍历顺序影响。
        for blocks in phi_placements.values_mut() {
            blocks.sort_unstable();
            blocks.dedup();
        }

        phi_placements
    }

    /// 剪掉「变量在该块入口已经是死的」的 phi 放置点（pruned SSA）。
    ///
    /// SSA 的 phi 实参必须由**每一条**入边各自提供。若某个前驱既没有定义
    /// 该变量、自己也没有对应的 phi，这条边就提供不出实参；
    /// `handle_jump_args` 里的 `filter_map` 会把这种实参悄悄丢掉，导致
    /// 入边实参个数与目标块参数个数不一致——参数保持旧值，运行期表现为
    /// 「值偶尔是错的」，极难定位。
    ///
    /// 典型触发场景：`for` 循环里嵌一个 `while`，`while` 的循环变量在
    /// 支配边界闭包传播下被放到了 `for` 头块，但该变量在头块里是死的
    /// （每轮都会被重新赋值），预前驱自然提供不出它。
    ///
    /// 判据用经典 pruned SSA：**变量在块入口必须是活的**（live-in）。
    /// 死变量不需要 phi —— 不同前驱传进来的值本来就一样。
    fn prune_dead_phi_placements(&self, phi_placements: &mut BTreeMap<Variable, Vec<BlockId>>) {
        let live_in = self.compute_liveness();
        for (var, blocks) in phi_placements.iter_mut() {
            blocks.retain(|block| live_in.get(block).is_some_and(|live| live.contains(var)));
        }
        phi_placements.retain(|_, blocks| !blocks.is_empty());
    }

    /// 活跃变量分析：计算每个块的 live-in 集合。
    ///
    /// 在**未插入 phi** 的原始 CFG 上计算（pruned SSA 的标准做法）：
    /// `live_in[B] = use[B] ∪ (live_out[B] - def[B])`，
    /// `live_out[B] = ∪_{S ∈ succ(B)} (live_in[S] - def[S])`。
    fn compute_liveness(&self) -> BTreeMap<BlockId, BTreeSet<Variable>> {
        // 每个块的 use（先使用后定义）与 def（定义过的变量）。
        let mut block_use: BTreeMap<BlockId, BTreeSet<Variable>> = BTreeMap::new();
        let mut block_def: BTreeMap<BlockId, BTreeSet<Variable>> = BTreeMap::new();

        for block in self.cfg.blocks() {
            let mut used: BTreeSet<Variable> = BTreeSet::new();
            let mut defined: BTreeSet<Variable> = BTreeSet::new();
            for inst in block.instructions() {
                let (defs, uses) = inst.defined_and_used_vars();
                for var in uses {
                    if !defined.contains(&var) {
                        used.insert(var);
                    }
                }
                for var in defs {
                    defined.insert(var);
                }
            }
            block_use.insert(block.id(), used);
            block_def.insert(block.id(), defined);
        }

        // 迭代到不动点。
        let mut live_in: BTreeMap<BlockId, BTreeSet<Variable>> = BTreeMap::new();
        loop {
            let mut changed = false;
            for block in self.cfg.blocks() {
                let id = block.id();
                let defs = &block_def[&id];

                let mut live_out: BTreeSet<Variable> = BTreeSet::new();
                for succ in self.cfg.get_successors(id) {
                    let succ_live = live_in.get(succ).cloned().unwrap_or_default();
                    for var in succ_live {
                        if !defs.contains(&var) {
                            live_out.insert(var);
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

    /// 为需要Phi节点的块添加块参数
    fn add_phi_parameters(&mut self, phi_placements: &BTreeMap<Variable, Vec<BlockId>>) {
        for (var, blocks) in phi_placements {
            for block_id in blocks {
                self.cfg.append_block_param(*block_id, *var);
            }
        }
    }

    /// 处理跳转参数：为跳转到需要Phi参数的块的前驱块添加参数
    fn handle_jump_args(
        &mut self,
        phi_placements: &BTreeMap<Variable, Vec<BlockId>>,
        block_var_versions: &BlockVarVersions,
    ) {
        // 建立块到其需要的Phi参数的映射
        let block_phi_vars: BTreeMap<BlockId, Vec<Variable>> = phi_placements
            .iter()
            .map(|(var, blocks)| blocks.iter().map(move |&block_id| (block_id, *var)))
            .fold(BTreeMap::new(), |mut acc, iter| {
                for (block_id, var) in iter {
                    acc.entry(block_id).or_default().push(var);
                }
                acc
            });

        // 为每个需要Phi的块处理其前驱块的跳转指令
        for (block_id, phi_vars) in &block_phi_vars {
            let predecessors = self.cfg.get_precedences(*block_id).clone();
            // 必须与 add_phi_parameters 追加块参数的顺序一致（按 Variable id 升序），
            // 否则 args 与 params 会错位。
            let mut sorted_vars = phi_vars.clone();
            sorted_vars.sort_unstable();
            sorted_vars.dedup();

            for pred_block_id in predecessors {
                // 获取前驱块中原始变量的最终版本
                let arg_values: Vec<Variable> = sorted_vars
                    .iter()
                    .filter_map(|phi_var| {
                        block_var_versions
                            .get(&pred_block_id)
                            .and_then(|pred_vars| pred_vars.get(phi_var).copied())
                    })
                    .collect();

                // 在前驱块的跳转指令中添加参数
                self.add_jump_arguments(pred_block_id, *block_id, &arg_values);
            }
        }
    }

    /// 为指定前驱块的跳转到目标块的指令添加参数
    fn add_jump_arguments(
        &mut self,
        pred_block_id: BlockId,
        target_block_id: BlockId,
        arg_values: &[Variable],
    ) {
        if let Some(pred_block) = self.cfg.get_block_mut(pred_block_id) {
            for inst in pred_block.instructions_mut().iter_mut() {
                match inst {
                    Instruction::Jump { dst, args } if dst.to_block() == target_block_id => {
                        args.extend(arg_values.iter().map(|&arg| Value::Variable(arg)));
                    }
                    Instruction::BrIf {
                        true_blk,
                        false_blk,
                        true_args,
                        false_args,
                        ..
                    } if true_blk.to_block() == target_block_id
                        || false_blk.to_block() == target_block_id =>
                    {
                        if true_blk.to_block() == target_block_id {
                            true_args.extend(arg_values.iter().map(|&arg| Value::Variable(arg)));
                        } else {
                            false_args.extend(arg_values.iter().map(|&arg| Value::Variable(arg)));
                        }
                    }
                    _ => {}
                }
            }
        }
    }

    /// 获取块的前驱
    fn get_block_predecessors(&self, block_id: BlockId) -> &Vec<BlockId> {
        self.cfg.get_precedences(block_id)
    }

    /// 执行SSA重命名算法
    fn rename_variables(
        &mut self,
        var_info: &BTreeMap<Variable, VariableInfo>,
    ) -> BlockVarVersions {
        let mut stacks: VersionStack = BTreeMap::new();
        let mut block_var_versions: BlockVarVersions = BTreeMap::new();

        // 从入口块开始遍历支配树
        let entry = self.cfg.entry().unwrap();
        self.rename_variables_in_block(entry, &mut stacks, var_info, &mut block_var_versions);

        block_var_versions
    }

    /// 重命名指定块及其子树中的变量
    fn rename_variables_in_block(
        &mut self,
        block_id: BlockId,
        stacks: &mut VersionStack,
        var_info: &BTreeMap<Variable, VariableInfo>,
        block_var_versions: &mut BlockVarVersions,
    ) {
        // 保存进入此块前的栈快照（用于在处理完所有子节点后恢复）
        let initial_snapshot: BTreeMap<Variable, Vec<Variable>> = stacks
            .iter()
            .map(|(var_id, stack)| (*var_id, stack.clone()))
            .collect();

        // 处理块参数（Phi参数）
        self.process_block_parameters(block_id, stacks);

        // 处理块内指令
        self.process_block_instructions(block_id, stacks);

        // 记录此块中每个原始变量的最终版本
        self.record_block_final_versions(block_id, stacks, block_var_versions);

        // 递归处理支配树中的子节点（确保子节点间状态隔离）
        self.process_child_blocks(block_id, stacks, var_info, block_var_versions);

        // 恢复进入此块前的栈状态
        *stacks = initial_snapshot;
    }

    /// 处理块参数（Phi参数）：创建新版本并更新块参数引用
    fn process_block_parameters(&mut self, block_id: BlockId, stacks: &mut VersionStack) {
        let param_var_ids: Vec<Variable> = self.cfg.get_block_params(block_id);

        // 为每个phi参数创建新版本
        let mut new_versions: BTreeMap<Variable, Variable> = BTreeMap::new();
        for var_id in &param_var_ids {
            let new_version = self.cfg.create_variable();
            let new_var_id = new_version.to_variable();
            new_versions.insert(*var_id, new_var_id);
        }

        // 更新块参数引用（将参数中的原始变量ID替换为新版本）
        {
            let block = self.cfg.get_block_mut(block_id).unwrap();
            for param in block.params_mut().iter_mut() {
                if let Some(new_version) = new_versions.get(param) {
                    *param = *new_version;
                }
            }
        }

        // 将新的phi参数版本压入栈中
        for (var_id, new_var_id) in new_versions {
            stacks.entry(var_id).or_default().push(new_var_id);
        }
    }

    /// 处理块内指令：重命名并更新变量栈
    fn process_block_instructions(&mut self, block_id: BlockId, stacks: &mut VersionStack) {
        let block = self.cfg.get_block_mut(block_id).unwrap();
        let mut instructions: Vec<Instruction> = block.instructions_mut().drain(..).collect();

        for inst in instructions.iter_mut() {
            let (defined, _) = inst.defined_and_used_vars();

            // 为定义创建新版本（先不压栈）
            let mut new_versions = BTreeMap::new();
            for var in &defined {
                let new_ver = self.cfg.create_variable().to_variable();
                new_versions.insert(*var, Value::Variable(new_ver));
            }

            // 重命名指令（使用点使用当前栈，定义点使用新版本）
            SSABuilder::rename_instruction(inst, &new_versions, stacks);

            // 将新定义的变量版本压栈
            for var in &defined {
                if let Some(new_ver) = new_versions.get(var)
                    && let Value::Variable(var_id) = new_ver
                {
                    stacks.entry(*var).or_default().push(*var_id);
                }
            }

            // 如果本条是 Jump/BrIf，立即回退它的 def （如果它定义了变量）
            if matches!(inst, Instruction::Jump { .. } | Instruction::BrIf { .. }) {
                for var in defined {
                    if let Some(stack) = stacks.get_mut(&var) {
                        stack.pop(); // 弹出jump/brif定义的变量
                    }
                }
            }
        }

        // 将处理后的指令放回块中
        let block = self.cfg.get_block_mut(block_id).unwrap();
        *block.instructions_mut() = instructions;
    }

    /// 记录此块中每个原始变量的最终版本
    fn record_block_final_versions(
        &self,
        block_id: BlockId,
        stacks: &VersionStack,
        block_var_versions: &mut BlockVarVersions,
    ) {
        for (var_id, stack) in stacks.iter() {
            if let Some(&current_version) = stack.last() {
                block_var_versions
                    .entry(block_id)
                    .or_default()
                    .insert(*var_id, current_version);
            }
        }
    }

    /// 递归处理支配树中的子节点，确保子节点间状态隔离
    fn process_child_blocks(
        &mut self,
        block_id: BlockId,
        stacks: &mut VersionStack,
        var_info: &BTreeMap<Variable, VariableInfo>,
        block_var_versions: &mut BlockVarVersions,
    ) {
        let block_node = self.cfg.graph_node(block_id);

        // 收集所有子节点
        let child_nodes: Vec<_> = self
            .cfg
            .graph_node_indices()
            .iter()
            .cloned()
            .filter(|node| self.dominators.immediate_dominator(*node) == Some(block_node))
            .collect();

        // 为每个子节点处理，确保状态隔离
        for child_node in child_nodes {
            let child_block_id = self.cfg.graph_node_weight(child_node);

            // 保存当前状态
            let child_snapshot: BTreeMap<Variable, Vec<Variable>> = stacks
                .iter()
                .map(|(var_id, stack)| (*var_id, stack.clone()))
                .collect();

            // 处理子节点
            self.rename_variables_in_block(child_block_id, stacks, var_info, block_var_versions);

            // 恢复状态以处理下一个子节点
            *stacks = child_snapshot;
        }
    }

    /// 重命名指令中的变量引用
    fn rename_instruction(
        inst: &mut Instruction,
        new_versions: &BTreeMap<Variable, Value>,
        stacks: &VersionStack,
    ) {
        match inst {
            Instruction::LoadArg { dst, .. } => {
                SSABuilder::rename_definition(dst, new_versions);
            }
            Instruction::LoadConst { dst, .. } => {
                SSABuilder::rename_definition(dst, new_versions);
            }
            Instruction::LoadEnv { dst, .. } => {
                SSABuilder::rename_definition(dst, new_versions);
            }
            Instruction::LoadCapture { dst, .. } => {
                SSABuilder::rename_definition(dst, new_versions);
            }
            Instruction::MakeClosure { dst, captures, .. } => {
                SSABuilder::rename_definition(dst, new_versions);
                for capture in captures.iter_mut() {
                    SSABuilder::rename_use(capture, stacks);
                }
            }
            Instruction::Move { dst, src } => {
                SSABuilder::rename_definition(dst, new_versions);
                SSABuilder::rename_use(src, stacks);
            }
            Instruction::UnaryOp { dst, src, .. } => {
                SSABuilder::rename_definition(dst, new_versions);
                SSABuilder::rename_use(src, stacks);
            }
            Instruction::BinaryOp { dst, lhs, rhs, .. } => {
                SSABuilder::rename_definition(dst, new_versions);
                SSABuilder::rename_use(lhs, stacks);
                SSABuilder::rename_use(rhs, stacks);
            }
            Instruction::Await { promise, dst } => {
                SSABuilder::rename_definition(dst, new_versions);
                SSABuilder::rename_use(promise, stacks);
            }
            Instruction::Call { func, args, result } => {
                SSABuilder::rename_definition(result, new_versions);
                SSABuilder::rename_use(func, stacks);
                for arg in args.iter_mut() {
                    SSABuilder::rename_use(arg, stacks);
                }
            }
            Instruction::CallEx {
                callable,
                args,
                result,
            } => {
                SSABuilder::rename_definition(result, new_versions);
                SSABuilder::rename_use(callable, stacks);
                for arg in args.iter_mut() {
                    SSABuilder::rename_use(arg, stacks);
                }
            }
            Instruction::CallNative { func, args, result } => {
                SSABuilder::rename_definition(result, new_versions);
                SSABuilder::rename_use(func, stacks);
                for arg in args.iter_mut() {
                    SSABuilder::rename_use(arg, stacks);
                }
            }
            Instruction::PropertyGet {
                dst,
                object,
                property,
            } => {
                SSABuilder::rename_definition(dst, new_versions);
                SSABuilder::rename_use(object, stacks);
                SSABuilder::rename_use(property, stacks);
            }
            Instruction::PropertySet {
                object,
                property,
                value,
            } => {
                SSABuilder::rename_use(object, stacks);
                SSABuilder::rename_use(property, stacks);
                SSABuilder::rename_use(value, stacks);
            }
            Instruction::MethodCall {
                object,
                target: _,
                args,
                result,
            } => {
                SSABuilder::rename_definition(result, new_versions);
                SSABuilder::rename_use(object, stacks);
                for arg in args.iter_mut() {
                    SSABuilder::rename_use(arg, stacks);
                }
            }
            Instruction::Return { value } => {
                if let Some(val) = value {
                    SSABuilder::rename_use(val, stacks);
                }
            }
            Instruction::Jump { dst, args } => {
                SSABuilder::rename_use(dst, stacks);
                for arg in args.iter_mut() {
                    SSABuilder::rename_use(arg, stacks);
                }
            }
            Instruction::BrIf {
                condition,
                true_blk,
                false_blk,
                true_args,
                false_args,
            } => {
                SSABuilder::rename_use(condition, stacks);
                SSABuilder::rename_use(true_blk, stacks);
                SSABuilder::rename_use(false_blk, stacks);
                for arg in true_args.iter_mut() {
                    SSABuilder::rename_use(arg, stacks);
                }
                for arg in false_args.iter_mut() {
                    SSABuilder::rename_use(arg, stacks);
                }
            }
            Instruction::MakeIterator { src, dst } => {
                SSABuilder::rename_definition(dst, new_versions);
                SSABuilder::rename_use(src, stacks);
            }
            Instruction::IterateNext {
                iter,
                item,
                has_next,
            } => {
                SSABuilder::rename_definition(item, new_versions);
                SSABuilder::rename_definition(has_next, new_versions);
                SSABuilder::rename_use(iter, stacks);
            }
            Instruction::MakeRange {
                begin, end, result, ..
            } => {
                SSABuilder::rename_definition(result, new_versions);
                if let Some(b) = begin {
                    SSABuilder::rename_use(b, stacks);
                }
                if let Some(e) = end {
                    SSABuilder::rename_use(e, stacks);
                }
            }
            Instruction::MakeArray { dst } => {
                SSABuilder::rename_definition(dst, new_versions);
            }
            Instruction::ArrayPush { array, value } => {
                SSABuilder::rename_use(array, stacks);
                SSABuilder::rename_use(value, stacks);
            }
            Instruction::MakeMap { dst } => {
                SSABuilder::rename_definition(dst, new_versions);
            }
            Instruction::MakeTable { dst } => {
                SSABuilder::rename_definition(dst, new_versions);
            }
            Instruction::IndexGet { dst, object, index } => {
                SSABuilder::rename_definition(dst, new_versions);
                SSABuilder::rename_use(object, stacks);
                SSABuilder::rename_use(index, stacks);
            }
            Instruction::IndexSet {
                object,
                index,
                value,
            } => {
                SSABuilder::rename_use(object, stacks);
                SSABuilder::rename_use(index, stacks);
                SSABuilder::rename_use(value, stacks);
            }
            Instruction::MakeSlice { dst, object, range } => {
                SSABuilder::rename_definition(dst, new_versions);
                SSABuilder::rename_use(object, stacks);
                SSABuilder::rename_use(range, stacks);
            }
            Instruction::MakeStruct { dst, name } => {
                SSABuilder::rename_definition(dst, new_versions);
                SSABuilder::rename_use(name, stacks);
            }
            Instruction::MakeStructField {
                object,
                field,
                value,
            } => {
                SSABuilder::rename_use(object, stacks);
                SSABuilder::rename_use(field, stacks);
                SSABuilder::rename_use(value, stacks);
            }
            Instruction::MakeEnum { dst, tag, fields } => {
                SSABuilder::rename_definition(dst, new_versions);
                SSABuilder::rename_use(tag, stacks);
                for field in fields.iter_mut() {
                    SSABuilder::rename_use(field, stacks);
                }
            }
            Instruction::TypeTag { dst, object } => {
                SSABuilder::rename_definition(dst, new_versions);
                SSABuilder::rename_use(object, stacks);
            }
            Instruction::EnumField { dst, object, .. } => {
                SSABuilder::rename_definition(dst, new_versions);
                SSABuilder::rename_use(object, stacks);
            }
            Instruction::Trap { message } => {
                SSABuilder::rename_use(message, stacks);
            }
            Instruction::Halt => {}
        }
    }

    /// 重命名定义点：使用预创建的新版本
    fn rename_definition(var: &mut Value, new_versions: &BTreeMap<Variable, Value>) {
        if let Value::Variable(var_id) = var
            && let Some(new_version) = new_versions.get(var_id)
        {
            *var = *new_version;
        }
    }

    /// 重命名使用点：从栈顶获取当前版本
    fn rename_use(var: &mut Value, stacks: &VersionStack) {
        if let Value::Variable(var_id) = var
            && let Some(stack) = stacks.get(var_id)
            && let Some(current_version) = stack.last()
        {
            *var = Value::Variable(*current_version);
        }
        // 如果栈为空，说明变量未定义，保持原样（可能会在后端报错）
    }
}
