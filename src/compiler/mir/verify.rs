//! MIR 验证器：在 lowering 后、每个 MIR pass 后、以及后端消费前运行。
//!
//! 覆盖：
//! - 模块结构：main 存在、函数 id 唯一且与下标一致；
//! - 函数结构：块 id 唯一且与下标一致、entry 合法、参数个数与签名一致；
//! - SSA：每个值唯一一次定义，所有使用都有定义且定义支配使用；
//! - 控制流：终结符目标存在，块参数与前驱实参数量一致；
//! - 引用：常量/函数/块/内建方法引用在范围内，名字类常量必须是 String；
//! - 调用：直接调用参数个数与目标签名一致；
//! - Effects：声明为 pure 的指令不得带副作用；
//! - flags：函数体含 Await 时 `has_await` 必须为 true。

use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::fmt;

use crate::runtime::vm::builtin::BuiltinMethod;

use super::ids::{MirBlockId, MirConstantId, MirFunctionId, MirValueId};
use super::inst::{
    MirInst, MirInstKind, MirMethodTarget, MirOperand, MirTerminator, mir_inst_defs, mir_inst_uses,
    mir_terminator_uses_vec,
};
use super::module::{MirBlock, MirConstant, MirFunction, MirModule};

/// MIR 验证错误。
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MirVerifyError {
    MissingMainFunction,
    DuplicateFunctionId {
        id: u32,
    },
    FunctionIndexMismatch {
        id: u32,
        index: usize,
    },
    DuplicateBlockId {
        function: u32,
        block: u32,
    },
    BlockIndexMismatch {
        function: u32,
        block: u32,
        index: usize,
    },
    InvalidEntryBlock {
        function: u32,
        block: u32,
    },
    DuplicateValueDefinition {
        function: u32,
        block: u32,
        value: u32,
        kind: String,
    },
    UndefinedValue {
        function: u32,
        block: u32,
        value: u32,
    },
    PhiArgumentMismatch {
        function: u32,
        block: u32,
        expected: usize,
        got: usize,
        from: u32,
    },
    InvalidBlockRef {
        function: u32,
        block: u32,
        target: u32,
    },
    InvalidConstantRef {
        function: u32,
        block: u32,
        constant: u32,
        len: usize,
    },
    InvalidConstantKind {
        function: u32,
        block: u32,
        constant: u32,
        expected: &'static str,
    },
    InvalidEnvSlot {
        function: u32,
        block: u32,
        slot: usize,
        len: usize,
    },
    InvalidStructLayout {
        function: u32,
        block: u32,
        layout: u32,
        len: usize,
    },
    InvalidStructSlot {
        function: u32,
        block: u32,
        layout: u32,
        slot: usize,
        len: usize,
    },
    InvalidFunctionRef {
        function: u32,
        block: u32,
        func: u32,
        len: usize,
    },
    InvalidBuiltinMethod {
        function: u32,
        block: u32,
        method: u32,
    },
    InvalidEffects {
        function: u32,
        block: u32,
        inst_index: usize,
    },
    /// 指令声明的 effects 没有覆盖该指令语义要求的下界（例如 call 必须 may_throw/may_gc）。
    InsufficientEffects {
        function: u32,
        block: u32,
        inst_index: usize,
        missing: &'static str,
    },
    /// `LoadArg` 只能出现在入口块。
    LoadArgOutsideEntry {
        function: u32,
        block: u32,
        inst_index: usize,
    },
    /// `LoadArg` 的 index 超出函数参数个数。
    LoadArgIndexOutOfRange {
        function: u32,
        block: u32,
        inst_index: usize,
        index: usize,
        param_count: usize,
    },
    /// 入口块有前驱（例如循环跳回入口）。
    EntryBlockHasPredecessors {
        function: u32,
        block: u32,
        from: u32,
    },
    /// 入口块不应带块参数（函数参数通过 `LoadArg` 获取）。
    EntryBlockHasParams {
        function: u32,
        block: u32,
        params: usize,
    },
    /// 边实参在顺序写目标块参数槽时会发生覆盖冲突（需要并行复制但后端不支持）。
    EdgeParallelCopyConflict {
        function: u32,
        from: u32,
        target: u32,
        position: usize,
        source_position: usize,
        value: u32,
    },
    CallArgCountMismatch {
        function: u32,
        block: u32,
        func: u32,
        expected: usize,
        got: usize,
    },
    SignatureParamCountMismatch {
        function: u32,
        expected: usize,
        got: usize,
    },
    FlagMismatch {
        function: u32,
        flag: &'static str,
    },
}

impl fmt::Display for MirVerifyError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            MirVerifyError::MissingMainFunction => {
                write!(f, "MIR verify: missing main function")
            }
            MirVerifyError::DuplicateFunctionId { id } => {
                write!(f, "MIR verify: duplicate function id {id}")
            }
            MirVerifyError::FunctionIndexMismatch { id, index } => write!(
                f,
                "MIR verify: function {id} at index {index}, id/index mismatch"
            ),
            MirVerifyError::DuplicateBlockId { function, block } => write!(
                f,
                "MIR verify: function {function}: duplicate block id {block}"
            ),
            MirVerifyError::BlockIndexMismatch {
                function,
                block,
                index,
            } => write!(
                f,
                "MIR verify: function {function}: block {block} at index {index}, id/index mismatch"
            ),
            MirVerifyError::InvalidEntryBlock { function, block } => write!(
                f,
                "MIR verify: function {function}: invalid entry block {block}"
            ),
            MirVerifyError::DuplicateValueDefinition {
                function,
                block,
                value,
                kind,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: duplicate definition of value {value} ({kind})"
            ),
            MirVerifyError::UndefinedValue {
                function,
                block,
                value,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: use of undefined/undominated value {value}"
            ),
            MirVerifyError::PhiArgumentMismatch {
                function,
                block,
                expected,
                got,
                from,
            } => write!(
                f,
                "MIR verify: function {function}: block {block} expects {expected} phi arguments from block {from}, got {got}"
            ),
            MirVerifyError::InvalidBlockRef {
                function,
                block,
                target,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: invalid block reference {target}"
            ),
            MirVerifyError::InvalidConstantRef {
                function,
                block,
                constant,
                len,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: constant reference {constant} out of range (len {len})"
            ),
            MirVerifyError::InvalidConstantKind {
                function,
                block,
                constant,
                expected,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: constant {constant} must be {expected}"
            ),
            MirVerifyError::InvalidEnvSlot {
                function,
                block,
                slot,
                len,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: env slot {slot} is outside env_names (len {len})"
            ),
            MirVerifyError::InvalidStructLayout {
                function,
                block,
                layout,
                len,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: struct layout {layout} is outside struct_layouts (len {len})"
            ),
            MirVerifyError::InvalidStructSlot {
                function,
                block,
                layout,
                slot,
                len,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: field slot {slot} is outside layout {layout} (fields {len})"
            ),
            MirVerifyError::InvalidFunctionRef {
                function,
                block,
                func,
                len,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: function reference {func} out of range (len {len})"
            ),
            MirVerifyError::InvalidBuiltinMethod {
                function,
                block,
                method,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: invalid builtin method id {method}"
            ),
            MirVerifyError::InvalidEffects {
                function,
                block,
                inst_index,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: invalid effects on instruction {inst_index}"
            ),
            MirVerifyError::InsufficientEffects {
                function,
                block,
                inst_index,
                missing,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: instruction {inst_index} must declare `{missing}`"
            ),
            MirVerifyError::LoadArgOutsideEntry {
                function,
                block,
                inst_index,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: load_arg at instruction {inst_index} outside entry block"
            ),
            MirVerifyError::LoadArgIndexOutOfRange {
                function,
                block,
                inst_index,
                index,
                param_count,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: load_arg at instruction {inst_index} uses index {index}, but function has {param_count} params"
            ),
            MirVerifyError::EntryBlockHasPredecessors {
                function,
                block,
                from,
            } => write!(
                f,
                "MIR verify: function {function}: entry block {block} has predecessor block {from}"
            ),
            MirVerifyError::EntryBlockHasParams {
                function,
                block,
                params,
            } => write!(
                f,
                "MIR verify: function {function}: entry block {block} must not have block params (got {params})"
            ),
            MirVerifyError::EdgeParallelCopyConflict {
                function,
                from,
                target,
                position,
                source_position,
                value,
            } => write!(
                f,
                "MIR verify: function {function}: edge {from} -> {target} writes value {value} at position {position}, but that value is target block param {source_position} which is overwritten earlier (parallel-copy conflict)"
            ),
            MirVerifyError::CallArgCountMismatch {
                function,
                block,
                func,
                expected,
                got,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: call to function {func} expects {expected} args, got {got}"
            ),
            MirVerifyError::SignatureParamCountMismatch {
                function,
                expected,
                got,
            } => write!(
                f,
                "MIR verify: function {function}: signature expects {expected} params, got {got}"
            ),
            MirVerifyError::FlagMismatch { function, flag } => write!(
                f,
                "MIR verify: function {function}: flag `{flag}` is not set but required by body"
            ),
        }
    }
}

pub type MirVerifyResult = Result<(), MirVerifyError>;

/// 对 MIR 模块做静态验证。
pub fn verify_mir(module: &MirModule) -> MirVerifyResult {
    verify_module(module)
}

fn verify_module(module: &MirModule) -> MirVerifyResult {
    if module.get_function(module.main).is_none() {
        return Err(MirVerifyError::MissingMainFunction);
    }

    let mut seen_ids: BTreeSet<u32> = BTreeSet::new();
    for function in &module.functions {
        if !seen_ids.insert(function.id.as_u32()) {
            return Err(MirVerifyError::DuplicateFunctionId {
                id: function.id.as_u32(),
            });
        }
    }

    for (index, function) in module.functions.iter().enumerate() {
        if function.id.as_usize() != index {
            return Err(MirVerifyError::FunctionIndexMismatch {
                id: function.id.as_u32(),
                index,
            });
        }
    }

    for function in &module.functions {
        verify_function(module, function)?;
    }

    Ok(())
}

#[derive(Debug, Clone, PartialEq, Eq)]
enum ValueDef {
    FunctionParam(usize),
    BlockParam(usize, usize),
    Instruction(usize, usize),
}

fn verify_function(module: &MirModule, function: &MirFunction) -> MirVerifyResult {
    let function_id = function.id.as_u32();

    // 1. 块 id 唯一且与下标一致。
    let mut block_index: BTreeMap<MirBlockId, usize> = BTreeMap::new();
    for (index, block) in function.blocks.iter().enumerate() {
        if block.id.as_usize() != index {
            return Err(MirVerifyError::BlockIndexMismatch {
                function: function_id,
                block: block.id.as_u32(),
                index,
            });
        }
        if block_index.insert(block.id, index).is_some() {
            return Err(MirVerifyError::DuplicateBlockId {
                function: function_id,
                block: block.id.as_u32(),
            });
        }
    }
    if !block_index.contains_key(&function.entry) {
        return Err(MirVerifyError::InvalidEntryBlock {
            function: function_id,
            block: function.entry.as_u32(),
        });
    }
    if function.params.len() != function.signature.param_count {
        return Err(MirVerifyError::SignatureParamCountMismatch {
            function: function_id,
            expected: function.signature.param_count,
            got: function.params.len(),
        });
    }

    // 入口块不变量：不允许有块参数，也不允许任何块跳回/跳入入口块。
    let entry_block = &function.blocks[function.entry.as_usize()];
    if !entry_block.params.is_empty() {
        return Err(MirVerifyError::EntryBlockHasParams {
            function: function_id,
            block: entry_block.id.as_u32(),
            params: entry_block.params.len(),
        });
    }
    for block in &function.blocks {
        let targets_entry = match &block.terminator {
            MirTerminator::Jump { target, .. } => *target == function.entry,
            MirTerminator::BrIf {
                true_block,
                false_block,
                ..
            } => *true_block == function.entry || *false_block == function.entry,
            _ => false,
        };
        if targets_entry {
            return Err(MirVerifyError::EntryBlockHasPredecessors {
                function: function_id,
                block: function.entry.as_u32(),
                from: block.id.as_u32(),
            });
        }
    }

    // 2. 收集所有值定义并检查唯一性。
    let mut value_defs: BTreeMap<MirValueId, ValueDef> = BTreeMap::new();
    for (block_index_value, block) in function.blocks.iter().enumerate() {
        for (param_index, param) in block.params.iter().enumerate() {
            if value_defs
                .insert(*param, ValueDef::BlockParam(block_index_value, param_index))
                .is_some()
            {
                return Err(MirVerifyError::DuplicateValueDefinition {
                    function: function_id,
                    block: block.id.as_u32(),
                    value: param.as_u32(),
                    kind: "block parameter".into(),
                });
            }
        }
        for (inst_index, inst) in block.insts.iter().enumerate() {
            for dst in mir_inst_defs(inst) {
                if value_defs
                    .insert(dst, ValueDef::Instruction(block_index_value, inst_index))
                    .is_some()
                {
                    return Err(MirVerifyError::DuplicateValueDefinition {
                        function: function_id,
                        block: block.id.as_u32(),
                        value: dst.as_u32(),
                        kind: "instruction result".into(),
                    });
                }
            }
        }
    }
    // 函数参数：若参数值由入口 LoadArg 指令定义（正常 lowering 路径），
    // 它是同一 SSA 定义的元数据别名，不重复登记；否则按函数参数定义登记
    // （兼容手工构造的 MIR 入口约定）。
    let mut seen_params: BTreeSet<MirValueId> = BTreeSet::new();
    for (index, param) in function.params.iter().enumerate() {
        if !seen_params.insert(*param) {
            return Err(MirVerifyError::DuplicateValueDefinition {
                function: function_id,
                block: function.entry.as_u32(),
                value: param.as_u32(),
                kind: "function parameter".into(),
            });
        }
        if value_defs.contains_key(param) {
            continue;
        }
        value_defs.insert(*param, ValueDef::FunctionParam(index));
    }

    // 3. 计算可达块与支配关系。
    let reachable = compute_reachable(function);
    let dominators = compute_dominators(function, &reachable);

    // 4. 逐块检查终结符、使用、引用、Effects。
    for block in &function.blocks {
        let block_idx = block_index[&block.id];
        let block_reachable = reachable.contains(&block.id);

        // 终止符目标与 phi 实参数量。
        verify_terminator_targets(function_id, function, &block_index, block)?;

        // 终结符使用值。
        let terminator_index = block.insts.len();
        for value in mir_terminator_uses_vec(&block.terminator) {
            check_value_use(
                function_id,
                block,
                block_idx,
                terminator_index,
                value,
                block_reachable,
                &value_defs,
                &dominators,
                &reachable,
                &function.blocks,
            )?;
        }
        check_terminator_refs(module, function, function_id, block)?;

        for (inst_index, inst) in block.insts.iter().enumerate() {
            for used in mir_inst_uses(inst) {
                check_value_use(
                    function_id,
                    block,
                    block_idx,
                    inst_index,
                    used,
                    block_reachable,
                    &value_defs,
                    &dominators,
                    &reachable,
                    &function.blocks,
                )?;
            }

            check_inst_refs(module, function, function_id, block, inst_index, inst)?;

            if inst.effects.is_pure
                && (inst.effects.may_throw || inst.effects.may_gc || inst.effects.may_suspend)
            {
                return Err(MirVerifyError::InvalidEffects {
                    function: function_id,
                    block: block.id.as_u32(),
                    inst_index,
                });
            }

            // Effects 下界：声明不能比指令语义更乐观。
            check_effects_lower_bound(function_id, block, inst_index, inst)?;

            // LoadArg 只允许在入口块，且 index 必须在参数范围内。
            if let MirInstKind::LoadArg { index, .. } = &inst.kind {
                if block.id != function.entry {
                    return Err(MirVerifyError::LoadArgOutsideEntry {
                        function: function_id,
                        block: block.id.as_u32(),
                        inst_index,
                    });
                }
                if *index >= function.signature.param_count {
                    return Err(MirVerifyError::LoadArgIndexOutOfRange {
                        function: function_id,
                        block: block.id.as_u32(),
                        inst_index,
                        index: *index,
                        param_count: function.signature.param_count,
                    });
                }
            }
        }
    }

    // 5. flags 一致性：函数体含 Await 时必须标记 has_await。
    let has_await_inst = function.blocks.iter().any(|block| {
        block
            .insts
            .iter()
            .any(|inst| matches!(inst.kind, MirInstKind::Await { .. }))
    });
    if has_await_inst && !function.flags.has_await {
        return Err(MirVerifyError::FlagMismatch {
            function: function_id,
            flag: "has_await",
        });
    }

    Ok(())
}

#[allow(clippy::too_many_arguments)]
fn check_value_use(
    function_id: u32,
    block: &MirBlock,
    use_block_idx: usize,
    use_inst_idx: usize,
    value: MirValueId,
    use_block_reachable: bool,
    value_defs: &BTreeMap<MirValueId, ValueDef>,
    dominators: &BTreeMap<MirBlockId, BTreeSet<MirBlockId>>,
    reachable: &BTreeSet<MirBlockId>,
    blocks: &[MirBlock],
) -> MirVerifyResult {
    let Some(def) = value_defs.get(&value) else {
        return Err(MirVerifyError::UndefinedValue {
            function: function_id,
            block: block.id.as_u32(),
            value: value.as_u32(),
        });
    };

    // 不可达块不做支配性要求（旧 lowering 可能保留被丢弃的死块），
    // 但仍要求值在模块内存在定义。
    if !use_block_reachable {
        return Ok(());
    }

    let undominated = || MirVerifyError::UndefinedValue {
        function: function_id,
        block: block.id.as_u32(),
        value: value.as_u32(),
    };

    match def {
        ValueDef::FunctionParam(_) => Ok(()),
        ValueDef::BlockParam(def_block_idx, _) => {
            if *def_block_idx == use_block_idx {
                return Ok(());
            }
            let def_block_id = blocks[*def_block_idx].id;
            if !reachable.contains(&def_block_id) {
                return Err(undominated());
            }
            if dominators
                .get(&block.id)
                .is_some_and(|set| set.contains(&def_block_id))
            {
                Ok(())
            } else {
                Err(undominated())
            }
        }
        ValueDef::Instruction(def_block_idx, def_inst_idx) => {
            if *def_block_idx == use_block_idx {
                if *def_inst_idx < use_inst_idx {
                    Ok(())
                } else {
                    Err(undominated())
                }
            } else {
                let def_block_id = blocks[*def_block_idx].id;
                if !reachable.contains(&def_block_id) {
                    return Err(undominated());
                }
                if dominators
                    .get(&block.id)
                    .is_some_and(|set| set.contains(&def_block_id))
                {
                    Ok(())
                } else {
                    Err(undominated())
                }
            }
        }
    }
}

fn compute_reachable(function: &MirFunction) -> BTreeSet<MirBlockId> {
    let mut reachable = BTreeSet::new();
    let mut queue = VecDeque::new();
    reachable.insert(function.entry);
    queue.push_back(function.entry);
    while let Some(id) = queue.pop_front() {
        let Some(block) = function.blocks.get(id.as_usize()) else {
            continue;
        };
        for succ in block.terminator.successors() {
            if reachable.insert(succ) {
                queue.push_back(succ);
            }
        }
    }
    reachable
}

fn compute_dominators(
    function: &MirFunction,
    reachable: &BTreeSet<MirBlockId>,
) -> BTreeMap<MirBlockId, BTreeSet<MirBlockId>> {
    // 前驱表（只计可达边）。
    let mut predecessors: BTreeMap<MirBlockId, BTreeSet<MirBlockId>> = BTreeMap::new();
    for &block_id in reachable {
        predecessors.entry(block_id).or_default();
    }
    for &block_id in reachable {
        let Some(block) = function.blocks.get(block_id.as_usize()) else {
            continue;
        };
        for succ in block.terminator.successors() {
            if reachable.contains(&succ) {
                predecessors.entry(succ).or_default().insert(block_id);
            }
        }
    }

    let mut dominators: BTreeMap<MirBlockId, BTreeSet<MirBlockId>> = BTreeMap::new();
    for &block_id in reachable {
        if block_id == function.entry {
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
            if block_id == function.entry {
                continue;
            }
            let preds = &predecessors[&block_id];
            let mut new_set: Option<BTreeSet<MirBlockId>> = None;
            for pred in preds {
                let pred_dom = &dominators[pred];
                match &mut new_set {
                    None => new_set = Some(pred_dom.clone()),
                    Some(set) => {
                        set.retain(|item| pred_dom.contains(item));
                    }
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

/// 指令语义要求的最小 effects 下界。
///
/// 优化 pass 依赖 effects 判断能否移动/删除/重排指令，因此声明必须覆盖真实副作用；
/// 下界取语义上的最小集合（例如 `PropertyGet` 可能触发宿主 getter 分配/报错，因此要求
/// `may_throw + may_gc`；纯算术/访问要求 `may_throw`；分配要求 `may_gc`；调用要求
/// `may_throw + may_gc`；`Await` 要求完整 `SUSPEND`）。
fn required_effects(kind: &MirInstKind) -> crate::compiler::mir::inst::Effects {
    use crate::compiler::mir::inst::Effects;
    match kind {
        MirInstKind::LoadArg { .. }
        | MirInstKind::LoadConst { .. }
        | MirInstKind::LoadCapture { .. }
        | MirInstKind::Move { .. }
        | MirInstKind::TypeTag { .. } => Effects::PURE,
        MirInstKind::LoadEnv { .. } | MirInstKind::LoadCurrentClosure { .. } => Effects::THROW,
        MirInstKind::MakeClosure { .. }
        | MirInstKind::MakeArray { .. }
        | MirInstKind::MakeMap { .. }
        | MirInstKind::MakeTable { .. }
        | MirInstKind::MakeStruct { .. }
        | MirInstKind::MakeEnum { .. } => Effects::GC,
        MirInstKind::Unary { .. }
        | MirInstKind::Binary { .. }
        | MirInstKind::ArrayPush { .. }
        | MirInstKind::MakeStructField { .. }
        | MirInstKind::FieldGet { .. }
        | MirInstKind::FieldSet { .. }
        | MirInstKind::EnumField { .. } => Effects::THROW,
        MirInstKind::CallDirect { .. }
        | MirInstKind::CallIndirect { .. }
        | MirInstKind::CallNative { .. }
        | MirInstKind::CallMethod { .. } => Effects::MAY_THROW_AND_GC,
        MirInstKind::PropertyGet { .. }
        | MirInstKind::PropertySet { .. }
        | MirInstKind::IndexGet { .. }
        | MirInstKind::IndexSet { .. }
        | MirInstKind::MakeSlice { .. }
        | MirInstKind::MakeRange { .. }
        | MirInstKind::MakeIterator { .. }
        | MirInstKind::IterateNext { .. } => Effects::MAY_THROW_AND_GC,
        MirInstKind::Await { .. } => Effects::SUSPEND,
    }
}

fn check_effects_lower_bound(
    function_id: u32,
    block: &MirBlock,
    inst_index: usize,
    inst: &MirInst,
) -> MirVerifyResult {
    let required = required_effects(&inst.kind);
    let missing = if required.may_throw && !inst.effects.may_throw {
        Some("may_throw")
    } else if required.may_gc && !inst.effects.may_gc {
        Some("may_gc")
    } else if required.may_suspend && !inst.effects.may_suspend {
        Some("may_suspend")
    } else {
        None
    };
    if let Some(missing) = missing {
        return Err(MirVerifyError::InsufficientEffects {
            function: function_id,
            block: block.id.as_u32(),
            inst_index,
            missing,
        });
    }
    Ok(())
}

/// 检查一条边上的 phi 实参在「按位置顺序写目标块参数槽」时是否安全。
///
/// 后端 `store_jump_args` 逐个把 arg_i 写入 param_i 的固定栈槽，不做临时寄存器
/// 轮换；若 `arg_i` 正好是目标块的 param_j 且 `j < i`，写 param_i 之前的步骤已经
/// 覆盖了 param_j 的槽位，会读到新值。要求 `j >= i`（自引用/前向引用安全）。
fn check_edge_parallel_copy(
    function_id: u32,
    from: &MirBlock,
    target: &MirBlock,
    args: &[MirOperand],
) -> MirVerifyResult {
    let param_positions: BTreeMap<MirValueId, usize> = target
        .params
        .iter()
        .enumerate()
        .map(|(position, value)| (*value, position))
        .collect();
    for (position, arg) in args.iter().enumerate() {
        let MirOperand::Value(value) = arg else {
            continue;
        };
        if let Some(&source_position) = param_positions.get(value)
            && source_position < position
        {
            return Err(MirVerifyError::EdgeParallelCopyConflict {
                function: function_id,
                from: from.id.as_u32(),
                target: target.id.as_u32(),
                position,
                source_position,
                value: value.as_u32(),
            });
        }
    }
    Ok(())
}

fn verify_terminator_targets(
    function_id: u32,
    function: &MirFunction,
    block_index: &BTreeMap<MirBlockId, usize>,
    block: &MirBlock,
) -> MirVerifyResult {
    match &block.terminator {
        MirTerminator::Jump { target, args } => {
            let target_block =
                check_block_target(function_id, function, block_index, block, *target)?;
            if target_block.params.len() != args.len() {
                return Err(MirVerifyError::PhiArgumentMismatch {
                    function: function_id,
                    block: target.as_u32(),
                    expected: target_block.params.len(),
                    got: args.len(),
                    from: block.id.as_u32(),
                });
            }
            check_edge_parallel_copy(function_id, block, target_block, args)?;
        }
        MirTerminator::BrIf {
            true_block,
            false_block,
            true_args,
            false_args,
            ..
        } => {
            let true_target =
                check_block_target(function_id, function, block_index, block, *true_block)?;
            let false_target =
                check_block_target(function_id, function, block_index, block, *false_block)?;
            if true_target.params.len() != true_args.len() {
                return Err(MirVerifyError::PhiArgumentMismatch {
                    function: function_id,
                    block: true_block.as_u32(),
                    expected: true_target.params.len(),
                    got: true_args.len(),
                    from: block.id.as_u32(),
                });
            }
            if false_target.params.len() != false_args.len() {
                return Err(MirVerifyError::PhiArgumentMismatch {
                    function: function_id,
                    block: false_block.as_u32(),
                    expected: false_target.params.len(),
                    got: false_args.len(),
                    from: block.id.as_u32(),
                });
            }
            check_edge_parallel_copy(function_id, block, true_target, true_args)?;
            check_edge_parallel_copy(function_id, block, false_target, false_args)?;
        }
        MirTerminator::Return { .. }
        | MirTerminator::Halt
        | MirTerminator::Trap { .. }
        | MirTerminator::Unreachable => {}
    }
    Ok(())
}

fn check_block_target<'a>(
    function_id: u32,
    function: &'a MirFunction,
    block_index: &BTreeMap<MirBlockId, usize>,
    block: &MirBlock,
    target: MirBlockId,
) -> Result<&'a MirBlock, MirVerifyError> {
    let Some(&index) = block_index.get(&target) else {
        return Err(MirVerifyError::InvalidBlockRef {
            function: function_id,
            block: block.id.as_u32(),
            target: target.as_u32(),
        });
    };
    function
        .blocks
        .get(index)
        .ok_or(MirVerifyError::InvalidBlockRef {
            function: function_id,
            block: block.id.as_u32(),
            target: target.as_u32(),
        })
}

fn check_struct_layout(
    module: &MirModule,
    function_id: u32,
    block: &MirBlock,
    layout: u32,
) -> MirVerifyResult {
    if layout as usize >= module.struct_layouts.len() {
        return Err(MirVerifyError::InvalidStructLayout {
            function: function_id,
            block: block.id.as_u32(),
            layout,
            len: module.struct_layouts.len(),
        });
    }
    Ok(())
}

fn check_struct_field(
    module: &MirModule,
    function_id: u32,
    block: &MirBlock,
    layout: u32,
    slot: usize,
) -> MirVerifyResult {
    check_struct_layout(module, function_id, block, layout)?;
    let fields = module.struct_layouts[layout as usize].fields.len();
    if slot >= fields {
        return Err(MirVerifyError::InvalidStructSlot {
            function: function_id,
            block: block.id.as_u32(),
            layout,
            slot,
            len: fields,
        });
    }
    Ok(())
}

fn constant_must_be_string(
    module: &MirModule,
    function_id: u32,
    block: &MirBlock,
    constant: MirConstantId,
) -> MirVerifyResult {
    let Some(value) = module.constants.get(constant.as_usize()) else {
        return Err(MirVerifyError::InvalidConstantRef {
            function: function_id,
            block: block.id.as_u32(),
            constant: constant.as_u32(),
            len: module.constants.len(),
        });
    };
    if !matches!(value, MirConstant::String(_)) {
        return Err(MirVerifyError::InvalidConstantKind {
            function: function_id,
            block: block.id.as_u32(),
            constant: constant.as_u32(),
            expected: "a string constant",
        });
    }
    Ok(())
}

fn check_constant_in_range(
    module: &MirModule,
    function_id: u32,
    block: &MirBlock,
    constant: MirConstantId,
) -> MirVerifyResult {
    if constant.as_usize() >= module.constants.len() {
        return Err(MirVerifyError::InvalidConstantRef {
            function: function_id,
            block: block.id.as_u32(),
            constant: constant.as_u32(),
            len: module.constants.len(),
        });
    }
    Ok(())
}

fn check_function_in_range(
    module: &MirModule,
    function_id: u32,
    block: &MirBlock,
    func: MirFunctionId,
) -> MirVerifyResult {
    if func.as_usize() >= module.functions.len() {
        return Err(MirVerifyError::InvalidFunctionRef {
            function: function_id,
            block: block.id.as_u32(),
            func: func.as_u32(),
            len: module.functions.len(),
        });
    }
    Ok(())
}

fn check_operand_refs(
    module: &MirModule,
    function_id: u32,
    block: &MirBlock,
    operand: &MirOperand,
) -> MirVerifyResult {
    match operand {
        MirOperand::Value(_) => {}
        MirOperand::Constant(constant) => {
            check_constant_in_range(module, function_id, block, *constant)?;
        }
        MirOperand::Function(func) => {
            check_function_in_range(module, function_id, block, *func)?;
        }
    }
    Ok(())
}

fn check_method_target(
    module: &MirModule,
    function_id: u32,
    block: &MirBlock,
    target: &MirMethodTarget,
) -> MirVerifyResult {
    match target {
        MirMethodTarget::Builtin(method) => {
            if BuiltinMethod::from_usize(*method as usize).is_none() {
                return Err(MirVerifyError::InvalidBuiltinMethod {
                    function: function_id,
                    block: block.id.as_u32(),
                    method: *method,
                });
            }
        }
        MirMethodTarget::Host(constant) => {
            constant_must_be_string(module, function_id, block, *constant)?;
        }
    }
    Ok(())
}

fn check_terminator_refs(
    module: &MirModule,
    function: &MirFunction,
    function_id: u32,
    block: &MirBlock,
) -> MirVerifyResult {
    match &block.terminator {
        MirTerminator::Jump { args, .. } => {
            for arg in args {
                check_operand_refs(module, function_id, block, arg)?;
            }
        }
        MirTerminator::BrIf {
            cond,
            true_args,
            false_args,
            ..
        } => {
            check_operand_refs(module, function_id, block, cond)?;
            for arg in true_args {
                check_operand_refs(module, function_id, block, arg)?;
            }
            for arg in false_args {
                check_operand_refs(module, function_id, block, arg)?;
            }
        }
        MirTerminator::Return { value } => {
            if let Some(value) = value {
                check_operand_refs(module, function_id, block, value)?;
            }
        }
        MirTerminator::Trap { message } => {
            constant_must_be_string(module, function_id, block, *message)?;
        }
        MirTerminator::Halt | MirTerminator::Unreachable => {}
    }
    let _ = function;
    Ok(())
}

fn check_inst_refs(
    module: &MirModule,
    function: &MirFunction,
    function_id: u32,
    block: &MirBlock,
    _inst_index: usize,
    inst: &MirInst,
) -> MirVerifyResult {
    let check_operand = |operand: &MirOperand| -> MirVerifyResult {
        check_operand_refs(module, function_id, block, operand)
    };

    match &inst.kind {
        MirInstKind::LoadArg { .. }
        | MirInstKind::MakeArray { .. }
        | MirInstKind::MakeMap { .. }
        | MirInstKind::MakeTable { .. } => {}
        MirInstKind::LoadConst { constant, .. } => {
            check_constant_in_range(module, function_id, block, *constant)?;
        }
        MirInstKind::LoadEnv { slot, .. } => {
            if *slot >= module.env_names.len() {
                return Err(MirVerifyError::InvalidEnvSlot {
                    function: function_id,
                    block: block.id.as_u32(),
                    slot: *slot,
                    len: module.env_names.len(),
                });
            }
        }
        MirInstKind::LoadCapture { .. } => {}
        MirInstKind::LoadCurrentClosure { .. } => {}
        MirInstKind::MakeClosure { func, captures, .. } => {
            check_function_in_range(module, function_id, block, *func)?;
            for capture in captures {
                check_operand(capture)?;
            }
        }
        MirInstKind::Move { src, .. } => check_operand(src)?,
        MirInstKind::Unary { src, .. } => check_operand(src)?,
        MirInstKind::Binary { lhs, rhs, .. } => {
            check_operand(lhs)?;
            check_operand(rhs)?;
        }
        MirInstKind::Await { promise, .. } => check_operand(promise)?,
        MirInstKind::CallDirect { func, args, .. } => {
            check_function_in_range(module, function_id, block, *func)?;
            let target = &module.functions[func.as_usize()];
            if target.signature.param_count != args.len() {
                return Err(MirVerifyError::CallArgCountMismatch {
                    function: function_id,
                    block: block.id.as_u32(),
                    func: func.as_u32(),
                    expected: target.signature.param_count,
                    got: args.len(),
                });
            }
            for arg in args {
                check_operand(arg)?;
            }
        }
        MirInstKind::CallIndirect { callable, args, .. } => {
            check_operand(callable)?;
            for arg in args {
                check_operand(arg)?;
            }
        }
        MirInstKind::CallNative { func, args, .. } => {
            check_operand(func)?;
            for arg in args {
                check_operand(arg)?;
            }
        }
        MirInstKind::CallMethod {
            object,
            target,
            args,
            ..
        } => {
            check_operand(object)?;
            check_method_target(module, function_id, block, target)?;
            for arg in args {
                check_operand(arg)?;
            }
        }
        MirInstKind::PropertyGet {
            object, property, ..
        } => {
            check_operand(object)?;
            constant_must_be_string(module, function_id, block, *property)?;
        }
        MirInstKind::PropertySet {
            object,
            property,
            value,
        } => {
            check_operand(object)?;
            constant_must_be_string(module, function_id, block, *property)?;
            check_operand(value)?;
        }
        MirInstKind::IndexGet { object, index, .. } => {
            check_operand(object)?;
            check_operand(index)?;
        }
        MirInstKind::IndexSet {
            object,
            index,
            value,
        } => {
            check_operand(object)?;
            check_operand(index)?;
            check_operand(value)?;
        }
        MirInstKind::ArrayPush { array, value } => {
            check_operand(array)?;
            check_operand(value)?;
        }
        MirInstKind::MakeSlice { object, range, .. } => {
            check_operand(object)?;
            check_operand(range)?;
        }
        MirInstKind::MakeStruct { layout, .. } => {
            check_struct_layout(module, function_id, block, *layout)?;
        }
        MirInstKind::MakeStructField {
            object,
            layout,
            slot,
            value,
        } => {
            check_operand(object)?;
            check_struct_field(module, function_id, block, *layout, *slot)?;
            check_operand(value)?;
        }
        MirInstKind::FieldGet {
            object,
            layout,
            slot,
            ..
        } => {
            check_operand(object)?;
            check_struct_field(module, function_id, block, *layout, *slot)?;
        }
        MirInstKind::FieldSet {
            object,
            layout,
            slot,
            value,
        } => {
            check_operand(object)?;
            check_struct_field(module, function_id, block, *layout, *slot)?;
            check_operand(value)?;
        }
        MirInstKind::MakeEnum { tag, fields, .. } => {
            constant_must_be_string(module, function_id, block, *tag)?;
            for field in fields {
                check_operand(field)?;
            }
        }
        MirInstKind::TypeTag { object, .. } => check_operand(object)?,
        MirInstKind::EnumField { object, .. } => check_operand(object)?,
        MirInstKind::MakeRange { begin, end, .. } => {
            if let Some(begin) = begin {
                check_operand(begin)?;
            }
            if let Some(end) = end {
                check_operand(end)?;
            }
        }
        MirInstKind::MakeIterator { src, .. } => check_operand(src)?,
        MirInstKind::IterateNext { iter, .. } => check_operand(iter)?,
    }
    let _ = function;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::super::ids::{MirConstantId, MirValueId};
    use super::super::inst::*;
    use super::super::module::{MirBlock, MirConstant, MirFunctionFlags, MirModule, MirSignature};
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

    fn make_module(functions: Vec<MirFunction>) -> MirModule {
        let mut module = MirModule::new();
        module.functions = functions;
        if let Some(f) = module.functions.first() {
            module.main = f.id;
        }
        module
    }

    #[test]
    fn valid_module_passes() {
        let mut module = make_module(vec![MirFunction {
            id: func(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: 0,
            },
            params: vec![],
            blocks: vec![MirBlock {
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
                terminator: MirTerminator::Return {
                    value: Some(MirOperand::Value(value(0))),
                },
            }],
            entry: block(0),
            flags: MirFunctionFlags::default(),
        }]);
        module.constants.push(MirConstant::Int(42));
        assert_eq!(verify_mir(&module), Ok(()));
    }

    #[test]
    fn undefined_value_is_rejected() {
        let module = make_module(vec![MirFunction {
            id: func(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: 0,
            },
            params: vec![],
            blocks: vec![MirBlock {
                id: block(0),
                params: vec![],
                insts: vec![],
                terminator: MirTerminator::Return {
                    value: Some(MirOperand::Value(value(5))),
                },
            }],
            entry: block(0),
            flags: MirFunctionFlags::default(),
        }]);
        match verify_mir(&module).unwrap_err() {
            MirVerifyError::UndefinedValue { value, .. } => assert_eq!(value, 5),
            other => panic!("expected UndefinedValue, got {other:?}"),
        }
    }

    #[test]
    fn phi_argument_mismatch_is_rejected() {
        let module = make_module(vec![MirFunction {
            id: func(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: 0,
            },
            params: vec![],
            blocks: vec![
                MirBlock {
                    id: block(0),
                    params: vec![value(0)],
                    insts: vec![],
                    terminator: MirTerminator::Return {
                        value: Some(MirOperand::Value(value(0))),
                    },
                },
                MirBlock {
                    id: block(1),
                    params: vec![],
                    insts: vec![],
                    terminator: MirTerminator::Jump {
                        target: block(0),
                        args: vec![],
                    },
                },
            ],
            entry: block(1),
            flags: MirFunctionFlags::default(),
        }]);
        match verify_mir(&module).unwrap_err() {
            MirVerifyError::PhiArgumentMismatch { expected, got, .. } => {
                assert_eq!(expected, 1);
                assert_eq!(got, 0);
            }
            other => panic!("expected PhiArgumentMismatch, got {other:?}"),
        }
    }

    #[test]
    fn duplicate_function_id_is_rejected() {
        let f = |id: u32| MirFunction {
            id: func(id),
            name: Some("f".into()),
            signature: MirSignature {
                name: Some("f".into()),
                param_count: 0,
            },
            params: vec![],
            blocks: vec![MirBlock {
                id: block(0),
                params: vec![],
                insts: vec![],
                terminator: MirTerminator::Return { value: None },
            }],
            entry: block(0),
            flags: MirFunctionFlags::default(),
        };
        let module = make_module(vec![f(0), f(0)]);
        match verify_mir(&module).unwrap_err() {
            MirVerifyError::DuplicateFunctionId { id } => assert_eq!(id, 0),
            other => panic!("expected DuplicateFunctionId, got {other:?}"),
        }
    }

    #[test]
    fn pure_effect_with_side_effect_is_rejected() {
        let module = make_module(vec![MirFunction {
            id: func(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: 0,
            },
            params: vec![],
            blocks: vec![MirBlock {
                id: block(0),
                params: vec![],
                insts: vec![MirInst {
                    kind: MirInstKind::MakeArray { dst: value(0) },
                    effects: Effects {
                        is_pure: true,
                        may_gc: true,
                        ..Effects::PURE
                    },
                    span: None,
                }],
                terminator: MirTerminator::Return {
                    value: Some(MirOperand::Value(value(0))),
                },
            }],
            entry: block(0),
            flags: MirFunctionFlags::default(),
        }]);
        match verify_mir(&module).unwrap_err() {
            MirVerifyError::InvalidEffects { inst_index, .. } => assert_eq!(inst_index, 0),
            other => panic!("expected InvalidEffects, got {other:?}"),
        }
    }

    #[test]
    fn non_dominating_definition_is_rejected() {
        // entry br_if cond(block param) -> then(def v0) / else(def v1); merge uses v0
        // v0 只在 then 分支定义，不支配 merge，必须拒绝。
        let module = make_module(vec![MirFunction {
            id: func(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: 1,
            },
            params: vec![value(10)],
            blocks: vec![
                MirBlock {
                    id: block(0),
                    params: vec![],
                    insts: vec![],
                    terminator: MirTerminator::BrIf {
                        cond: MirOperand::Value(value(10)),
                        true_block: block(1),
                        false_block: block(2),
                        true_args: vec![],
                        false_args: vec![],
                    },
                },
                MirBlock {
                    id: block(1),
                    params: vec![],
                    insts: vec![MirInst {
                        kind: MirInstKind::Move {
                            dst: value(0),
                            src: MirOperand::Constant(MirConstantId::new(0)),
                        },
                        effects: Effects::PURE,
                        span: None,
                    }],
                    terminator: MirTerminator::Jump {
                        target: block(3),
                        args: vec![],
                    },
                },
                MirBlock {
                    id: block(2),
                    params: vec![],
                    insts: vec![],
                    terminator: MirTerminator::Jump {
                        target: block(3),
                        args: vec![],
                    },
                },
                MirBlock {
                    id: block(3),
                    params: vec![],
                    insts: vec![],
                    terminator: MirTerminator::Return {
                        value: Some(MirOperand::Value(value(0))),
                    },
                },
            ],
            entry: block(0),
            flags: MirFunctionFlags::default(),
        }]);
        let mut module = module;
        module.constants.push(MirConstant::Int(1));
        match verify_mir(&module).unwrap_err() {
            MirVerifyError::UndefinedValue { value, .. } => assert_eq!(value, 0),
            other => panic!("expected UndefinedValue, got {other:?}"),
        }
    }

    fn single_block_function(insts: Vec<MirInst>, param_count: usize) -> MirFunction {
        MirFunction {
            id: func(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count,
            },
            params: Vec::new(),
            blocks: vec![MirBlock {
                id: block(0),
                params: vec![],
                insts,
                terminator: MirTerminator::Return { value: None },
            }],
            entry: block(0),
            flags: MirFunctionFlags::default(),
        }
    }

    #[test]
    fn insufficient_effects_are_rejected() {
        // MakeArray 会分配堆对象，声明成 PURE 必须被下界检查拒绝。
        let module = make_module(vec![single_block_function(
            vec![MirInst {
                kind: MirInstKind::MakeArray { dst: value(0) },
                effects: Effects::PURE,
                span: None,
            }],
            0,
        )]);
        match verify_mir(&module).unwrap_err() {
            MirVerifyError::InsufficientEffects {
                inst_index,
                missing,
                ..
            } => {
                assert_eq!(inst_index, 0);
                assert_eq!(missing, "may_gc");
            }
            other => panic!("expected InsufficientEffects, got {other:?}"),
        }

        // 调用既要 may_throw 也要 may_gc；只标 THROW 不够。
        let module = make_module(vec![single_block_function(
            vec![MirInst {
                kind: MirInstKind::CallNative {
                    dst: value(0),
                    func: MirOperand::Constant(MirConstantId::new(0)),
                    args: vec![],
                },
                effects: Effects::THROW,
                span: None,
            }],
            0,
        )]);
        let mut module = module;
        module.constants.push(MirConstant::Int(1));
        match verify_mir(&module).unwrap_err() {
            MirVerifyError::InsufficientEffects { missing, .. } => {
                assert_eq!(missing, "may_gc");
            }
            other => panic!("expected InsufficientEffects for call, got {other:?}"),
        }
    }

    #[test]
    fn load_arg_invariants_are_enforced() {
        // 非入口块里的 LoadArg。
        let module = make_module(vec![MirFunction {
            id: func(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: 0,
            },
            params: Vec::new(),
            blocks: vec![
                MirBlock {
                    id: block(0),
                    params: vec![],
                    insts: vec![],
                    terminator: MirTerminator::Return { value: None },
                },
                MirBlock {
                    id: block(1),
                    params: vec![],
                    insts: vec![MirInst {
                        kind: MirInstKind::LoadArg {
                            dst: value(0),
                            index: 0,
                        },
                        effects: Effects::PURE,
                        span: None,
                    }],
                    terminator: MirTerminator::Return { value: None },
                },
            ],
            entry: block(0),
            flags: MirFunctionFlags::default(),
        }]);
        assert!(matches!(
            verify_mir(&module).unwrap_err(),
            MirVerifyError::LoadArgOutsideEntry { block: 1, .. }
        ));

        // 入口块的 LoadArg index 越界。
        let module = make_module(vec![single_block_function(
            vec![MirInst {
                kind: MirInstKind::LoadArg {
                    dst: value(0),
                    index: 3,
                },
                effects: Effects::PURE,
                span: None,
            }],
            0,
        )]);
        assert!(matches!(
            verify_mir(&module).unwrap_err(),
            MirVerifyError::LoadArgIndexOutOfRange {
                index: 3,
                param_count: 0,
                ..
            }
        ));
    }

    #[test]
    fn entry_block_must_not_have_predecessors_or_params() {
        // 入口块带块参数。
        let module = make_module(vec![MirFunction {
            id: func(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: 0,
            },
            params: Vec::new(),
            blocks: vec![MirBlock {
                id: block(0),
                params: vec![value(0)],
                insts: vec![],
                terminator: MirTerminator::Return { value: None },
            }],
            entry: block(0),
            flags: MirFunctionFlags::default(),
        }]);
        assert!(matches!(
            verify_mir(&module).unwrap_err(),
            MirVerifyError::EntryBlockHasParams { .. }
        ));

        // 另一个块跳回入口。
        let module = make_module(vec![MirFunction {
            id: func(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: 0,
            },
            params: Vec::new(),
            blocks: vec![
                MirBlock {
                    id: block(0),
                    params: vec![],
                    insts: vec![],
                    terminator: MirTerminator::Return { value: None },
                },
                MirBlock {
                    id: block(1),
                    params: vec![],
                    insts: vec![],
                    terminator: MirTerminator::Jump {
                        target: block(0),
                        args: vec![],
                    },
                },
            ],
            entry: block(0),
            flags: MirFunctionFlags::default(),
        }]);
        match verify_mir(&module).unwrap_err() {
            MirVerifyError::EntryBlockHasPredecessors { from, .. } => assert_eq!(from, 1),
            other => panic!("expected EntryBlockHasPredecessors, got {other:?}"),
        }
    }

    #[test]
    fn parallel_copy_conflict_on_edge_is_rejected() {
        // block1 有两个块参数 p0,p1；入口块把 [p1,p0] 传给它：
        // 顺序写槽时 position 1 会读到已被覆盖的 p0，属于并行复制冲突。
        let p0 = value(0);
        let p1 = value(1);
        let module = make_module(vec![MirFunction {
            id: func(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: 0,
            },
            params: Vec::new(),
            blocks: vec![
                MirBlock {
                    id: block(0),
                    params: vec![],
                    insts: vec![],
                    terminator: MirTerminator::Jump {
                        target: block(1),
                        args: vec![MirOperand::Value(p1), MirOperand::Value(p0)],
                    },
                },
                MirBlock {
                    id: block(1),
                    params: vec![p0, p1],
                    insts: vec![],
                    terminator: MirTerminator::Return { value: None },
                },
            ],
            entry: block(0),
            flags: MirFunctionFlags::default(),
        }]);
        match verify_mir(&module).unwrap_err() {
            MirVerifyError::EdgeParallelCopyConflict {
                position,
                source_position,
                value: conflict_value,
                ..
            } => {
                assert_eq!(position, 1);
                assert_eq!(source_position, 0);
                assert_eq!(conflict_value, 0);
            }
            other => panic!("expected EdgeParallelCopyConflict, got {other:?}"),
        }
    }
}
