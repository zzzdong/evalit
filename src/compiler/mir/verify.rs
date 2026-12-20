//! MIR 验证器：在 lowering 后、每个 MIR pass 后、以及后端消费前运行。
//! 至少检查：函数 id 唯一、块 id 有效、值定义唯一且使用处有定义、
//! SSA 支配性、块参数与跳转实参数量一致、每条路径以终结符结尾、
//! 引用的常量/函数/块 id 在范围内、Effects 约束。

use std::collections::{BTreeMap, BTreeSet};

use super::ids::{MirBlockId, MirFunctionId, MirValueId};
use super::inst::{MirInst, MirInstKind, MirMethodTarget, MirTerminator};
use super::module::{MirBlock, MirFunction, MirModule};

/// MIR 验证错误。
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MirVerifyError {
    /// 主函数 id 不存在。
    MissingMainFunction,
    /// 函数 id 重复。
    DuplicateFunctionId { id: u32 },
    /// 函数表的索引与 id 不一致。
    FunctionIndexMismatch { id: u32, index: usize },
    /// 块 id 重复。
    DuplicateBlockId { function: u32, block: u32 },
    /// 块索引与 id 不一致。
    BlockIndexMismatch { function: u32, block: u32, index: usize },
    /// 无效的条目块。
    InvalidEntryBlock { function: u32, block: u32 },
    /// 值定义重复。
    DuplicateValueDefinition {
        function: u32,
        block: u32,
        value: u32,
        kind: String,
    },
    /// 使用了未定义的值。
    UndefinedValue { function: u32, block: u32, value: u32 },
    /// 块参数数量与跳转实参数量不一致。
    PhiArgumentMismatch {
        function: u32,
        block: u32,
        expected: usize,
        got: usize,
        from: u32,
    },
    /// 缺少终结符。
    MissingTerminator { function: u32, block: u32 },
    /// 非终结符出现在终结符之后（死代码）。
    InstructionAfterTerminator { function: u32, block: u32 },
    /// 无效的块引用。
    InvalidBlockRef { function: u32, block: u32, target: u32 },
    /// 无效的常量引用。
    InvalidConstantRef { function: u32, block: u32, constant: u32, len: usize },
    /// 无效的函数引用。
    InvalidFunctionRef { function: u32, block: u32, func: u32, len: usize },
    /// Effects 约束违反：is_pure 但带副作用。
    InvalidEffects { function: u32, block: u32, inst_index: usize },
    /// 调用参数数量与目标函数签名不一致。
    CallArgCountMismatch {
        function: u32,
        block: u32,
        func: u32,
        expected: usize,
        got: usize,
    },
}

impl std::fmt::Display for MirVerifyError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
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
                "MIR verify: function {function} block {block}: use of undefined value {value}"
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
            MirVerifyError::MissingTerminator { function, block } => write!(
                f,
                "MIR verify: function {function} block {block}: missing terminator"
            ),
            MirVerifyError::InstructionAfterTerminator { function, block } => write!(
                f,
                "MIR verify: function {function} block {block}: instruction after terminator"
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
            MirVerifyError::InvalidFunctionRef {
                function,
                block,
                func,
                len,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: function reference {func} out of range (len {len})"
            ),
            MirVerifyError::InvalidEffects {
                function,
                block,
                inst_index,
            } => write!(
                f,
                "MIR verify: function {function} block {block}: invalid effects on instruction {inst_index}"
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
        }
    }
}

/// 验证结果。
pub type MirVerifyResult = Result<(), MirVerifyError>;

/// 对 MIR 模块做静态验证。
pub fn verify_mir(module: &MirModule) -> MirVerifyResult {
    let mut verifier = MirVerifier::new(module);
    verifier.run()
}

/// 验证器状态。
struct MirVerifier<'a> {
    module: &'a MirModule,
    /// 每个函数：值 id → 定义所在 (block_index, inst_index) 或 Param / BlockParam
    value_defs: BTreeMap<MirValueId, ValueDef>,
    /// 每个函数：块 id → 块索引
    block_index: BTreeMap<MirBlockId, usize>,
    /// 支配关系（简化：用 RPO 位置近似，定义必须在使用前出现）
    rpo_positions: BTreeMap<MirFunctionId, BTreeMap<MirBlockId, usize>>,
}

/// 值的定义位置。
#[derive(Debug, Clone, PartialEq, Eq)]
enum ValueDef {
    /// 函数参数，索引为参数位置。
    FunctionParam(usize),
    /// 块参数，(块索引, 参数位置)。
    BlockParam(usize, usize),
    /// 指令结果，(块索引, 指令索引)。
    Instruction(usize, usize),
}

impl<'a> MirVerifier<'a> {
    fn new(module: &'a MirModule) -> Self {
        Self {
            module,
            value_defs: BTreeMap::new(),
            block_index: BTreeMap::new(),
            rpo_positions: BTreeMap::new(),
        }
    }

    fn run(&mut self) -> MirVerifyResult {
        // 1. 主函数必须存在。
        if self.module.get_function(self.module.main).is_none() {
            return Err(MirVerifyError::MissingMainFunction);
        }

        // 2. 函数 id 唯一。
        let mut seen_ids: BTreeSet<u32> = BTreeSet::new();
        for function in &self.module.functions {
            if !seen_ids.insert(function.id.as_u32()) {
                return Err(MirVerifyError::DuplicateFunctionId {
                    id: function.id.as_u32(),
                });
            }
        }

        // 3. 函数 id 必须与索引一致。
        for (index, function) in self.module.functions.iter().enumerate() {
            if function.id.as_usize() != index {
                return Err(MirVerifyError::FunctionIndexMismatch {
                    id: function.id.as_u32(),
                    index,
                });
            }
        }

        // 4. 每个函数独立验证。
        for function in &self.module.functions {
            self.verify_function(function)?;
        }

        // 5. 跨函数引用检查（CallDirect 的函数 id 必须存在）。
        let func_count = self.module.functions.len();
        for function in &self.module.functions {
            for block in &function.blocks {
                for inst in &block.insts {
                    if let MirInstKind::CallDirect { func, .. } = &inst.kind {
                        if func.as_usize() >= func_count {
                            return Err(MirVerifyError::InvalidFunctionRef {
                                function: function.id.as_u32(),
                                block: block.id.as_u32(),
                                func: func.as_u32(),
                                len: func_count,
                            });
                        }
                    }
                }
            }
        }

        Ok(())
    }

    fn verify_function(&mut self, function: &MirFunction) -> MirVerifyResult {
        // 块 id 唯一且索引一致。
        self.block_index.clear();
        for (index, block) in function.blocks.iter().enumerate() {
            if block.id.as_usize() != index {
                return Err(MirVerifyError::BlockIndexMismatch {
                    function: function.id.as_u32(),
                    block: block.id.as_u32(),
                    index,
                });
            }
            self.block_index.insert(block.id, index);
        }

        // 条目块必须存在。
        if !self.block_index.contains_key(&function.entry) {
            return Err(MirVerifyError::InvalidEntryBlock {
                function: function.id.as_u32(),
                block: function.entry.as_u32(),
            });
        }

        // 计算 RPO 位置（用于支配性近似检查）。
        let rpo = self.compute_rpo(function);
        self.rpo_positions.insert(function.id, rpo);

        // 值定义表清空，重新收集。
        self.value_defs.clear();

        // 函数参数。
        for (i, param) in function.params.iter().enumerate() {
            if let Some(_) = self.value_defs.insert(*param, ValueDef::FunctionParam(i)) {
                return Err(MirVerifyError::DuplicateValueDefinition {
                    function: function.id.as_u32(),
                    block: function.entry.as_u32(),
                    value: param.as_u32(),
                    kind: "function parameter".into(),
                });
            }
        }

        // 每个块：先收集块参数定义，再验证指令和终结符。
        for block in &function.blocks {
            let block_idx = self.block_index[&block.id];

            // 块参数。
            for (i, param) in block.params.iter().enumerate() {
                if let Some(_) = self.value_defs.insert(*param, ValueDef::BlockParam(block_idx, i)) {
                    return Err(MirVerifyError::DuplicateValueDefinition {
                        function: function.id.as_u32(),
                        block: block.id.as_u32(),
                        value: param.as_u32(),
                        kind: "block parameter".into(),
                    });
                }
            }

            // 指令。
            let mut saw_terminator = false;
            for (inst_index, inst) in block.insts.iter().enumerate() {
                if saw_terminator {
                    return Err(MirVerifyError::InstructionAfterTerminator {
                        function: function.id.as_u32(),
                        block: block.id.as_u32(),
                    });
                }

                // 检查 dst 是否已定义。
                let dst = self.inst_dst(inst);
                if let Some(dst) = dst {
                    if self.value_defs.contains_key(&dst) {
                        return Err(MirVerifyError::DuplicateValueDefinition {
                            function: function.id.as_u32(),
                            block: block.id.as_u32(),
                            value: dst.as_u32(),
                            kind: "instruction result".into(),
                        });
                    }
                    self.value_defs.insert(dst, ValueDef::Instruction(block_idx, inst_index));
                }

                // 检查操作数都已定义，并在支配位置（定义出现在使用前）。
                for used in self.inst_uses(inst) {
                    if !self.value_defs.contains_key(&used) {
                        return Err(MirVerifyError::UndefinedValue {
                            function: function.id.as_u32(),
                            block: block.id.as_u32(),
                            value: used.as_u32(),
                        });
                    }
                    // 同一块内：定义必须在使用之前（指令索引更小）。
                    if let Some(ValueDef::Instruction(def_block, def_inst)) =
                        self.value_defs.get(&used)
                    {
                        if *def_block == block_idx && *def_inst >= inst_index {
                            return Err(MirVerifyError::UndefinedValue {
                                function: function.id.as_u32(),
                                block: block.id.as_u32(),
                                value: used.as_u32(),
                            });
                        }
                    }
                    // 跨块使用：定义块必须支配使用块（近似：RPO 位置更小）。
                    if let Some(ValueDef::Instruction(def_block, _)) = self.value_defs.get(&used) {
                        if *def_block != block_idx {
                            if let Some(rpo_map) = self.rpo_positions.get(&function.id) {
                                let def_pos = rpo_map.get(&function.blocks[*def_block].id);
                                let use_pos = rpo_map.get(&block.id);
                                match (def_pos, use_pos) {
                                    (Some(d), Some(u)) if d >= u => {
                                        return Err(MirVerifyError::UndefinedValue {
                                            function: function.id.as_u32(),
                                            block: block.id.as_u32(),
                                            value: used.as_u32(),
                                        });
                                    }
                                    _ => {}
                                }
                            }
                        }
                    }
                }

                // 检查常量/函数/块引用范围。
                self.check_inst_refs(function, block, inst_index, inst)?;

                // 检查 Effects 约束。
                if inst.effects.is_pure
                    && (inst.effects.may_throw || inst.effects.may_gc || inst.effects.may_suspend)
                {
                    return Err(MirVerifyError::InvalidEffects {
                        function: function.id.as_u32(),
                        block: block.id.as_u32(),
                        inst_index,
                    });
                }
            }

            // 终结符检查。
            if !block.insts.is_empty() && self.inst_is_terminator(&block.insts[block.insts.len() - 1]) {
                return Err(MirVerifyError::InstructionAfterTerminator {
                    function: function.id.as_u32(),
                    block: block.id.as_u32(),
                });
            }

            self.verify_terminator(function, &block.id)?;
        }

        Ok(())
    }

    /// 验证终结符及其跳转边的 phi 实参数量。
    fn verify_terminator(&self, function: &MirFunction, block: &MirBlockId) -> MirVerifyResult {
        let block_idx = self.block_index[block];
        let block = &function.blocks[block_idx];
        match &block.terminator {
            MirTerminator::Jump { target, args } => {
                self.check_block_target(function, block, *target)?;
                let target_block = &function.blocks[target.as_usize()];
                if target_block.params.len() != args.len() {
                    return Err(MirVerifyError::PhiArgumentMismatch {
                        function: function.id.as_u32(),
                        block: target.as_u32(),
                        expected: target_block.params.len(),
                        got: args.len(),
                        from: block.id.as_u32(),
                    });
                }
            }
            MirTerminator::BrIf {
                cond: _,
                true_block,
                false_block,
                true_args,
                false_args,
            } => {
                self.check_block_target(function, block, *true_block)?;
                self.check_block_target(function, block, *false_block)?;
                let true_block = &function.blocks[true_block.as_usize()];
                let false_block = &function.blocks[false_block.as_usize()];
                if true_block.params.len() != true_args.len() {
                    return Err(MirVerifyError::PhiArgumentMismatch {
                        function: function.id.as_u32(),
                        block: true_block.id.as_u32(),
                        expected: true_block.params.len(),
                        got: true_args.len(),
                        from: block.id.as_u32(),
                    });
                }
                if false_block.params.len() != false_args.len() {
                    return Err(MirVerifyError::PhiArgumentMismatch {
                        function: function.id.as_u32(),
                        block: false_block.id.as_u32(),
                        expected: false_block.params.len(),
                        got: false_args.len(),
                        from: block.id.as_u32(),
                    });
                }
            }
            MirTerminator::Return { value } => {
                if let Some(v) = value {
                    if !self.value_defs.contains_key(v) {
                        return Err(MirVerifyError::UndefinedValue {
                            function: function.id.as_u32(),
                            block: block.id.as_u32(),
                            value: v.as_u32(),
                        });
                    }
                }
            }
            MirTerminator::Trap { message } => {
                if !self.value_defs.contains_key(message) {
                    return Err(MirVerifyError::UndefinedValue {
                        function: function.id.as_u32(),
                        block: block.id.as_u32(),
                        value: message.as_u32(),
                    });
                }
            }
            MirTerminator::Unreachable => {}
        }
        Ok(())
    }

    /// 计算反向后序位置（用于跨块支配性近似）。
    fn compute_rpo(&self, function: &MirFunction) -> BTreeMap<MirBlockId, usize> {
        let mut result = BTreeMap::new();
        let mut visited = BTreeSet::new();
        let mut order = Vec::new();

        let mut stack: Vec<(MirBlockId, bool)> = vec![(function.entry, false)];
        while let Some((block, processed)) = stack.pop() {
            if processed {
                order.push(block);
            } else if visited.insert(block) {
                stack.push((block, true));
                let block_idx = self.block_index[&block];
                let mut succs: Vec<MirBlockId> = match &function.blocks[block_idx].terminator {
                    MirTerminator::Jump { target, .. } => vec![*target],
                    MirTerminator::BrIf {
                        true_block,
                        false_block,
                        ..
                    } => vec![*true_block, *false_block],
                    _ => Vec::new(),
                };
                succs.sort();
                for succ in succs.into_iter().rev() {
                    if !visited.contains(&succ) {
                        stack.push((succ, false));
                    }
                }
            }
        }
        order.reverse();
        for (pos, block) in order.iter().enumerate() {
            result.insert(*block, pos);
        }
        result
    }

    fn check_block_target(
        &self,
        function: &MirFunction,
        _block: &MirBlock,
        target: MirBlockId,
    ) -> MirVerifyResult {
        if !self.block_index.contains_key(&target) {
            return Err(MirVerifyError::InvalidBlockRef {
                function: function.id.as_u32(),
                block: function.entry.as_u32(), // 使用 entry 作为报错块，因为无法确定具体块
                target: target.as_u32(),
            });
        }
        Ok(())
    }

    fn check_inst_refs(
        &self,
        function: &MirFunction,
        block: &MirBlock,
        inst_index: usize,
        inst: &MirInst,
    ) -> MirVerifyResult {
        match &inst.kind {
            MirInstKind::LoadConst { constant, .. } => {
                if constant.as_usize() >= self.module.constants.len() {
                    return Err(MirVerifyError::InvalidConstantRef {
                        function: function.id.as_u32(),
                        block: block.id.as_u32(),
                        constant: constant.as_u32(),
                        len: self.module.constants.len(),
                    });
                }
            }
            MirInstKind::LoadEnv { name, .. } => {
                if name.as_usize() >= self.module.constants.len() {
                    return Err(MirVerifyError::InvalidConstantRef {
                        function: function.id.as_u32(),
                        block: block.id.as_u32(),
                        constant: name.as_u32(),
                        len: self.module.constants.len(),
                    });
                }
            }
            MirInstKind::MakeStruct { name, .. } => {
                if name.as_usize() >= self.module.constants.len() {
                    return Err(MirVerifyError::InvalidConstantRef {
                        function: function.id.as_u32(),
                        block: block.id.as_u32(),
                        constant: name.as_u32(),
                        len: self.module.constants.len(),
                    });
                }
            }
            MirInstKind::MakeEnum { tag, .. } => {
                if tag.as_usize() >= self.module.constants.len() {
                    return Err(MirVerifyError::InvalidConstantRef {
                        function: function.id.as_u32(),
                        block: block.id.as_u32(),
                        constant: tag.as_u32(),
                        len: self.module.constants.len(),
                    });
                }
            }
            MirInstKind::CallDirect { func, .. } => {
                if func.as_usize() >= self.module.functions.len() {
                    return Err(MirVerifyError::InvalidFunctionRef {
                        function: function.id.as_u32(),
                        block: block.id.as_u32(),
                        func: func.as_u32(),
                        len: self.module.functions.len(),
                    });
                }
            }
            MirInstKind::CallMethod { target, .. } => match target {
                MirMethodTarget::Host(const_id) => {
                    if const_id.as_usize() >= self.module.constants.len() {
                        return Err(MirVerifyError::InvalidConstantRef {
                            function: function.id.as_u32(),
                            block: block.id.as_u32(),
                            constant: const_id.as_u32(),
                            len: self.module.constants.len(),
                        });
                    }
                }
                MirMethodTarget::Builtin(_) => {}
            },
            _ => {}
        }
        Ok(())
    }

    /// 返回指令定义的值（若有）。
    fn inst_dst(&self, inst: &MirInst) -> Option<MirValueId> {
        match &inst.kind {
            MirInstKind::LoadArg { dst, .. } => Some(*dst),
            MirInstKind::LoadConst { dst, .. } => Some(*dst),
            MirInstKind::LoadEnv { dst, .. } => Some(*dst),
            MirInstKind::LoadCapture { dst, .. } => Some(*dst),
            MirInstKind::MakeClosure { dst, .. } => Some(*dst),
            MirInstKind::Move { dst, .. } => Some(*dst),
            MirInstKind::Unary { dst, .. } => Some(*dst),
            MirInstKind::Binary { dst, .. } => Some(*dst),
            MirInstKind::Await { dst, .. } => Some(*dst),
            MirInstKind::CallDirect { dst, .. } => Some(*dst),
            MirInstKind::CallIndirect { dst, .. } => Some(*dst),
            MirInstKind::CallNative { dst, .. } => Some(*dst),
            MirInstKind::CallMethod { dst, .. } => Some(*dst),
            MirInstKind::PropertyGet { dst, .. } => Some(*dst),
            MirInstKind::IndexGet { dst, .. } => Some(*dst),
            MirInstKind::MakeArray { dst, .. } => Some(*dst),
            MirInstKind::MakeMap { dst, .. } => Some(*dst),
            MirInstKind::MakeTable { dst, .. } => Some(*dst),
            MirInstKind::MakeSlice { dst, .. } => Some(*dst),
            MirInstKind::MakeStruct { dst, .. } => Some(*dst),
            MirInstKind::MakeStructField { .. } => None,
            MirInstKind::MakeEnum { dst, .. } => Some(*dst),
            MirInstKind::TypeTag { dst, .. } => Some(*dst),
            MirInstKind::EnumField { dst, .. } => Some(*dst),
            MirInstKind::MakeRange { dst, .. } => Some(*dst),
            MirInstKind::MakeIterator { dst, .. } => Some(*dst),
            MirInstKind::IterateNext { item, .. } => Some(*item),
            MirInstKind::PropertySet { .. } => None,
            MirInstKind::IndexSet { .. } => None,
            MirInstKind::ArrayPush { .. } => None,
            MirInstKind::Trap { .. } => None,
        }
    }

    /// 返回指令使用的所有值。
    fn inst_uses(&self, inst: &MirInst) -> Vec<MirValueId> {
        match &inst.kind {
            MirInstKind::LoadArg { .. } => vec![],
            MirInstKind::LoadConst { .. } => vec![],
            MirInstKind::LoadEnv { .. } => vec![],
            MirInstKind::LoadCapture { .. } => vec![],
            MirInstKind::MakeClosure { captures, .. } => captures.clone(),
            MirInstKind::Move { src, .. } => vec![*src],
            MirInstKind::Unary { src, .. } => vec![*src],
            MirInstKind::Binary { lhs, rhs, .. } => vec![*lhs, *rhs],
            MirInstKind::Await { promise, .. } => vec![*promise],
            MirInstKind::CallDirect { args, .. } => args.clone(),
            MirInstKind::CallIndirect { callable, args, .. } => {
                let mut v = vec![*callable];
                v.extend(args.iter().copied());
                v
            }
            MirInstKind::CallNative { func, args, .. } => {
                let mut v = vec![*func];
                v.extend(args.iter().copied());
                v
            }
            MirInstKind::CallMethod { object, args, .. } => {
                let mut v = vec![*object];
                v.extend(args.iter().copied());
                v
            }
            MirInstKind::PropertyGet { object, property, .. } => {
                vec![*object, *property]
            }
            MirInstKind::PropertySet { object, property, value } => {
                vec![*object, *property, *value]
            }
            MirInstKind::IndexGet { object, index, .. } => vec![*object, *index],
            MirInstKind::IndexSet { object, index, value } => {
                vec![*object, *index, *value]
            }
            MirInstKind::MakeArray { .. } => vec![],
            MirInstKind::ArrayPush { array, value } => vec![*array, *value],
            MirInstKind::MakeMap { .. } => vec![],
            MirInstKind::MakeTable { .. } => vec![],
            MirInstKind::MakeSlice { object, range, .. } => vec![*object, *range],
            MirInstKind::MakeStruct { .. } => vec![],
            MirInstKind::MakeStructField { object, field, value } => {
                vec![*object, *field, *value]
            }
            MirInstKind::MakeEnum { fields, .. } => fields.clone(),
            MirInstKind::TypeTag { object, .. } => vec![*object],
            MirInstKind::EnumField { object, .. } => vec![*object],
            MirInstKind::MakeRange { begin, end, .. } => {
                let mut v = Vec::new();
                if let Some(b) = begin {
                    v.push(*b);
                }
                if let Some(e) = end {
                    v.push(*e);
                }
                v
            }
            MirInstKind::MakeIterator { src, .. } => vec![*src],
            MirInstKind::IterateNext { iter, .. } => vec![*iter],
            MirInstKind::Trap { message } => vec![*message],
        }
    }

    /// 指令本身是否为终结符。在 MIR 中，终结符都存放在
    /// `MirBlock.terminator`，不在 `block.insts` 里，因此始终返回 false。
    fn inst_is_terminator(&self, _inst: &MirInst) -> bool {
        false
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use super::super::ids::{MirConstantId, MirValueId};
    use super::super::inst::*;
    use super::super::module::{MirBlock, MirConstant, MirFunctionFlags, MirModule, MirSignature};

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
                terminator: MirTerminator::Return { value: Some(value(0)) },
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
                terminator: MirTerminator::Return { value: Some(value(5)) },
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
                    terminator: MirTerminator::Return { value: Some(value(0)) },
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
                terminator: MirTerminator::Return { value: Some(value(0)) },
            }],
            entry: block(0),
            flags: MirFunctionFlags::default(),
        }]);
        match verify_mir(&module).unwrap_err() {
            MirVerifyError::InvalidEffects { inst_index, .. } => assert_eq!(inst_index, 0),
            other => panic!("expected InvalidEffects, got {other:?}"),
        }
    }
}
