//! 常量池压缩 pass：删除优化后不再被任何函数引用的 MIR 常量并重编号。
//!
//! `const_fold` 会在折叠时向 `MirModule::constants` 追加新常量，后续 `dce` /
//! `cfg_simplify` 删除使用它们的指令后旧常量仍然留在池中。本 pass 在固定点
//! 管线末尾回收这些死常量：按旧下标升序重建新池（保持被引用常量的相对顺序），
//! 并把所有函数里的常量引用重映射到新下标。字节码常量池在 codegen 时另行
//! 按实际使用的字符串常量构建，这里只影响 MIR 调试信息与模块内存占用。

use std::collections::{BTreeMap, BTreeSet};

use super::{MirPass, PassResult};
use crate::compiler::mir::inst::{mir_inst_constants_mut, mir_terminator_constants_mut};
use crate::compiler::mir::module::{MirConstant, MirFunction, MirModule};

/// 常量池压缩 pass。
#[derive(Debug, Default)]
pub struct ConstCompact;

impl MirPass for ConstCompact {
    fn name(&self) -> &'static str {
        "const_compact"
    }

    fn run_fn(&mut self, _func: &mut MirFunction, _constants: &mut Vec<MirConstant>) -> PassResult {
        PassResult::Unchanged
    }

    fn run_module(&mut self, module: &mut MirModule) -> PassResult {
        let mut used: BTreeSet<u32> = BTreeSet::new();
        for func in &mut module.functions {
            for block in &mut func.blocks {
                for inst in &mut block.insts {
                    mir_inst_constants_mut(inst, |id| {
                        used.insert(id.as_u32());
                    });
                }
                mir_terminator_constants_mut(&mut block.terminator, |id| {
                    used.insert(id.as_u32());
                });
            }
        }

        // 引用越界常量时原样交给 verifier 报错，不在压缩阶段掩盖非法 MIR。
        let all_in_range = used
            .iter()
            .all(|&id| (id as usize) < module.constants.len());
        if !all_in_range || used.len() == module.constants.len() {
            return PassResult::Unchanged;
        }

        let mut map: BTreeMap<u32, u32> = BTreeMap::new();
        let mut new_constants = Vec::with_capacity(used.len());
        for &old_id in &used {
            let Some(constant) = module.constants.get(old_id as usize).cloned() else {
                return PassResult::Unchanged;
            };
            map.insert(old_id, new_constants.len() as u32);
            new_constants.push(constant);
        }
        debug_assert_eq!(new_constants.len(), used.len());

        for func in &mut module.functions {
            for block in &mut func.blocks {
                for inst in &mut block.insts {
                    mir_inst_constants_mut(inst, |id| {
                        *id = remap_constant(*id, &map);
                    });
                }
                mir_terminator_constants_mut(&mut block.terminator, |id| {
                    *id = remap_constant(*id, &map);
                });
            }
        }
        module.constants = new_constants;
        PassResult::Changed
    }
}

fn remap_constant(
    id: crate::compiler::mir::ids::MirConstantId,
    map: &BTreeMap<u32, u32>,
) -> crate::compiler::mir::ids::MirConstantId {
    crate::compiler::mir::ids::MirConstantId::new(
        map.get(&id.as_u32()).copied().unwrap_or(id.as_u32()),
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::compiler::mir::ids::*;
    use crate::compiler::mir::inst::*;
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

    fn make_module(constants: Vec<MirConstant>, inst: MirInst, term: MirTerminator) -> MirModule {
        let mut module = MirModule::new();
        module.constants = constants;
        module.functions = vec![MirFunction {
            id: func(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: 0,
            },
            params: Vec::new(),
            blocks: vec![MirBlock {
                id: block(0),
                params: vec![],
                insts: vec![inst],
                terminator: term,
            }],
            entry: block(0),
            flags: MirFunctionFlags::default(),
        }];
        module.main = func(0);
        module
    }

    #[test]
    fn const_compact_removes_dead_constants_and_remaps_references() {
        let inst = MirInst {
            kind: MirInstKind::LoadConst {
                dst: value(0),
                constant: MirConstantId::new(2),
            },
            effects: Effects::PURE,
            span: None,
        };
        let term = MirTerminator::Return {
            value: Some(MirOperand::Constant(MirConstantId::new(1))),
        };
        let mut module = make_module(
            vec![
                MirConstant::Int(10),
                MirConstant::Int(20),
                MirConstant::Int(30),
            ],
            inst,
            term,
        );

        let result = ConstCompact.run_module(&mut module);
        assert_eq!(result, PassResult::Changed);
        // 常量 0 已无引用，只剩 1/2 按原顺序重编号为 0/1。
        assert_eq!(
            module.constants,
            vec![MirConstant::Int(20), MirConstant::Int(30)]
        );
        let MirInstKind::LoadConst { constant, .. } = &module.functions[0].blocks[0].insts[0].kind
        else {
            panic!("expected LoadConst");
        };
        assert_eq!(*constant, MirConstantId::new(1));
        match &module.functions[0].blocks[0].terminator {
            MirTerminator::Return {
                value: Some(MirOperand::Constant(id)),
            } => {
                assert_eq!(*id, MirConstantId::new(0));
            }
            other => panic!("unexpected terminator: {other:?}"),
        }

        // 已无死常量时不再报告变化（固定点收敛）。
        assert_eq!(ConstCompact.run_module(&mut module), PassResult::Unchanged);
    }

    #[test]
    fn const_compact_keeps_typed_constant_fields() {
        let inst = MirInst {
            kind: MirInstKind::PropertyGet {
                dst: value(0),
                object: MirOperand::Value(value(1)),
                property: MirConstantId::new(2),
            },
            effects: Effects::THROW,
            span: None,
        };
        let mut module = make_module(
            vec![
                MirConstant::Int(1),
                MirConstant::Bool(true),
                MirConstant::String("name".into()),
            ],
            inst,
            MirTerminator::Halt,
        );
        // 入口块的 LoadArg 可使对象值合法；这里只调用 module 级压缩，不跑 verifier。
        assert_eq!(ConstCompact.run_module(&mut module), PassResult::Changed);
        assert_eq!(module.constants, vec![MirConstant::String("name".into())]);
        let MirInstKind::PropertyGet { property, .. } =
            &module.functions[0].blocks[0].insts[0].kind
        else {
            panic!("expected PropertyGet");
        };
        assert_eq!(*property, MirConstantId::new(0));
    }
}
