//! 常量折叠 pass（ConstFold）。
//!
//! 规则（见 `docs/MIR-REFACTOR-DESIGN.md` 第 6.2 节）：
//! - 只折叠纯标量整数/浮点/布尔/字符与比较运算；
//! - 无错误风险的操作才能折叠：整数除零、溢出、负数/类型错误等不折叠；
//! - f64 除零按 IEEE 754 产出 Inf/NaN，与 VM 运行期一致，可折叠；
//! - 动态类型不确定的操作（操作数类型不匹配）不折叠，保守处理。
//!
//! 实现：单块内常量传播。对每个块维护 `MirValueId -> MirConstant` 环境，
//! `LoadConst` 把 dst 登记为常量；`Binary`/`Unary` 若操作数均为已知常量
//! 且可安全折叠，则把该指令替换为 `LoadConst` 并把结果写入常量池。

use std::collections::BTreeMap;

use super::MirPass;
use super::PassResult;
use crate::compiler::mir::ids::*;
use crate::compiler::mir::inst::*;
use crate::compiler::mir::module::*;

pub struct ConstFold;

impl ConstFold {
    pub fn new() -> Self {
        Self
    }
}

impl Default for ConstFold {
    fn default() -> Self {
        Self::new()
    }
}

impl MirPass for ConstFold {
    fn name(&self) -> &'static str {
        "const_fold"
    }

    fn run_fn(
        &mut self,
        _func_index: usize,
        func: &mut MirFunction,
        constants: &mut Vec<MirConstant>,
    ) -> PassResult {
        let mut changed = PassResult::Unchanged;

        for block in func.blocks.iter_mut() {
            // 块内常量环境：值 -> 常量。块参数在编译期未知，不登记。
            let mut env: BTreeMap<MirValueId, MirConstant> = BTreeMap::new();

            for inst in block.insts.iter_mut() {
                // 先把本条指令相关的值全部复制出来（都是 Copy 类型），
                // 避免 match 借用 inst.kind 导致后续无法修改 inst.kind。
                let mut fold_binary_opts = None;
                let mut fold_unary_opts = None;
                let mut load_const_dst = None;
                let mut load_const_const = None;
                let mut move_dst_src = None;

                match &inst.kind {
                    MirInstKind::LoadConst { dst, constant } => {
                        load_const_dst = Some(*dst);
                        load_const_const = Some(*constant);
                    }
                    MirInstKind::Binary { op, dst, lhs, rhs } => {
                        fold_binary_opts = Some((*op, *dst, *lhs, *rhs));
                    }
                    MirInstKind::Unary { op, dst, src } => {
                        fold_unary_opts = Some((*op, *dst, *src));
                    }
                    MirInstKind::Move { dst, src } => {
                        move_dst_src = Some((*dst, *src));
                    }
                    _ => {}
                }

                if let Some((dst, constant)) = load_const_dst.zip(load_const_const) {
                    env.insert(
                        dst,
                        constants[constant.as_usize()].clone(),
                    );
                } else if let Some((op, dst, lhs, rhs)) = fold_binary_opts {
                    if let (Some(lc), Some(rc)) = (env.get(&lhs), env.get(&rhs)) {
                        if let Some((result, effects)) = fold_binary(op, lc, rc) {
                            let new_id = MirConstantId::new(constants.len() as u32);
                            constants.push(result);
                            inst.kind = MirInstKind::LoadConst {
                                dst,
                                constant: new_id,
                            };
                            inst.effects = effects;
                            env.insert(dst, constants[new_id.as_usize()].clone());
                            changed = PassResult::Changed;
                        }
                    }
                } else if let Some((op, dst, src)) = fold_unary_opts {
                    if let Some(lc) = env.get(&src) {
                        if let Some((result, effects)) = fold_unary(op, lc) {
                            let new_id = MirConstantId::new(constants.len() as u32);
                            constants.push(result);
                            inst.kind = MirInstKind::LoadConst {
                                dst,
                                constant: new_id,
                            };
                            inst.effects = effects;
                            env.insert(dst, constants[new_id.as_usize()].clone());
                            changed = PassResult::Changed;
                        }
                    }
                } else if let Some((dst, src)) = move_dst_src {
                    if let Some(c) = env.get(&src) {
                        env.insert(dst, c.clone());
                    }
                }
            }
        }

        changed
    }
}

/// 折叠二元运算。返回 `(结果常量, 折叠后的 Effects)`；返回 `None` 表示不能折叠。
fn fold_binary(op: MirBinaryOp, lhs: &MirConstant, rhs: &MirConstant) -> Option<(MirConstant, Effects)> {
    use MirBinaryOp::*;
    use MirConstant::*;

    match op {
        Add | Sub | Mul => match (lhs, rhs) {
            (Int(a), Int(b)) => match op {
                Add => i64::checked_add(*a, *b).map(|r| (Int(r), Effects::PURE)),
                Sub => i64::checked_sub(*a, *b).map(|r| (Int(r), Effects::PURE)),
                Mul => i64::checked_mul(*a, *b).map(|r| (Int(r), Effects::PURE)),
                _ => unreachable!(),
            },
            (Float(ab), Float(bb)) => {
                let fa = f64::from_bits(*ab);
                let fb = f64::from_bits(*bb);
                let r = match op {
                    Add => fa + fb,
                    Sub => fa - fb,
                    Mul => fa * fb,
                    _ => unreachable!(),
                };
                Some((Float(r.to_bits()), Effects::PURE))
            }
            _ => None,
        },
        Div => match (lhs, rhs) {
            (Int(a), Int(b)) => {
                if *b == 0 {
                    // 整数除零：运行期会报错，不折叠，保留原语义错误。
                    return None;
                }
                // i64::MIN / -1 会溢出，运行期可能报错或 wrapping，不折叠。
                if *a == i64::MIN && *b == -1 {
                    return None;
                }
                Some((Int(a / b), Effects::PURE))
            }
            (Float(ab), Float(bb)) => {
                let fa = f64::from_bits(*ab);
                let fb = f64::from_bits(*bb);
                // f64 除零按 IEEE 754 产出 Inf/NaN，与 VM 一致，可折叠。
                Some((Float((fa / fb).to_bits()), Effects::PURE))
            }
            _ => None,
        },
        Rem => match (lhs, rhs) {
            (Int(a), Int(b)) => {
                if *b == 0 {
                    return None;
                }
                Some((Int(a % b), Effects::PURE))
            }
            _ => None,
        },
        And | Or => match (lhs, rhs) {
            (Bool(a), Bool(b)) => {
                let r = match op {
                    And => *a && *b,
                    Or => *a || *b,
                    _ => unreachable!(),
                };
                Some((Bool(r), Effects::PURE))
            }
            _ => None,
        },
        Less | LessEqual | Greater | GreaterEqual => match (lhs, rhs) {
            (Int(a), Int(b)) => {
                let r = match op {
                    Less => *a < *b,
                    LessEqual => *a <= *b,
                    Greater => *a > *b,
                    GreaterEqual => *a >= *b,
                    _ => unreachable!(),
                };
                Some((Bool(r), Effects::PURE))
            }
            (Float(ab), Float(bb)) => {
                let fa = f64::from_bits(*ab);
                let fb = f64::from_bits(*bb);
                let r = match op {
                    Less => fa < fb,
                    LessEqual => fa <= fb,
                    Greater => fa > fb,
                    GreaterEqual => fa >= fb,
                    _ => unreachable!(),
                };
                Some((Bool(r), Effects::PURE))
            }
            (Char(a), Char(b)) => {
                let r = match op {
                    Less => *a < *b,
                    LessEqual => *a <= *b,
                    Greater => *a > *b,
                    GreaterEqual => *a >= *b,
                    _ => unreachable!(),
                };
                Some((Bool(r), Effects::PURE))
            }
            _ => None,
        },
        Equal | NotEqual => match (lhs, rhs) {
            (Null, Null) => {
                let r = matches!(op, Equal);
                Some((Bool(r), Effects::PURE))
            }
            (Bool(a), Bool(b)) => {
                let r = (a == b) == matches!(op, Equal);
                Some((Bool(r), Effects::PURE))
            }
            (Int(a), Int(b)) => {
                let r = (a == b) == matches!(op, Equal);
                Some((Bool(r), Effects::PURE))
            }
            (Float(ab), Float(bb)) => {
                let fa = f64::from_bits(*ab);
                let fb = f64::from_bits(*bb);
                // f64 比较：NaN 与任何值（包括自身）都不相等，这是 IEEE 754 与 VM 一致的语义。
                let r = match op {
                    Equal => fa == fb,
                    NotEqual => fa != fb,
                    _ => unreachable!(),
                };
                Some((Bool(r), Effects::PURE))
            }
            (Char(a), Char(b)) => {
                let r = (a == b) == matches!(op, Equal);
                Some((Bool(r), Effects::PURE))
            }
            (String(a), String(b)) => {
                let r = (a == b) == matches!(op, Equal);
                Some((Bool(r), Effects::PURE))
            }
            _ => None,
        },
    }
}

/// 折叠单目运算。
fn fold_unary(op: MirUnaryOp, c: &MirConstant) -> Option<(MirConstant, Effects)> {
    use MirConstant::*;
    use MirUnaryOp::*;

    match op {
        Not => match c {
            Bool(b) => Some((Bool(!b), Effects::PURE)),
            _ => None,
        },
        Neg => match c {
            Int(i) => i.checked_neg().map(|r| (Int(r), Effects::PURE)),
            Float(bits) => Some((Float((-f64::from_bits(*bits)).to_bits()), Effects::PURE)),
            _ => None,
        },
        // Len 的运行期长度取决于对象，编译期无法确定（除非是字符串常量，
        // 但 v0 保守不折叠，避免与 VM 行为不一致）。
        Len => None,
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

    fn make_function() -> MirFunction {
        MirFunction {
            id: func(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: 0,
            },
            params: vec![],
            blocks: vec![],
            entry: block(0),
            flags: MirFunctionFlags::default(),
        }
    }

    fn const_int(module: &mut MirModule, v: i64) -> MirConstantId {
        let id = MirConstantId::new(module.constants.len() as u32);
        module.constants.push(MirConstant::Int(v));
        id
    }

    #[test]
    fn const_fold_binary_add() {
        let mut module = MirModule::new();
        module.functions.push(make_function());
        let c1 = const_int(&mut module, 3);
        let c2 = const_int(&mut module, 5);
        let block = MirBlock {
            id: block(0),
            params: vec![],
            insts: vec![MirInst {
                kind: MirInstKind::Binary {
                    op: MirBinaryOp::Add,
                    dst: value(0),
                    lhs: value(1),
                    rhs: value(2),
                },
                effects: Effects {
                    may_throw: true,
                    is_pure: false,
                    may_gc: false,
					may_suspend: false,
                },
                span: None,
            }],
            terminator: MirTerminator::Return { value: Some(value(0)) },
        };
        // 设置常量环境：value(1) -> 3, value(2) -> 5
        // 需要先有一个 LoadConst 把 value(1)/value(2) 登记为常量
        // 这里直接测试 fold_binary 函数
        let (result, effects) = fold_binary(MirBinaryOp::Add, &MirConstant::Int(3), &MirConstant::Int(5)).unwrap();
        assert_eq!(result, MirConstant::Int(8));
        assert!(effects.is_pure);
    }

    #[test]
    fn const_fold_binary_div_by_zero_not_folded() {
        let result = fold_binary(MirBinaryOp::Div, &MirConstant::Int(1), &MirConstant::Int(0));
        assert!(result.is_none());
    }

    #[test]
    fn const_fold_binary_overflow_not_folded() {
        let result = fold_binary(MirBinaryOp::Mul, &MirConstant::Int(i64::MIN), &MirConstant::Int(-1));
        assert!(result.is_none());
    }

    #[test]
    fn const_fold_unary_not() {
        let (result, effects) = fold_unary(MirUnaryOp::Not, &MirConstant::Bool(true)).unwrap();
        assert_eq!(result, MirConstant::Bool(false));
        assert!(effects.is_pure);
    }

    #[test]
    fn const_fold_unary_len_not_folded() {
        let result = fold_unary(MirUnaryOp::Len, &MirConstant::Int(5));
        assert!(result.is_none());
    }

    #[test]
    fn const_fold_pass_replaces_binary_with_load_const() {
        let mut module = MirModule::new();
        module.functions.push(make_function());
        let c1 = const_int(&mut module, 3);
        let c2 = const_int(&mut module, 5);

        let block = MirBlock {
            id: block(0),
            params: vec![],
            insts: vec![
                MirInst {
                    kind: MirInstKind::LoadConst { dst: value(1), constant: c1 },
                    effects: Effects::PURE,
                    span: None,
                },
                MirInst {
                    kind: MirInstKind::LoadConst { dst: value(2), constant: c2 },
                    effects: Effects::PURE,
                    span: None,
                },
                MirInst {
                    kind: MirInstKind::Binary {
                        op: MirBinaryOp::Add,
                        dst: value(0),
                        lhs: value(1),
                        rhs: value(2),
                    },
                    effects: Effects {
                        may_throw: true,
                        is_pure: false,
                        may_gc: false,
                        may_suspend: false,
                    },
                    span: None,
                },
            ],
            terminator: MirTerminator::Return { value: Some(value(0)) },
        };
        module.functions[0].blocks.push(block);

        let mut fold = ConstFold::new();
        let result = fold.run_fn(0, &mut module.functions[0], &mut module.constants);
        assert!(result.changed());

        // 第三条指令应变成 LoadConst
        let inst = &module.functions[0].blocks[0].insts[2];
        match &inst.kind {
            MirInstKind::LoadConst { constant, .. } => {
                assert_eq!(module.constants[constant.as_usize()], MirConstant::Int(8));
            }
            other => panic!("expected LoadConst, got {other:?}"),
        }
    }
}
