//! 常量折叠 pass（ConstFold）。
//!
//! 规则（见 `docs/MIR-REFACTOR-DESIGN.md` 第 6.2 节）：
//! - 只折叠纯标量整数/浮点/布尔/字符与比较运算；
//! - 无错误风险的操作才能折叠：整数除零、溢出、负数/类型错误等不折叠；
//! - 浮点 NaN 比较在 VM 中会抛错，不折叠；
//! - Char 大小比较在 VM 中没有实现（会抛错），不折叠；Char 相等可折叠；
//! - f64 除零按 IEEE 754 产出 Inf/NaN，与 VM 运行期一致，可折叠；
//! - 动态类型不确定的操作（操作数类型不匹配）不折叠，保守处理。
//!
//! 实现：单块内常量传播。操作数既可以是 `LoadConst` 定义的值，也可以是
//! 内联常量 `MirOperand::Constant`。折叠结果写回常量池并替换为 `LoadConst`。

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

fn intern_constant(constants: &mut Vec<MirConstant>, constant: MirConstant) -> MirConstantId {
    if let Some(index) = constants.iter().position(|c| c == &constant) {
        return MirConstantId::new(index as u32);
    }
    let id = MirConstantId::new(constants.len() as u32);
    constants.push(constant);
    id
}

fn operand_constant(
    operand: &MirOperand,
    env: &BTreeMap<MirValueId, MirConstant>,
    constants: &[MirConstant],
) -> Option<MirConstant> {
    match operand {
        MirOperand::Value(v) => env.get(v).cloned(),
        MirOperand::Constant(c) => constants.get(c.as_usize()).cloned(),
        MirOperand::Function(_) => None,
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
            let mut env: BTreeMap<MirValueId, MirConstant> = BTreeMap::new();

            for inst in block.insts.iter_mut() {
                let mut new_kind: Option<MirInstKind> = None;

                match &inst.kind {
                    MirInstKind::LoadConst { dst, constant } => {
                        if let Some(value) = constants.get(constant.as_usize()) {
                            env.insert(*dst, value.clone());
                        }
                    }
                    MirInstKind::Move { dst, src } => {
                        if inst.effects.is_pure
                            && !inst.effects.may_throw
                            && !inst.effects.may_gc
                            && !inst.effects.may_suspend
                            && let Some(value) = operand_constant(src, &env, constants)
                        {
                            env.insert(*dst, value);
                        }
                    }
                    MirInstKind::Binary { op, dst, lhs, rhs } => {
                        let lhs_value = operand_constant(lhs, &env, constants);
                        let rhs_value = operand_constant(rhs, &env, constants);
                        if let (Some(lhs_value), Some(rhs_value)) = (lhs_value, rhs_value)
                            && let Some(result) = fold_binary(*op, &lhs_value, &rhs_value)
                        {
                            let new_id = intern_constant(constants, result);
                            env.insert(*dst, constants[new_id.as_usize()].clone());
                            new_kind = Some(MirInstKind::LoadConst {
                                dst: *dst,
                                constant: new_id,
                            });
                        }
                    }
                    MirInstKind::Unary { op, dst, src } => {
                        if let Some(value) = operand_constant(src, &env, constants)
                            && let Some(result) = fold_unary(*op, &value)
                        {
                            let new_id = intern_constant(constants, result);
                            env.insert(*dst, constants[new_id.as_usize()].clone());
                            new_kind = Some(MirInstKind::LoadConst {
                                dst: *dst,
                                constant: new_id,
                            });
                        }
                    }
                    _ => {}
                }

                if let Some(kind) = new_kind {
                    inst.kind = kind;
                    inst.effects = Effects::PURE;
                    changed = PassResult::Changed;
                }
            }
        }

        changed
    }
}

/// 折叠二元运算。返回 `None` 表示不能安全折叠。
fn fold_binary(op: MirBinaryOp, lhs: &MirConstant, rhs: &MirConstant) -> Option<MirConstant> {
    use MirBinaryOp::*;
    use MirConstant::*;

    match op {
        Add | Sub | Mul => match (lhs, rhs) {
            (Int(a), Int(b)) => match op {
                Add => i64::checked_add(*a, *b).map(Int),
                Sub => i64::checked_sub(*a, *b).map(Int),
                Mul => i64::checked_mul(*a, *b).map(Int),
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
                Some(Float(r.to_bits()))
            }
            _ => None,
        },
        Div => match (lhs, rhs) {
            (Int(a), Int(b)) => {
                if *b == 0 {
                    return None;
                }
                if *a == i64::MIN && *b == -1 {
                    return None;
                }
                Some(Int(a / b))
            }
            (Float(ab), Float(bb)) => {
                let fa = f64::from_bits(*ab);
                let fb = f64::from_bits(*bb);
                Some(Float((fa / fb).to_bits()))
            }
            _ => None,
        },
        Rem => match (lhs, rhs) {
            (Int(a), Int(b)) => {
                if *b == 0 || (*a == i64::MIN && *b == -1) {
                    return None;
                }
                Some(Int(a % b))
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
                Some(Bool(r))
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
                Some(Bool(r))
            }
            (Float(ab), Float(bb)) => {
                let fa = f64::from_bits(*ab);
                let fb = f64::from_bits(*bb);
                // VM 对 NaN 比较会运行期报错（compare_values 返回 None -> Err），
                // 不能把它折成 false/true。
                let ordering = fa.partial_cmp(&fb)?;
                let r = match op {
                    Less => ordering == std::cmp::Ordering::Less,
                    LessEqual => ordering != std::cmp::Ordering::Greater,
                    Greater => ordering == std::cmp::Ordering::Greater,
                    GreaterEqual => ordering != std::cmp::Ordering::Less,
                    _ => unreachable!(),
                };
                Some(Bool(r))
            }
            // VM compare_values 未实现 Char 分支，Char 排序会运行期报错，不折叠。
            _ => None,
        },
        Equal | NotEqual => match (lhs, rhs) {
            (Null, Null) => Some(Bool(matches!(op, Equal))),
            (Bool(a), Bool(b)) => Some(Bool((a == b) == matches!(op, Equal))),
            (Int(a), Int(b)) => Some(Bool((a == b) == matches!(op, Equal))),
            (Byte(a), Byte(b)) => Some(Bool((a == b) == matches!(op, Equal))),
            (Float(ab), Float(bb)) => {
                let fa = f64::from_bits(*ab);
                let fb = f64::from_bits(*bb);
                let r = match op {
                    Equal => fa == fb,
                    NotEqual => fa != fb,
                    _ => unreachable!(),
                };
                Some(Bool(r))
            }
            (Char(a), Char(b)) => Some(Bool((a == b) == matches!(op, Equal))),
            (String(a), String(b)) => Some(Bool((a == b) == matches!(op, Equal))),
            _ => None,
        },
    }
}

/// 折叠单目运算。
fn fold_unary(op: MirUnaryOp, c: &MirConstant) -> Option<MirConstant> {
    use MirConstant::*;
    use MirUnaryOp::*;

    match op {
        Not => match c {
            Bool(b) => Some(Bool(!b)),
            _ => None,
        },
        Neg => match c {
            Int(i) => i.checked_neg().map(Int),
            Float(bits) => Some(Float((-f64::from_bits(*bits)).to_bits())),
            _ => None,
        },
        Len => None,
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
        assert_eq!(
            fold_binary(MirBinaryOp::Add, &MirConstant::Int(3), &MirConstant::Int(5)),
            Some(MirConstant::Int(8))
        );
    }

    #[test]
    fn const_fold_binary_div_by_zero_not_folded() {
        assert!(
            fold_binary(MirBinaryOp::Div, &MirConstant::Int(1), &MirConstant::Int(0)).is_none()
        );
    }

    #[test]
    fn const_fold_binary_overflow_not_folded() {
        assert!(
            fold_binary(
                MirBinaryOp::Mul,
                &MirConstant::Int(i64::MIN),
                &MirConstant::Int(-1)
            )
            .is_none()
        );
    }

    #[test]
    fn const_fold_rem_min_not_folded() {
        assert!(
            fold_binary(
                MirBinaryOp::Rem,
                &MirConstant::Int(i64::MIN),
                &MirConstant::Int(-1)
            )
            .is_none()
        );
    }

    #[test]
    fn const_fold_char_ordering_not_folded() {
        assert!(
            fold_binary(
                MirBinaryOp::Less,
                &MirConstant::Char('a'),
                &MirConstant::Char('b')
            )
            .is_none()
        );
        assert_eq!(
            fold_binary(
                MirBinaryOp::Equal,
                &MirConstant::Char('a'),
                &MirConstant::Char('a')
            ),
            Some(MirConstant::Bool(true))
        );
    }

    #[test]
    fn const_fold_nan_compare_not_folded() {
        let nan = MirConstant::Float(f64::NAN.to_bits());
        let one = MirConstant::Float(1.0f64.to_bits());
        assert!(fold_binary(MirBinaryOp::Less, &nan, &one).is_none());
        assert!(fold_binary(MirBinaryOp::GreaterEqual, &one, &nan).is_none());
        assert_eq!(
            fold_binary(MirBinaryOp::Equal, &nan, &nan),
            Some(MirConstant::Bool(false))
        );
    }

    #[test]
    fn const_fold_unary_not() {
        assert_eq!(
            fold_unary(MirUnaryOp::Not, &MirConstant::Bool(true)),
            Some(MirConstant::Bool(false))
        );
    }

    #[test]
    fn const_fold_unary_len_not_folded() {
        assert!(fold_unary(MirUnaryOp::Len, &MirConstant::Int(5)).is_none());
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
                    kind: MirInstKind::LoadConst {
                        dst: value(1),
                        constant: c1,
                    },
                    effects: Effects::PURE,
                    span: None,
                },
                MirInst {
                    kind: MirInstKind::LoadConst {
                        dst: value(2),
                        constant: c2,
                    },
                    effects: Effects::PURE,
                    span: None,
                },
                MirInst {
                    kind: MirInstKind::Binary {
                        op: MirBinaryOp::Add,
                        dst: value(0),
                        lhs: MirOperand::Value(value(1)),
                        rhs: MirOperand::Value(value(2)),
                    },
                    effects: Effects::THROW,
                    span: None,
                },
            ],
            terminator: MirTerminator::Return {
                value: Some(MirOperand::Value(value(0))),
            },
        };
        module.functions[0].blocks.push(block);

        let mut fold = ConstFold::new();
        let result = fold.run_fn(0, &mut module.functions[0], &mut module.constants);
        assert!(result.changed());

        let inst = &module.functions[0].blocks[0].insts[2];
        match &inst.kind {
            MirInstKind::LoadConst { constant, .. } => {
                assert_eq!(module.constants[constant.as_usize()], MirConstant::Int(8));
            }
            other => panic!("expected LoadConst, got {other:?}"),
        }
    }
}
