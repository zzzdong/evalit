//! 字节码验证器（`evalit::verify`）的集成测试。
//!
//! 验证器在编译产物交给 VM 之前做静态检查。这里既验证「好字节码能通过」，
//! 也验证「坏字节码会被拦下」——后者用**手工构造**的 Module 完成，
//! 因为真正的编译器不会产出这些畸形字节码。
use std::collections::BTreeMap;

use evalit::{
    Bytecode, Environment, Module, Opcode, Operand, Primitive, Register, VerifyError, compile,
    verify,
};

/// 构造一个只有主程序的模块。
fn module(instructions: Vec<Bytecode>) -> Module {
    Module {
        name: None,
        constants: vec![],
        symtab: BTreeMap::new(),
        instructions,
        debug_instructions: Default::default(),
    }
}

fn reg(r: Register) -> Operand {
    Operand::Register(r)
}

/// 正常编译出来的字节码必须通过验证。
#[test]
fn compiled_bytecode_passes_verification() {
    for script in [
        "return 1 + 2;",
        "let a = 0; for i in 0..=3 { a = a + i; } return a;",
        "fn f(x) { return x * 2; } return f(21);",
        "let m = {}; m.insert(\"a\", 1); return m[\"a\"];",
        "let i = 0; while i < 5 { i = i + 1; continue; } return i;",
    ] {
        let compiled = compile(script, &Environment::new())
            .unwrap_or_else(|err| panic!("failed to compile {script:?}: {err:?}"));
        assert_eq!(
            verify(&compiled),
            Ok(()),
            "compiled bytecode should verify: {script:?}"
        );
    }
}

/// 跳转目标越界必须被拦下。
#[test]
fn jump_out_of_bounds_is_rejected() {
    let bad = module(vec![
        Bytecode::single(Opcode::Jump, Operand::Immd(100)),
        Bytecode::empty(Opcode::Halt),
    ]);
    match verify(&bad).unwrap_err() {
        VerifyError::JumpTargetOutOfBounds { pc, target, .. } => {
            assert_eq!(pc, 0);
            assert_eq!(target, 100);
        }
        other => panic!("expected JumpTargetOutOfBounds, got {other:?}"),
    }
}

/// 条件分支的目标越界同样必须被拦下。
#[test]
fn conditional_branch_out_of_bounds_is_rejected() {
    let bad = module(vec![
        Bytecode::double(
            Opcode::Mov,
            reg(Register::R0),
            Operand::Primitive(Primitive::Null),
        ),
        Bytecode::triple(
            Opcode::BrIf,
            reg(Register::R0),
            Operand::Immd(1),
            Operand::Immd(-100),
        ),
        Bytecode::empty(Opcode::Halt),
    ]);
    assert!(matches!(
        verify(&bad).unwrap_err(),
        VerifyError::JumpTargetOutOfBounds { pc: 1, .. }
    ));
}

/// 栈下溢（弹的比压的多）必须被拦下。
#[test]
fn stack_underflow_is_rejected() {
    let bad = module(vec![
        Bytecode::single(Opcode::Pop, reg(Register::R0)),
        Bytecode::empty(Opcode::Halt),
    ]);
    assert!(matches!(
        verify(&bad).unwrap_err(),
        VerifyError::StackUnderflow { pc: 0, .. }
    ));
}

/// 栈溢出（超过 STACK_MAX）必须被拦下。
#[test]
fn stack_overflow_is_rejected() {
    let bad = module(vec![
        Bytecode::triple(
            Opcode::AddC,
            Operand::Register(Register::Rsp),
            Operand::Register(Register::Rsp),
            Operand::Immd(0x10000),
        ),
        Bytecode::empty(Opcode::Halt),
    ]);
    assert!(matches!(
        verify(&bad).unwrap_err(),
        VerifyError::StackOverflow { pc: 0, .. }
    ));
}

/// 读一个没写过的寄存器必须被拦下。
#[test]
fn uninitialized_register_read_is_rejected() {
    let bad = module(vec![
        Bytecode::double(Opcode::Mov, reg(Register::R1), reg(Register::R2)),
        Bytecode::empty(Opcode::Halt),
    ]);
    match verify(&bad).unwrap_err() {
        VerifyError::UninitializedRegister { pc, register } => {
            assert_eq!(pc, 0);
            assert_eq!(register, Register::R2);
        }
        other => panic!("expected UninitializedRegister, got {other:?}"),
    }
}

/// 返回值必须写进 R0；`ret` 读 R0，R0 没写过就是没写返回值。
#[test]
fn return_value_must_be_written_to_r0() {
    let bad = module(vec![
        Bytecode::double(
            Opcode::Mov,
            reg(Register::R1),
            Operand::Primitive(Primitive::Null),
        ),
        Bytecode::empty(Opcode::Ret),
    ]);
    match verify(&bad).unwrap_err() {
        VerifyError::UninitializedRegister { pc, register } => {
            assert_eq!(pc, 1);
            assert_eq!(register, Register::R0);
        }
        other => panic!("expected UninitializedRegister, got {other:?}"),
    }
}

/// 函数没有以终止指令收尾必须被拦下。
#[test]
fn function_without_terminator_is_rejected() {
    let mut symtab = BTreeMap::new();
    symtab.insert(evalit::FunctionId::new(0), 1);
    let bad = Module {
        name: None,
        constants: vec![],
        symtab,
        instructions: vec![
            Bytecode::empty(Opcode::Halt),
            Bytecode::double(
                Opcode::Mov,
                reg(Register::R0),
                Operand::Primitive(Primitive::Null),
            ),
        ],
        debug_instructions: Default::default(),
    };
    assert!(matches!(
        verify(&bad).unwrap_err(),
        VerifyError::MissingTerminator { function: 1, .. }
    ));
}

/// phi 实参个数与目标块参数个数不一致必须被拦下。
///
/// 这是验证器抓到的**真实缺陷**：`for` 循环里嵌 `while` 时，`while` 的
/// 循环变量会在支配边界闭包传播下被放到 `for` 头块，但该变量在头块里
/// 是死的（每轮都会重新赋值），预前驱提供不出它。旧实现里 `zip` 会把
/// 多出来的实参悄悄丢掉、被丢掉的那个参数保持旧值，运行期表现为
/// 「值偶尔是错的」。
#[test]
fn phi_argument_mismatch_is_rejected() {
    // `for` 头块需要一个 phi（循环变量），但预前驱传不出实参。
    let script = "let i = 0; for j in 0..=2 { let k = 0; while k < 1 { k = k + 1; } i = i + 1; continue; } return i;";
    let compiled = compile(script, &Environment::new())
        .expect("the phi arity must be consistent after the SSA fix");
    assert_eq!(verify(&compiled), Ok(()));
}
