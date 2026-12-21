//! 调用约定回归：返回值走通用寄存器 R0（类比 x86-64 RAX / AArch64 x0），
//! 不再有专用 Rv 伪寄存器；R0 仍参与普通分配，调用点按 caller-clobbered 处理。
use evalit::{Environment, Interpreter, Null, OwnedValue};

fn run(script: &str) -> OwnedValue {
    Interpreter::eval(script, Environment::new())
        .unwrap()
        .unwrap()
}

#[test]
fn return_value_uses_a_general_register() {
    let script = r#"
    fn add(a, b) {
        return a + b;
    }
    let keep = 100;
    let r = add(3, 4);
    return keep + r;
    "#;
    assert_eq!(run(script), 107i64);
}

#[test]
fn function_without_return_yields_null() {
    let script = r#"
    fn noop() {
        let x = 1;
    }
    let r = noop();
    return r;
    "#;
    assert_eq!(run(script), Null);
}

#[test]
fn value_live_in_return_register_survives_calls() {
    let script = r#"
    fn add(a, b) {
        return a + b;
    }
    let a = 1;
    let b = 2;
    let c = 3;
    let d = 4;
    let first = add(a, b);
    let second = add(c, d);
    return a + b + c + d + first + second;
    "#;
    assert_eq!(run(script), 20i64);
}

#[test]
fn script_without_return_yields_null() {
    let script = r#"
    let a = 1;
    a = a + 1;
    "#;
    assert_eq!(run(script), Null);
}

/// `CallMethod` 可能回调脚本（map/filter/reduce 等）；活跃寄存器在调用前必须备份。
#[test]
fn live_register_survives_method_call_with_nested_callback() {
    let script = r#"
    let keys = [1, 2];
    let before = keys.len();
    let mapped = [3, 4].map(|v| {
        keys.push(v);
        return v * 10;
    });
    return before * 100 + keys.len() * 10 + mapped[1];
    "#;
    // before=2, keys.len()=4, mapped[1]=40 → 200 + 40 + 40 = 280。
    assert_eq!(run(script), 280i64);
}

/// `CallNative`（pcall 回调脚本）同样会改写寄存器；调用前必须备份活跃寄存器。
#[test]
fn live_register_survives_native_call_with_script_callback() {
    let script = r#"
    let x = 5;
    let r = pcall(|| {
        let a = 1;
        let b = 2;
        let c = 3;
        return a + b + c;
    });
    return x * 10 + r[1];
    "#;
    assert_eq!(run(script), 56i64);
}

/// 普通方法调用（内建方法）期间，跨调用的活跃寄存器同样不能丢。
#[test]
fn live_register_survives_simple_method_call() {
    let script = r#"
    let m = {};
    m.insert("a", 1);
    let first = m.len();
    let second = m.len();
    return first * 10 + second;
    "#;
    assert_eq!(run(script), 11i64);
}
