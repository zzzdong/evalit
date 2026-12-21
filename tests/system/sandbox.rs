//! 能力沙箱：`Environment::empty()` / `with_builtins` 白名单。
//!
//! `Environment::new()` 安装全部默认全局函数（含 `print` / `pcall` / `panic`）；
//! 需要最小权限的宿主可以改用空环境 + 白名单，只暴露脚本真正需要的能力。
use evalit::{Environment, Interpreter, RuntimeError};

fn eval_value(script: &str, env: Environment) -> evalit::OwnedValue {
    Interpreter::eval(script, env)
        .expect("script should evaluate")
        .expect("script should return a value")
}

#[test]
fn empty_environment_has_no_builtin_functions() {
    let env = Environment::empty();
    assert_eq!(env.keys().count(), 0);

    let err = Interpreter::eval("return len([1, 2]);", env).expect_err("len must be absent");
    assert!(
        matches!(err, evalit::Error::Compile(_)),
        "unknown builtin should be a compile error, got {err:?}"
    );
}

#[test]
fn empty_environment_still_supports_host_values_and_functions() {
    let env = Environment::empty()
        .with_variable("base", 10i64)
        .with_function("double", |x: i64| x * 2);
    let value = eval_value("return double(base) + 22;", env);
    assert_eq!(value, 42i64);
}

#[test]
fn builtin_allowlist_exposes_only_requested_functions() {
    let env = Environment::with_builtins(["len", "assert"]).expect("valid allowlist");

    // 白名单内可用。
    assert_eq!(eval_value("return len([1, 2, 3]);", env.clone()), 3i64);
    assert_eq!(eval_value("assert(true); return 1;", env.clone()), 1i64);

    // 未列入白名单的能力在编译期就不可见。
    for script in [
        "print(1);",
        "return pcall(len, [1]);",
        "return abs(-1);",
        "panic(1);",
    ] {
        let err = Interpreter::eval(script, env.clone()).expect_err("must be rejected");
        assert!(
            matches!(err, evalit::Error::Compile(_)),
            "script `{script}` should fail at compile time, got {err:?}"
        );
    }
}

#[test]
fn unknown_builtin_in_allowlist_is_reported() {
    let err = Environment::with_builtins(["len", "definitely_not_a_builtin"])
        .expect_err("unknown builtin must be rejected");
    assert!(
        matches!(err, RuntimeError::SymbolNotFound { ref name } if name.contains("definitely_not_a_builtin")),
        "unexpected error: {err:?}"
    );
}

#[test]
fn default_environment_keeps_full_builtin_surface() {
    let env = Environment::new();
    assert!(env.keys().any(|name| name == "print"));
    assert_eq!(eval_value("return len([1, 2]);", env), 2i64);
}
