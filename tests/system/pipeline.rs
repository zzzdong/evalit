//! 编译流水线：源码 → 编译器 → `Module` → `VM` → 宿主环境。
//!
//! 与 `embedding.rs` 的单向嵌入示例不同，这里强调「多个模块一起工作」：
//! 编译产物复用、类型化宿主返回值、native 函数、错误分层、组合脚本、
//! 同步/异步入口一致性。
use std::sync::Arc;

use evalit::{
    Environment, Error, Interpreter, Module, OwnedValue, RuntimeError, VM, compile, eval,
};

use crate::support::run_module;

/// JSON 边界 API 不依赖 `serde` feature，且超深 JSON 树返回 RangeError。
#[test]
fn json_conversion_is_feature_independent_and_depth_limited() {
    let env = Environment::new();
    let module = compile("return 1;", &env).unwrap();
    let mut vm = VM::new(module, env);

    let shallow = serde_json::json!({"a": [1, 2]});
    let value = evalit::json_to_value(&shallow, &mut vm).expect("shallow json");
    let back = evalit::value_to_json(&value).expect("back to json");
    assert_eq!(back, shallow);

    let mut deep = serde_json::Value::from(0);
    for _ in 0..130 {
        deep = serde_json::Value::Array(vec![deep]);
    }
    let err = evalit::json_to_value(&deep, &mut vm).expect_err("overdeep json must fail");
    assert!(
        matches!(err.inner(), RuntimeError::RangeError(_)),
        "unexpected error: {err:?}"
    );
}

fn run_vm(program: Arc<Module>, env: Environment) -> Result<OwnedValue, RuntimeError> {
    run_module(program, env)
}

#[test]
fn compiler_vm_pipeline_agrees_with_interpreter() {
    let script = r#"
    fn add(a, b) {
        return a + b;
    }
    return add(20, 22);
    "#;
    let env = Environment::new();
    let module = compile(script, &env).unwrap();
    let via_vm = run_vm(module, env.clone()).unwrap();
    let via_interpreter = Interpreter::eval(script, env).unwrap().unwrap();
    assert_eq!(via_vm, 42i64);
    assert_eq!(via_interpreter, 42i64);
}

#[test]
fn one_module_runs_with_different_environments() {
    let script = "return factor * 3;";
    let env1 = Environment::new().with_variable("factor", 4i64);
    let env2 = Environment::new().with_variable("factor", 7i64);

    let module = compile(script, &env1).unwrap();

    let r1 = run_vm(module.clone(), env1).unwrap();
    let r2 = run_vm(module, env2).unwrap();

    assert_eq!(r1, 12i64);
    assert_eq!(r2, 21i64);
}

#[test]
fn host_values_can_be_read_back_from_environment() {
    let mut env = Environment::new();
    env.insert("x", 42i64);

    let script = "return x;";
    let module = compile(script, &env).unwrap();

    let ret = run_vm(module, env).unwrap();
    assert_eq!(ret, 42i64);
}

#[test]
fn host_string_value_crosses_the_whole_pipeline() {
    let mut env = Environment::new();
    env.insert("greet", "hello".to_string());

    let script = "return greet;";
    let module = compile(script, &env).unwrap();
    let ret = run_vm(module, env).unwrap();

    match ret {
        OwnedValue::String(s) => assert_eq!(s.as_ref(), "hello"),
        _ => panic!("expected string"),
    }
}

#[test]
fn typed_eval_reports_type_mismatch_as_runtime_error() {
    let err = eval::<i64>("return true;", Environment::new()).unwrap_err();
    assert!(matches!(err, Error::Runtime(_)));
}

#[test]
fn module_exposes_a_consistent_snapshot() {
    let script = "return 7;";
    let env = Environment::new();
    let module = compile(script, &env).unwrap();

    // 同一个 module 可以用于多个 VM 实例
    let ret1 = run_vm(module.clone(), Environment::new()).unwrap();
    let ret2 = run_vm(module, Environment::new()).unwrap();

    assert_eq!(ret1, 7i64);
    assert_eq!(ret2, 7i64);
}

#[tokio::test]
async fn async_entry_matches_sync_entry() {
    let script = "return 42;";
    let env = Environment::new();

    let module = compile(script, &env).unwrap();
    let async_ret = {
        let mut vm = VM::new(module.clone(), env.clone());
        vm.run_async().await.unwrap()
    }
    .unwrap();

    let sync_ret = run_vm(module, env).unwrap();

    assert_eq!(async_ret, 42i64);
    assert_eq!(sync_ret, 42i64);
}

#[test]
fn typed_eval_returns_host_values() {
    let env = Environment::new().with_variable("answer", 42i64);

    let ret = eval::<i64>("return answer;", env).unwrap();
    assert_eq!(ret, Some(42));
}

#[test]
fn compiler_vm_pipeline_agrees_with_interpreter2() {
    let script = r#"
    return 100;
    "#;
    let env = Environment::new();
    let module = compile(script, &env).unwrap();
    let via_vm = run_vm(module, env).unwrap();
    assert_eq!(via_vm, 100i64);
}

#[test]
fn compile_and_runtime_failures_are_distinct() {
    // 编译错误
    let compile_err = compile("let = 1;", &Environment::new());
    assert!(compile_err.is_err());

    // 运行时错误
    let script = "return 1/0;";
    let module = compile(script, &Environment::new()).unwrap();
    let runtime_err = run_vm(module, Environment::new());
    assert!(runtime_err.is_err());
}

#[test]
fn environment_is_reusable_across_compilations() {
    let mut env = Environment::new();
    env.insert("base", 100i64);

    let script1 = "return base + 1;";
    let module1 = compile(script1, &env).unwrap();
    let ret1 = run_vm(module1, env.clone()).unwrap();
    assert_eq!(ret1, 101i64);

    let script2 = "return base * 2;";
    let module2 = compile(script2, &env).unwrap();
    let ret2 = run_vm(module2, env).unwrap();
    assert_eq!(ret2, 200i64);
}
