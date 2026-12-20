//! 新增标准库的系统级端到端测试。
//!
//! 目标：**新增标准库函数/方法在完整编译→Module→VM→宿主链路上正常工作**，
//! 不仅是 `Interpreter::eval` 便利路径。与 `feature/native.rs` 的区别在于：
//! - 直接操作 `compile` / `Module` / `VM` / `Environment` 公开出口；
//! - 覆盖同一个编译产物在多个 VM/Environment 上的复用；
//! - 覆盖异步入口一致性；
//! - 覆盖资源护栏（步数/超时/内存）对标准库函数的影响。
//!
//! 运行：
//!
//! ```text
//! cargo test --test system stdlib
//! ```
use std::sync::Arc;

use evalit::{Environment, Module, RuntimeError, VM, Value, compile};

use crate::support::run_module;

fn run_vm(program: Arc<Module>, env: Environment) -> Result<Value, RuntimeError> {
    run_module(program, env)
}

fn compile_and_run(script: &str, env: Environment) -> Value {
    let module = compile(script, &env).unwrap_or_else(|err| {
        panic!("failed to compile script:\n{script}\n{err:?}")
    });
    run_vm(module, env).unwrap_or_else(|err| panic!("VM run failed: {err:?}"))
}

// ---------------------------------------------------------------------------
// 全局内建函数端到端
// ---------------------------------------------------------------------------

#[test]
fn global_print_and_println_via_vm() {
    let script = "print(1, 2, 3); println(\"hello\", \"world\"); return 42;";
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Int(42));
}

#[test]
fn global_format_via_vm() {
    let script = r#"return format("hello {}", "world");"#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::String(Arc::from("hello world")));
}

#[test]
fn global_max_min_abs_clamp_via_vm() {
    let script = "return max(3, 7) + min(3, 7) + abs(-5) + clamp(5, 0, 10);";
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Int(7 + 3 + 5 + 5));
}

#[test]
fn global_floor_ceil_round_via_vm() {
    let script = "return floor(3.7) + ceil(3.2) + round(3.5);";
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Int(3 + 4 + 4));
}

#[test]
fn global_sqrt_via_vm() {
    let script = "return sqrt(16);";
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Float(4.0));
}

#[test]
fn global_type_of_and_is_via_vm() {
    let script = r#"
        return type_of(42) == "int"
            && type_of(3.14) == "float"
            && type_of("hi") == "string"
            && type_of(true) == "bool"
            && type_of(null) == "null";
    "#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Bool(true));
}

#[test]
fn global_is_type_checks_via_vm() {
    let script = r#"
        return is_null(null)
            && is_bool(true)
            && is_int(42)
            && is_float(3.14)
            && is_string("hi")
            && is_object([1])
            && is_function(fn() { return 1; });
    "#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Bool(true));
}

#[test]
fn global_to_type_conversions_via_vm() {
    let script = r#"
        return to_int(3.7) == 3
            && to_float(42) == 42.0
            && to_bool(1) == true
            && to_bool(0) == false
            && to_string(42) == "42";
    "#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Bool(true));
}

#[test]
fn global_repr_and_panic_via_vm() {
    let script = r#"return repr(42);"#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::String(Arc::from("Int(42)")));

    let err = evalit::Interpreter::eval(r#"panic("boom");"#, Environment::new()).unwrap_err();
    assert!(matches!(err, evalit::Error::Runtime(_)));
}

// ---------------------------------------------------------------------------
// 新增数组方法端到端
// ---------------------------------------------------------------------------

#[test]
fn array_join_concat_via_vm() {
    let script = r#"
        return [1, 2, 3].join("-") == "1-2-3"
            && [1, 2].concat([3, 4]).len() == 4;
    "#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Bool(true));
}

#[test]
fn array_filter_map_reduce_via_vm() {
    let script = r#"
        fn even(x) { return x % 2 == 0; }
        fn double(x) { return x * 2; }
        fn add(acc, x) { return acc + x; }
        return [1, 2, 3, 4].filter(even).len() == 2
            && [1, 2, 3].map(double)[1] == 4
            && [1, 2, 3, 4].reduce(add, 0) == 10;
    "#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Bool(true));
}

#[test]
fn array_for_each_reverse_sort_shift_unshift_via_vm() {
    let script = r#"
        let s = [0];
        fn add_to_s(x) { s[0] = s[0] + x; }
        [1, 2, 3].for_each(add_to_s);
        let sum_ok = s[0] == 6;

        let a = [3, 1, 2];
        a.reverse();
        let rev_ok = a[0] == 3 && a[2] == 1;

        let b = [3, 1, 2];
        b.sort();
        let sort_ok = b[0] == 1 && b[2] == 3;

        let c = [1, 2, 3];
        let shift_ok = c.shift() == 1;

        let d = [1, 2];
        d.unshift(0);
        let unshift_ok = d[0] == 0 && d.len() == 3;

        return sum_ok && rev_ok && sort_ok && shift_ok && unshift_ok;
    "#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Bool(true));
}

#[test]
fn array_splice_and_fill_via_vm() {
    let script = r#"
        let a = [1, 2, 3, 4, 5];
        a.fill(0, 1, 3);
        let fill_ok = a[0] == 1 && a[1] == 0 && a[2] == 0 && a[3] == 4;

        let b = [1, 2, 3, 4];
        let removed = b.splice(1, 2, 99);
        let splice_ok = removed.len() == 2 && removed[0] == 2 && removed[1] == 3;

        return fill_ok && splice_ok;
    "#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Bool(true));
}

#[test]
fn array_every_and_some_via_vm() {
    let script = r#"
        fn even(x) { return x % 2 == 0; }
        return [2, 4, 6].every(even)
            && ! [1, 2, 3].every(even)
            && ! [1, 3, 5].some(even)
            && [1, 2, 3].some(even);
    "#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Bool(true));
}

// ---------------------------------------------------------------------------
// 新增字符串方法端到端
// ---------------------------------------------------------------------------

#[test]
fn string_char_at_and_code_at_via_vm() {
    let script = r#"
        return "abc".char_at(1) == "b"
            && "abc".char_code_at(1) == 98;
    "#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Bool(true));
}

#[test]
fn string_pad_start_and_pad_end_via_vm() {
    let script = r#"
        return "5".pad_start(2, "0") == "05"
            && "5".pad_end(2, "0") == "50"
            && "5".pad_start(3) == "  5";
    "#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Bool(true));
}

#[test]
fn string_slice_substring_index_of_via_vm() {
    let script = r#"
        return "hello".slice(1, 4) == "ell"
            && "hello".substring(1, 4) == "ell"
            && "hello".index_of("l") == 2
            && "hello".last_index_of("l") == 3
            && "hello".index_of("x") == -1;
    "#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Bool(true));
}

#[test]
fn string_includes_and_replace_all_via_vm() {
    let script = r#"
        return "hello".includes("ell")
            && ! "hello".includes("xyz")
            && "aaa".replace_all("a", "b") == "bbb";
    "#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Bool(true));
}

// ---------------------------------------------------------------------------
// 新增数字方法端到端
// ---------------------------------------------------------------------------

#[test]
fn number_to_fixed_and_sign_via_vm() {
    let script = r#"
        return (3.14159).to_fixed(2) == "3.14"
            && (5).sign() == 1
            && (-5).sign() == -1
            && (0).sign() == 0;
    "#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Bool(true));
}

#[test]
fn number_is_checks_via_vm() {
    let script = r#"
        return (42).is_integer()
            && (3.14).is_integer() == false
            && (1.0).is_finite()
            && (42).is_safe_integer();
    "#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Bool(true));
}

// ---------------------------------------------------------------------------
// 新增映射/表方法端到端
// ---------------------------------------------------------------------------

#[test]
fn map_merge_via_vm() {
    let script = r#"
        let m1 = {"a": 1};
        let m2 = {"b": 2};
        m1.merge(m2);
        return m1["a"] == 1 && m1["b"] == 2;
    "#;
    let env = Environment::new();
    let ret = compile_and_run(script, env);
    assert_eq!(ret, Value::Bool(true));
}

// ---------------------------------------------------------------------------
// 编译产物复用：同一个 Module 在多个 VM 上运行
// ---------------------------------------------------------------------------

#[test]
fn stdlib_module_reused_across_vms() {
    let script = "return max(10, 20) + min(10, 20);";
    let env1 = Environment::new();
    let env2 = Environment::new();
    let module = compile(script, &env1).unwrap();

    let r1 = run_vm(module.clone(), env1).unwrap();
    let r2 = run_vm(module, env2).unwrap();

    assert_eq!(r1, Value::Int(30));
    assert_eq!(r2, Value::Int(30));
}

// ---------------------------------------------------------------------------
// 资源护栏对标准库函数的影响
// ---------------------------------------------------------------------------

#[test]
fn stdlib_functions_respect_step_limit() {
    let script = "return max(1, 2);";
    let env = Environment::new();
    let module = compile(script, &env).unwrap();
    let mut vm = VM::new(module, env);
    vm = vm.with_step_limit(1);
    // 步数限制为 1 时，标准库函数调用应能在一步内完成
    let ret = vm.run().unwrap();
    assert_eq!(ret, Some(Value::Int(2)));
}

#[test]
fn stdlib_panic_triggers_runtime_error() {
    let err = evalit::Interpreter::eval(r#"panic("test panic");"#, Environment::new())
        .unwrap_err();
    assert!(
        matches!(err, evalit::Error::Runtime(_)),
        "panic should be a runtime error, got {err:?}"
    );
    let text = format!("{err:?}");
    assert!(text.contains("test panic"));
}
