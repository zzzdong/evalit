//! 嵌入式引擎能力：Lua 风格 table、全局内建、protected call、repeat/until、length 运算。
use evalit::{Environment, Interpreter};

use crate::support::{expect_compile_error, init_logger};

fn eval(script: &str) -> evalit::OwnedValue {
    Interpreter::eval(script, Environment::new())
        .unwrap_or_else(|err| panic!("script should evaluate:\n{script}\n{err:?}"))
        .unwrap_or(evalit::OwnedValue::Null)
}

#[test]
fn table_literals_indexing_properties_and_methods() {
    init_logger();
    let script = r#"
    let t = {
        10,
        20,
        name = "alice",
        ["dynamic"] = 30,
    };
    let first = t[1] + t[2];
    let named = t.name == "alice" && t["dynamic"] == 30;
    let bonus = 1;
    if !named { bonus = 0; }
    t.age = 7;
    t.push(100);
    let pushed = t.pop();
    t[3] = 99;
    for k in { a = 1, b = 2, c = 3 } {
        if k == "a" {
            t.a = 1;
        } else if k == "b" {
            t.b = 2;
        } else {
            t.c = 3;
        }
    }
    return first + t[3] + t.age + pushed + t.a + t.b + t.c + #t + bonus;
    "#;
    // 表共有 9 个键：1,2,name,dynamic,age,3,a,b,c。
    assert_eq!(eval(script), 30 + 99 + 7 + 100 + 1 + 2 + 3 + 9 + 1);
}

#[test]
fn table_iteration_is_deterministic_and_supports_key_types() {
    init_logger();
    let script = r#"
    let t = { z = 3, a = 1, m = 2 };
    let order = "";
    for k in t {
        if k == "a" { order += "a"; }
        if k == "m" { order += "m"; }
        if k == "z" { order += "z"; }
    }
    t[true] = "yes";
    t[1.5] = "float";
    return order == "amz" && t[true] == "yes" && t[1.5] == "float" && len(t) == 5;
    "#;
    assert_eq!(eval(script), true);
}

#[test]
fn pairs_global_and_multi_binding_for_loop() {
    init_logger();
    let script = r#"
    let t = { b = 2, a = 1, c = 3 };
    let order = "";
    let total = 0;
    for k, v in pairs(t) {
        if k == "a" { order += "a"; };
        if k == "b" { order += "b"; };
        if k == "c" { order += "c"; };
        total += v;
    }
    let arr_total = 0;
    for i, v in pairs([10, 20, 30]) {
        arr_total += i * 100 + v;
    }
    return order == "abc" && total == 6 && arr_total == 360;
    "#;
    assert_eq!(eval(script), true);
}

#[test]
fn repeat_until_runs_body_at_least_once_and_handles_break_continue() {
    init_logger();
    let script = r#"
    let i = 0;
    let sum = 0;
    repeat {
        i += 1;
        if i % 2 == 0 { continue; };
        sum += i;
    } until i >= 5;

    let j = 0;
    repeat {
        j += 1;
        if j == 3 { break; };
    } until false;
    return sum * 10 + j;
    "#;
    assert_eq!(eval(script), 93i64);

    let script = r#"
    let n = 0;
    repeat {
        n += 1;
    } until true;
    return n;
    "#;
    assert_eq!(eval(script), 1i64);
}

#[test]
fn length_operator_and_chars() {
    init_logger();
    let script = r#"
    let arr = [1, 2, 3];
    let s = "hello";
    let t = { a = 1, b = 2 };
    let chars = s.chars();
    return #arr == 3 && #s == 5 && #t == 2 && #chars == 5 && chars[1] == 'e';
    "#;
    assert_eq!(eval(script), true);
    expect_compile_error("return #42;");
}

#[test]
fn default_global_builtins() {
    init_logger();
    let script = r#"
    return type(1) == "int"
        && type("x") == "string"
        && type(true) == "bool"
        && type([1]) == "array"
        && type({ a = 1 }) == "table"
        && type(|| { return 1; }) == "function"
        && tostring(42) == "42"
        && tostring("hi") == "hi"
        && tonumber("42") == 42
        && tonumber("ff", 16) == 255
        && tonumber("0x10") == 16
        && tonumber("nope") == null
        && len([1, 2, 3]) == 3
        && assert(true) == true;
    "#;
    assert_eq!(eval(script), true);
}

#[test]
fn pcall_and_error_values_isolate_failures() {
    init_logger();
    let script = r#"
    fn add(a, b) { return a + b; }
    let ok = pcall(add, 20, 22);
    let bad = pcall(|| { error("boom"); });
    let failed = pcall(|| { assert(false, "nope"); });
    let caught = pcall(|| { let a = [1]; return a[9]; });
    return ok[0] && ok[1] == 42
        && !bad[0] && bad[1] == "boom"
        && !failed[0] && failed[1] == "nope"
        && !caught[0]
        && type(caught[1]) == "string";
    "#;
    assert_eq!(eval(script), true);

    let script = r#"
    let nested = pcall(|| {
        let inner = pcall(|| { error({ code = 7 }); });
        return inner[0] == false && inner[1].code == 7;
    });
    return nested[0] && nested[1];
    "#;
    assert_eq!(eval(script), true);
}

#[test]
fn maps_remain_backward_compatible_with_table_runtime() {
    init_logger();
    let script = r#"
    let m = {"a": 1, "b": 2};
    m.insert("c", 3);
    m.remove("b");
    let key_count = 0;
    for k in m {
        if m.has(k) { key_count += 1; }
    }
    return m.len() * 10 + m["a"] + m["c"] + key_count;
    "#;
    assert_eq!(eval(script), 2 * 10 + 1 + 3 + 2);
}
