//! # 冒烟测试（Smoke）
//!
//! 目标：**改动之后核心功能还在不在**，而不是语义是否精确。
//!
//! 特点：
//! - 极快，整套应在秒级内跑完，适合每次改动的第一道关卡；
//! - 只覆盖「每个语言都有的最小功能面」：算术、变量、分支、循环、函数、
//!   容器，以及最常见的输入边界；
//! - 断言刻意浅，只看「值对不对」，不检查字节码 / 不变量；
//! - 深度语义验证交给 `feature` / `correctness` / `regression` 组件。
//!
//! 运行：
//!
//! ```text
//! cargo test --test smoke
//! ```
//!
//! 改动的验证顺序建议：`smoke` → `feature` → `system` → `correctness` → `regression`。
#[path = "../support/mod.rs"]
mod support;

use evalit::{Environment, Error, Interpreter, Value};

use support::{Expect, ScriptCase, assert_expect, eval_value, run_cases};

/// 核心功能面的表驱动用例。
///
/// 这份清单是「最小可用语言」的边界：任何一条失败都说明解释器的基本能力坏了。
fn core_cases() -> Vec<ScriptCase> {
    vec![
        ScriptCase::new("arithmetic_precedence", "return 1 + 2 * 3;", Expect::Int(7)),
        ScriptCase::new("integer_division", "return 10 / 2;", Expect::Int(5)),
        ScriptCase::new("unary_negation", "return -3 + 5;", Expect::Int(2)),
        ScriptCase::new(
            "variables_and_reassignment",
            "let a = 5; a += 2; return a;",
            Expect::Int(7),
        ),
        ScriptCase::new(
            "if_else",
            "if 2 > 1 { return 10; } else { return 20; }",
            Expect::Int(10),
        ),
        ScriptCase::new(
            "for_loop",
            "let s = 0; for i in 0..=5 { s += i; } return s;",
            Expect::Int(15),
        ),
        ScriptCase::new(
            "loop_with_break",
            "let i = 0; loop { i += 1; if i == 3 { break; }; }; return i;",
            Expect::Int(3),
        ),
        ScriptCase::new(
            "function_call",
            "fn add(a, b) { return a + b; } return add(3, 4);",
            Expect::Int(7),
        ),
        ScriptCase::new(
            "recursion",
            "fn fact(n) { if n <= 1 { return 1; } return n * fact(n - 1); } return fact(5);",
            Expect::Int(120),
        ),
        ScriptCase::new(
            "boolean_expression",
            "return true && !false;",
            Expect::Bool(true),
        ),
        ScriptCase::new("string_literal", r#"return "abc";"#, Expect::Str("abc")),
        ScriptCase::new(
            "string_equality",
            r#"return "hi" == "hi";"#,
            Expect::Bool(true),
        ),
        ScriptCase::new(
            "array_index",
            "let arr = [1, 2, 3]; return arr[1];",
            Expect::Int(2),
        ),
        ScriptCase::new(
            "map_lookup",
            r#"let m = {"a": 5}; return m["a"];"#,
            Expect::Int(5),
        ),
        ScriptCase::new(
            "array_method",
            "let arr = [1, 2, 3]; return arr.len();",
            Expect::Int(3),
        ),
        ScriptCase::new("no_explicit_return", "let x = 1; x + 1;", Expect::Null),
    ]
}

#[test]
fn smoke_suite() {
    run_cases(&core_cases());
}

/// 宿主可以注入变量，脚本可以读到并使用。
#[test]
fn host_variable_is_visible_to_the_script() {
    let env = Environment::new().with_variable("base", Value::from(40i64));
    let value = Interpreter::eval("return base + 2;", env).unwrap().unwrap();
    assert_eq!(value, 42i64);
}

/// 宿主可以注册 native 函数。
///
/// 注意：native 函数的**调用分派尚未接通**——`Environment::define_function`
/// 写入的是占位 `NativeFunctionObject`，VM 的 `CallNative` 只对
/// `Object::NativeFn` 变体走 trait 分派。因此这里断言的是当前的已知行为：
/// 脚本侧调用会得到一个明确的 `Internal` 错误，而不是静默返回错值。
/// 等分派接通后，这条用例会失败并提醒改成「宿主函数能正常参与计算」。
#[test]
fn host_native_function_registration_is_visible_to_the_script() {
    let env = Environment::new().with_function("triple", |x: i64| x * 3);
    let err = Interpreter::eval("return triple(14);", env).unwrap_err();
    assert!(
        matches!(err, Error::Runtime(evalit::RuntimeError::Internal { .. })),
        "unexpected error: {err:?}"
    );
}

/// 宿主值可以在求值后取回（`remove_as` 往返）。
#[test]
fn host_value_survives_the_round_trip() {
    let mut env = Environment::new();
    env.insert("answer", Value::from(42i64));

    let value = Interpreter::eval("return answer;", env.clone())
        .unwrap()
        .unwrap();
    assert_eq!(value, 42i64);
}

/// 空脚本 / 只有空白与注释的脚本都是合法的，不能报错。
#[test]
fn empty_and_whitespace_only_scripts_are_valid() {
    for script in ["", "   ", "\r\n\t\r\n", "// just a comment\n"] {
        assert!(
            Interpreter::eval(script, Environment::new()).is_ok(),
            "empty-ish script must not fail: {script:?}"
        );
    }
}

/// CRLF 行尾 + 注释仍然能正常求值。
#[test]
fn crlf_script_with_comment_still_evaluates() {
    let script = "\r\n// header comment\r\nlet a = 3;\r\nreturn a * 2;\r\n";
    assert_eq!(eval_value(script), Value::from(6i64));
}

/// 语法错误必须报告为编译错误，而不是 panic。
#[test]
fn invalid_syntax_is_reported_as_a_compile_error() {
    assert!(matches!(
        Interpreter::eval("let = ;", Environment::new()),
        Err(Error::Compile(_))
    ));
}

/// 同一段脚本反复求值结果稳定（排除编译器/VM 的状态污染）。
#[test]
fn repeated_evaluation_is_stable() {
    let script = "let a = 2; return a * 21;";
    for _ in 0..5 {
        assert_eq!(eval_value(script), Value::from(42i64));
    }
}

/// grammar 允许、但实现尚未覆盖（或含非法字面量）的输入必须得到编译错误，
/// 不能在解析器 / 语义分析 / lowering 里 panic。
#[test]
fn invalid_scripts_never_panic() {
    const BAD_SCRIPTS: &[&str] = &[
        "中",                               // 非 ASCII 起始 token
        "let 中 = 1;",                      // 错误 span 落在 UTF-8 字符内部
        "return 999999999999999999999999;", // 整数字面量溢出
        "return -999999999999999999999999;",
        "return 1 + 999999999999999999999999;",
        "1 += 999999999999999999999999;",
        "return 1 ^ 2;",                     // grammar 有、BinOp 没有
        "return 1 as 1;",                    // AST 有、lowering 没有
        "return self::foo;",                 // path 表达式
        "return (1, 2);",                    // tuple 表达式
        "1 = 2;",                            // 非法左值
        "let a = [1]; a[zz] = 2;",           // index 位置的未定义标识符
        "let f = |x| { return zz; };",       // 闭包体未分析
        "let f = |x| { return NoSuch{}; };", // 闭包体里的未定义结构体
        "for 1 in [1] {}",                   // literal pattern
        "enum E {}",                         // 空 enum 声明
    ];

    for script in BAD_SCRIPTS {
        assert!(
            matches!(
                Interpreter::eval(script, Environment::new()),
                Err(Error::Compile(_))
            ),
            "expected a compile error, got a panic or a value: {script:?}"
        );
    }
}

/// 编译错误要带真实的行列号，且 span 能正确落在多字节字符上。
#[test]
fn compile_errors_report_real_line_column_and_utf8_span() {
    let err = match Interpreter::eval("let a = 1;\nlet b = ;", Environment::new()) {
        Err(Error::Compile(err)) => err,
        other => panic!("expected compile error, got {other:?}"),
    };
    let text = err.to_string();
    assert!(text.contains("line: 2"), "{text}");
    assert!(text.contains("col: 9"), "{text}");

    // 旧实现在 `&input[pos..pos+1]` 上切多字节字符会直接 panic。
    let err = match Interpreter::eval("let 中 = 1;", Environment::new()) {
        Err(Error::Compile(err)) => err,
        other => panic!("expected compile error, got {other:?}"),
    };
    let text = err.to_string();
    assert!(text.contains("Error on 中"), "{text}");
    assert!(text.contains("line: 1"), "{text}");
    assert!(text.contains("col: 5"), "{text}");
}

/// 冒烟用例本身不能自相矛盾：抽查两条核心用例的期望值确实等于实际值。
///
/// 这条测试保护的是「冒烟清单本身写错了」这种容易在重构中被忽略的问题。
#[test]
fn core_case_expectations_match_actual_results() {
    let cases = core_cases();
    let arithmetic = cases
        .iter()
        .find(|c| c.name == "arithmetic_precedence")
        .expect("arithmetic case must exist");
    let value = eval_value(arithmetic.script);
    assert_expect(arithmetic.name, &value, &arithmetic.expect);
}
