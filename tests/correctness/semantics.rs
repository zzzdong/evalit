//! 错误分层与历史缺陷的语义回归钉子。
//!
//! 这里的每条用例都对应一个真实修过的缺陷；改动相关代码时不要删它们。
use evalit::{Environment, Error, Interpreter, RuntimeError, eval};

use crate::support::eval_int;

/// 编译错误必须覆盖解析、语义、类型三个层次。
#[test]
fn compile_errors_cover_parse_semantic_and_type_layers() {
    for script in [
        "let = ;",                     // parse
        "return missing_variable;",    // semantic
        "let x = 1 + true; return x;", // type
    ] {
        assert!(
            matches!(
                Interpreter::eval(script, Environment::new()),
                Err(Error::Compile(_))
            ),
            "expected a compile error for: {script}"
        );
    }
}

/// 运行时错误必须是有类型的错误，而不是 panic。
#[test]
fn runtime_errors_are_typed_not_just_panics() {
    let bad_type = eval::<i64>("return true;", Environment::new()).unwrap_err();
    assert!(matches!(
        &bad_type,
        Error::Runtime(err) if matches!(err.inner(), RuntimeError::InvalidType { .. })
    ));

    let overflow = Interpreter::eval(
        r#"
        fn recurse(n) {
            if n > 0 { return recurse(n - 1); }
            return 0;
        }
        return recurse(10000);
        "#,
        Environment::new(),
    )
    .unwrap_err();
    assert!(matches!(
        &overflow,
        Error::Runtime(err) if matches!(err.inner(), RuntimeError::StackOverflow)
    ));
}

/// 空白与注释的混排不得改变结果。
#[test]
fn mixed_whitespace_and_comments_do_not_change_results() {
    // 该语言只支持 // 行注释，这里混合 CRLF、制表符、空行与行尾注释。
    let script =
        "\r\n\t// leading comment\r\n  let a = 2;  // trailing\r\n\r\n  return a * 21;\r\n";
    assert_eq!(eval_int(script), 42);

    assert_eq!(eval_int("\n\n  return 7;\r\n"), 7);
    assert_eq!(eval_int("// only a comment\nreturn 3;"), 3);
}

/// `Interpreter::eval` 与类型化的 `eval::<T>` 必须给出一致的结果。
#[test]
fn interpreter_and_typed_eval_agree_on_a_set_of_programs() {
    for script in [
        "return 1 + 2;",
        "let s = 0; for i in 0..=4 { s += i; } return s;",
        "fn f(a) { return a * a; } return f(9);",
    ] {
        let via_interpreter = Interpreter::eval(script, Environment::new())
            .unwrap()
            .unwrap();
        let via_typed = eval::<i64>(script, Environment::new()).unwrap().unwrap();
        assert_eq!(via_interpreter, via_typed, "{script}");
    }
}

/// 字符串与字符字面量必须正确转义。
#[test]
fn string_and_char_literals_are_unescaped_correctly() {
    let strings: &[(&str, &str)] = &[
        (r#"return "a\"";"#, "a\""),
        (r#"return "a\nb\t\\";"#, "a\nb\t\\"),
        (r#"return "中\u{6587}";"#, "中文"),
        (r#"return "\'";"#, "'"),
    ];
    for (script, expected) in strings {
        let value = eval::<String>(script, Environment::new())
            .unwrap_or_else(|err| panic!("{script}: {err:?}"))
            .unwrap();
        assert_eq!(value, *expected, "{script}");
    }

    // 旧实现取的是字面量开头的单引号，所有字符都成了 '\''。
    let chars: &[(&str, char)] = &[
        ("return 'a';", 'a'),
        (r"return '\n';", '\n'),
        ("return '中';", '中'),
        (r"return '\'';", '\''),
        (r"return '\u{4e2d}';", '中'),
    ];
    for (script, expected) in chars {
        let value = eval::<char>(script, Environment::new())
            .unwrap_or_else(|err| panic!("{script}: {err:?}"))
            .unwrap();
        assert_eq!(value, *expected, "{script}");
    }
}

/// `&&` / `||` 必须短路求值。
#[test]
fn logical_operators_short_circuit() {
    let cases: &[(&str, bool)] = &[
        ("return false && true;", false),
        ("return true || false;", true),
        ("return true && 2 > 1;", true),
        ("return false || 2 > 1;", true),
        ("return false && (1 / 0 == 0);", false),
        ("return true || (1 / 0 == 0);", true),
        ("let a = [1]; return false && a[9] == 1;", false),
        ("let a = [1]; return true || a[9] == 1;", true),
    ];
    for (script, expected) in cases {
        let value = eval::<bool>(script, Environment::new())
            .unwrap_or_else(|err| panic!("{script}: {err:?}"))
            .unwrap();
        assert_eq!(value, *expected, "{script}");
    }
}

/// `continue` 回到循环条件处重新求值，并正确弹出循环上下文。
#[test]
fn continue_in_while_reevaluates_condition_and_pops_loop_context() {
    // 旧实现把 continue 指向循环体开头，条件不再求值，脚本死循环。
    assert_eq!(
        eval_int("let i = 0; while i < 5 { i = i + 1; continue; } return i;"),
        5
    );
    // while 不弹 loop context 时，嵌套在 for 里会污染外层 continue 的目标。
    assert_eq!(
        eval_int(
            "let i = 0; for j in 0..=2 { let k = 0; while k < 1 { k = k + 1; } i = i + 1; continue; } return i;"
        ),
        3
    );
}

/// 不同匿名闭包必须保留各自不同的函数体。
#[test]
fn distinct_closures_keep_distinct_bodies() {
    // 匿名闭包签名相同会共用 FunctionId，后一个函数体覆盖前一个。
    assert_eq!(
        eval_int("let f = || { return 1; }; let g = || { return 2; }; return f() + g() * 10;"),
        21
    );
}

/// 超过八个参数的调用必须正常工作。
#[test]
fn calls_with_more_than_eight_arguments_work() {
    assert_eq!(
        eval_int(
            "fn f(a,b,c,d,e,f,g,h,i) { return a+b+c+d+e+f+g+h+i; } return f(1,2,3,4,5,6,7,8,9);"
        ),
        45
    );
}

/// 函数可以先被引用、后被定义。
#[test]
fn functions_can_be_referenced_before_definition() {
    assert_eq!(eval_int("let g = f; fn f() { return 7; } return g();"), 7);
}
