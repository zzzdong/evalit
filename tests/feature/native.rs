//! 内建方法（NativeSpec）特性测试。
//!
//! Phase 2 把内建方法从「按名字逐臂比较」改成「编译期解析成 id，
//! 运行期按 id 取静态 `NativeSpec`」。这里覆盖：
//!
//! - 每个内建方法在它的接收者类型上都工作；
//! - 方法名在**编译期**解析：未知方法名是编译错误，不是运行期错误；
//! - 接收者类型不对、参数个数不对时报的是明确的运行时错误。
use evalit::{Environment, Interpreter, RuntimeError, Value};

/// 求值并返回顶层值。
fn eval(script: &str) -> Value {
    Interpreter::eval(script, Environment::new())
        .unwrap_or_else(|err| panic!("failed to evaluate {script:?}: {err:?}"))
        .unwrap()
}

/// 求值并断言结果是整数。
fn eval_int(script: &str) -> i64 {
    eval(script)
        .as_int()
        .unwrap_or_else(|| panic!("expected an int result from {script:?}"))
}

// ---------------------------------------------------------------------------
// 数组
// ---------------------------------------------------------------------------

#[test]
fn array_methods_work() {
    assert_eq!(eval_int("let a = [1, 2, 3]; return a.len();"), 3);
    assert_eq!(eval_int("let a = [1]; a.push(2); return a.len();"), 2);
    assert_eq!(eval_int("let a = [1, 2, 3]; a.clear(); return a.len();"), 0);
    assert_eq!(eval_int("let a = [1, 2, 3]; a.pop(); return a.len();"), 2);
    assert_eq!(
        eval_int("let a = [1, 2, 3]; a.remove(1); return a.len();"),
        2
    );
    assert_eq!(eval_int("let a = [1, 2, 3]; a.remove(1); return a[1];"), 3);
}

// ---------------------------------------------------------------------------
// map
// ---------------------------------------------------------------------------

#[test]
fn map_methods_work() {
    assert_eq!(
        eval_int("let m = {}; m.insert(\"a\", 1); return m.len();"),
        1
    );
    assert_eq!(
        eval_int("let m = {}; m.insert(\"a\", 1); return m[\"a\"];"),
        1
    );
    assert_eq!(
        eval_int("let m = {}; m.insert(\"a\", 1); m.remove(\"a\"); return m.len();"),
        0
    );
    assert_eq!(
        eval_int("let m = {\"a\": 1}; if m.has(\"a\") { return 1; } return 0;"),
        1
    );
    assert_eq!(
        eval_int("let m = {\"a\": 1}; m.clear(); return m.len();"),
        0
    );
    // `set` 与 `insert` 是别名。
    assert_eq!(eval_int("let m = {}; m.set(\"a\", 7); return m[\"a\"];"), 7);
}

// ---------------------------------------------------------------------------
// 字符串
// ---------------------------------------------------------------------------

#[test]
fn string_methods_work() {
    assert_eq!(eval_int("return \"abc\".len();"), 3);
    assert_eq!(
        eval("return \"abc\".to_uppercase();")
            .as_string()
            .unwrap()
            .as_ref(),
        "ABC"
    );
    assert_eq!(
        eval("return \"ABC\".to_lowercase();")
            .as_string()
            .unwrap()
            .as_ref(),
        "abc"
    );
    assert_eq!(
        eval_int("if \"abc\".starts_with(\"ab\") { return 1; } return 0;"),
        1
    );
    assert_eq!(
        eval_int("if \"abc\".ends_with(\"bc\") { return 1; } return 0;"),
        1
    );
    assert_eq!(
        eval_int("if \"abc\".contains(\"b\") { return 1; } return 0;"),
        1
    );
    assert_eq!(
        eval("return \"aXbXc\".replace(\"X\", \"-\");")
            .as_string()
            .unwrap()
            .as_ref(),
        "a-b-c"
    );
    assert_eq!(
        eval("return \"  x  \".trim();")
            .as_string()
            .unwrap()
            .as_ref(),
        "x"
    );
    assert_eq!(
        eval("return \"  x\".trim_start();")
            .as_string()
            .unwrap()
            .as_ref(),
        "x"
    );
    assert_eq!(
        eval("return \"x  \".trim_end();")
            .as_string()
            .unwrap()
            .as_ref(),
        "x"
    );
}

// ---------------------------------------------------------------------------
// 错误边界
// ---------------------------------------------------------------------------

/// 未知方法名在**编译期**就被拒绝。
///
/// 方法名在语义分析阶段解析成内建方法 id，解析不到就是编译错误；
/// 运行期只剩「按 id 取函数指针」，不再有名字匹配。
#[test]
fn unknown_method_is_a_compile_error() {
    let err = Interpreter::eval(
        "let a = [1]; return a.no_such_method();",
        Environment::new(),
    )
    .unwrap_err();
    let text = format!("{err:?}");
    assert!(
        text.contains("no_such_method"),
        "the error should name the unknown method: {text}"
    );
    assert!(
        matches!(err, evalit::Error::Compile(_)),
        "unknown methods must be rejected at compile time: {text}"
    );
}

/// 方法名对但接收者类型不对时，报的是明确的运行时错误。
#[test]
fn wrong_receiver_type_is_a_runtime_error() {
    let err = Interpreter::eval("let a = 1; return a.push(2);", Environment::new()).unwrap_err();
    assert!(
        matches!(
            err,
            evalit::Error::Runtime(RuntimeError::MissingMethod { .. })
        ),
        "unexpected error: {err:?}"
    );
}

/// 参数个数不对时，报的是参数个数错误。
#[test]
fn wrong_argument_count_is_a_runtime_error() {
    let err = Interpreter::eval("let a = [1]; return a.push();", Environment::new()).unwrap_err();
    assert!(
        matches!(
            err,
            evalit::Error::Runtime(RuntimeError::InvalidArgumentCount { .. })
        ),
        "unexpected error: {err:?}"
    );
}
