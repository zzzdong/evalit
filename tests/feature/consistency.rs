//! 语言/类型一致性（P1-G）：复合赋值单次求值、数组切片、类型检查盲区、
//! 数值溢出与 Char 比较策略。
use evalit::{Environment, Interpreter, OwnedValue, RuntimeError};

fn eval(script: &str) -> OwnedValue {
    Interpreter::eval(script, Environment::new())
        .unwrap_or_else(|err| panic!("eval failed for `{script}`: {err:?}"))
        .unwrap_or(OwnedValue::Null)
}

fn eval_err(script: &str) -> evalit::Error<'_> {
    Interpreter::eval(script, Environment::new()).expect_err("script must fail")
}

/// 复合赋值对目标/索引只求值一次，并写回结果（普通变量、属性、索引）。
#[test]
fn compound_assignment_evaluates_target_once_and_writes_back() {
    // 变量：表达式值是新值，且写回变量。
    assert_eq!(
        eval("let x = 1; let r = (x += 4); return x * 10 + r;"),
        55i64
    );
    // 索引：`f()` 只调用一次。
    let script = r#"
    let a = [1, 2, 3];
    let calls = [0];
    let idx = || { calls[0] += 1; return 1; };
    a[idx()] += 10;
    return a[1] * 100 + calls[0];
    "#;
    assert_eq!(eval(script), 1201i64);
    // 属性：接收者表达式 `get()` 只求值一次。
    let script = r#"
    let t = { x = 1 };
    let calls = [0];
    let get = || { calls[0] += 1; return t; };
    get().x *= 4;
    return t.x * 100 + calls[0];
    "#;
    assert_eq!(eval(script), 401i64);
    // 嵌套索引：`a[1][0] += 5`。
    assert_eq!(
        eval("let a = [[1, 2], [3, 4]]; a[1][0] += 5; return a[1][0];"),
        8i64
    );
    // 全部复合运算符。
    assert_eq!(
        eval("let x = 10; x -= 3; x *= 2; x /= 7; x %= 4; return x;"),
        2i64
    );
    // 溢出走统一的 Overflow。
    let err = eval_err("let x = 9223372036854775807; x += 1; return x;");
    assert!(matches!(
        err,
        evalit::Error::Runtime(err) if matches!(err.inner(), RuntimeError::Overflow)
    ));
    // 非法目标/类型仍在编译期拒绝。
    assert!(Interpreter::eval("1 += 2;", Environment::new()).is_err());
    assert!(Interpreter::eval("let x = 1; x += \"a\"; return x;", Environment::new()).is_err());
}

/// 数组切片生成独立的新数组；字符串切片保持既有行为；非法范围报错。
#[test]
fn array_slice_creates_independent_array() {
    let script = r#"
    let a = [1, 2, 3, 4, 5];
    let b = a[1..4];
    b[0] = 99;
    return a[1] * 1000 + b[0] * 10 + b.len();
    "#;
    assert_eq!(eval(script), 2993i64);

    assert_eq!(
        eval("let a = [1, 2, 3, 4, 5]; let b = a[1..=3]; return b[0] * 100 + b[2];"),
        204i64
    );
    assert_eq!(
        eval("let a = [1, 2, 3, 4, 5]; let b = a[3..]; return b[0] * 10 + b[1];"),
        45i64
    );
    assert_eq!(
        eval("let a = [1, 2, 3]; let b = a[..]; b.push(4); return a.len() * 10 + b.len();"),
        34i64
    );
    // 字符串切片不变。
    assert_eq!(eval("let s = \"hello\"; return s[1..4] == \"ell\";"), true);

    let err = eval_err("let a = [1, 2]; return a[0..3];");
    assert!(
        matches!(&err, evalit::Error::Runtime(e) if matches!(e.inner(), RuntimeError::IndexOutOfBounds { .. })),
        "out-of-range slice must be IndexOutOfBounds: {err:?}"
    );
    let err = eval_err("let a = [1, 2]; return a[1..0];");
    assert!(
        matches!(&err, evalit::Error::Runtime(e) if matches!(e.inner(), RuntimeError::InvalidOperation { .. })),
        "reversed slice must be an invalid operation: {err:?}"
    );

    // 包含式范围的上界必须 < len：end == len 不能越过切片上界 panic。
    assert_eq!(eval("return \"abc\"[..=2];"), "abc");
    for script in [
        "return \"abc\"[..=3];",
        "return \"abc\"[0..=3];",
        "let a = [1, 2, 3]; return a[..=3];",
    ] {
        let err = eval_err(script);
        assert!(
            matches!(&err, evalit::Error::Runtime(e) if matches!(e.inner(), RuntimeError::IndexOutOfBounds { .. })),
            "inclusive slice end == len must be IndexOutOfBounds for `{script}`: {err:?}"
        );
    }
}

/// 循环里的并行复制（swap 实参）必须编译成功并保持语义正确。
#[test]
fn parallel_copy_swap_loop_compiles_and_runs() {
    let script = r#"
    let a = 1;
    let b = 2;
    let i = 0;
    while i < 3 {
        let t = a;
        a = b;
        b = t;
        i += 1;
    }
    return a * 10 + b;
    "#;
    assert_eq!(eval(script), 21i64);

    // 条件两边都有 phi 实参：if 分支汇合点不能互相覆盖。
    let script = r#"
    let out = 0;
    let i = 0;
    while i < 4 {
        if i % 2 == 0 {
            out = out + 10;
        } else {
            out = out + 1;
        }
        i += 1;
    }
    return out;
    "#;
    assert_eq!(eval(script), 22i64);
}

/// 类型检查不再漏掉闭包体、索引/方法实参、for 迭代器；合法闭包/捕获仍通过。
#[test]
fn type_checker_checks_closures_index_methods_and_for_scope() {
    for script in [
        // 闭包体参与类型检查。
        "let f = || { return 1 + true; }; return f();",
        // 闭包参数作用域：参与检查且不泄漏。
        "let f = |x| { return x + true; }; return f(1);",
        // 索引子表达式。
        "let a = [1]; return a[1 + true];",
        // 索引赋值子表达式。
        "let a = [1]; a[1 + true] = 2; return a[0];",
        // 方法实参。
        "let a = [1]; return a.push(1 + true);",
        // for 迭代器表达式。
        "for i in 1 + true { } return 0;",
        // for 循环变量不泄漏到循环之后（编译期拒绝未定义标识符）。
        "for i in 0..1 { } return i;",
        // 闭包变量不泄漏。
        "let f = |p| { return p; }; return p;",
    ] {
        let err = Interpreter::eval(script, Environment::new());
        assert!(err.is_err(), "expected compile/type error for `{script}`");
    }

    // 合法闭包体/捕获/返回任意类型仍通过。
    assert_eq!(
        eval("let base = 10; let f = |x| { return x + base; }; return f(5);"),
        15i64
    );
    assert_eq!(eval("let f = || { return \"ok\"; }; return f();"), "ok");
    // for 循环体里使用循环变量与外层变量。
    assert_eq!(
        eval("let total = 0; for i in 0..4 { total += i; } return total;"),
        6i64
    );
}

/// 数值策略：整数 checked 溢出/除零/取余零统一为 Overflow；浮点遵守 IEEE 754；
/// Char 支持与相等比较一致的排序比较。
#[test]
fn numeric_overflow_and_char_comparison_are_unified() {
    for script in [
        "return 9223372036854775807 + 1;",
        "return -9223372036854775807 - 2;",
        "return 9223372036854775807 * 2;",
        "return -(-9223372036854775807 - 1);",
        "return 1 / 0;",
        "return 1 % 0;",
        "return (-9223372036854775807 - 1) / -1;",
    ] {
        let err = eval_err(script);
        assert!(
            matches!(&err, evalit::Error::Runtime(e) if matches!(e.inner(), RuntimeError::Overflow)),
            "expected Overflow for `{script}`, got {err:?}"
        );
    }

    // 浮点是 IEEE 754：除零得 inf/NaN，不报错。
    assert_eq!(eval("return (1.0 / 0.0).is_finite();"), false);
    assert_eq!(eval("return (1.0 % 0.0).is_nan();"), true);
    assert_eq!(eval("return (0.0 / 0.0).is_nan();"), true);

    // 混合 int/float 仍被严格类型检查拒绝（与 let 标注一致）；Any 动态值保持运行期规则。
    assert!(Interpreter::eval("return 1 + 2.0;", Environment::new()).is_err());

    // Char 按 Unicode 标量排序；与 ==/!= 策略一致。
    assert_eq!(
        eval(
            r#"
            return 'a' < 'b' && 'a' <= 'a' && 'b' > 'a' && !('a' >= 'b')
                && 'a' == 'a' && 'a' != 'b' && '中' > 'a';
            "#
        ),
        true
    );
}

#[test]
fn outer_closure_and_captured_function_calls_work() {
    assert_eq!(
        eval("let h = |x| { return x + 1; }; fn f() { return h(1); } return f();"),
        2i64
    );
    assert_eq!(
        eval("let x = 1; fn g() { return x; } fn f() { return g(); } return f();"),
        1i64
    );
    // 前向引用带捕获函数的裸直接调用没有闭包对象可用：必须给出编译期诊断，
    // 不能落到运行期 load_current_closure outside a closure frame。
    let err = Interpreter::eval(
        "let x = 1; fn f() { return g(); } fn g() { return x; } return f();",
        Environment::new(),
    )
    .expect_err("forward call to capturing function must be a compile error");
    assert!(matches!(err, evalit::Error::Compile(_)), "got {err:?}");
}

/// 类型检查补漏：数组/Map 字面量、切片边界、Any 可调用值实参与算术规则。
#[test]
fn type_checker_rejects_invalid_literal_elements_slices_any_calls_and_arithmetic() {
    let invalid = [
        // 数组/Map 字面量元素。
        "let a = [1 + true]; return a;",
        "let m = {\"a\": 1 + true}; return m;",
        // 切片边界表达式。
        "return \"abc\"[1 + true..2];",
        "return \"abc\"[1..2 + true];",
        // Any 可调用值的实参仍要检查（索引结果是 Any）。
        "let f = [|x| { return x; }][0]; return f(1 + true);",
        // 算术仅允许同型数值与字符串拼接（Add）。
        "return true + false;",
        "return \"a\" - \"b\";",
        "return 'a' * 'b';",
    ];
    for script in invalid {
        let result = Interpreter::eval(script, Environment::new());
        assert!(
            result.is_err(),
            "expected compile/type error for `{script}`, got {result:?}"
        );
    }
    // 合法字符串拼接、数值算术与切片仍通过。
    assert_eq!(eval("return \"a\" + \"b\";"), "ab");
    assert_eq!(eval("return \"abc\"[1..2];"), "b");
}

/// 声明与模式作用域的编译期诊断：重复函数/参数/for 绑定、嵌套函数、
/// or-pattern 展开预算。
#[test]
fn duplicate_declarations_and_pattern_budget_are_rejected() {
    let invalid = [
        "fn f() { return 1; } fn f() { return 2; } return f();",
        "fn f(a, a) { return a; } return f(1, 2);",
        "let f = |a, a| { return a; }; return f(1, 2);",
        "for (a, a) in [1] { return a; } return 0;",
        "if true { fn inner() { return 1; } return inner(); } return 0;",
    ];
    for script in invalid {
        let result = Interpreter::eval(script, Environment::new());
        assert!(
            result.is_err(),
            "expected compile/type error for `{script}`, got {result:?}"
        );
    }

    // 1500 个 or-pattern 候选超过 1024 的穷尽性展开预算：必须报编译错误而不是
    // 物化全部候选（更不用说嵌套元组 or-pattern 的指数爆炸）。
    let alternatives = vec!["0"; 1500].join("|");
    let script = format!("match 0 {{ {alternatives} => 0, _ => 1 }}");
    let err = Interpreter::eval(&script, Environment::new())
        .expect_err("over-budget or-pattern must be rejected");
    match err {
        evalit::Error::Compile(compile_err) => {
            assert!(
                compile_err.to_string().contains("alternatives"),
                "unexpected compile error: {compile_err}"
            );
        }
        other => panic!("expected compile error, got {other:?}"),
    }
}
