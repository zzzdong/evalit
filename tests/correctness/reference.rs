//! 与独立参考实现对照。
//!
//! 这里的期望值全部由宿主（Rust）独立算出，而不是抄一份脚本运行结果，
//! 因此能发现「实现和实现比对了，但两者一起错」的情况。
use crate::support::eval_int;

/// 循环求和必须等于等差数列闭式解。
#[test]
fn loop_sums_match_the_closed_form() {
    for n in 0..=12i64 {
        let script = format!("let s = 0; for i in 0..={n} {{ s += i; }} return s;");
        assert_eq!(eval_int(&script), n * (n + 1) / 2, "n = {n}");
    }
}

/// 递归斐波那契必须等于迭代参考实现。
#[test]
fn recursive_fibonacci_matches_an_iterative_reference() {
    for n in 0..=10i64 {
        let script = format!(
            "fn fib(k) {{ if k <= 0 {{ return 0; }} if k <= 2 {{ return 1; }} return fib(k-1) + fib(k-2); }} return fib({n});"
        );
        // 标准 fib：f(0)=0, f(1)=1, f(2)=1, f(3)=2 ...
        let mut a = 0i64;
        let mut b = 1i64;
        let expected = match n {
            0 => 0,
            1 => 1,
            _ => {
                for _ in 2..=n {
                    let next = a + b;
                    a = b;
                    b = next;
                }
                b
            }
        };
        assert_eq!(eval_int(&script), expected, "fib({n})");
    }
}

/// 嵌套循环的乘积和必须等于双重求和的闭式解。
#[test]
fn nested_loop_products_match_a_double_sum() {
    for n in 0..=5i64 {
        let script = format!(
            "let t = 0; for i in 0..={n} {{ for j in 0..={n} {{ t = t + i * j; }} }} return t;"
        );
        let half = n * (n + 1) / 2;
        assert_eq!(eval_int(&script), half * half, "n = {n}");
    }
}

/// 算术表达式的优先级与结合性必须与宿主一致。
#[test]
fn arithmetic_expressions_match_host_evaluation() {
    let cases: &[(&str, i64)] = &[
        ("return 1 + 2 * 3 - 4;", 3),
        ("return (1 + 2) * (3 - 4);", -3),
        ("return 17 / 5 + 17 % 5;", 5),
        ("return -8 + 3 * -2;", -14),
        ("return 2 * 3 * 4 * 5;", 120),
        ("return 100 - 50 - 25;", 25),
    ];
    for (script, expected) in cases {
        assert_eq!(eval_int(script), *expected, "{script}");
    }
}

/// 深层括号与长串语句不得丢值。
#[test]
fn deeply_nested_parentheses_do_not_lose_values() {
    let mut script = String::from("return ");
    script.push_str(&"(".repeat(32));
    script.push_str("1 + 2");
    script.push_str(&")".repeat(32));
    script.push(';');
    assert_eq!(eval_int(&script), 3);

    let mut chained = String::from("let x = 0;\n");
    for _ in 0..64 {
        chained.push_str("x = x + 1;\n");
    }
    chained.push_str("return x;");
    assert_eq!(eval_int(&chained), 64);
}
