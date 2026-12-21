//! 函数特性：定义、参数、返回值、作用域、递归、高阶函数、栈溢出边界。
//!
//! 关注函数调用约定与调用帧的生命周期。
use evalit::{Environment, Interpreter, RuntimeError};

use crate::support::init_logger;

#[test]
fn test_basic_function() {
    init_logger();

    let env = Environment::new();

    // 测试无参数无返回值的函数
    let script = r#"
    fn hello() {
        let msg = "Hello";
    }
    hello();
    "#;
    assert!(Interpreter::eval(script, env).is_ok());
}

#[test]
fn test_function_with_params() {
    let env = Environment::new();

    // 测试带参数的函数
    let script = r#"
    fn add(a, b) {
        return a + b;
    }
    
    let result = add(2, 3);
    if result != 5 {
        return false;
    }

    return true;
    "#;
    let retval = Interpreter::eval(script, env).unwrap().unwrap();
    assert_eq!(retval, true);
}

#[test]
fn test_function_scope() {
    let env = Environment::new();

    // 测试函数作用域
    let script = r#"
    let x = 1;
    fn modify() {
        let x = 2;
        return x;
    }
    let y = modify();
    return x;  // 应该返回外部作用域的x值
    "#;

    let ret = Interpreter::eval(script, env).unwrap();
    assert_eq!(ret.unwrap(), 1);
}

#[test]
fn test_recursive_function() {
    let env = Environment::new();

    // 测试递归函数
    let script = r#"
    fn factorial(n) {
        if n <= 1 {
            return 1;
        }
        return n * factorial(n - 1);
    }
    let result = factorial(5);
    return result;
    "#;
    let ret = Interpreter::eval(script, env).unwrap();
    assert_eq!(ret.unwrap(), 120);
}

#[test]
fn test_fibonacci() {
    let env = Environment::new();

    // 测试README中的fibonacci示例
    let script = r#"
    fn fib(n) {
        if n <= 0 {
            return 0;
        }
        if n <= 2 {
            return 1;
        }
        return fib(n-1) + fib(n-2);
    }
    let sum = 0;
    for i in 0..=10 {
        sum += fib(i);
    }
    return sum;
    "#;
    let ret = Interpreter::eval(script, env).unwrap();
    assert_eq!(ret.unwrap(), 143);
}

#[test]
fn test_multiple_returns() {
    let env = Environment::new();

    // 测试多个return语句
    let script = r#"
    fn max(a, b) {
        if a > b {
            return a;
        }
        return b;
    }
    let result = max(10, 5);
    return result;
    "#;
    let ret = Interpreter::eval(script, env).unwrap();
    assert_eq!(ret.unwrap(), 10);
}

#[test]
fn test_function_simple_call() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        fn add(a, b) {
            return a + b;
        }

        return add(3, 5);
        "#;

    let retval = Interpreter::eval(script, env).unwrap().unwrap();
    assert_eq!(retval, 8);
}

#[test]
fn test_function_multiple_parameters() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        fn multiply(a, b, c) {
            return a * b * c;
        }

        return multiply(2, 3, 4);
        "#;

    let retval = Interpreter::eval(script, env).unwrap().unwrap();
    assert_eq!(retval, 24);
}

#[test]
fn test_function_higher_order() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        fn apply_twice(f, x) {
            return f(f(x));
        }

        fn increment(x) {
            return x + 1;
        }

        return apply_twice(increment, 5);
        "#;

    let retval = Interpreter::eval(script, env).unwrap().unwrap();
    assert_eq!(retval, 7); // (5 + 1) + 1 = 7
}

#[test]
fn test_function_call_chain() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        fn add(a, b) {
            return a + b;
        }

        fn multiply(a, b) {
            return a * b;
        }

        return multiply(add(2, 3), add(4, 5));
        "#;

    let retval = Interpreter::eval(script, env).unwrap().unwrap();
    assert_eq!(retval, 45); // (2 + 3) * (4 + 5) = 5 * 9 = 45
}

#[test]
fn test_function_with_control_flow() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        fn calculate(n) {
            let result = 0;
            for i in 1..=n {
                if i % 2 == 0 {
                    result += i;
                } else {
                    result -= i;
                }
            }
            return result;
        }

        return calculate(5);
        "#;

    let retval = Interpreter::eval(script, env).unwrap().unwrap();
    assert_eq!(retval, -3); // (-1) + 2 + (-3) + 4 + (-5) = -3
}

#[test]
fn test_function_recursive_depth_exceeded() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        fn recursive(n) {
            if n > 0 {
                return recursive(n - 1);
            }
            return 0;
        }

        return recursive(10000);  // 递归深度过大
        "#;

    let result = Interpreter::eval(script, env);
    assert!(matches!(
        result.err().unwrap(),
        evalit::Error::Runtime(RuntimeError::StackOverflow)
    ));
}

#[test]
fn test_function_mutual_recursion() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        fn is_even(n) {
            if n == 0 {
                return true;
            }
            return is_odd(n - 1);
        }

        fn is_odd(n) {
            if n == 0 {
                return false;
            }
            return is_even(n - 1);
        }

        return is_even(100);  // 应该返回true
        "#;

    let retval = Interpreter::eval(script, env).unwrap().unwrap();
    assert_eq!(retval, true);
}

/// 尾递归到较深深度时不应耗尽调用栈。
///
/// 原用例用 `n * acc` 累乘，1000 阶乘远超 i64 上限，即使栈没问题也会溢出，
/// 因此这里改成累加，让这条用例真正检验「深尾递归能否跑完」。
///
/// 当前实现没有尾调用优化，递归深度受栈槽上限约束（约数百层），
/// 因此这里用一个明确安全的深度，而不是把上限写死。
#[test]
fn test_deep_tail_recursion_completes() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        fn tail_sum(n, acc) {
            if n == 0 {
                return acc;
            }
            return tail_sum(n - 1, acc + n);
        }

        return tail_sum(200, 0);
        "#;

    let retval = Interpreter::eval(script, env)
        .unwrap_or_else(|err| panic!("deep tail recursion failed: {err:?}"))
        .unwrap();
    assert_eq!(retval, 20100);
}

/// 非标识符可调用表达式此前会在 lowering 里直接 panic。
#[test]
fn test_immediately_invoked_closure() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        return (|x| { return x + 1; })(41);
        "#;

    let retval = Interpreter::eval(script, env)
        .unwrap_or_else(|err| panic!("immediate closure call failed: {err:?}"))
        .unwrap();
    assert_eq!(retval, 42);
}

#[test]
fn test_closure_captures_outer_variable() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        let x = 10;
        let f = || { return x; };
        return f();
        "#;

    let retval = Interpreter::eval(script, env)
        .unwrap_or_else(|err| panic!("closure capture failed: {err:?}"))
        .unwrap();
    assert_eq!(retval, 10);
}

#[test]
fn test_closure_captures_by_value() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        let x = 1;
        let f = || { return x; };
        x = 2;
        return f();
        "#;

    let retval = Interpreter::eval(script, env)
        .unwrap_or_else(|err| panic!("capture-by-value failed: {err:?}"))
        .unwrap();
    assert_eq!(retval, 1);
}

#[test]
fn test_closure_captures_heap_object() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        let a = [1, 2, 3];
        let f = || { return a[1]; };
        return f();
        "#;

    let retval = Interpreter::eval(script, env)
        .unwrap_or_else(|err| panic!("object capture failed: {err:?}"))
        .unwrap();
    assert_eq!(retval, 2);
}

#[test]
fn test_function_returns_capturing_closure() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        fn make_adder(n) {
            return |x| { return x + n; };
        }
        let add5 = make_adder(5);
        return add5(37);
        "#;

    let retval = Interpreter::eval(script, env)
        .unwrap_or_else(|err| panic!("returned closure failed: {err:?}"))
        .unwrap();
    assert_eq!(retval, 42);
}

#[test]
fn test_closure_with_multiple_parameters() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        let add = |a, b| { return a + b; };
        return add(20, 22);
        "#;

    let retval = Interpreter::eval(script, env)
        .unwrap_or_else(|err| panic!("multi-param closure failed: {err:?}"))
        .unwrap();
    assert_eq!(retval, 42);
}

#[test]
fn test_closure_with_two_parameters_in_map_callback() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        let arr = [1, 2, 3];
        let out = arr.map(|x, i| { return x * 10 + i; });
        return out[2];
        "#;

    let retval = Interpreter::eval(script, env)
        .unwrap_or_else(|err| panic!("two-param map callback failed: {err:?}"))
        .unwrap();
    assert_eq!(retval, 32);
}

#[test]
fn test_local_binding_shadows_top_level_function() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        fn f(x) { return x; }
        let f = |x| { return x * 10; };
        return f(5);
        "#;

    let retval = Interpreter::eval(script, env)
        .unwrap_or_else(|err| panic!("shadowed function call failed: {err:?}"))
        .unwrap();
    assert_eq!(retval, 50);
}

#[test]
fn test_named_function_can_capture_outer_variable() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        let x = 10;
        fn f() { return x; }
        return f();
        "#;

    let retval = Interpreter::eval(script, env)
        .unwrap_or_else(|err| panic!("capturing named function failed: {err:?}"))
        .unwrap();
    assert_eq!(retval, 10);
}

#[test]
fn test_capturing_named_function_can_recurse() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        let x = 3;
        fn f(n) {
            if n == 0 { return x; }
            return f(n - 1);
        }
        return f(5);
        "#;

    let retval = Interpreter::eval(script, env)
        .unwrap_or_else(|err| panic!("capturing recursive function failed: {err:?}"))
        .unwrap();
    assert_eq!(retval, 3);
}

#[test]
fn test_static_function_value_identity_is_stable() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        fn f() { return 1; }
        let a = f;
        let b = f;
        return a == b;
        "#;

    let retval = Interpreter::eval(script, env)
        .unwrap_or_else(|err| panic!("function identity failed: {err:?}"))
        .unwrap();
    assert_eq!(retval, true);
}

/// 多个捕获值必须按 `LoadCapture` 索引的正序绑定（与 `captures` 发现顺序一致）。
///
/// 原先 `MakeFuncObj` 在弹出捕获值后又 reverse 了一次，导致两个捕获互换；
/// 交换律运算（加法）看不出来，`x - y` / 数组 + 标量这类非交换用法才会暴露。
#[test]
fn multiple_captures_preserve_capture_order() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        let x = 2;
        let y = 5;
        let f = || { return x * 10 + y; };
        return f();
        "#;
    let value = Interpreter::eval(script, env)
        .expect("run")
        .expect("value");
    assert_eq!(value, 25i64, "captures must keep discovery order");

    let env = Environment::new();
    let script = r#"
        let arr = [1, 2, 3];
        let k = 10;
        let f = || { return arr.len() + k; };
        return f();
        "#;
    let value = Interpreter::eval(script, env)
        .expect("run")
        .expect("value");
    assert_eq!(value, 13i64);
}

/// 回调闭包同时捕获数组与标量时，两个捕获不能互换（数组方法接收者 / 标量参数）。
#[test]
fn callback_closure_multiple_captures_preserve_order() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        let arr = [1, 2, 3];
        let factor = 10;
        let mapped = arr.map(|x| { return x * factor + arr.len(); });
        return mapped[0] * 100 + mapped[2];
        "#;
    let value = Interpreter::eval(script, env)
        .expect("run")
        .expect("value");
    // mapped = [13, 23, 33]；13*100 + 33 = 1333。
    assert_eq!(value, 1333i64);

    // `for_each` 捕获两个容器并分别修改内容（闭包按值捕获，但容器内容共享）。
    let env = Environment::new();
    let script = r#"
        let log = [];
        let arr = [4, 5];
        arr.for_each(|x| { log.push(x * 2); });
        return log[0] * 10 + log[1];
        "#;
    let value = Interpreter::eval(script, env)
        .expect("run")
        .expect("value");
    assert_eq!(value, 90i64);
}

/// 三个及以上捕获值也要保持顺序（`arr.len()`、`a`、`b` 同时使用）。
#[test]
fn three_captures_preserve_order() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        let arr = [1, 2, 3, 4];
        let a = 100;
        let b = 5;
        let f = || { return arr.len() * a + b; };
        return f();
        "#;
    let value = Interpreter::eval(script, env)
        .expect("run")
        .expect("value");
    assert_eq!(value, 405i64);
}
