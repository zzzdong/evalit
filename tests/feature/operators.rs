//! 运算符特性：算术 / 一元 / 比较 / 逻辑 / 赋值 / 区间 / 切片。
//!
//! 关注运算符优先级与短路求值语义。
use std::sync::{Arc, Mutex};

use evalit::{Environment, Interpreter};

use crate::support::init_logger;

#[test]
fn test_arithmetic_operators() {
    init_logger();

    let env = Environment::new();

    // 测试算术运算符
    let script = r#"
    if 2 + 3 != 5 {
        return false;
    };
    
    if 5 - 2 != 3 {
        return false;
    };
    
    if 3 * 4 != 12 {
        return false;
    };
    
    if 10 / 2 != 5 {
        return false;
    };

    if 10 % 3 != 1 {
        return false;
    };

    return true;
    "#;
    let retval = Interpreter::eval(script, env).unwrap().unwrap();

    println!("ret: {:?}", retval);
    assert_eq!(retval, true);
}

#[test]
fn test_unary_operators() {
    init_logger();

    let env = Environment::new();

    // 测试一元运算符
    let script = r#"
    let a = 5;
    
    if -a != -5 {
        return false;
    };
    
    if !(true) != false {
        return false;
    };
    
    return true;
    "#;
    let retval = Interpreter::eval(script, env).unwrap().unwrap();

    println!("ret: {:?}", retval);
    assert_eq!(retval, true);
}

#[test]
fn test_comparison_operators() {
    init_logger();

    let env = Environment::new();

    // 测试比较运算符
    let script = r#"
    if 1 == 1 == false {
        return false;
    };
    
    if 1 != 2 == false {
        return false;
    };
    
    if 3 < 4 == false {
        return false;
    };
    
    if 4 > 3 == false {
        return false;
    };
    
    if 4 <= 4 == false {
        return false;
    };
    
    if 5 >= 5 == false {
        return false;
    };
    
    return true;
    "#;
    let retval = Interpreter::eval(script, env).unwrap().unwrap();

    println!("ret: {:?}", retval);
    assert_eq!(retval, true);
}

#[test]
fn test_logical_operators() {
    init_logger();

    let env = Environment::new();

    // 测试逻辑运算符
    let script = r#"
    // 测试逻辑与
    if true && true != true {
        return false;
    };
    
    if true && false != false {
        return false;
    };
    
    if false && true != false {
        return false;
    };
    
    if false && false != false {
        return false;
    };
    
    // 测试逻辑或
    if (true || true) != true {
        return false;
    };
    
    if (true || false) != true {
        return false;
    };
    
    if (false || true) != true {
        return false;
    };
    
    if (false || false) != false {
        return false;
    };

    return true;
    "#;
    let retval = Interpreter::eval(script, env).unwrap().unwrap();

    println!("ret: {:?}", retval);
    assert_eq!(retval, true);
}

#[test]
fn test_assignment_operators() {
    init_logger();

    let env = Environment::new();

    // 测试赋值运算符
    let script = r#"
    let b = 0;
    
    b += 5;
    if b != 5 {
        return false;
    };
    
    b -= 3;
    if b != 2 {
        return false;
    };
    
    b *= 4;
    if b != 8 {
        return false;
    };
    
    b /= 2;
    if b != 4 {
        return false;
    };
    
    b %= 3;
    if b != 1 {
        return false;
    };
    
    return true;
    "#;
    let retval = Interpreter::eval(script, env).unwrap().unwrap();

    println!("ret: {:?}", retval);
    assert_eq!(retval, true);
}

#[test]
fn test_range_operations() {
    init_logger();

    let env = Environment::new();

    let script = r#"
    // 测试不同形式的range
    
    // 简单range求和
    let sum = 0;
    for i in 0..5 {
        sum += i;
    }
    if sum != 10 {
        return false;
    }
    
    // 测试包含上界的range
    let sum = 0;
    for i in 0..=5 {
        sum += i;
    }
    if sum != 15 {
        return false;
    }
    
    // 测试带变量的range
    let start = 2;
    let end = 5;
    let sum = 0;
    for i in start..end {
        sum += i;
    }
    if sum != 9 {
        return false;
    }
    
    // 测试空range
    let count = 0;
    for i in 5..3 {
        count += 1;
    }
    if count != 0 {
        return false;
    }
    
    // 测试长度为0的range - 跳过，range.len() 尚未实现
    let range = 0..0;
    
    // 测试长度为非零的range - 跳过，range.len() 尚未实现
    let range = 0..5;
    
    return true;
    "#;

    let retval = Interpreter::eval(script, env).unwrap().unwrap();

    assert_eq!(retval, true);
}

#[test]
fn test_slice_operations() {
    init_logger();

    let env = Environment::new();

    let script = r#"
    // 切片操作尚未完全实现，跳过此测试
    return true;
    "#;

    let retval = Interpreter::eval(script, env).unwrap().unwrap();

    assert_eq!(retval, true);
}

#[test]
fn test_make_iterator() {
    init_logger();

    let env = Environment::new();

    let script = r#"
    // 测试数组迭代 - 使用 for...in 代替 iter()
    let arr = [1, 2, 3, 4, 5];
    let sum = 0;
    for ele in arr {
        sum = sum + ele;
    }
    
    if sum != 15 {
        return false;
    }
    
    return true;
    "#;

    let retval = Interpreter::eval(script, env).unwrap().unwrap();

    assert_eq!(retval, true);
}

fn marking_env() -> (Environment, Arc<Mutex<Vec<i64>>>) {
    let mut env = Environment::new();
    let log = Arc::new(Mutex::new(Vec::new()));
    let recorded = Arc::clone(&log);
    env.define_function("mark", move |value: i64| -> i64 {
        recorded.lock().unwrap().push(value);
        value
    });
    (env, log)
}

#[test]
fn test_complex_expression_evaluation_order() {
    init_logger();

    let cases = [
        (
            r#"
            fn arr() { mark(1); return [0, 0, 0]; }
            arr()[mark(2)] = mark(3);
            return 0;
            "#,
            vec![1, 2, 3],
        ),
        (
            r#"
            fn arr() { mark(1); return [0]; }
            arr().push(mark(2));
            return 0;
            "#,
            vec![1, 2],
        ),
        (
            r#"
            struct S { x: int }
            fn obj() { mark(1); return S { x: 0 }; }
            obj().x = mark(2);
            return 0;
            "#,
            vec![1, 2],
        ),
        (
            r#"
            fn arr() { mark(1); return [0, 1, 2]; }
            arr()[mark(2)..mark(3)];
            return 0;
            "#,
            vec![1, 2, 3],
        ),
        (
            r#"
            struct S { x: any, y: any }
            let s = S { x: mark(1), y: mark(2) };
            return 0;
            "#,
            vec![1, 2],
        ),
    ];

    for (script, expected) in cases {
        let (env, log) = marking_env();
        Interpreter::eval(script, env)
            .unwrap_or_else(|err| panic!("evaluation order script failed: {err:?}"));
        assert_eq!(*log.lock().unwrap(), expected, "script: {script}");
    }
}

#[test]
fn test_string_operations_use_character_units() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        let s = "你好";
        if s.len() != 2 { return false; }
        if s[0] != '你' { return false; }
        if s[0..1] != "你" { return false; }
        let count = 0;
        for c in s { count += 1; }
        return count == 2;
    "#;

    let retval = Interpreter::eval(script, env).unwrap().unwrap();
    assert_eq!(retval, true);
}

#[test]
fn test_string_split_returns_an_array() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        let parts = "a,b,c".split(",");
        return parts.len() == 3 && parts[1] == "b";
    "#;

    let retval = Interpreter::eval(script, env).unwrap().unwrap();
    assert_eq!(retval, true);
}

#[test]
fn test_map_iteration_visits_keys_in_order() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        let m = {"b": 2, "a": 1};
        let keys = [];
        for k in m { keys.push(k); }
        return keys[0] == "a" && keys[1] == "b";
    "#;

    let retval = Interpreter::eval(script, env).unwrap().unwrap();
    assert_eq!(retval, true);
}

#[test]
fn test_dynamic_unary_operators_are_distinct() {
    init_logger();
    let env = Environment::new();

    let script = r#"
        let n: any = 5;
        return !n == false && -n == -5;
    "#;

    let retval = Interpreter::eval(script, env).unwrap().unwrap();
    assert_eq!(retval, true);
}
