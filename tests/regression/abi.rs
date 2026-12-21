//! 调用约定回归：返回值走通用寄存器 R0（类比 x86-64 RAX / AArch64 x0），
//! 不再有专用 Rv 伪寄存器；R0 仍参与普通分配，调用点按 caller-clobbered 处理。
use evalit::{Environment, Interpreter, Null, OwnedValue, Script, Session};

fn run(script: &str) -> OwnedValue {
    Interpreter::eval(script, Environment::new())
        .unwrap()
        .unwrap()
}

#[test]
fn return_value_uses_a_general_register() {
    let script = r#"
    fn add(a, b) {
        return a + b;
    }
    let keep = 100;
    let r = add(3, 4);
    return keep + r;
    "#;
    assert_eq!(run(script), 107i64);
}

#[test]
fn function_without_return_yields_null() {
    let script = r#"
    fn noop() {
        let x = 1;
    }
    let r = noop();
    return r;
    "#;
    assert_eq!(run(script), Null);
}

#[test]
fn value_live_in_return_register_survives_calls() {
    let script = r#"
    fn add(a, b) {
        return a + b;
    }
    let a = 1;
    let b = 2;
    let c = 3;
    let d = 4;
    let first = add(a, b);
    let second = add(c, d);
    return a + b + c + d + first + second;
    "#;
    assert_eq!(run(script), 20i64);
}

#[test]
fn script_without_return_yields_null() {
    let script = r#"
    let a = 1;
    a = a + 1;
    "#;
    assert_eq!(run(script), Null);
}

/// `CallMethod` 可能回调脚本（map/filter/reduce 等）；活跃寄存器在调用前必须备份。
#[test]
fn live_register_survives_method_call_with_nested_callback() {
    let script = r#"
    let keys = [1, 2];
    let before = keys.len();
    let mapped = [3, 4].map(|v| {
        keys.push(v);
        return v * 10;
    });
    return before * 100 + keys.len() * 10 + mapped[1];
    "#;
    // before=2, keys.len()=4, mapped[1]=40 → 200 + 40 + 40 = 280。
    assert_eq!(run(script), 280i64);
}

/// `CallNative`（pcall 回调脚本）同样会改写寄存器；调用前必须备份活跃寄存器。
#[test]
fn live_register_survives_native_call_with_script_callback() {
    let script = r#"
    let x = 5;
    let r = pcall(|| {
        let a = 1;
        let b = 2;
        let c = 3;
        return a + b + c;
    });
    return x * 10 + r[1];
    "#;
    assert_eq!(run(script), 56i64);
}

/// 普通方法调用（内建方法）期间，跨调用的活跃寄存器同样不能丢。
#[test]
fn live_register_survives_simple_method_call() {
    let script = r#"
    let m = {};
    m.insert("a", 1);
    let first = m.len();
    let second = m.len();
    return first * 10 + second;
    "#;
    assert_eq!(run(script), 11i64);
}

/// 间接调用（`CallEx`）按函数声明的 `param_count` 严格检查实参个数：
/// 缺参不再读调用者旧栈，多参不再静默忽略。
#[test]
fn indirect_calls_check_argument_count() {
    // lambda 以值形式调用：缺参与多参都报 InvalidArgumentCount。
    for (script, expected, got) in [
        ("let f = |x| { return x + 1; }; return f();", 1usize, 0usize),
        ("let f = |x| { return x + 1; }; return f(1, 2);", 1, 2),
    ] {
        let err = Interpreter::eval(script, Environment::new()).expect_err("must fail");
        assert!(
            matches!(
                &err,
                evalit::Error::Runtime(err)
                    if matches!(err.inner(), evalit::RuntimeError::InvalidArgumentCount {
                        expected: e,
                        got: g
                    } if *e == expected && *g == got)
            ),
            "unexpected error for `{script}`: {err:?}"
        );
    }

    // 原生函数值同样可通过 `CallEx` 调用，并受参数个数约束。
    let value = Interpreter::eval("let f = len; return f([1, 2, 3]);", Environment::new())
        .expect("native function value is callable")
        .unwrap();
    assert_eq!(value, 3i64);
    let err = Interpreter::eval("let f = len; return f();", Environment::new())
        .expect_err("missing arg must fail");
    assert!(
        matches!(
            &err,
            evalit::Error::Runtime(err)
                if matches!(err.inner(), evalit::RuntimeError::InvalidArgumentCount { .. })
        ),
        "unexpected error: {err:?}"
    );

    // pcall 捕获缺参错误（返回 `[false, message]`），而不是读到旧栈值。
    let value = Interpreter::eval(
        "let r = pcall(|x| { return x; }); return r[0];",
        Environment::new(),
    )
    .expect("pcall should succeed")
    .unwrap();
    assert_eq!(value, false);
}

/// 内建回调（map/filter/reduce/...）按脚本回调声明参数个数传参：
/// `|x|` 只收到元素，`|x, i|` 同时收到索引；`reduce` 的 `|acc, x|` 不会因多传索引报错。
#[test]
fn callback_arity_adapts_to_declared_parameters() {
    let script = r#"
    let values = [10, 20, 30];
    let one = values.map(|x| { return x + 1; });
    let two = values.map(|x, i| { return x + i; });
    let only = values.filter(|x| { return x > 10; });
    let sum = values.reduce(|acc, x| { return acc + x; }, 0);
    let with_index = values.reduce(|acc, x, i| { return acc + x * i; }, 0);
    return one[0] * 10000 + two[2] * 1000 + only.len() * 100 + sum * 10 + with_index;
    "#;
    let value = Interpreter::eval(script, Environment::new())
        .expect("callbacks should run")
        .unwrap();
    // one[0]=11, two[2]=32, only.len()=2, sum=60,
    // with_index = 10*0 + 20*1 + 30*2 = 80
    // 11*10000 + 32*1000 + 2*100 + 60*10 + 80 = 142880
    assert_eq!(value, 142_880i64);
}

/// 超过 8 个实参时：前 8 个走 R1..R8，其余按逆序压栈溢出；直接调用与函数值调用
/// （CallEx）都必须保持实参顺序与栈平衡。
#[test]
fn script_calls_with_more_than_eight_arguments_use_register_and_overflow_slots() {
    let script = r#"
    fn sum12(a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11) {
        return a0 + a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + a10 + a11;
    }
    let direct = sum12(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12);
    let f = sum12;
    let indirect = f(12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1);
    return direct * 1000 + indirect;
    "#;
    let value = Interpreter::eval(script, Environment::new())
        .expect("overflow args should work")
        .unwrap();
    assert_eq!(value, 78_078i64);
}

/// `pcall` 的实参本身超过 8 个：CallNative 读取溢出实参，随后脚本回调帧再按
/// 8 寄存器 + 溢出栈装载被调函数实参。
#[test]
fn pcall_with_more_than_eight_arguments() {
    let script = r#"
    fn sum10(a0, a1, a2, a3, a4, a5, a6, a7, a8, a9) {
        return a0 + a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9;
    }
    let r = pcall(sum10, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10);
    return r[0] == true && r[1] == 55;
    "#;
    let value = Interpreter::eval(script, Environment::new())
        .expect("pcall overflow args should work")
        .unwrap();
    assert_eq!(value, true);
}

/// 宿主原生函数（CallNative）同样通过 R1..R8 + 溢出栈收参。
#[test]
fn native_host_calls_with_more_than_eight_arguments() {
    let env = Environment::new().with_function(
        "sum10",
        |a0: i64,
         a1: i64,
         a2: i64,
         a3: i64,
         a4: i64,
         a5: i64,
         a6: i64,
         a7: i64,
         a8: i64,
         a9: i64| { a0 + a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 },
    );
    let value = Interpreter::eval("return sum10(1, 2, 3, 4, 5, 6, 7, 8, 9, 10);", env)
        .expect("native overflow args should work")
        .unwrap();
    assert_eq!(value, 55i64);
}

/// 宿主 `Session::call_function` 经 `call_value -> invoke_script_sync` 重入脚本，
/// 实参同样按寄存器 ABI 装载（含溢出栈）。
#[test]
fn session_call_function_with_more_than_eight_arguments() {
    let script = Script::compile(
        "fn sum10(a0, a1, a2, a3, a4, a5, a6, a7, a8, a9) {
            return a0 + a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9;
        }
        return 0;",
        Environment::new(),
    )
    .expect("compiles");
    let mut session = Session::from_script(script).expect("valid session");
    assert_eq!(
        session.run_blocking().expect("main script"),
        Some(OwnedValue::Int(0))
    );
    let args: Vec<OwnedValue> = (1..=10).map(OwnedValue::Int).collect();
    let result = session.call_function("sum10", &args).expect("call sum10");
    assert_eq!(result, OwnedValue::Int(55));
}
