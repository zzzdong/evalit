//! P1-E：pcall / 数组高阶方法走 VM 回调帧 + 续体，不再用 Rust 递归重入脚本。
use std::{thread, time::Duration};

use evalit::{Environment, Error, OwnedValue, RuntimeError, Script};

fn eval(script: &str) -> OwnedValue {
    Script::compile(script, Environment::new())
        .expect("compiles")
        .run_blocking()
        .expect("runs")
        .unwrap_or(OwnedValue::Null)
}

fn runtime_error(err: Error<'_>) -> RuntimeError {
    match err {
        Error::Runtime(err) => err.into_inner(),
        other => panic!("expected runtime error, got {other:?}"),
    }
}

/// 回调递归只在 VM 帧/续体上展开：在很小的 Rust 线程栈上也能跑深回调。
#[test]
fn callback_recursion_is_iterative_on_a_small_rust_stack() {
    let handle = thread::Builder::new()
        .stack_size(256 * 1024)
        .spawn(|| {
            let script = r#"
fn rec(n) {
    if n <= 0 { return 0; }
    return [n].map(|x| { return rec(x - 1); })[0];
}
return rec(300);
"#;
            Script::compile(script, Environment::new())
                .expect("compiles")
                .run_blocking()
        })
        .expect("thread should spawn");
    let result = handle.join().expect("must not overflow the native stack");
    assert_eq!(
        result.expect("runs"),
        Some(OwnedValue::Int(0)),
        "300 levels of map callback recursion must work without Rust recursion"
    );
}

/// pcall 的成功/失败/参数错误/嵌套/回调内错误都在续体模型下保持语义。
#[test]
fn pcall_semantics_across_continuations() {
    assert_eq!(
        eval("let r = pcall(|| { return 42; }); return r[0] && r[1] == 42;"),
        true
    );
    assert_eq!(
        eval("let r = pcall(|x| { return x + 1; }, 41); return r[0] && r[1] == 42;"),
        true
    );
    // 缺少/多出实参与不可调用值都变成 [false, message]，而不是抛错。
    assert_eq!(
        eval("let r = pcall(|a, b| { return a + b; }, 1); return !r[0] && r[1].len() > 0;"),
        true
    );
    assert_eq!(
        eval("let r = pcall(|a| { return a; }, 1, 2); return !r[0] && r[1].len() > 0;"),
        true
    );
    assert_eq!(
        eval("let r = pcall(1); return !r[0] && r[1].len() > 0;"),
        true
    );
    // 数组回调里的错误由外层 pcall 捕获。
    assert_eq!(
        eval(
            r#"
            let r = pcall(|| {
                let xs = [1, 2, 3].map(|x| { return x / 0; });
                return xs[0];
            });
            return !r[0] && r[1].len() > 0;
            "#
        ),
        true
    );
    // 嵌套 pcall：内层失败被内层捕获，外层继续成功返回。
    assert_eq!(
        eval(
            r#"
            let r = pcall(|| {
                let inner = pcall(|| { return 1 / 0; });
                return inner[0];
            });
            return r[0] && r[1] == false;
            "#
        ),
        true
    );
    // pcall 自身缺参数是运行期错误（没有可调用值可捕获）。
    let err = runtime_error(
        Script::compile("pcall(); return 0;", Environment::new())
            .expect("compiles")
            .run_blocking()
            .expect_err("pcall without args must fail"),
    );
    assert!(
        matches!(err, RuntimeError::InvalidArgumentCount { .. }),
        "{err:?}"
    );
}

/// pcall 作为普通可调用值传递时也必须工作，不能落到内部占位 stub。
#[test]
fn pcall_works_as_a_first_class_callable() {
    // pcall(pcall, f)：外层 pcall 调用内层 pcall，内层成功得到 [true, 42]，
    // 外层再包装成 [true, [true, 42]]。
    assert_eq!(
        eval("let r = pcall(pcall, || { return 42; }); return r[0] && r[1][0] && r[1][1] == 42;"),
        true
    );
    // 内层失败由内层捕获，外层仍然成功。
    assert_eq!(
        eval(
            "let r = pcall(pcall, || { return 1 / 0; }); return r[0] && !r[1][0] && r[1][1].len() > 0;"
        ),
        true
    );
    // pcall 作为数组高阶方法的回调值：map 把 (元素, 下标) 交给 pcall，
    // pcall 再用元素作为 callable、下标作为实参调用它。
    assert_eq!(
        eval("let r = [|x| { return x + 10; }].map(pcall); return r[0][0] && r[0][1] == 10;"),
        true
    );
    // 元素不可调用时 pcall 捕获错误返回 [false, message]。
    assert_eq!(
        eval("let r = [1].map(pcall); return !r[0][0] && r[0][1].len() > 0;"),
        true
    );
}

/// 回调里的错误 trace 同时包含回调帧与脚本调用者。
#[test]
fn callback_error_trace_has_callback_and_caller_frames() {
    let source = "fn wrapper() {\n    return [1].map(|x| { return 1 / 0; });\n}\nreturn wrapper();";
    let err = Script::compile(source, Environment::new())
        .expect("compiles")
        .run_blocking()
        .expect_err("division by zero must fail");
    let Error::Runtime(runtime) = &err else {
        panic!("expected runtime error: {err:?}");
    };
    assert!(matches!(runtime.inner(), RuntimeError::Overflow));
    let trace = runtime.trace().expect("runtime error must carry a trace");
    assert!(
        trace.frames.len() >= 3,
        "callback error trace must include callback + caller frames: {:?}",
        trace.frames
    );
    assert_eq!(trace.location.as_ref().map(|loc| loc.line), Some(2));
    assert!(
        trace
            .frames
            .iter()
            .any(|frame| frame.location.as_ref().map(|loc| loc.line) == Some(4)),
        "outer call site line 4 must be in the trace: {:?}",
        trace.frames
    );
    let text = err.to_string();
    assert!(text.contains("Overflow"), "{text}");
    assert!(text.contains("stack:"), "{text}");
}

/// 续体持有的快照元素/累加器/结果在每条指令 GC stress 下都必须保活；
/// 回调里清空接收者不影响已快照的迭代。
#[test]
fn continuation_roots_survive_gc_stress_and_receiver_mutation() {
    let script = r#"
    let a = [1, 2, 3, 4];

    let mapped = a.map(|x| { a.clear(); return [x, x * 2]; });
    let map_score = mapped[0][1] * 100 + mapped[3][1];

    let a2 = [1, 2, 3, 4];
    let kept = a2.filter(|x| { a2.clear(); return x % 2 == 0; });
    let filter_score = kept.len() * 10 + kept[1];

    let a3 = [1, 2, 3, 4];
    let total = a3.reduce(|acc, x| { a3.clear(); return acc + x; }, 0);

    return map_score + filter_score + total;
    "#;
    let value = Script::compile(script, Environment::new())
        .expect("compiles")
        .with_gc_stress(true)
        .run_blocking()
        .expect("runs")
        .expect("value");
    // map: 2*100 + 8 = 208；filter: 2*10 + 4 = 24；reduce: 10。
    assert_eq!(value, OwnedValue::Int(208 + 24 + 10));
}

/// 步数/时间护栏覆盖回调内部指令（回调不会重置预算）。
#[test]
fn guards_cover_instructions_executed_inside_callbacks() {
    // 护栏每 1024 步检查一次；让回调本身执行超过 1024 步，确保计数覆盖回调内部。
    let script = "return [1].map(|x| { let s = 0; for i in 0..200 { s += i; } return s; })[0];";
    let err = Script::compile(script, Environment::new())
        .expect("compiles")
        .with_step_limit(1024)
        .run_blocking()
        .expect_err("step budget must trip inside callback work");
    let err = runtime_error(err);
    assert!(
        matches!(&err, RuntimeError::LimitExceeded { resource, .. } if *resource == "step"),
        "{err:?}"
    );

    let err = Script::compile(script, Environment::new())
        .expect("compiles")
        .with_timeout(Duration::from_nanos(1))
        .run_blocking()
        .expect_err("zero-ish timeout must trip");
    let err = runtime_error(err);
    assert!(
        matches!(&err, RuntimeError::LimitExceeded { resource, .. } if *resource == "timeout"),
        "{err:?}"
    );
}
