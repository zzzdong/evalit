//! 错误边界：编译期与运行期错误在整条流水线上必须能被宿主清楚地区分。
//!
//! 关注点：
//! - `compile()` 抛出的错误与 `VM::run()` 抛出的错误不能混淆；
//! - 一次运行失败不能污染编译产物，同一个 `Module` 之后仍然可用；
//! - 宿主注册的错误要能原样传回脚本；
//! - 错误文本要带足够的定位信息，便于宿主展示。
use std::sync::Arc;
use std::thread;

use evalit::{
    CompileErrorKind, Environment, Error, Module, OwnedValue, RuntimeError, Script, Session,
    compile,
};

use crate::support::{expect_compile_error, run_module};

/// 编译失败时，`compile` 返回错误，宿主拿到的是 `Error::Compile`。
#[test]
fn compile_failures_surface_as_compile_errors() {
    // `compile` 直接返回编译期错误类型。
    let err = compile("let = 1;", &Environment::new()).unwrap_err();
    assert!(
        !err.to_string().is_empty(),
        "compile error must carry a message"
    );

    // `Interpreter::eval` 把编译期错误包进 `Error::Compile`。
    assert!(matches!(
        evalit::Interpreter::eval("let = 1;", Environment::new()),
        Err(Error::Compile(_))
    ));
}

/// 编译成功但运行失败时，错误来自 `VM::run`，宿主拿到的是 `Error::Runtime`。
#[test]
fn runtime_failures_surface_as_runtime_errors() {
    let module = compile("return 1 / 0;", &Environment::new()).expect("must compile");
    let err = run_module(module, Environment::new()).unwrap_err();
    assert!(
        matches!(err.inner(), RuntimeError::Overflow),
        "unexpected runtime error: {err:?}"
    );
}

/// 编译期环境有某个全局、运行期环境没有时：`LoadEnv` 的槽位为缺失，
/// 执行到它报 `undefined variable`，而不是 panic 或读到别的槽。
#[test]
fn a_global_missing_from_the_runtime_environment_is_undefined() {
    let compile_env = Environment::new().with_variable("value", 1i64);
    let module = compile("return value;", &compile_env).expect("compiles");
    let mut session = Session::new(module, Environment::new()).expect("valid session");
    let err = session.run_blocking().unwrap_err();
    let text = format!("{err:?}");
    assert!(
        text.contains("undefined variable"),
        "unexpected runtime error: {err:?}"
    );
}

/// 同一个 `Module` 上一次运行失败，不会影响后续运行。
///
/// 这条用例保护的是「VM 状态被错误地写进了共享的 `Module`」这类难以察觉的缺陷。
#[test]
fn a_failing_run_does_not_poison_the_compiled_module() {
    // 宿主变量必须在编译期与运行期都可见：语义分析阶段会拒绝未定义的标识符，
    // 运行期的 `load_env` 也要求环境里真的有这个键。
    let failing_env = Environment::new().with_variable("divisor", 0i64);
    let module: Arc<Module> = compile(
        r#"
        if divisor == 0 {
            return 1 / divisor;
        }
        return 100 / divisor;
        "#,
        &failing_env,
    )
    .unwrap();

    // divisor 为 0 → 运行期除零错误。
    let err = run_module(module.clone(), failing_env).unwrap_err();
    assert!(
        matches!(err.inner(), RuntimeError::Overflow),
        "unexpected error: {err:?}"
    );

    // 换一个宿主环境，同一个模块可以正常跑出正确结果。
    let ok_env = Environment::new().with_variable("divisor", 4i64);
    assert_eq!(run_module(module, ok_env).unwrap(), 25i64);
}

/// 宿主注册的 native 函数可以正常参与计算。
#[test]
fn host_native_functions_participate_in_the_pipeline() {
    let env = Environment::new().with_function("add", |a: i64, b: i64| a + b);
    let module = compile("return add(20, 22);", &env).unwrap();
    assert_eq!(run_module(module, env).unwrap(), 42i64);
}

/// 宿主 native 函数返回的错误必须原样传回脚本。
#[test]
fn host_native_function_errors_propagate_to_the_caller() {
    let env = Environment::new().with_function("boom", || -> Result<i64, RuntimeError> {
        Err(RuntimeError::RangeError("host said no".to_string()))
    });
    let module = compile("return boom();", &env).unwrap();
    let err = run_module(module, env).unwrap_err();
    assert!(
        matches!(err.inner(), RuntimeError::RangeError(msg) if msg == "host said no"),
        "unexpected error: {err:?}"
    );
}

/// 宿主 native 函数的参数个数不匹配时必须报参数错误，而不是静默出错。
#[test]
fn host_native_function_arity_is_checked() {
    let env = Environment::new().with_function("add", |a: i64, b: i64| a + b);
    let module = compile("return add(1);", &env).unwrap();
    let err = run_module(module, env).unwrap_err();
    assert!(
        matches!(err.inner(), RuntimeError::InvalidArgumentCount { .. }),
        "unexpected error: {err:?}"
    );
}

/// 编译错误要带行列号，宿主才能把错误定位到源码。
#[test]
fn compile_errors_carry_source_positions() {
    let text = expect_compile_error("let a = 1;\nlet b = ;");
    assert!(text.contains("line: 2"), "{text}");
    assert!(text.contains("col: 9"), "{text}");
}

/// 未定义符号属于语义分析阶段，错误里要带上符号名。
#[test]
fn undefined_symbol_errors_name_the_symbol() {
    let text = expect_compile_error("return definitely_not_defined;");
    assert!(
        text.contains("definitely_not_defined"),
        "error text should mention the missing symbol: {text}"
    );
}

/// 类型不匹配的错误要能区分「编译期拒绝」与「运行期类型转换失败」。
#[test]
fn type_mismatches_are_reported_at_the_right_layer() {
    // 运行期：脚本本身合法，但取回宿主时类型对不上。
    let err = evalit::eval::<i64>("return true;", Environment::new()).unwrap_err();
    assert!(
        matches!(&err, Error::Runtime(err) if matches!(err.inner(), RuntimeError::InvalidType { .. })),
        "unexpected error: {err:?}"
    );

    // 编译期：类型系统直接拒绝。
    assert!(
        compile("let x = 1 + true; return x;", &Environment::new()).is_err(),
        "type errors must be rejected at compile time"
    );
}

/// `Script` 的执行入口必须原样保留 `RuntimeError` 变体。
///
/// 过去 `run_blocking` / `run` 会把任何运行时错误包成
/// `Internal { message: "{err:?}" }`，宿主无法匹配 `Overflow` /
/// `RangeError` 等具体错误，也丢失了可读的错误文本。
#[test]
fn script_blocking_entry_point_preserves_runtime_error_variants() {
    let script = Script::compile("return 1 / 0;", Environment::new()).expect("compiles");
    let err = script.run_blocking().unwrap_err();
    assert!(
        matches!(&err, Error::Runtime(err) if matches!(err.inner(), RuntimeError::Overflow)),
        "unexpected error: {err:?}"
    );

    let script = Script::compile("loop { }", Environment::new()).expect("compiles");
    let err = script.with_step_limit(100).run_blocking().unwrap_err();
    assert!(
        matches!(
            &err,
            Error::Runtime(err)
                if matches!(err.inner(), RuntimeError::LimitExceeded { resource: "step", message } if message.contains("step limit"))
        ),
        "unexpected error: {err:?}"
    );
}

/// 异步入口同理：`Script::run` 返回的 future 也要保留具体错误变体。
#[tokio::test]
async fn script_async_entry_point_preserves_runtime_error_variants() {
    let script = Script::compile("return 1 / 0;", Environment::new()).expect("compiles");
    let err = script.run().await.unwrap_err();
    assert!(
        matches!(&err, Error::Runtime(err) if matches!(err.inner(), RuntimeError::Overflow)),
        "unexpected error: {err:?}"
    );
}

/// 编译输入的资源上限：深嵌套 / 长链 / 超大源码必须返回可捕获的编译错误，
/// 而不是在 2MB 线程栈（tokio 工作线程默认栈）上 abort 进程。
#[test]
fn oversized_or_deeply_nested_sources_are_rejected_without_stack_overflow() {
    let cases: Vec<(&str, String)> = vec![
        (
            "delimiter nesting",
            format!("return {}1{};", "[".repeat(500), "]".repeat(500)),
        ),
        (
            "block nesting",
            format!(
                "let x = 0; {}x = 1;{} return x;",
                "if true {".repeat(500),
                "}".repeat(500)
            ),
        ),
        (
            "operator chain",
            format!("return 1{};", " + 1".repeat(1000)),
        ),
        (
            "else-if chain",
            format!(
                "let x = 0; if false {{ x = 1; }} {} else {{ x = 1; }} return x;",
                "else if false { x = 1; }".repeat(1000)
            ),
        ),
        ("oversized source", {
            let mut src = String::from("return 1;");
            src.push_str(&" ".repeat(1024 * 1024));
            src
        }),
    ];
    let handle = thread::Builder::new()
        .stack_size(2 * 1024 * 1024)
        .spawn(move || {
            cases
                .into_iter()
                .map(|(name, src)| {
                    let env = Environment::new();
                    let text = compile(&src, &env).err().map(|err| err.to_string());
                    (name, text)
                })
                .collect::<Vec<_>>()
        })
        .expect("thread should spawn");
    let results = handle
        .join()
        .expect("compilation must not abort the process");
    for (name, text) in results {
        let text = text.unwrap_or_else(|| panic!("{name} must be rejected by compile limits"));
        assert!(
            text.to_lowercase().contains("limit"),
            "{name}: unexpected error: {text}"
        );
    }
}

/// 字符串、字符字面量与注释里的括号不计入嵌套深度；上限内的正常代码仍可编译。
#[test]
fn brackets_in_strings_and_comments_do_not_count_toward_nesting_limit() {
    let scripts = [
        format!("let s = \"{}\"; return s.len();", "(".repeat(200)),
        format!("/* {} */ return 1;", "[".repeat(200)),
        format!("// {}\nreturn 1;", "{".repeat(200)),
        "let c = '('; return 1;".to_string(),
        format!("return 1{};", " + 1".repeat(100)),
        format!("return {}1{};", "[".repeat(120), "]".repeat(120)),
    ];
    for script in scripts {
        assert!(
            compile(&script, &Environment::new()).is_ok(),
            "should compile: {}",
            &script[..script.len().min(60)]
        );
    }
}

/// `CompileError` 对外提供稳定分类、行列号与出错片段；`Display` 可读且保留
/// 既有定位信息（`Error on ...`、`line:`、`col:`）。
#[test]
fn compile_error_exposes_structured_accessors() {
    let env = Environment::new();

    let err = compile("let a = 1;\nlet b = ;", &env).unwrap_err();
    assert_eq!(err.kind(), CompileErrorKind::Parse);
    assert_eq!(err.line(), 2);
    assert_eq!(err.col(), 9);
    assert!(err.span_text().chars().count() <= 1);
    let text = err.to_string();
    assert!(text.contains("line: 2"), "{text}");
    assert!(text.contains("col: 9"), "{text}");
    assert!(
        err.detail().starts_with("Parse error"),
        "unexpected detail: {}",
        err.detail()
    );

    let err = compile("let x = 1 + true; return x;", &env).unwrap_err();
    assert_eq!(err.kind(), CompileErrorKind::Type, "{}", err.detail());

    let err = compile("return missing_symbol;", &env).unwrap_err();
    assert_eq!(err.kind(), CompileErrorKind::Semantic, "{}", err.detail());
    assert!(
        err.detail().contains("missing_symbol"),
        "unexpected detail: {}",
        err.detail()
    );

    let mut big = String::from("return 1;");
    big.push_str(&" ".repeat(1024 * 1024));
    let err = compile(&big, &env).unwrap_err();
    assert_eq!(err.kind(), CompileErrorKind::Limit);
    assert!(
        err.detail().to_lowercase().contains("limit"),
        "unexpected detail: {}",
        err.detail()
    );
}

/// `Error` 实现 `Display` 与 `std::error::Error`，可自然参与 `?` 与
/// `Box<dyn Error>` 传播；编译错误与运行时错误都保留可读消息。
#[test]
fn error_implements_display_and_std_error() {
    fn compile_and_run() -> Result<Option<OwnedValue>, Box<dyn std::error::Error>> {
        let script = Script::compile("return 1 / 0;", Environment::new())?;
        Ok(script.run_blocking()?)
    }
    let err = compile_and_run().unwrap_err();
    assert!(err.to_string().contains("Overflow"), "{err}");

    let err: Box<dyn std::error::Error> =
        Box::new(compile("return missing_symbol;", &Environment::new()).unwrap_err());
    assert!(err.to_string().contains("missing_symbol"), "{err}");

    let err: Box<dyn std::error::Error> = Box::new(Error::Runtime(RuntimeError::Overflow));
    assert_eq!(err.to_string(), "Overflow");
}

/// 运行期错误必须带源码位置与完整调用栈：行/列、所属函数、每一层调用点。
#[test]
fn runtime_errors_carry_source_location_and_call_stack() {
    let script = Script::compile(
        "fn inner() {\n    return 1 / 0;\n}\nreturn inner();\n",
        Environment::new(),
    )
    .expect("compiles");
    let err = script.run_blocking().unwrap_err();
    let Error::Runtime(runtime) = &err else {
        panic!("expected runtime error, got {err:?}");
    };
    assert!(
        matches!(runtime.inner(), RuntimeError::Overflow),
        "unexpected inner error: {runtime:?}"
    );
    let trace = runtime.trace().expect("runtime error must carry a trace");
    let location = trace.location.as_ref().expect("error location");
    assert_eq!(location.line, 2, "division is on line 2: {location:?}");
    assert!(
        location.col >= 5,
        "col should point into the line: {location:?}"
    );
    assert_eq!(location.function, Some(evalit::FunctionId::new(0)));
    assert_eq!(trace.frames.len(), 2, "inner + main caller: {trace:?}");
    assert_eq!(trace.frames[0].function, Some(evalit::FunctionId::new(0)));
    assert_eq!(trace.frames[1].function, None);
    assert_eq!(
        trace.frames[1].location.as_ref().map(|loc| loc.line),
        Some(4),
        "caller frame points at the call site on line 4"
    );

    let text = err.to_string();
    assert!(
        text.contains("Overflow"),
        "text keeps the inner message: {text}"
    );
    assert!(text.contains("line 2"), "text contains source line: {text}");
    assert!(text.contains("stack:"), "text contains call stack: {text}");
}

/// 多层嵌套调用：每一帧都在栈里，最内层在前，最外层是主程序。
#[test]
fn runtime_error_trace_lists_every_nested_frame() {
    let script = Script::compile(
        "fn a() {\n    return b();\n}\nfn b() {\n    let xs = [1];\n    return xs[9];\n}\nreturn a();\n",
        Environment::new(),
    )
    .expect("compiles");
    let err = script.run_blocking().unwrap_err();
    let Error::Runtime(runtime) = &err else {
        panic!("expected runtime error, got {err:?}");
    };
    let trace = runtime.trace().expect("trace");
    assert!(matches!(
        runtime.inner(),
        RuntimeError::IndexOutOfBounds {
            index: 9,
            length: 1
        }
    ));
    let frames: Vec<_> = trace
        .frames
        .iter()
        .map(|frame| (frame.function, frame.location.as_ref().map(|loc| loc.line)))
        .collect();
    assert_eq!(
        frames,
        vec![
            (Some(evalit::FunctionId::new(1)), Some(6)),
            (Some(evalit::FunctionId::new(0)), Some(2)),
            (None, Some(8)),
        ],
        "frames should be innermost-first with call-site lines"
    );
}

/// `Error` 能自然参与 `?` / `Box<dyn Error>`，运行期错误的 `source()` 指向内部错误。
#[test]
fn error_source_chain_and_boxed_error_interop() {
    fn run() -> Result<(), Box<dyn std::error::Error>> {
        Script::compile(
            "fn fail() {\n    return 1 / 0;\n}\nreturn fail();\n",
            Environment::new(),
        )?
        .run_blocking()?;
        Ok(())
    }

    let err = run().expect_err("script must fail");
    let text = err.to_string();
    assert!(text.contains("Overflow"), "unexpected text: {text}");
    let source = err.source().expect("runtime error should expose a source");
    assert!(
        source.to_string().contains("Overflow"),
        "source should be the inner RuntimeError, got {source}"
    );
    // 编译错误的 source 为 None（CompileError 借用输入源码，非 'static）。
    let compile_err = Script::compile("let = 1;", Environment::new()).unwrap_err();
    assert!(std::error::Error::source(&compile_err).is_none());
}

/// `Module` 的源码表/函数表可把 pc 映射到行/列与所属函数。
#[test]
fn module_source_map_maps_pc_to_line_and_function() {
    let module = compile(
        "fn helper(x) {\n    return x + 1;\n}\nreturn helper(41);\n",
        &Environment::new(),
    )
    .expect("compiles");
    // 主程序唯一的语句是第 4 行的 `return helper(41);`（函数声明不产生主程序指令）。
    let first_pc = *module.span_map.keys().next().expect("span entries");
    let location = module.location(first_pc).expect("location");
    assert_eq!(location.function, None);
    assert_eq!(location.line, 4);
    assert!(location.col >= 8);

    let (helper_id, &helper_entry) = module.symtab.iter().next().expect("helper symbol");
    assert_eq!(module.function_at_pc(helper_entry), Some(*helper_id));
    let helper_location = module.location(helper_entry).expect("helper location");
    assert_eq!(helper_location.function, Some(*helper_id));
    assert_eq!(helper_location.line, 2);
    assert!(helper_location.col >= 5);
}
