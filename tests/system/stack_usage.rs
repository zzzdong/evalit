use std::thread;

/// 在给定栈大小下跑一段脚本，返回是否成功（用于定位栈消耗）。
fn run_with_stack(stack_size: usize, script: &'static str) -> bool {
    let handle = thread::Builder::new()
        .stack_size(stack_size)
        .spawn(move || {
            let env = evalit::Environment::new();
            evalit::eval::<i64>(script, env).is_ok()
        })
        .expect("thread should spawn");
    handle.join().unwrap_or(false)
}

/// 只建 VM（不执行）：量出「VM 本身」的栈需求。
fn vm_only_with_stack(stack_size: usize) -> bool {
    let handle = thread::Builder::new()
        .stack_size(stack_size)
        .spawn(move || {
            let env = evalit::Environment::new();
            let module = evalit::compile("return 1 + 2;", &env);
            module.is_ok()
        })
        .expect("thread should spawn");
    handle.join().unwrap_or(false)
}

/// 栈用量测量。
///
/// 脚本引擎要能在 tokio 工作线程（默认 2MB 栈）上跑，所以栈消耗必须
/// 远小于 2MB。这条用例把「能跑通所需的最小栈」钉下来，防止将来有人
/// 又把大数组内联回 `State` / `Heap`。
#[test]
fn the_script_engine_fits_in_a_small_stack() {
    // 128KB 足够跑完一个简单脚本：VM / 堆都必须在堆上，不能内联进栈。
    assert!(
        run_with_stack(128 * 1024, "return 1 + 2;"),
        "the script engine must not need more than 128KB of stack"
    );
}

#[test]
fn compilation_fits_in_a_small_stack() {
    assert!(
        vm_only_with_stack(128 * 1024),
        "compilation must not need more than 128KB of stack"
    );
}

/// 内建方法回调脚本（`map` / `pcall` 等）时，重入深度必须有硬上限。
///
/// 每一层重入都会在 Rust 栈上递归；没有上限时脚本能轻松打爆 2MB 的 tokio
/// 工作线程栈（进程 abort，宿主无法捕获）。这里在 2MB 线程上递归 1500 层，
/// 要求返回可捕获的 `StackOverflow`，同时确认 50 层以内的合法递归仍然可用。
#[test]
fn callback_recursion_is_bounded_on_a_two_megabyte_stack() {
    let handle = thread::Builder::new()
        .stack_size(2 * 1024 * 1024)
        .spawn(|| {
            let deep = r#"
fn rec(n) {
    if n <= 0 { return 0; }
    let r = [n].map(|x| { return rec(x - 1); });
    return r[0];
}
return rec(1500);
"#;
            let shallow = r#"
fn rec(n) {
    if n <= 0 { return 0; }
    let r = [n].map(|x| { return rec(x - 1); });
    return r[0] + 1;
}
return rec(50);
"#;
            let deep_result = {
                let env = evalit::Environment::new();
                let script = evalit::Script::compile(deep, env).expect("compiles");
                script.run_blocking()
            };
            let shallow_result = {
                let env = evalit::Environment::new();
                let script = evalit::Script::compile(shallow, env).expect("compiles");
                script.run_blocking()
            };
            (deep_result, shallow_result)
        })
        .expect("thread should spawn");
    let (deep_result, shallow_result) = handle.join().expect("must not abort the process");
    assert!(
        matches!(
            &deep_result,
            Err(evalit::Error::Runtime(err)) if matches!(err.inner(), evalit::RuntimeError::StackOverflow)
        ),
        "deep callback recursion must surface as StackOverflow: {deep_result:?}"
    );
    assert_eq!(
        shallow_result.expect("50 levels of callback recursion must succeed"),
        Some(evalit::OwnedValue::Int(50))
    );
}
