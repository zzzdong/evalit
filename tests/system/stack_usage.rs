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
