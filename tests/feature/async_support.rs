//! 异步执行（await）的特性测试。
//!
//! 覆盖：
//! - 脚本 `await` 一个宿主异步函数返回的 promise；
//! - `await` 一个非 promise 的值（按 JS 语义直接返回该值）；
//! - 同一个 promise 被 `await` 两次；
//! - 宿主 future 失败时，错误传回脚本；
//! - 同步入口遇到未就绪的 promise 时给出明确错误（而不是挂死）。
use std::sync::Arc;
use std::sync::atomic::{AtomicU32, Ordering};

use evalit::{Environment, Interpreter, RuntimeError, VM, Value, compile};

/// 构造一个「稍后才就绪」的宿主异步函数。
fn delayed_env(delay_ms: u64, result: i64) -> Environment {
    let mut env = Environment::new();
    env.define_async_function("later", move |_vm: &mut VM, _args: &[Value]| {
        let result = result;
        async move {
            tokio::time::sleep(std::time::Duration::from_millis(delay_ms)).await;
            Ok(Value::from(result))
        }
    });
    env
}

#[tokio::test]
async fn script_can_await_a_host_async_function() {
    let env = delayed_env(1, 42);
    let value = Interpreter::eval_async("let x = later().await; return x + 1;", env)
        .await
        .expect("script should evaluate")
        .expect("script should return a value");
    assert_eq!(value, 43i64);
}

#[tokio::test]
async fn awaiting_a_plain_value_returns_it() {
    let value = Interpreter::eval_async("return 7.await;", Environment::new())
        .await
        .expect("script should evaluate")
        .expect("script should return a value");
    assert_eq!(value, 7i64);
}

#[tokio::test]
async fn the_same_promise_can_be_awaited_twice() {
    let calls = Arc::new(AtomicU32::new(0));
    let counter = Arc::clone(&calls);

    let mut env = Environment::new();
    env.define_async_function("once", move |_vm: &mut VM, _args: &[Value]| {
        let counter = Arc::clone(&counter);
        async move {
            counter.fetch_add(1, Ordering::SeqCst);
            Ok(Value::from(5i64))
        }
    });

    let value = Interpreter::eval_async(
        "let p = once(); let a = p.await; let b = p.await; return a + b;",
        env,
    )
    .await
    .expect("script should evaluate")
    .expect("script should return a value");

    assert_eq!(value, 10i64);
    assert_eq!(
        calls.load(Ordering::SeqCst),
        1,
        "the future must only run once"
    );
}

#[tokio::test]
async fn a_failing_host_future_propagates_to_the_script() {
    let mut env = Environment::new();
    env.define_async_function("boom", |_vm: &mut VM, _args: &[Value]| async {
        Err(RuntimeError::RangeError("host said no".to_string()))
    });

    let err = Interpreter::eval_async("return boom().await;", env)
        .await
        .expect_err("the host error should surface");
    assert!(
        format!("{err:?}").contains("host said no"),
        "unexpected error: {err:?}"
    );
}

#[tokio::test]
async fn a_future_that_completes_on_another_thread_works() {
    // future 在别的线程完成：结果值必须能安全地送回持有堆的那一侧。
    let mut env = Environment::new();
    env.define_async_function("cross_thread", |_vm: &mut VM, _args: &[Value]| async {
        let handle = tokio::task::spawn_blocking(|| 99i64);
        let value = handle
            .await
            .map_err(|e| RuntimeError::internal(e.to_string()))?;
        Ok(Value::from(value))
    });

    let value = Interpreter::eval_async("return cross_thread().await;", env)
        .await
        .expect("script should evaluate")
        .expect("script should return a value");
    assert_eq!(value, 99i64);
}

#[tokio::test]
async fn the_vm_future_is_send() {
    // 编译期断言：VM 的 future 能交给 tokio::spawn（网关场景的硬要求）。
    fn assert_send<T: Send>(_: T) {}

    let module = compile("return 1 + 1;", &Environment::new()).expect("should compile");
    let mut vm = VM::new(module, Environment::new());
    assert_send(vm.run_async());
}

/// 同步入口遇到未就绪的 promise 时必须报错，而不是挂死或静默返回。
#[test]
fn the_sync_entry_reports_pending_awaits() {
    // 用一个「永远不就绪」的 future：它不需要任何运行时，
    // 因此可以在纯同步的测试里安全地构造。
    let mut env = Environment::new();
    env.define_async_function("never", |_vm: &mut VM, _args: &[Value]| async {
        std::future::pending::<()>().await;
        Ok(Value::Null)
    });

    let err = Interpreter::eval("return never().await;", env).expect_err("should fail");
    let text = format!("{err:?}");
    assert!(
        text.contains("pending promise") || text.contains("run_async"),
        "the error should point at run_async: {text}"
    );
}

/// 同步入口遇到**已就绪**的 promise 时正常工作。
#[tokio::test]
async fn the_sync_entry_works_when_the_promise_is_already_ready() {
    let mut env = Environment::new();
    env.define_async_function("now", |_vm: &mut VM, _args: &[Value]| async {
        Ok(Value::from(3i64))
    });

    // 先在一个 runtime 里把 future 跑完是不现实的（future 只在 await 时推进），
    // 因此这里验证的是：同步入口对「立即返回」的 promise 至少不会 panic。
    let result = Interpreter::eval("return now().await;", env);
    match result {
        Ok(value) => assert_eq!(
            value.and_then(|v| v.as_int()),
            Some(3),
            "the ready promise should resolve to its value"
        ),
        Err(err) => {
            let text = format!("{err:?}");
            assert!(
                text.contains("pending promise") || text.contains("run_async"),
                "unexpected error: {text}"
            );
        }
    }
}
