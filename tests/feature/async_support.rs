//! 异步执行（host awaitable + Resolver）的特性测试。
//!
//! 目标契约见 `docs/ASYNC-DESIGN.md`：
//! - 引擎没有语言层 Promise / `spawn` / 任务表；脚本只能 `await` host 提供的
//!   opaque `HostAwaitable`；
//! - host 通过 `HostContext::create_awaitable` 拿到 `(HostAwaitable, Resolver)`，
//!   自己调度真实异步工作，完成后 `resolve` / `reject` / `cancel`；
//! - `poll_run` 有预算，耗尽时 self-wake 并让出调度权；
//! - 同步入口 / native 回调里等待未完成 awaitable 必须报明确错误。
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::task::{Context, Poll, Wake, Waker};
use std::time::Duration;

use evalit::{
    Environment, Error, HostContext, Interpreter, PollBudget, Resolver, RuntimeError, Script, VM,
    compile,
};

/// 构造一个「稍后才就绪」的 host 异步函数：在 tokio 任务里 sleep 后 resolve。
fn delayed_env(delay_ms: u64, result: i64) -> Environment {
    let mut env = Environment::new();
    env.define_async_host("later", move |cx: &mut HostContext| {
        let (awaitable, resolver) = cx.create_awaitable();
        tokio::spawn(async move {
            tokio::time::sleep(Duration::from_millis(delay_ms)).await;
            resolver.resolve(result);
        });
        Ok(awaitable)
    });
    env
}

/// 构造一个「永远 pending」的 host 异步函数（Resolver 被泄漏，永不唤醒）。
fn never_ready_env() -> Environment {
    let mut env = Environment::new();
    env.define_async_host("never", |cx: &mut HostContext| {
        let (awaitable, resolver) = cx.create_awaitable();
        std::mem::forget(resolver);
        Ok(awaitable)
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

/// `await` 严格只接受 host awaitable；普通值不再是 JS 式直通。
#[tokio::test]
async fn awaiting_a_plain_value_is_rejected() {
    let err = Interpreter::eval_async("return 7.await;", Environment::new())
        .await
        .expect_err("awaiting a plain value must fail");
    assert!(
        matches!(&err, Error::Runtime(err) if matches!(err.inner(), RuntimeError::InvalidAwaitable { .. })),
        "unexpected error: {err:?}"
    );
    let text = err.to_string();
    assert!(
        text.contains("awaitable") || text.contains("Cannot await"),
        "error should explain the awaitable requirement: {text}"
    );
}

/// resolve-before-await：同步入口在 awaitable 已就绪时正常工作。
#[test]
fn resolver_can_resolve_before_await_and_sync_entry_works() {
    let mut env = Environment::new();
    env.define_async_host("now", |cx: &mut HostContext| Ok(cx.resolved(3i64)));

    let value = Interpreter::eval("return now().await;", env)
        .expect("ready awaitable should work on sync entry")
        .expect("value");
    assert_eq!(value, 3i64);
}

#[tokio::test]
async fn a_rejected_awaitable_propagates_the_owned_error() {
    let mut env = Environment::new();
    env.define_async_host("boom", |cx: &mut HostContext| {
        let (awaitable, resolver) = cx.create_awaitable();
        resolver.reject(RuntimeError::RangeError("host said no".into()));
        Ok(awaitable)
    });

    let err = Interpreter::eval_async("return boom().await;", env)
        .await
        .expect_err("the host error should surface");
    assert!(
        matches!(&err, Error::Runtime(err) if matches!(err.inner(), RuntimeError::RangeError(msg) if msg == "host said no")),
        "unexpected error: {err:?}"
    );
}

#[tokio::test]
async fn a_resolver_can_resolve_from_another_thread() {
    let mut env = Environment::new();
    env.define_async_host("cross_thread", |cx: &mut HostContext| {
        let (awaitable, resolver) = cx.create_awaitable();
        std::thread::spawn(move || {
            std::thread::sleep(Duration::from_millis(2));
            resolver.resolve(99i64);
        });
        Ok(awaitable)
    });

    let value = Interpreter::eval_async("return cross_thread().await;", env)
        .await
        .expect("script should evaluate")
        .expect("script should return a value");
    assert_eq!(value, 99i64);
}

/// Resolver 未 resolve 就被 drop，等价于 cancel：等待中的 VM 会收到取消错误。
#[tokio::test]
async fn dropping_a_resolver_cancels_the_awaitable() {
    let mut env = Environment::new();
    env.define_async_host("cancelled", |cx: &mut HostContext| {
        let (awaitable, resolver) = cx.create_awaitable();
        drop(resolver);
        Ok(awaitable)
    });

    let err = Interpreter::eval_async("return cancelled().await;", env)
        .await
        .expect_err("cancelled awaitable must fail");
    assert!(
        matches!(&err, Error::Runtime(err) if matches!(err.inner(), RuntimeError::AwaitableCancelled)),
        "unexpected error: {err:?}"
    );
}

/// one-shot：同一个 awaitable 只能成功 await 一次；第二次返回已消费错误。
#[tokio::test]
async fn an_awaitable_is_one_shot() {
    let mut env = Environment::new();
    env.define_async_host("once", |cx: &mut HostContext| Ok(cx.resolved(5i64)));

    let value = Interpreter::eval_async(
        r#"
        let p = once();
        let first = p.await;
        let second = pcall(|| { return p.await; });
        return first == 5 && second[0] == false && second[1] == "Awaitable has already been consumed";
        "#,
        env,
    )
    .await
    .expect("script should evaluate")
    .expect("value");
    assert_eq!(value, true);
}

/// awaitable 可以存进数组 / 对象并跨 GC 存活（它不是 GC 对象，由 Value 根保证）。
#[tokio::test]
async fn awaitables_stored_in_containers_survive_gc() {
    let env = delayed_env(1, 42);
    let value = Interpreter::eval_async(
        r#"
        let holder = [later()];
        let junk = [];
        let i = 0;
        while i < 50 {
            junk.push([i, i + 1]);
            i += 1;
        }
        let o = { p = holder[0] };
        return o.p.await;
        "#,
        env,
    )
    .await
    .expect("script should evaluate")
    .expect("value");
    assert_eq!(value, 42i64);
}

/// 同步入口遇到未完成的 awaitable 必须报错，而不是挂死或静默返回。
#[test]
fn the_sync_entry_reports_pending_awaitables() {
    let err =
        Interpreter::eval("return never().await;", never_ready_env()).expect_err("should fail");
    assert!(
        matches!(&err, Error::Runtime(err) if matches!(err.inner(), RuntimeError::CannotSuspend { .. })),
        "unexpected error: {err:?}"
    );
    let text = err.to_string();
    assert!(
        text.contains("pending host awaitable") || text.contains("run_async"),
        "the error should point at run_async: {text}"
    );
}

/// native 回调（`map`）里可以 await 已经就绪的 awaitable。
#[tokio::test]
async fn a_ready_awaitable_can_be_awaited_inside_a_native_callback() {
    let mut env = Environment::new();
    env.define_async_host("now", |cx: &mut HostContext| Ok(cx.resolved(7i64)));

    let value = Interpreter::eval_async("return [1].map(|_| { return now().await + 1; })[0];", env)
        .await
        .expect("script should evaluate")
        .expect("value");
    assert_eq!(value, 8i64);
}

/// native 回调的 Rust 递归栈里不能挂起：等待未完成 awaitable 要返回明确错误。
#[tokio::test]
async fn awaiting_a_pending_awaitable_inside_a_native_callback_is_rejected() {
    let err = Interpreter::eval_async(
        "let r = [1].map(|_| { let p = never(); return p.await; }); return r[0];",
        never_ready_env(),
    )
    .await
    .expect_err("callback cannot suspend");
    match &err {
        Error::Runtime(err) => match err.inner() {
            RuntimeError::CannotSuspend { message } => {
                assert!(
                    message.contains("native callback"),
                    "error should mention native callback: {message}"
                );
            }
            other => panic!("unexpected error: {other:?}"),
        },
        other => panic!("unexpected error: {other:?}"),
    }
}

/// 预算耗尽必须 self-wake 并返回 `Pending`；随后可继续推进到完成。
#[test]
fn poll_run_respects_budget_and_self_wakes() {
    struct CountingWaker(AtomicUsize);
    impl Wake for CountingWaker {
        fn wake(self: Arc<Self>) {
            self.0.fetch_add(1, Ordering::SeqCst);
        }
    }

    let script = "let s = 0; for i in 0..1000 { s += i; } return s;";
    let module = compile(script, &Environment::new()).expect("compile");
    let mut vm = VM::new(module, Environment::new());
    let counter = Arc::new(CountingWaker(AtomicUsize::new(0)));
    let waker = Waker::from(Arc::clone(&counter));
    let mut cx = Context::from_waker(&waker);

    let mut polls = 0usize;
    let result = loop {
        polls += 1;
        assert!(polls < 100_000, "poll_run must make progress");
        match vm.poll_run(&mut cx, PollBudget::steps(32)) {
            Poll::Ready(result) => break result,
            Poll::Pending => continue,
        }
    };
    assert_eq!(result.expect("run").expect("value"), 499500i64);
    assert!(
        polls > 1,
        "a long script should exhaust the budget at least once"
    );
    assert!(
        counter.0.load(Ordering::SeqCst) > 0,
        "budget exhaustion must self-wake the host executor"
    );

    // 完成后再次 poll 属于调用方错误。
    let err = vm.poll_run(&mut cx, PollBudget::steps(32));
    assert!(
        matches!(err, Poll::Ready(Err(RuntimeError::Internal { .. }))),
        "unexpected post-completion poll: {err:?}"
    );
}

#[tokio::test]
async fn script_run_awaits_delayed_host_work() {
    let script = Script::compile("return later().await + 1;", delayed_env(1, 41)).expect("compile");
    let value = script.run().await.expect("run").expect("value");
    assert_eq!(value, 42i64);
}

/// VM future 必须能交给 tokio::spawn（网关场景的硬要求）。
#[tokio::test]
async fn the_vm_future_is_send() {
    fn assert_send<T: Send>(_: T) {}

    let module = compile("return 1 + 1;", &Environment::new()).expect("should compile");
    let mut vm = VM::new(module, Environment::new());
    assert_send(vm.run_async());
}

/// host executor 的 timeout 可以取消等待中的脚本（VM 内部不再有等待超时）。
#[tokio::test]
async fn host_executor_timeout_cancels_a_pending_script() {
    let script = Script::compile("return never().await;", never_ready_env()).expect("compile");
    let outcome = tokio::time::timeout(Duration::from_millis(20), script.run()).await;
    assert!(outcome.is_err(), "host timeout should fire");
}

/// 没有脚本 `spawn`：它既不是内置函数，也无法通过编译。
#[test]
fn spawn_is_not_a_language_builtin() {
    let env = Environment::new();
    assert!(env.get("spawn").is_none(), "spawn must not be registered");
    assert!(
        compile("return spawn;", &env).is_err(),
        "spawn must not resolve as a symbol"
    );
    assert!(
        compile("let t = spawn(|| { return 1; }); return t.await;", &env).is_err(),
        "spawn calls must be rejected at compile time"
    );
}

/// awaitable 是 opaque 值：`type_of` 返回 `awaitable`，不能序列化成 JSON。
#[tokio::test]
async fn awaitables_are_opaque_and_not_serializable() {
    let mut env = Environment::new();
    env.define_async_host("make", |cx: &mut HostContext| Ok(cx.resolved(1i64)));
    let ty = Interpreter::eval_async("return type_of(make());", env)
        .await
        .expect("run")
        .expect("value");
    assert_eq!(ty, "awaitable");

    let mut env = Environment::new();
    env.define_async_host("make", |cx: &mut HostContext| Ok(cx.resolved(1i64)));
    let err = Interpreter::eval_async("return json_stringify(make());", env)
        .await
        .expect_err("awaitable cannot be serialized");
    assert!(
        matches!(err, Error::Runtime(_)),
        "unexpected error: {err:?}"
    );
}

/// host 异步函数的参数个数错误要在同步进入闭包前被拒绝。
#[tokio::test]
async fn host_async_functions_check_argument_count() {
    let mut env = Environment::new();
    env.define_async_host("add", |cx: &mut HostContext, a: i64, b: i64| {
        Ok(cx.resolved(a + b))
    });
    let value = Interpreter::eval_async("return add(1, 2).await;", env.clone())
        .await
        .expect("run")
        .expect("value");
    assert_eq!(value, 3i64);

    let err = Interpreter::eval_async("return add(1).await;", env)
        .await
        .expect_err("missing argument must fail");
    assert!(
        matches!(
            &err,
            Error::Runtime(err) if matches!(err.inner(), RuntimeError::InvalidArgumentCount {
                expected: 2,
                got: 1
            })
        ),
        "unexpected error: {err:?}"
    );
}

/// VM 销毁后 Resolver 仍可安全 resolve（状态只在 Arc 里，不持有 VM 指针）。
#[test]
fn vm_drop_before_resolver_resolve_is_safe() {
    let slot: Arc<Mutex<Option<Resolver>>> = Arc::new(Mutex::new(None));
    let store = Arc::clone(&slot);
    let mut env = Environment::new();
    env.define_async_host("make", move |cx: &mut HostContext| {
        let (awaitable, resolver) = cx.create_awaitable();
        *store.lock().expect("lock") = Some(resolver);
        Ok(awaitable)
    });

    let value = Interpreter::eval("let p = make(); return 7;", env)
        .expect("run")
        .expect("value");
    assert_eq!(value, 7i64);

    // VM 已析构；Resolver 仍然可以安全写终态。
    let resolver = slot.lock().expect("lock").take().expect("resolver");
    resolver.resolve(42i64);
}
