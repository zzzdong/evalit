//! 宿主驱动集成（P1-D）：`Session` 跨多次 poll、调用脚本函数、读写全局、
//! host async 函数 + Resolver 的 tokio/手动适配，以及单活动调用约束。
use std::{
    sync::{
        Arc, Mutex,
        atomic::{AtomicUsize, Ordering},
    },
    task::{Context, Poll, Wake, Waker},
    time::Duration,
};

use evalit::{Environment, HostContext, OwnedValue, Resolver, RuntimeError, Script, Session};

/// 记录被唤醒次数的 waker；用于手动驱动（无 tokio）与锁外 wake 断言。
struct CountingWake {
    wakes: Arc<AtomicUsize>,
}

impl Wake for CountingWake {
    fn wake(self: Arc<Self>) {
        self.wakes.fetch_add(1, Ordering::SeqCst);
    }

    fn wake_by_ref(self: &Arc<Self>) {
        self.wakes.fetch_add(1, Ordering::SeqCst);
    }
}

fn counting_waker() -> (Waker, Arc<AtomicUsize>) {
    let wakes = Arc::new(AtomicUsize::new(0));
    let waker = Waker::from(Arc::new(CountingWake {
        wakes: wakes.clone(),
    }));
    (waker, wakes)
}

/// await-only yield：无 await 的 CPU 脚本在 `Session::poll` 中一次跑完，不产生
/// self-wake；只有等待 host awaitable 时才会 `Pending`（见下方手动驱动用例）。
#[test]
fn session_poll_runs_cpu_script_to_completion_without_self_wake() {
    let script = Script::compile(
        "let sum = 0; for i in 0..100 { sum += i; } return sum;",
        Environment::new(),
    )
    .expect("compiles");
    let mut session = Session::from_script(script).expect("valid session");
    let (waker, wakes) = counting_waker();
    let mut cx = Context::from_waker(&waker);

    let result = match session.poll(&mut cx) {
        Poll::Ready(result) => result.expect("script completes"),
        Poll::Pending => panic!("CPU-only script must not yield Pending"),
    };
    assert!(!session.is_pending());
    assert_eq!(result, Some(OwnedValue::Int(4950)));
    assert_eq!(
        wakes.load(Ordering::SeqCst),
        0,
        "poll must not self-wake without a pending awaitable"
    );
}

/// 会话完成后（以及运行前）宿主都能按名字调用脚本函数；参数个数严格检查。
#[test]
fn session_calls_script_functions_and_checks_arity() {
    let script = Script::compile(
        "fn add(a, b) { return a + b; }\nreturn add(1, 2);",
        Environment::new(),
    )
    .expect("compiles");
    let mut session = Session::from_script(script).expect("valid session");
    assert_eq!(
        session.run_blocking().expect("main script"),
        Some(OwnedValue::Int(3))
    );

    let result = session
        .call_function("add", &[OwnedValue::Int(20), OwnedValue::Int(22)])
        .expect("call add");
    assert_eq!(result, OwnedValue::Int(42));

    // 缺参在 Session 层就被拦截为 InvalidArgumentCount，不会读旧栈。
    let err = session
        .call_function("add", &[OwnedValue::Int(1)])
        .expect_err("arity mismatch must fail");
    assert!(matches!(
        err,
        RuntimeError::InvalidArgumentCount {
            expected: 2,
            got: 1
        }
    ));

    // 不存在的函数名报 SymbolNotFound。
    let err = session
        .call_function("missing", &[])
        .expect_err("unknown function");
    assert!(matches!(err, RuntimeError::SymbolNotFound { .. }));

    // 调用脚本函数产生的运行时错误也带位置与调用栈。
    let script =
        Script::compile("fn boom() {\n    return 1 / 0;\n}", Environment::new()).expect("compiles");
    let mut session = Session::from_script(script).expect("valid session");
    let err = session.call_function("boom", &[]).expect_err("must fail");
    assert!(matches!(err.inner(), RuntimeError::Overflow));
    let trace = err.trace().expect("runtime error trace");
    assert_eq!(trace.location.as_ref().map(|loc| loc.line), Some(2));
}

/// 宿主可以读写全局（`Environment` 变量）；脚本 `load_env` 看到更新后的值。
#[test]
fn session_reads_and_writes_globals() {
    let env = Environment::new().with_variable("value", 10i64);
    let script = Script::compile("return value * 2;", env).expect("compiles");
    let mut session = Session::from_script(script).expect("valid session");

    assert_eq!(
        session.get_global("value").expect("read global"),
        Some(OwnedValue::Int(10))
    );
    assert_eq!(session.get_global("missing").expect("missing"), None);

    session.set_global("value", 21i64).expect("write global");
    assert_eq!(
        session.get_global("value").expect("read global"),
        Some(OwnedValue::Int(21))
    );
    assert_eq!(
        session.run_blocking().expect("run with updated global"),
        Some(OwnedValue::Int(42))
    );
}

/// 脚本可以通过赋值/复合赋值写回环境变量，且 Session::get_global 看到新值。
#[test]
fn script_assignment_updates_environment_slots() {
    let env = Environment::new().with_variable("value", 10i64);
    let script =
        Script::compile("value += 5; value = value * 2; return value;", env).expect("compiles");
    let mut session = Session::from_script(script).expect("valid session");
    assert_eq!(
        session.run_blocking().expect("run"),
        Some(OwnedValue::Int(30))
    );
    assert_eq!(
        session.get_global("value").expect("read global"),
        Some(OwnedValue::Int(30))
    );

    // 局部变量遮蔽同名环境变量时写的是局部，不应污染 env。
    let env = Environment::new().with_variable("x", 1i64);
    let script = Script::compile("let x = 100; x += 1; return x;", env).expect("compiles");
    let mut session = Session::from_script(script).expect("valid session");
    assert_eq!(
        session.run_blocking().expect("run"),
        Some(OwnedValue::Int(101))
    );
    assert_eq!(
        session.get_global("x").expect("read global"),
        Some(OwnedValue::Int(1))
    );
}

/// 原生函数型全局在 VM 启动时预物化为一个缓存的 `NativeFunction` 对象：
/// 多次 `load_env` 返回同一对象（身份稳定），GC stress 下仍存活。
#[test]
fn native_function_globals_are_pre_materialized_and_cached() {
    let script = Script::compile(
        "let f = abs; let g = abs; return f == g && f(-3) == 3;",
        Environment::new(),
    )
    .expect("compiles")
    .with_gc_stress(true);
    let mut session = Session::from_script(script).expect("valid session");
    assert_eq!(
        session.run_blocking().expect("run"),
        Some(OwnedValue::Bool(true))
    );
}

/// tokio 适配：host async 函数把 `Resolver` 交给 `tokio::spawn`，`Session::run`
/// 在挂起与唤醒后继续执行；引擎内部没有任务表。
#[tokio::test]
async fn session_awaits_host_async_function_driven_by_tokio() {
    let mut env = Environment::new();
    env.define_async_host("delayed", |cx: &mut HostContext, n: i64| {
        let (awaitable, resolver) = cx.create_awaitable();
        tokio::spawn(async move {
            tokio::time::sleep(Duration::from_millis(5)).await;
            resolver.resolve(n * 2);
        });
        Ok(awaitable)
    });
    let script =
        Script::compile("let v = delayed(21).await; return v + 1;", env).expect("compiles");
    let mut session = Session::from_script(script).expect("valid session");
    let result = session.run().await.expect("session completes");
    assert_eq!(result, Some(OwnedValue::Int(43)));
    assert!(!session.is_pending());
}

/// 手动驱动（无 tokio）：`Resolver` 从另一个线程 resolve，唤醒计数增加，
/// 下一次 poll 返回 Ready；`poll` 挂起期间拒绝重入 `call_function`。
#[test]
fn manual_resolver_wakes_session_and_pending_poll_is_single_active() {
    let slot: Arc<Mutex<Option<Resolver>>> = Arc::new(Mutex::new(None));
    let host_slot = slot.clone();
    let mut env = Environment::new();
    env.define_async_host("wait_for_it", move |cx: &mut HostContext| {
        let (awaitable, resolver) = cx.create_awaitable();
        *host_slot.lock().expect("slot") = Some(resolver);
        Ok(awaitable)
    });
    let script = Script::compile("return wait_for_it().await;", env).expect("compiles");
    let mut session = Session::from_script(script).expect("valid session");
    let (waker, wakes) = counting_waker();
    let mut cx = Context::from_waker(&waker);

    // 等待中的 awaitable：登记 waker 并返回 Pending（不 self-wake）。
    match session.poll(&mut cx) {
        Poll::Pending => {}
        other => panic!("expected Pending while awaiting host, got {other:?}"),
    }
    assert!(session.is_pending());
    assert_eq!(wakes.load(Ordering::SeqCst), 0, "await must not self-wake");

    // 单活动约束：挂起期间不能重入脚本函数。
    let err = session
        .call_function("wait_for_it", &[])
        .expect_err("reentrant call must be rejected");
    assert!(
        matches!(err, RuntimeError::InvalidOperation { .. }),
        "unexpected error: {err:?}"
    );

    // 另一个线程取出 Resolver 并 resolve（锁外唤醒；不依赖 tokio）。
    let resolver = slot.lock().expect("slot").take().expect("resolver");
    let handle = std::thread::spawn(move || {
        std::thread::sleep(Duration::from_millis(5));
        resolver.resolve(OwnedValue::Int(42));
    });
    // 等待后台线程完成唤醒（wake 由 Resolver 在锁外调用）。
    for _ in 0..200 {
        if wakes.load(Ordering::SeqCst) > 0 {
            break;
        }
        std::thread::sleep(Duration::from_millis(1));
    }
    assert!(
        wakes.load(Ordering::SeqCst) > 0,
        "responder must wake the session"
    );
    handle.join().expect("resolver thread");

    let result = match session.poll(&mut cx) {
        Poll::Ready(result) => result.expect("await completes"),
        Poll::Pending => panic!("resolved awaitable should not stay pending"),
    };
    assert_eq!(result, Some(OwnedValue::Int(42)));
    assert!(!session.is_pending());
}

/// 取消：挂起期间取消 Resolver 会唤醒会话，下一次 poll 返回带位置/栈的
/// `AwaitableCancelled`。
#[test]
fn cancelling_pending_resolver_wakes_and_errors_with_trace() {
    let slot: Arc<Mutex<Option<Resolver>>> = Arc::new(Mutex::new(None));
    let host_slot = slot.clone();
    let mut env = Environment::new();
    env.define_async_host("never", move |cx: &mut HostContext| {
        let (awaitable, resolver) = cx.create_awaitable();
        *host_slot.lock().expect("slot") = Some(resolver);
        Ok(awaitable)
    });
    let script = Script::compile("let v = never().await;\nreturn v;", env).expect("compiles");
    let mut session = Session::from_script(script).expect("valid session");
    let (waker, wakes) = counting_waker();
    let mut cx = Context::from_waker(&waker);

    assert!(matches!(session.poll(&mut cx), Poll::Pending));
    let resolver = slot.lock().expect("slot").take().expect("resolver");
    resolver.cancel();
    assert!(wakes.load(Ordering::SeqCst) > 0, "cancel must wake waiters");

    match session.poll(&mut cx) {
        Poll::Ready(Err(err)) => {
            assert!(matches!(err.inner(), RuntimeError::AwaitableCancelled));
            let trace = err.trace().expect("cancellation should carry a trace");
            assert_eq!(trace.location.as_ref().map(|loc| loc.line), Some(1));
        }
        other => panic!("expected AwaitableCancelled, got {other:?}"),
    }
    assert!(!session.is_pending());
}

/// 同步入口在等待未完成 host awaitable 时返回带位置/栈的 `CannotSuspend`。
#[test]
fn session_blocking_entry_reports_cannot_suspend_with_trace() {
    let mut env = Environment::new();
    env.define_async_host("never", |cx: &mut HostContext| {
        let (awaitable, resolver) = cx.create_awaitable();
        // 不 resolve：保持 pending；drop resolver 会取消，所以保留在线程里。
        std::mem::forget(resolver);
        Ok(awaitable)
    });
    let script = Script::compile("return never().await;", env).expect("compiles");
    let mut session = Session::from_script(script).expect("valid session");
    let err = session
        .run_blocking()
        .expect_err("sync entry cannot suspend");
    assert!(matches!(err.inner(), RuntimeError::CannotSuspend { .. }));
    let trace = err.trace().expect("CannotSuspend should carry a trace");
    assert_eq!(trace.location.as_ref().map(|loc| loc.line), Some(1));
    // VM 仍停在未完成的 await 上，单活动约束仍然成立：Session 保持 pending，
    // call_function 必须被拒绝，直到继续 poll 到 Ready。
    assert!(session.is_pending());
    let err = session
        .call_function("never", &[])
        .expect_err("pending session must reject reentrant calls");
    assert!(matches!(err.inner(), RuntimeError::InvalidOperation { .. }));
}
