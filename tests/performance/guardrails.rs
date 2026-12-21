//! 资源护栏：步数 / 超时 / 内存限制，以及可选的耗时预算。
//!
//! VM 自带三档护栏（`with_step_limit` / `with_timeout` / `with_memory_limit`），
//! 它们是解释器面对死循环或内存爆炸时的最后一道防线。这几条用例确保护栏
//! **真的会触发**，而不是写在那里好看。
//!
//! 耗时预算受机器速度影响，标记为 `#[ignore]`，需要时显式运行：
//!
//! ```text
//! cargo test --test performance -- --ignored
//! ```
use std::time::{Duration, Instant};

use evalit::{Environment, RuntimeError, compile};

use crate::support::run_module;

/// 步数上限必须能打断死循环。
#[test]
fn step_limit_stops_a_runaway_loop() {
    let module = compile("loop { }", &Environment::new()).expect("must compile");

    let result = {
        let mut vm = evalit::VM::new(module, Environment::new()).with_step_limit(10_000);
        vm.run()
    };

    match result {
        Err(err) => {
            let RuntimeError::LimitExceeded { resource, message } = err.inner() else {
                panic!("expected the step limit to trigger, got {err:?}");
            };
            assert_eq!(*resource, "step");
            assert!(
                message.contains("step limit"),
                "unexpected message: {message}"
            );
        }
        other => panic!("expected a resource limit error, got {other:?}"),
    }
}

/// 超时上限必须能打断死循环。
#[test]
fn timeout_stops_a_runaway_loop() {
    let module = compile("loop { }", &Environment::new()).expect("must compile");

    let result = {
        let mut vm =
            evalit::VM::new(module, Environment::new()).with_timeout(Duration::from_millis(50));
        vm.run()
    };

    match result {
        Err(err) => {
            let RuntimeError::LimitExceeded { resource, message } = err.inner() else {
                panic!("expected the timeout to trigger, got {err:?}");
            };
            assert_eq!(*resource, "timeout");
            assert!(message.contains("time"), "unexpected message: {message}");
        }
        other => panic!("expected a resource limit error, got {other:?}"),
    }
}

/// 内存上限必须能打断持续分配的脚本。
///
/// 内存护栏统计从 VM 根可达对象的真实字节（对象头 + 容器容量 + 字符串等），
/// 因此既保留在数组里的内层数组、也会被数组自身的容量增长触发。
#[test]
fn memory_limit_stops_a_runaway_allocation() {
    let script = r#"
    let arr = [];
    for i in 0..100000 {
        arr.push([i]);
    }
    return arr.len();
    "#;
    let module = compile(script, &Environment::new()).expect("must compile");

    let result = {
        let mut vm = evalit::VM::new(module, Environment::new()).with_memory_limit(64 * 1024);
        vm.run()
    };

    match result {
        Err(err) => {
            let RuntimeError::LimitExceeded { resource, message } = err.inner() else {
                panic!("expected the memory limit to trigger, got {err:?}");
            };
            assert_eq!(*resource, "memory");
            assert!(
                message.contains("memory limit"),
                "unexpected message: {message}"
            );
        }
        other => panic!("expected a resource limit error, got {other:?}"),
    }
}

/// 不设置任何护栏时，正常脚本必须照常跑完——护栏不能误伤。
#[test]
fn guardrails_do_not_fire_on_normal_scripts() {
    let module = compile(
        "let s = 0; for i in 0..=100 { s += i; } return s;",
        &Environment::new(),
    )
    .expect("must compile");
    assert_eq!(run_module(module, Environment::new()).unwrap(), 5050i64);
}

/// 耗时预算：一次典型负载必须在预算内跑完。
///
/// 预算默认 60 秒（远高于正常耗时），只有出现灾难性的复杂度退化才会触发；
/// 可用 `EVALIT_PERF_BUDGET_MS` 覆盖。
#[test]
#[ignore = "耗时预算受机器速度影响，默认不运行"]
fn a_representative_workload_stays_within_budget() {
    let budget = Duration::from_millis(
        std::env::var("EVALIT_PERF_BUDGET_MS")
            .ok()
            .and_then(|v| v.parse().ok())
            .unwrap_or(60_000),
    );

    let module = compile(
        r#"
        fn fib(n) {
            if n <= 1 { return n; }
            return fib(n - 1) + fib(n - 2);
        }
        let total = 0;
        for i in 0..=10 {
            total += fib(i);
        }
        return total;
        "#,
        &Environment::new(),
    )
    .expect("must compile");

    let start = Instant::now();
    let value = run_module(module, Environment::new()).unwrap();
    let elapsed = start.elapsed();

    assert_eq!(value, 143i64);
    assert!(
        elapsed <= budget,
        "workload took {elapsed:?}, budget is {budget:?}"
    );
}

/// 耗时预算：长循环必须在预算内跑完。
#[test]
#[ignore = "耗时预算受机器速度影响，默认不运行"]
fn a_long_loop_stays_within_budget() {
    let budget = Duration::from_millis(
        std::env::var("EVALIT_PERF_BUDGET_MS")
            .ok()
            .and_then(|v| v.parse().ok())
            .unwrap_or(60_000),
    );

    let module = compile(
        "let s = 0; for i in 0..=20000 { s += i; } return s;",
        &Environment::new(),
    )
    .expect("must compile");

    let start = Instant::now();
    let value = run_module(module, Environment::new()).unwrap();
    let elapsed = start.elapsed();

    assert_eq!(value, 20000i64 * 20001 / 2);
    assert!(
        elapsed <= budget,
        "long loop took {elapsed:?}, budget is {budget:?}"
    );
}

/// 内存上限必须计入字符串字节（`Value::String` 不在 GC 堆里，不能漏算）。
#[test]
fn memory_limit_counts_string_growth() {
    let script = r#"
    let s = "";
    for i in 0..5000 {
        s = s + "0123456789012345678901234567890123456789";
    }
    return s.len();
    "#;
    let module = compile(script, &Environment::new()).expect("must compile");
    let result = {
        let mut vm = evalit::VM::new(module, Environment::new()).with_memory_limit(64 * 1024);
        vm.run()
    };
    match result {
        Err(err) => {
            let RuntimeError::LimitExceeded { resource, message } = err.inner() else {
                panic!("expected the memory limit to trigger, got {err:?}");
            };
            assert_eq!(*resource, "memory");
            assert!(
                message.contains("memory limit"),
                "unexpected message: {message}"
            );
        }
        other => panic!("expected a resource limit error, got {other:?}"),
    }
}

/// 数组容量增长也计入内存；不是只有「GC 对象数量」才触发。
#[test]
fn memory_limit_counts_array_capacity_growth() {
    let script = r#"
    let arr = [];
    for i in 0..100000 {
        arr.push(i);
    }
    return arr.len();
    "#;
    let module = compile(script, &Environment::new()).expect("must compile");
    let result = {
        let mut vm = evalit::VM::new(module, Environment::new()).with_memory_limit(64 * 1024);
        vm.run()
    };
    match result {
        Err(err) => {
            let RuntimeError::LimitExceeded { resource, message } = err.inner() else {
                panic!("expected the memory limit to trigger, got {err:?}");
            };
            assert_eq!(*resource, "memory");
            assert!(
                message.contains("memory limit"),
                "unexpected message: {message}"
            );
        }
        other => panic!("expected a resource limit error, got {other:?}"),
    }
}

/// 惰性 range 迭代：`for i in 0..100000` 不应预先收集 10 万个整数快照。
///
/// 旧实现 `MakeIter` 会把整个 range collect 成 `Vec<Value>`（约 2.4MB），
/// 1MB 内存上限下会误触发；惰性游标只占常量内存。
#[test]
fn range_iteration_is_lazy_and_stays_under_memory_limit() {
    let script = r#"
    let s = 0;
    for i in 0..100000 {
        s += i;
    }
    return s;
    "#;
    let module = compile(script, &Environment::new()).expect("must compile");
    let result = {
        let mut vm = evalit::VM::new(module, Environment::new()).with_memory_limit(1024 * 1024);
        vm.run()
    };
    match result {
        Ok(Some(value)) => assert_eq!(value.as_int(), Some(4_999_950_000)),
        other => panic!("lazy range should stay under 1MB limit, got {other:?}"),
    }
}

/// 内存上限不能误伤正常的小脚本。
#[test]
fn memory_limit_does_not_fire_on_moderate_scripts() {
    let script = r#"
    let arr = [];
    for i in 0..1000 {
        arr.push(i);
    }
    return arr.len();
    "#;
    let module = compile(script, &Environment::new()).expect("must compile");
    let result = {
        let mut vm = evalit::VM::new(module, Environment::new()).with_memory_limit(1024 * 1024);
        vm.run()
    };
    match result {
        Ok(Some(value)) => assert_eq!(value.as_int(), Some(1000)),
        other => panic!("moderate script should fit in 1MB, got {other:?}"),
    }
}

/// `pcall` / 回调重入不能重置步数预算：内层每次调用都低于上限，但累计必须触发。
#[test]
fn pcall_cannot_bypass_the_global_step_limit() {
    let script = r#"
    fn spin() {
        let x = 0;
        for i in 0..100 {
            x += i;
        }
        return x;
    }
    let sum = 0;
    for i in 0..50 {
        let r = pcall(spin);
        if r[0] {
            sum += r[1];
        }
    }
    return sum;
    "#;
    let module = compile(script, &Environment::new()).expect("must compile");
    let result = {
        let mut vm = evalit::VM::new(module, Environment::new()).with_step_limit(5000);
        vm.run()
    };
    match result {
        Err(err) => {
            let RuntimeError::LimitExceeded { resource, message } = err.inner() else {
                panic!("pcall should not bypass the step limit, got {err:?}");
            };
            assert_eq!(*resource, "step");
            assert!(
                message.contains("step limit"),
                "unexpected message: {message}"
            );
        }
        other => panic!("expected a resource limit error, got {other:?}"),
    }
}

/// 显式 `Limits` + `Script::with_limits`：步数 / 内存 / 超时都能通过统一配置传入。
#[test]
fn explicit_limits_apply_through_script_and_vm() {
    use evalit::{Limits, Script};

    let script = Script::compile("loop { }", Environment::new())
        .expect("must compile")
        .with_limits(Limits::new().with_step_limit(2000));
    match script.run_blocking() {
        Err(evalit::Error::Runtime(err)) => match err.inner() {
            RuntimeError::LimitExceeded { resource, .. } => assert_eq!(*resource, "step"),
            other => panic!("expected step LimitExceeded, got {other:?}"),
        },
        other => panic!("expected step LimitExceeded, got {other:?}"),
    }

    let module = compile(
        "let a = []; for i in 0..100000 { a.push(i); } return a.len();",
        &Environment::new(),
    )
    .expect("must compile");
    let result = {
        let mut vm = evalit::VM::new(module, Environment::new())
            .with_limits(Limits::new().with_memory_limit(64 * 1024));
        vm.run()
    };
    match result {
        Err(err) => match err.inner() {
            RuntimeError::LimitExceeded { resource, .. } => assert_eq!(*resource, "memory"),
            other => panic!("expected memory LimitExceeded, got {other:?}"),
        },
        other => panic!("expected memory LimitExceeded, got {other:?}"),
    }
}
