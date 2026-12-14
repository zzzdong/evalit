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

use evalit::{Environment, RuntimeError, Value, compile};

use crate::support::run_module;

/// 步数上限必须能打断死循环。
#[test]
fn step_limit_stops_a_runaway_loop() {
    let module = compile("loop { }", &Environment::new()).expect("must compile");

    #[cfg(not(feature = "async"))]
    let result = {
        let vm = evalit::VM::new(module, Environment::new()).with_step_limit(10_000);
        let mut vm = vm;
        vm.run()
    };

    #[cfg(feature = "async")]
    let result = {
        let mut vm = evalit::VM::new(module, Environment::new()).with_step_limit(10_000);
        futures::executor::block_on(vm.run())
    };

    match result {
        Err(RuntimeError::RangeError(msg)) => {
            assert!(msg.contains("step limit"), "unexpected message: {msg}");
        }
        other => panic!("expected the step limit to trigger, got {other:?}"),
    }
}

/// 超时上限必须能打断死循环。
#[test]
fn timeout_stops_a_runaway_loop() {
    let module = compile("loop { }", &Environment::new()).expect("must compile");

    #[cfg(not(feature = "async"))]
    let result = {
        let mut vm =
            evalit::VM::new(module, Environment::new()).with_timeout(Duration::from_millis(50));
        vm.run()
    };

    #[cfg(feature = "async")]
    let result = {
        let mut vm =
            evalit::VM::new(module, Environment::new()).with_timeout(Duration::from_millis(50));
        futures::executor::block_on(vm.run())
    };

    match result {
        Err(RuntimeError::RangeError(msg)) => {
            assert!(msg.contains("timeout"), "unexpected message: {msg}");
        }
        other => panic!("expected the timeout to trigger, got {other:?}"),
    }
}

/// 内存上限必须能打断持续分配的脚本。
///
/// 注意：内存护栏统计的是**堆上 Gc 对象的字节数**，数组 / map 自身的容量增长
/// 不计入其中。因此这里让脚本反复创建新的内层数组，真正产生堆分配。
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

    #[cfg(not(feature = "async"))]
    let result = {
        let mut vm = evalit::VM::new(module, Environment::new()).with_memory_limit(64 * 1024);
        vm.run()
    };

    #[cfg(feature = "async")]
    let result = {
        let mut vm = evalit::VM::new(module, Environment::new()).with_memory_limit(64 * 1024);
        futures::executor::block_on(vm.run())
    };

    match result {
        Err(RuntimeError::RangeError(msg)) => {
            assert!(msg.contains("memory limit"), "unexpected message: {msg}");
        }
        other => panic!("expected the memory limit to trigger, got {other:?}"),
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
    assert_eq!(
        run_module(module, Environment::new()).unwrap(),
        Value::from(5050i64)
    );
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

    assert_eq!(value, Value::from(143i64));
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

    assert_eq!(value, Value::from(20000i64 * 20001 / 2));
    assert!(
        elapsed <= budget,
        "long loop took {elapsed:?}, budget is {budget:?}"
    );
}
