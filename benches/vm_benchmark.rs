//! VM 基准：按 **compile / startup / steady / gc / host** 分组，避免把编译成本
//! 混进执行成本。
//!
//! - `compile`：只编译（`compile(script, &env)`），不含执行；
//! - `startup`：预编译 `Module` 后新建 VM 并执行最小脚本；
//! - `steady`：预编译并复用 `Module`/`Environment`，只测 VM 持续执行（算术/函数/数组/回调）；
//! - `gc`：分配密集型负载，对比默认阈值、低阈值强制回收与显式 `gc_collect`；
//! - `host`：宿主 native 函数与宿主对象方法调用的跨边界开销。
//!
//! 运行：`cargo bench --bench vm_benchmark`；只验证编译/不跑完整基准可用
//! `cargo bench --bench vm_benchmark -- --test`。
use std::sync::Arc;

use criterion::{Criterion, criterion_group, criterion_main};
use evalit::{Environment, HostObject, Module, OwnedValue, VM, Value, compile};

fn run_vm(program: Arc<Module>, env: Environment) -> Value {
    let mut vm = VM::new(program, env);
    vm.run().unwrap().unwrap()
}

fn compiled(script: &str, env: &Environment) -> Arc<Module> {
    compile(script, env).map_err(|e| e.to_string()).unwrap()
}

// ---------------------------------------------------------------------------
// compile：只测编译成本
// ---------------------------------------------------------------------------

fn bench_compile(c: &mut Criterion) {
    let env = Environment::new();
    let arith = "let a = 1 + 2 * 3; let b = a - 4; return b;";
    let control = r#"
    fn fib(n) {
        if n <= 1 { return n; }
        return fib(n - 1) + fib(n - 2);
    }
    let sum = 0;
    for i in 0..=10 {
        sum = sum + fib(i);
    }
    return sum;
    "#;
    let mut group = c.benchmark_group("compile");
    group.bench_function("arith", |b| {
        b.iter(|| compiled(arith, &env));
    });
    group.bench_function("control_flow_and_function", |b| {
        b.iter(|| compiled(control, &env));
    });
    group.finish();
}

// ---------------------------------------------------------------------------
// startup：预编译后建 VM + 跑最小脚本
// ---------------------------------------------------------------------------

fn bench_startup(c: &mut Criterion) {
    let env = Environment::new();
    let module = compiled("return 1 + 2;", &env);
    let mut group = c.benchmark_group("startup");
    group.bench_function("vm_new_and_run", |b| {
        b.iter(|| {
            let ret = run_vm(module.clone(), env.clone());
            assert_eq!(ret, Value::from(3i64));
        });
    });
    group.finish();
}

// ---------------------------------------------------------------------------
// steady：预编译，只测 VM 持续执行（不含编译、不含建 VM 之外的准备）
// ---------------------------------------------------------------------------

fn bench_steady(c: &mut Criterion) {
    let env = Environment::new();
    let loop_script = r#"
    let s = 0;
    for i in 0..2000 {
        s = s + i;
    }
    return s;
    "#;
    let loop_module = compiled(loop_script, &env);
    let call_script = r#"
    fn inc(x) { return x + 1; }
    let s = 0;
    for i in 0..500 {
        s = inc(s);
    }
    return s;
    "#;
    let call_module = compiled(call_script, &env);
    let array_script = r#"
    let arr = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10];
    for i in 0..1000 {
        arr[i % 10] = arr[(i + 1) % 10];
    }
    return arr[0];
    "#;
    let array_module = compiled(array_script, &env);
    let callback_script = r#"
    let total = 0;
    for i in 0..100 {
        total += [1, 2, 3].map(|x| { return x + 1; })[2];
    }
    return total;
    "#;
    let callback_module = compiled(callback_script, &env);

    let mut group = c.benchmark_group("steady");
    group.bench_function("loop_arithmetic", |b| {
        b.iter(|| {
            let ret = run_vm(loop_module.clone(), env.clone());
            assert_eq!(ret, Value::from(1999000i64));
        });
    });
    group.bench_function("function_calls", |b| {
        b.iter(|| {
            let ret = run_vm(call_module.clone(), env.clone());
            assert_eq!(ret, Value::from(500i64));
        });
    });
    group.bench_function("array_index", |b| {
        b.iter(|| {
            let ret = run_vm(array_module.clone(), env.clone());
            // 1000 次相邻覆盖后数组元素都变成初始 arr[1]。
            assert_eq!(ret, Value::from(2i64));
        });
    });
    group.bench_function("map_callback", |b| {
        b.iter(|| {
            let ret = run_vm(callback_module.clone(), env.clone());
            assert_eq!(ret, Value::from(400i64));
        });
    });
    group.finish();
}

// ---------------------------------------------------------------------------
// gc：分配密集型负载（默认阈值 / 强制低阈值 / 显式回收）
// ---------------------------------------------------------------------------

fn bench_gc(c: &mut Criterion) {
    let env = Environment::new();
    let script = r#"
    let arr = [];
    for i in 0..2000 {
        arr.push([i]);
    }
    return arr.len();
    "#;
    let module = compiled(script, &env);

    let mut group = c.benchmark_group("gc");
    group.bench_function("allocate_default_threshold", |b| {
        b.iter(|| {
            let ret = run_vm(module.clone(), env.clone());
            assert_eq!(ret, Value::from(2000i64));
        });
    });
    group.bench_function("allocate_low_threshold", |b| {
        b.iter(|| {
            let mut vm = VM::new(module.clone(), env.clone()).with_gc_threshold(8 * 1024);
            let ret = vm.run().unwrap().unwrap();
            assert_eq!(ret, Value::from(2000i64));
        });
    });
    group.bench_function("allocate_then_explicit_collect", |b| {
        b.iter(|| {
            let mut vm = VM::new(module.clone(), env.clone());
            let ret = vm.run().unwrap().unwrap();
            vm.gc_collect();
            let stats = vm.gc_stats();
            assert!(stats.collections >= 1);
            assert_eq!(ret, Value::from(2000i64));
        });
    });
    group.finish();
}

// ---------------------------------------------------------------------------
// host：宿主函数与宿主对象方法调用边界
// ---------------------------------------------------------------------------

struct Counter {
    value: i64,
}

fn counter_object() -> HostObject {
    // 宿主对象数据在 Environment::clone / 多 VM 间共享；基准方法保持只读，
    // 否则跨样本累加会让精确断言失败（bump 会从 1000 涨到 2000...）。
    HostObject::new("Counter", Counter { value: 7 })
        .method("read", |counter: &mut Counter, _args: &[OwnedValue]| {
            Ok(counter.value.into())
        })
}

fn bench_host(c: &mut Criterion) {
    let mut env = Environment::new().with_function("inc", |x: i64| x + 1);
    env.insert_host_object("counter", counter_object());

    let native_script = r#"
    let s = 0;
    for i in 0..1000 {
        s = inc(s);
    }
    return s;
    "#;
    let native_module = compiled(native_script, &env);

    let object_script = r#"
    let s = 0;
    for i in 0..1000 {
        s = s + counter.read();
    }
    return s;
    "#;
    let object_module = compiled(object_script, &env);

    let mut group = c.benchmark_group("host");
    group.bench_function("native_function_call", |b| {
        b.iter(|| {
            let ret = run_vm(native_module.clone(), env.clone());
            assert_eq!(ret, Value::from(1000i64));
        });
    });
    group.bench_function("host_object_method_call", |b| {
        b.iter(|| {
            // 每次迭代用新 VM；宿主对象数据跨 VM 共享，方法只读所以结果稳定。
            let ret = run_vm(object_module.clone(), env.clone());
            assert_eq!(ret, Value::from(7000i64));
        });
    });
    group.finish();
}

criterion_group!(
    benches,
    bench_compile,
    bench_startup,
    bench_steady,
    bench_gc,
    bench_host,
);
criterion_main!(benches);
