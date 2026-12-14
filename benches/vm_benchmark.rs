use std::sync::Arc;

use criterion::{Criterion, criterion_group, criterion_main};
use evalit::{Environment, Interpreter, Module, VM, Value, compile};

fn run_script(code: &str) -> Result<(), String> {
    Interpreter::eval(code, Environment::new()).unwrap();

    Ok(())
}

fn run_vm(program: Arc<Module>, env: Environment) -> Value {
    let mut vm = VM::new(program, env);

    #[cfg(not(feature = "async"))]
    return vm.run().unwrap().unwrap();

    #[cfg(feature = "async")]
    {
        use futures::executor::block_on;
        return block_on(vm.run()).unwrap().unwrap();
    }
}

fn bench_simple_math(c: &mut Criterion) {
    c.bench_function("simple math", |b| {
        b.iter(|| {
            run_script("1 + 2 * 3 - 4 / 5;").unwrap();
        })
    });
}

fn bench_function_call(c: &mut Criterion) {
    let script = r#"
    fn inc(x) { x + 1; }
    for i in 0..1000 {
        inc(i);
    }
    "#;

    c.bench_function("function call", |b| {
        b.iter(|| {
            run_script(script).unwrap();
        })
    });
}

fn bench_array_index_access(c: &mut Criterion) {
    let script = r#"
    let arr = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10];
    for i in 0..1000 {
        arr[i % 10] = arr[(i + 1) % 10];
    }
    "#;

    c.bench_function("array index access", |b| {
        b.iter(|| {
            run_script(script).unwrap();
        })
    });
}

fn bench_fibonacci(c: &mut Criterion) {
    let script = r#"
    fn fib(n) {
        if n <= 1 {
            return n;
        }
        return fib(n - 1) + fib(n - 2);
    }
    return fib(10);
    "#;

    let env = Environment::new();
    let module = compile(script, &env).map_err(|e| e.to_string()).unwrap();

    c.bench_function("fibonacci", |b| {
        b.iter(|| {
            let ret = run_vm(module.clone(), env.clone());
            assert_eq!(ret, Value::from(55i64));
        })
    });
}

fn bench_native_fibonacci(c: &mut Criterion) {
    fn fib(n: i64) -> i64 {
        if n <= 1 {
            return n;
        }
        fib(n - 1) + fib(n - 2)
    }

    c.bench_function("native fibonacci", |b| {
        b.iter(|| {
            fib(10);
        })
    });
}

fn bench_string_concatenation(c: &mut Criterion) {
    let script = r#"
    let s = "";
    for i in 0..500 {
        s = s + "x";
    }
    return s;
    "#;

    c.bench_function("string concatenation", |b| {
        b.iter(|| {
            run_script(script).unwrap();
        })
    });
}

fn bench_map_operations(c: &mut Criterion) {
    let script = r#"
    let m = {};
    for i in 0..500 {
        m.insert("key", i);
    }
    return m.len();
    "#;

    c.bench_function("map insert", |b| {
        b.iter(|| {
            run_script(script).unwrap();
        })
    });
}

fn bench_deep_recursion(c: &mut Criterion) {
    let script = r#"
    fn depth_sum(n) {
        if n == 0 { return 0; }
        return n + depth_sum(n - 1);
    }
    return depth_sum(200);
    "#;

    let env = Environment::new();
    let module = compile(script, &env).map_err(|e| e.to_string()).unwrap();

    c.bench_function("deep recursion", |b| {
        b.iter(|| {
            let ret = run_vm(module.clone(), env.clone());
            assert_eq!(ret, Value::from(20100i64));
        })
    });
}

/// 分配密集型负载：反复创建堆对象，用来观察 GC 安全点与回收开销。
fn bench_heap_allocation(c: &mut Criterion) {
    let script = r#"
    let arr = [];
    for i in 0..2000 {
        arr.push([i]);
    }
    return arr.len();
    "#;

    let env = Environment::new();
    let module = compile(script, &env).map_err(|e| e.to_string()).unwrap();

    c.bench_function("heap allocation", |b| {
        b.iter(|| {
            let ret = run_vm(module.clone(), env.clone());
            assert_eq!(ret, Value::from(2000i64));
        })
    });
}

// 注册新的 benchmark 到 criterion_group!
criterion_group!(
    benches,
    bench_simple_math,
    bench_function_call,
    bench_array_index_access,
    bench_fibonacci,
    bench_native_fibonacci,
    bench_string_concatenation,
    bench_map_operations,
    bench_deep_recursion,
    bench_heap_allocation,
);
criterion_main!(benches);
