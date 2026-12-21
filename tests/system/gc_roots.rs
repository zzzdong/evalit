//! P0-C：GC root 完整性回归。
//!
//! 这些用例用 `VM::with_gc_stress(true)`（等价 `EVALIT_GC_STRESS=1`，每条指令
//! 边界都尝试 GC）把「快照值只被 Rust 局部 Vec 持有、没有登记为 GC root」的
//! 缺陷稳定暴露出来：回调清空接收者后，下一次 GC 会回收快照里的对象，后续
//! 迭代读取悬垂 `Gc`。
//!
//! 注意：闭包捕获是**按值**捕获（见 `tests/feature/functions.rs`），因此脚本里
//! 不能指望在回调内 `total += x` 改到外层 `total`；跨回调累积要么用闭包捕获的
//! 可变容器（数组/对象引用），要么用 `map`/`filter` 的返回值。
use evalit::{Environment, OwnedValue, VM, compile};

fn run_stressed(script: &str) -> OwnedValue {
    let env = Environment::new();
    let module = compile(script, &env).expect("compile");
    let mut vm = VM::new(module, env).with_gc_stress(true);
    vm.run_blocking().expect("run").expect("value")
}

/// `for x in a { a.clear(); ... }`：迭代器快照必须自己保活元素。
#[test]
fn enumerator_snapshot_survives_receiver_clear_under_gc_stress() {
    let value = run_stressed(
        r#"
        let a = [{ v = 1 }, { v = 2 }, { v = 3 }];
        let total = 0;
        for x in a {
            a.clear();
            total += x.v;
        }
        return total;
        "#,
    );
    assert_eq!(value, 6i64);
}

/// `map`：回调清空接收者后，后续快照元素与返回的对象结果都必须存活。
#[test]
fn map_snapshot_and_results_survive_receiver_clear_under_gc_stress() {
    let value = run_stressed(
        r#"
        let a = [{ v = 1 }, { v = 2 }, { v = 3 }];
        let mapped = a.map(|x| {
            a.clear();
            return { v = x.v * 10 };
        });
        return mapped[0].v + mapped[1].v + mapped[2].v;
        "#,
    );
    assert_eq!(value, 60i64);
}

/// `filter`：保留元素来自回调前的快照，不能因接收者被清空而失效。
#[test]
fn filter_keeps_live_snapshot_elements_under_gc_stress() {
    let value = run_stressed(
        r#"
        let a = [{ v = 1 }, { v = 2 }, { v = 3 }, { v = 4 }];
        let kept = a.filter(|x| {
            a.clear();
            return x.v % 2 == 0;
        });
        return kept.len() * 10 + kept[0].v + kept[1].v;
        "#,
    );
    assert_eq!(value, 26i64);
}

#[test]
fn find_and_find_index_keep_snapshot_alive_under_gc_stress() {
    let found = run_stressed(
        r#"
        let a = [{ v = 1 }, { v = 2 }, { v = 3 }];
        let found = a.find(|x| {
            a.clear();
            return x.v == 2;
        });
        return found.v;
        "#,
    );
    assert_eq!(found, 2i64);

    let index = run_stressed(
        r#"
        let b = [10, 20, 30];
        let idx = b.find_index(|x| {
            b.clear();
            return x == 20;
        });
        return idx;
        "#,
    );
    assert_eq!(index, 1i64);
}

/// `for_each`：用闭包捕获的数组累积；同时覆盖多捕获顺序（`a` 与 `log` 都按值捕获，
/// 但数组内容可变）。回调内清空接收者后，快照元素仍存活。
#[test]
fn for_each_keeps_snapshot_alive_under_gc_stress() {
    let value = run_stressed(
        r#"
        let log = [];
        let a = [{ v = 1 }, { v = 2 }];
        a.for_each(|x| {
            a.clear();
            log.push(x.v);
        });
        return log[0] * 10 + log[1];
        "#,
    );
    assert_eq!(value, 12i64);
}

#[test]
fn every_and_some_keep_snapshot_alive_under_gc_stress() {
    let every = run_stressed(
        r#"
        let a = [{ v = 1 }, { v = 2 }];
        let r = a.every(|x| {
            a.clear();
            return x.v > 0;
        });
        return r;
        "#,
    );
    assert_eq!(every, true);

    let some = run_stressed(
        r#"
        let a = [{ v = 1 }, { v = 2 }];
        let r = a.some(|x| {
            a.clear();
            return x.v == 2;
        });
        return r;
        "#,
    );
    assert_eq!(some, true);
}

/// `reduce`：累加器是回调返回的对象，必须跨回调持续保活。
#[test]
fn reduce_accumulator_and_snapshot_stay_alive_under_gc_stress() {
    let value = run_stressed(
        r#"
        let a = [{ v = 1 }, { v = 2 }, { v = 3 }];
        let r = a.reduce(|acc, x| {
            a.clear();
            return { v = acc.v + x.v };
        }, { v = 0 });
        return r.v;
        "#,
    );
    assert_eq!(value, 6i64);
}

/// 宿主注入的 owned 容器在 GC stress 下物化 / 读取也必须安全。
#[test]
fn owned_environment_materialization_survives_gc_stress() {
    let env = Environment::new().with_variable(
        "items",
        vec![
            OwnedValue::from(1i64),
            OwnedValue::from(2i64),
            OwnedValue::from(3i64),
        ],
    );
    let module = compile("let total = 0; for x in items { total += x; } return total;", &env)
        .expect("compile");
    let mut vm = VM::new(module, env).with_gc_stress(true);
    assert_eq!(vm.run_blocking().expect("run").expect("value"), 6i64);
}
