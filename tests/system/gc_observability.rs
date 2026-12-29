//! GC 可观测性与精确活跃（P1-F）：公开统计、显式回收、阈值配置、命名根守卫、
//! 死亡局部槽不再长期保活大对象。
use evalit::{Environment, GcStats, HostObject, Limits, OwnedValue, VM, compile};

/// 公开统计：分配/回收计数、对象数与近似 live bytes 都可观测；显式 collect 生效。
#[test]
fn gc_stats_are_public_and_explicit_collect_works() {
    let module = compile(
        "let a = []; for i in 0..100 { a.push(i); } return a.len();",
        &Environment::new(),
    )
    .expect("compiles");
    let mut vm = VM::try_new(module, Environment::new()).expect("valid module");
    let before = vm.gc_stats();
    assert_eq!(before.collections, 0);
    assert!(
        before.allocations > 0,
        "VM setup allocates objects: {before:?}"
    );
    assert!(
        before.live_objects > 0,
        "global/env objects are live: {before:?}"
    );
    assert!(before.live_bytes > 0);
    assert_eq!(before.roots, 0);
    assert!(before.min_collect_threshold >= 4096);
    assert!(before.next_collect_threshold >= before.min_collect_threshold);

    let value = vm.run_blocking().expect("run").expect("value");
    assert_eq!(value, 100i64);

    let after_run = vm.gc_stats();
    assert!(after_run.allocations > before.allocations);
    vm.gc_collect();
    let after_collect = vm.gc_stats();
    assert_eq!(
        after_collect.collections,
        after_run.collections + 1,
        "explicit gc_collect increments collections"
    );
    // 显式回收后，脚本已结束，局部变量都不再活跃：只剩 VM 自身固定根。
    assert!(
        after_collect.live_bytes < after_run.live_bytes.max(4096),
        "collect should reclaim script garbage: before={after_run:?} after={after_collect:?}"
    );
    // 结构体可比较/复制，便于宿主缓存与断言。
    let copy: GcStats = after_collect;
    assert_eq!(copy, after_collect);
}

/// 阈值可显式配置（`Limits` / `VM` / `Script`），低阈值会让分配循环触发回收。
#[test]
fn gc_threshold_is_configurable_and_triggers_collection() {
    let script = "let a = []; for i in 0..500 { a.push([i, i + 1]); } return a.len();";
    let module = compile(script, &Environment::new()).expect("compiles");
    let mut vm = VM::new(module, Environment::new()).with_gc_threshold(8 * 1024);
    let configured = vm.gc_stats();
    assert_eq!(configured.next_collect_threshold, 8 * 1024);
    assert_eq!(configured.min_collect_threshold, 8 * 1024);

    assert_eq!(
        vm.run_blocking().expect("run").expect("value"),
        OwnedValue::Int(500)
    );
    let stats = vm.gc_stats();
    assert!(
        stats.collections > 0,
        "low GC threshold should trigger collections during allocation loop: {stats:?}"
    );
    assert!(stats.next_collect_threshold >= 8 * 1024);

    // Limits::with_gc_threshold 通过 VM::with_limits 生效。
    let module = compile(script, &Environment::new()).expect("compiles");
    let mut vm =
        VM::new(module, Environment::new()).with_limits(Limits::new().with_gc_threshold(8 * 1024));
    assert_eq!(vm.gc_stats().next_collect_threshold, 8 * 1024);
    assert_eq!(vm.run_blocking().expect("run").expect("value"), 500i64);
    assert!(vm.gc_stats().collections > 0);
}

/// 死亡局部槽不再作为 GC 根：函数结束后大数组/长字符串应被回收。
#[test]
fn dead_stack_slots_do_not_retain_large_objects() {
    let script = r#"
    let big = [];
    for i in 0..3000 {
        big.push(i);
    }
    let text = "x";
    for i in 0..200 {
        text += "y";
    }
    return 1;
    "#;
    let module = compile(script, &Environment::new()).expect("compiles");
    let mut vm = VM::new(module, Environment::new());
    assert_eq!(vm.run_blocking().expect("run").expect("value"), 1i64);
    vm.gc_collect();
    let stats = vm.gc_stats();
    // 旧实现扫描 data_stack[0..rsp] 会把 big/text 的局部槽当根，保留 > 30KB 的负载；
    // 按活跃槽扫描后，脚本结束（Ret 处无活跃局部）这些对象都应被回收。
    assert!(
        stats.live_bytes < 4096,
        "dead locals must not keep objects alive: {stats:?}"
    );
    assert!(
        stats.live_objects <= 2,
        "only VM fixed roots may remain: {stats:?}"
    );
}

/// 命名根守卫：`root_named` 可在统计/诊断中识别，保活对象直到 drop。
#[test]
fn named_root_guards_are_observable_and_keep_values_alive() {
    let module = compile("let a = [1, 2, 3]; return a;", &Environment::new()).expect("compiles");
    let mut vm = VM::try_new(module, Environment::new()).expect("valid module");
    let value = vm.run().expect("run").expect("value");
    let root = vm.root_named("kept-array", &value).expect("array root");
    assert_eq!(root.name(), Some("kept-array"));
    assert_eq!(vm.root_names(), vec![Some("kept-array".to_string())]);
    assert_eq!(vm.gc_stats().roots, 1);
    let plain = vm.root(&value).expect("unnamed root");
    assert_eq!(plain.name(), None);
    assert_eq!(vm.gc_stats().roots, 2);
    assert_eq!(vm.root_names(), vec![Some("kept-array".to_string()), None]);

    vm.gc_collect();
    let rooted = vm.gc_stats();
    assert!(
        rooted.live_objects >= 1,
        "rooted array must survive collection: {rooted:?}"
    );
    assert!(rooted.live_bytes >= 3 * std::mem::size_of::<evalit::Value>());

    // 根守卫期间对象存活；drop 守卫后 GC 才能回收（之后不再访问旧句柄）。
    drop(plain);
    drop(root);
    assert_eq!(vm.gc_stats().roots, 0);
    vm.gc_collect();
    let released = vm.gc_stats();
    assert!(
        released.live_objects < rooted.live_objects,
        "object should be collected after root drop: rooted={rooted:?} released={released:?}"
    );
}

/// 根守卫跨线程 drop 仍能正确解除；Resolver/awaitable 由 host 持有，不挂 VM 指针。
#[test]
fn root_guard_can_be_dropped_on_another_thread() {
    let module = compile("return [1, 2, 3];", &Environment::new()).expect("compiles");
    let mut vm = VM::try_new(module, Environment::new()).expect("valid module");
    let value = vm.run().expect("run").expect("value");
    let root = vm.root_named("cross-thread", &value).expect("root");
    assert_eq!(vm.gc_stats().roots, 1);
    std::thread::spawn(move || drop(root))
        .join()
        .expect("thread join");
    assert_eq!(vm.gc_stats().roots, 0);
    vm.gc_collect();
    assert!(vm.gc_stats().live_objects <= 2);
}

/// VM 先于根守卫销毁时，Root drop 只操作根栈 Arc，不解引用已释放的堆/槽位；
/// Root 不再提供 `value()` 访问器，因此无法在 VM 销毁后重新拿到悬垂 `Gc`。
#[test]
fn root_guard_drop_after_vm_teardown_is_safe() {
    let module = compile("return [1, 2];", &Environment::new()).expect("compiles");
    let mut vm = VM::try_new(module, Environment::new()).expect("valid module");
    let value = vm.run().expect("run").expect("value");
    let root = vm.root_named("outlives-vm", &value).expect("root");
    drop(vm);
    drop(root);
}

/// 对象正被可变借用时，`gc_collect` 必须安全延后（不能 RefCell panic 留下 Marked
/// 状态），借用释放后的下一次回收正常完成。
#[test]
fn gc_collect_while_object_is_mutably_borrowed_is_deferred() {
    let module = compile("return [1, 2, 3];", &Environment::new()).expect("compiles");
    let mut vm = VM::try_new(module, Environment::new()).expect("valid module");
    let value = vm.run().expect("run").expect("value");
    let root = vm.root(&value).expect("root");
    let gc = value.as_object().expect("array object");
    let before = vm.gc_stats().collections;
    let borrowed = gc.borrow_mut();
    vm.gc_collect();
    assert_eq!(
        vm.gc_stats().collections,
        before,
        "collection must be deferred while a live slot is mutably borrowed"
    );
    drop(borrowed);
    vm.gc_collect();
    assert!(vm.gc_stats().collections > before);
    drop(root);
}

/// `with_limits` 是全量替换：重新应用默认 Limits 会清掉之前的低内存/低阈值配置。
#[test]
fn with_limits_replaces_previous_limit_configuration() {
    let module = compile("return 1;", &Environment::new()).expect("compiles");
    let vm = VM::new(module, Environment::new()).with_memory_limit(64 * 1024);
    assert_eq!(vm.gc_stats().min_collect_threshold, 64 * 1024);

    let vm = vm.with_limits(Limits::new());
    let stats = vm.gc_stats();
    assert_eq!(stats.min_collect_threshold, 1024 * 1024);
    assert_eq!(stats.next_collect_threshold, 1024 * 1024);

    // 重新设置低内存限制后再次应用 Limits 也能清掉阈值。
    let vm = vm.with_gc_threshold(8 * 1024);
    assert_eq!(vm.gc_stats().min_collect_threshold, 8 * 1024);
    let vm = vm.with_limits(Limits::new().with_memory_limit(32 * 1024));
    assert_eq!(vm.gc_stats().min_collect_threshold, 32 * 1024);
}

/// 分配驱动 + 分配点安全点：没有分支/循环的直线基本块，只要分配越过阈值也会
/// 在 `MakeArray` 结果入根后回收，不依赖 1024 步检查点或循环回边。
#[test]
fn straight_line_allocations_trigger_gc_at_allocation_safepoint() {
    let mut source = String::new();
    for _ in 0..120 {
        source.push_str("[1]; ");
    }
    source.push_str("return 1;");
    let module = compile(&source, &Environment::new()).expect("compiles");
    let mut vm = VM::new(module, Environment::new()).with_gc_threshold(4 * 1024);

    assert_eq!(vm.run_blocking().expect("run").expect("value"), 1i64);
    let stats = vm.gc_stats();
    assert!(
        stats.collections > 0,
        "straight-line allocations must trigger GC at an allocation safepoint: {stats:?}"
    );
}

/// 循环迭代边界安全点：host getter 在 `PropGet` 里物化数组（不在分配指令的
/// 显式 hook 上），请求由循环回边消费；用 `IndexGet` 避免 `CallMethod` 的调用
/// 边界安全点提前回收。迭代数刻意小于 1024 步检查点。
#[test]
fn loop_back_edge_collects_gc_requested_by_host_getter() {
    let holder = HostObject::new("Holder", ()).field("items", |_: &()| {
        OwnedValue::Array(vec![OwnedValue::Int(1)])
    });
    let mut env = Environment::new();
    env.insert_host_object("holder", holder);
    let module = compile(
        "let total = 0; for i in 0..64 { total += holder.items[0]; } return total;",
        &env,
    )
    .expect("compiles");
    let mut vm = VM::new(module, env).with_gc_threshold(4 * 1024);

    assert_eq!(vm.run_blocking().expect("run").expect("value"), 64i64);
    let stats = vm.gc_stats();
    assert!(
        stats.collections > 0,
        "loop back-edge must collect GC requested by host getter materialization: {stats:?}"
    );
}
