//! P0-A：host 边界值所有权。
//!
//! 覆盖：
//! - `Interpreter` / `Script` 返回 `OwnedValue`，VM 销毁后仍可安全读取；
//! - 宿主注入的 owned 值每个 VM 物化独立一份；
//! - 数组 / map / 结构体 / 枚举 / 表可以往返跨 VM 边界；
//! - 循环引用与深嵌套在快照时返回错误而不是无限递归；
//! - `error(value)` 的 `Thrown` 携带 owned 值，宿主可安全显示与匹配；
//! - owned 值可序列化为 JSON。
use evalit::{Environment, Error, Interpreter, OwnedValue, RuntimeError, Script, compile};

/// 宿主注入的 owned 容器在每个 VM 里独立物化：脚本修改不写回宿主、不串 VM。
#[test]
fn owned_container_values_are_materialized_per_vm() {
    let env = Environment::new().with_variable("items", vec![1i64, 2, 3]);

    let first = Interpreter::eval("items.push(4); return items.len();", env.clone())
        .expect("first run")
        .expect("value");
    assert_eq!(first, 4i64);

    // 第二次执行拿到全新物化的数组，长度仍是 3，不会被上一次的 push 污染。
    let second = Interpreter::eval("items.push(9); return items.len();", env.clone())
        .expect("second run")
        .expect("value");
    assert_eq!(second, 4i64);

    let fresh = Interpreter::eval("return items.len();", env).expect("third run");
    assert_eq!(fresh.expect("value"), 3i64);
}

/// 嵌套宿主数据（map / array）可以注入并读回，且每个 VM 独立。
#[test]
fn owned_nested_host_data_survives_the_round_trip() {
    let mut map = std::collections::BTreeMap::new();
    map.insert("name".to_string(), OwnedValue::from("Ada"));
    map.insert(
        "scores".to_string(),
        OwnedValue::Array(vec![OwnedValue::from(10i64), OwnedValue::from(20i64)]),
    );
    let env = Environment::new().with_variable("cfg", map);

    let total = Interpreter::eval(
        r#"
        cfg["scores"][1] = 99;
        if cfg["name"] != "Ada" { return 0; }
        return cfg["scores"][0] + cfg["scores"][1];
        "#,
        env.clone(),
    )
    .expect("run")
    .expect("value");
    assert_eq!(total, 109i64);

    // 宿主注入的副本没被脚本改掉。
    let free = Interpreter::eval("return cfg[\"scores\"][1];", env).expect("run");
    assert_eq!(free.expect("value"), 20i64);
}

/// `Interpreter::eval` 的结果是自包含的 `OwnedValue`：VM 已销毁仍可读取，
/// 并且可以再注入到另一个 VM 中还原语义（结构体 / 枚举 / 数组）。
#[test]
fn owned_results_outlive_the_vm_and_round_trip_across_vms() {
    let owned = Interpreter::eval(
        r#"
        struct Point { x: int, y: int }
        enum Shape { Empty, Circle(int) }
        return [Point { x: 1, y: 2 }, Shape::Circle(7), [3, 4]];
        "#,
        Environment::new(),
    )
    .expect("first run")
    .expect("value");
    let items = owned.as_array().expect("array result");
    assert_eq!(items.len(), 3);

    let env = Environment::new().with_variable("v", items);
    let total = Interpreter::eval(
        r#"
        struct Point { x: int, y: int }
        enum Shape { Empty, Circle(int) }
        let p = v[0];
        let s = v[1];
        let arr = v[2];
        let n = match s { Shape::Empty => 0, Shape::Circle(r) => r };
        return p.x + p.y + n + arr[0] + arr[1];
        "#,
        env,
    )
    .expect("second run")
    .expect("value");
    assert_eq!(total, 1 + 2 + 7 + 3 + 4);
}

/// `Script::run_blocking` 同样返回 owned 数据；结果不依赖已析构的 VM。
#[test]
fn script_run_blocking_returns_owned_values() {
    let script =
        Script::compile("return [1, { a = 2 }, \"three\"];", Environment::new()).expect("compile");
    let value = script.run_blocking().expect("run").expect("value");
    let items = value.as_array().expect("array");
    assert_eq!(items[0], 1i64);
    assert_eq!(items[2], "three");
}

/// 循环引用无法快照成 owned 值：返回可捕获的运行期错误，而不是无限递归 / UAF。
#[test]
fn circular_results_are_rejected_at_the_host_boundary() {
    let err = Interpreter::eval(
        "let o = { a = 1 }; o[\"self\"] = o; return o;",
        Environment::new(),
    )
    .expect_err("circular result must be rejected");
    match err {
        Error::Runtime(err) => match err.inner() {
            RuntimeError::InvalidOperation { message, .. } => {
                assert!(
                    message.contains("circular"),
                    "unexpected message: {message}"
                );
            }
            other => panic!("unexpected error: {other:?}"),
        },
        other => panic!("unexpected error: {other:?}"),
    }

    // 通过 Script 入口也一样：错误保留原分类。
    let script = Script::compile(
        "let a = [1]; let b = [a]; a.push(b); return a;",
        Environment::new(),
    )
    .expect("compiles");
    let err = script.run_blocking().unwrap_err();
    assert!(
        matches!(&err, Error::Runtime(err) if matches!(err.inner(), RuntimeError::InvalidOperation { .. })),
        "unexpected error: {err:?}"
    );
}

/// 超过 owned 深度上限的嵌套结果返回错误。
#[test]
fn overly_deep_results_are_rejected_at_the_host_boundary() {
    let script = "let a = [1]; let i = 0; while i < 300 { a = [a]; i += 1; } return a;";
    let err = Interpreter::eval(script, Environment::new()).expect_err("too deep");
    match err {
        Error::Runtime(err) => match err.inner() {
            RuntimeError::RangeError(message) => {
                assert!(message.contains("nesting"), "unexpected message: {message}");
            }
            other => panic!("unexpected error: {other:?}"),
        },
        other => panic!("unexpected error: {other:?}"),
    }
}

/// `error(value)` 抛出的是 owned 值：错误可以安全离开 VM、可读地显示、
/// 也能被 `pcall` 物化回脚本值。
#[test]
fn thrown_error_values_are_owned_and_safe_to_display() {
    let err = Interpreter::eval("error({ code = 7, msg = \"boom\" });", Environment::new())
        .expect_err("script should throw");
    let Error::Runtime(runtime) = &err else {
        panic!("expected runtime error, got {err:?}");
    };
    let RuntimeError::Thrown(owned) = runtime.inner() else {
        panic!("expected Thrown, got {err:?}");
    };
    // Thrown 不含 Gc：错误对象在 VM 销毁后仍然有效。
    let map = owned.as_map().expect("thrown object is owned map/table");
    let code = map
        .iter()
        .find(|(key, _)| key == "code")
        .map(|(_, value)| value.clone())
        .expect("code field");
    assert_eq!(code, 7i64);
    assert!(err.to_string().contains("boom"), "display: {err}");

    // pcall 把 owned 错误物化回脚本值，仍能按字段访问。
    let report = Interpreter::eval(
        "let caught = pcall(|| { error({ code = 7 }); }); return !caught[0] && caught[1].code == 7;",
        Environment::new(),
    )
    .expect("run")
    .expect("value");
    assert_eq!(report, true);
}

/// 宿主可以在没有 VM 的情况下把脚本结果（owned）序列化为 JSON。
#[cfg(feature = "serde")]
#[test]
fn owned_values_serialize_to_json() {
    let value = Interpreter::eval(
        "return { name = \"Ada\", scores = [10, 20] };",
        Environment::new(),
    )
    .expect("run")
    .expect("value");
    let json = value.to_json().expect("owned -> json");
    assert_eq!(json["name"], serde_json::Value::from("Ada"));
    assert_eq!(json["scores"][1], serde_json::Value::from(20));
}

/// 编译产物本身仍可复用；`Environment` 的 owned 注入不依赖 `Value` 的 GC 句柄。
#[test]
fn compiled_module_can_be_run_with_owned_environment_twice() {
    let env = Environment::new().with_variable("factor", 3i64);
    let module = compile("return factor * factor;", &env).expect("compile");
    let first = Script::from_module(module.clone(), env.clone())
        .expect("valid module")
        .run_blocking()
        .expect("run");
    let second = Script::from_module(module, env)
        .expect("valid module")
        .run_blocking()
        .expect("run");
    assert_eq!(first, Some(OwnedValue::Int(9)));
    assert_eq!(second, Some(OwnedValue::Int(9)));
}

/// Tuple 在迭代、序列化、JSON 与宿主读回边界上按序列语义一致处理。
#[test]
fn tuple_is_consistent_across_host_boundaries() {
    let tuple = OwnedValue::Tuple(vec![OwnedValue::Int(1), OwnedValue::Int(2)]);
    let env = Environment::new().with_variable("t", tuple.clone());
    let sum = Interpreter::eval("let s = 0; for x in t { s += x; } return s + len(t);", env)
        .expect("run")
        .expect("value");
    assert_eq!(sum, 5i64);

    let env = Environment::new().with_variable("t", tuple.clone());
    let values = Script::compile("return t;", env)
        .expect("compile")
        .run_blocking_as::<Vec<i64>>()
        .expect("run")
        .expect("value");
    assert_eq!(values, vec![1, 2]);

    let env = Environment::new().with_variable("t", tuple);
    let json = Interpreter::eval("return json_stringify(t);", env)
        .expect("run")
        .expect("value");
    assert_eq!(json, OwnedValue::from("[1,2]"));
}
