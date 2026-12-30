//! serde 桥接的集成测试（需要 `serde` feature）。
//!
//! 覆盖：
//! - Rust struct → 脚本对象（字段按 serde 规则命名）；
//! - 脚本改字段 → 读回 Rust struct 时看到改动；
//! - 嵌套结构（struct 里的 Vec / struct）；
//! - 字段重命名（`rename` / `rename_all`）。
#![cfg(feature = "serde")]

use std::collections::{BTreeMap, HashMap};

use evalit::{Environment, Interpreter, OwnedValue, Script, VM, from_value, to_value};
use serde::{Deserialize, Serialize};

/// 一个普通的数据 struct。
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
struct User {
    id: u64,
    name: String,
    active: bool,
    tags: Vec<String>,
}

/// 字段名按 serde 规则重命名。
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
struct Config {
    max_size: u32,
    dry_run: bool,
}

/// 求值并返回顶层 owned 值。
fn eval(script: &str, env: Environment) -> OwnedValue {
    Interpreter::eval(script, env)
        .expect("script should evaluate")
        .expect("script should return a value")
}

/// 建一个只有主程序的 VM（serde 转换需要堆）。
fn vm() -> VM {
    let module = evalit::compile("return 1;", &Environment::new()).expect("should compile");
    VM::new(module, Environment::new())
}

#[test]
fn a_rust_struct_becomes_a_script_object() {
    let user = User {
        id: 7,
        name: "Alice".into(),
        active: true,
        tags: vec!["admin".into(), "dev".into()],
    };

    // 字段按 serde 的名字暴露给脚本；注入走 owned/延迟物化，不跨 VM 传 Gc。
    let env = Environment::new().with_serde("user", user.clone());
    let id = eval("return user.id;", env);
    assert_eq!(id.as_int(), Some(7));

    let env = Environment::new().with_serde("user", user);
    let name = eval("return user.name;", env);
    assert_eq!(name.as_string().map(|s| s.as_ref()), Some("Alice"));
}

#[test]
fn a_script_can_mutate_a_struct_and_the_host_reads_it_back() {
    let user = User {
        id: 1,
        name: "Alice".into(),
        active: true,
        tags: vec![],
    };

    // 读取宿主对象：每个 VM 物化独立一份，脚本修改后由 run_blocking_serde 读回。
    let env = Environment::new().with_serde("user", user.clone());
    let back: User = Script::compile("user.name = \"Bob\"; user.id = 2; return user;", env)
        .expect("compile")
        .run_blocking_serde()
        .expect("run")
        .expect("script returns a value");
    assert_eq!(back.name, "Bob");
    assert_eq!(back.id, 2);
}

#[test]
fn nested_structures_survive_the_round_trip() {
    #[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
    struct Inner {
        tag: String,
        count: i32,
    }
    #[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
    struct Outer {
        inner: Inner,
        items: Vec<Inner>,
    }

    let outer = Outer {
        inner: Inner {
            tag: "a".into(),
            count: 1,
        },
        items: vec![
            Inner {
                tag: "b".into(),
                count: 2,
            },
            Inner {
                tag: "c".into(),
                count: 3,
            },
        ],
    };

    let mut vm = vm();
    let value = to_value(&outer, &mut vm).expect("conversion should succeed");
    let back: Outer = from_value(&value).expect("deserialization should succeed");
    assert_eq!(back, outer);
}

#[test]
fn serde_rename_rules_are_respected() {
    let config = Config {
        max_size: 1024,
        dry_run: true,
    };

    let env = Environment::new().with_serde("config", config.clone());
    let size = eval("return config.maxSize;", env);
    assert_eq!(size.as_int(), Some(1024));

    let env = Environment::new().with_serde("config", config.clone());
    let dry = eval("return config.dryRun;", env);
    assert_eq!(dry.as_bool(), Some(true));

    let env = Environment::new().with_serde("config", config.clone());
    let back: Config = Script::compile("return config;", env)
        .expect("compile")
        .run_blocking_serde()
        .expect("run")
        .expect("script returns a value");
    assert_eq!(back, config);
}

#[test]
fn a_value_can_be_serialized_to_json() {
    let mut vm = vm();
    let value = to_value(
        &User {
            id: 3,
            name: "Zoe".into(),
            active: false,
            tags: vec![],
        },
        &mut vm,
    )
    .expect("conversion should succeed");

    let json = serde_json::to_string(&value).expect("serialization should succeed");
    assert!(json.contains("\"name\":\"Zoe\""), "unexpected json: {json}");
}

// ---------------------------------------------------------------------------
// 直通桥接：不经 JSON 中转才能保持的语义
// ---------------------------------------------------------------------------

#[test]
fn non_finite_floats_survive_the_bridge() {
    let mut vm = vm();
    let value = to_value(&f64::INFINITY, &mut vm).expect("conversion should succeed");
    assert_eq!(from_value::<f64>(&value).expect("read back"), f64::INFINITY);
}

#[test]
fn a_struct_object_can_be_read_back_as_a_map() {
    let user = User {
        id: 42,
        name: "Ada".into(),
        active: true,
        tags: vec!["dev".into()],
    };
    let mut vm = vm();
    let value = to_value(&user, &mut vm).expect("conversion should succeed");

    let map: HashMap<String, serde_json::Value> =
        from_value(&value).expect("deserialize object as map");
    assert_eq!(map["id"], serde_json::Value::from(42));
    assert_eq!(map["name"], serde_json::Value::from("Ada"));

    let btree: BTreeMap<String, serde_json::Value> =
        from_value(&value).expect("BTreeMap read back");
    assert_eq!(btree, map.into_iter().collect());
}

#[test]
fn serde_enums_round_trip_through_script_values() {
    #[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
    enum Shape {
        Unit,
        Newtype(i64),
        Pair(i64, String),
        Named { x: i64, label: String },
    }

    let cases = [
        Shape::Unit,
        Shape::Newtype(9),
        Shape::Pair(3, "three".into()),
        Shape::Named {
            x: 4,
            label: "four".into(),
        },
    ];

    let mut vm = vm();
    for case in cases {
        let value = to_value(&case, &mut vm).expect("enum should serialize");
        let back: Shape = from_value(&value).expect("enum should deserialize");
        assert_eq!(back, case);
    }
}

// ---------------------------------------------------------------------------
// typed 注入 / 取回 API
// ---------------------------------------------------------------------------

#[test]
fn typed_data_can_be_injected_without_a_vm() {
    let user = User {
        id: 11,
        name: "Grace".into(),
        active: true,
        tags: vec![],
    };
    let env = Environment::new().with_serde("user", user.clone());
    let name = eval("return user.name;", env);
    assert_eq!(name.as_string().map(|s| s.as_ref()), Some("Grace"));

    // 读回整个对象要用 Script::run_blocking_serde：它在 VM 析构前完成转换。
    let env = Environment::new().with_serde("user", user.clone());
    let back: User = Script::compile("return user;", env)
        .expect("compile")
        .run_blocking_serde()
        .expect("run")
        .expect("script returns a value");
    assert_eq!(back, user);
}

#[test]
fn script_run_serde_returns_a_typed_struct() {
    let user = User {
        id: 12,
        name: "Linus".into(),
        active: true,
        tags: vec!["os".into()],
    };
    let env = Environment::new().with_serde("user", user.clone());
    let script = Script::compile("return user;", env).expect("compile");
    let back: User = script
        .run_blocking_serde()
        .expect("run")
        .expect("script returns a value");
    assert_eq!(back, user);
}

#[test]
fn script_run_serde_can_return_a_json_value() {
    let env = Environment::new().with_serde("answer", 42u32);
    let script = Script::compile("return answer;", env).expect("compile");
    let json: serde_json::Value = script
        .run_blocking_serde()
        .expect("run")
        .expect("script returns a value");
    assert_eq!(json, serde_json::Value::from(42));
}

#[test]
fn u64_overflow_is_reported_instead_of_degrading_to_f64() {
    let mut vm = vm();
    let err = to_value(&u64::MAX, &mut vm).expect_err("u64::MAX does not fit in i64");
    assert!(
        err.to_string().contains("does not fit in i64"),
        "unexpected error: {err}"
    );
    let err = to_value(&(u128::from(u64::MAX) + 1), &mut vm)
        .expect_err("u128 beyond i64 must be rejected");
    assert!(
        err.to_string().contains("does not fit in i64"),
        "unexpected error: {err}"
    );
}

#[test]
fn from_value_rejects_cyclic_and_overdeep_values() {
    let module =
        evalit::compile("let a = []; a.push(a); return a;", &Environment::new()).expect("compiles");
    let mut vm = VM::new(module, Environment::new());
    let value = vm.run().expect("run").expect("value");
    let err = from_value::<serde_json::Value>(&value)
        .expect_err("cyclic array must not recurse without bound");
    assert!(
        matches!(err.inner(), evalit::RuntimeError::RangeError(_)),
        "expected RangeError for cycle, got {err:?}"
    );

    // 129 层嵌套数组：深度超过 128 上限。
    let mut source = String::from("let a: any = 0; ");
    for _ in 0..129 {
        source.push_str("a = [a]; ");
    }
    source.push_str("return a;");
    let module = evalit::compile(&source, &Environment::new()).expect("compiles");
    let mut vm = VM::new(module, Environment::new());
    let value = vm.run().expect("run").expect("value");
    let err = from_value::<serde_json::Value>(&value).expect_err("overdeep value must be rejected");
    assert!(
        matches!(err.inner(), evalit::RuntimeError::RangeError(_)),
        "expected RangeError for deep value, got {err:?}"
    );
}
