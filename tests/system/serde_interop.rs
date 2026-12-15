//! serde 桥接的集成测试（需要 `serde` feature）。
//!
//! 覆盖：
//! - Rust struct → 脚本对象（字段按 serde 规则命名）；
//! - 脚本改字段 → 读回 Rust struct 时看到改动；
//! - 嵌套结构（struct 里的 Vec / struct）；
//! - 字段重命名（`rename` / `rename_all`）。
#![cfg(feature = "serde")]

use evalit::{Environment, Interpreter, VM, from_value, to_value};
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

/// 求值并返回顶层值。
fn eval(script: &str, env: Environment) -> evalit::Value {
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

    let mut vm = vm();
    let value = to_value(&user, &mut vm).expect("conversion should succeed");

    // 字段按 serde 的名字暴露给脚本。
    let mut env = Environment::new();
    env.insert("user", value.clone());
    let id = eval("return user.id;", env);
    assert_eq!(id.as_int(), Some(7));

    let mut env = Environment::new();
    env.insert("user", value.clone());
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

    let mut vm = vm();
    let value = to_value(&user, &mut vm).expect("conversion should succeed");

    let mut env = Environment::new();
    env.insert("user", value.clone());
    eval("user.name = \"Bob\"; user.id = 2;", env);

    // 宿主读回：脚本的修改必须看得见。
    let back: User = from_value(&value).expect("deserialization should succeed");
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

    let mut vm = vm();
    let value = to_value(&config, &mut vm).expect("conversion should succeed");

    let mut env = Environment::new();
    env.insert("config", value.clone());
    let size = eval("return config.maxSize;", env);
    assert_eq!(size.as_int(), Some(1024));

    let mut env = Environment::new();
    env.insert("config", value.clone());
    let dry = eval("return config.dryRun;", env);
    assert_eq!(dry.as_bool(), Some(true));

    let back: Config = from_value(&value).expect("deserialization should succeed");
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
