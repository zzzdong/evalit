//! Rust 集成测试：数据（serde）与行为（宿主对象）两个方向。
//!
//! - 数据：Rust struct → 脚本对象（字段可读写）→ 读回 Rust struct。
//! - 行为：Rust struct 的方法注册到运行时，脚本里直接 `obj.method()` 调用，
//!   而且方法看到的是宿主那份数据（脚本改了字段，方法立刻能看到）。
use std::sync::{Arc, Mutex};

use evalit::{Environment, HostObject, Interpreter, OwnedValue, Value};

/// 一个带方法的宿主类型。
#[derive(Debug, Clone)]
struct User {
    name: String,
    age: u32,
}

impl User {
    fn greeting(&self) -> String {
        format!("Hi {}", self.name)
    }
}

/// 把 `User` 包成宿主对象：字段可读写，方法可调用。
fn user_object(user: User) -> HostObject {
    HostObject::new("User", user)
        .field_rw(
            "name",
            |u: &User| u.name.clone(),
            |u: &mut User, v: OwnedValue| {
                let Some(name) = v.as_string() else {
                    return false;
                };
                u.name = name.to_string();
                true
            },
        )
        .field_rw(
            "age",
            |u: &User| u.age as i64,
            |u: &mut User, v: OwnedValue| {
                let Some(age) = v.as_int() else {
                    return false;
                };
                u.age = age as u32;
                true
            },
        )
        .method("greet", |u: &mut User, _args: &[OwnedValue]| {
            Ok(u.greeting().into())
        })
}

// ---------------------------------------------------------------------------
// 宿主对象
// ---------------------------------------------------------------------------

#[test]
fn a_host_object_exposes_readable_fields() {
    let mut env = Environment::new();
    env.insert_host_object(
        "user",
        user_object(User {
            name: "Alice".into(),
            age: 30,
        }),
    );

    let value = Interpreter::eval("return user.name;", env)
        .expect("script should evaluate")
        .expect("script should return a value");
    assert_eq!(value.as_string().map(|s| s.as_ref()), Some("Alice"));
}

#[test]
fn a_host_object_exposes_callable_methods() {
    let mut env = Environment::new();
    env.insert_host_object(
        "user",
        user_object(User {
            name: "Alice".into(),
            age: 30,
        }),
    );

    let value = Interpreter::eval("return user.greet();", env)
        .expect("script should evaluate")
        .expect("script should return a value");
    assert_eq!(value.as_string().map(|s| s.as_ref()), Some("Hi Alice"));
}

#[test]
fn writing_a_host_field_reaches_the_host_data() {
    let user = Arc::new(Mutex::new(User {
        name: "Alice".into(),
        age: 30,
    }));
    let shared = Arc::clone(&user);

    let mut env = Environment::new();
    env.insert_host_object(
        "user",
        HostObject::new("User", Arc::clone(&user))
            .field_rw(
                "name",
                |u: &Arc<Mutex<User>>| u.lock().unwrap().name.clone(),
                |u: &mut Arc<Mutex<User>>, v: OwnedValue| {
                    let Some(name) = v.as_string() else {
                        return false;
                    };
                    u.lock().unwrap().name = name.to_string();
                    true
                },
            )
            .method("greet", |u: &mut Arc<Mutex<User>>, _args: &[OwnedValue]| {
                Ok(u.lock().unwrap().greeting().into())
            }),
    );

    let value = Interpreter::eval("user.name = \"Bob\"; return user.greet();", env)
        .expect("script should evaluate")
        .expect("script should return a value");

    assert_eq!(value.as_string().map(|s| s.as_ref()), Some("Hi Bob"));
    assert_eq!(shared.lock().unwrap().name, "Bob");
}

#[test]
fn a_host_method_on_the_wrong_type_is_an_error() {
    let mut env = Environment::new();
    env.insert_host_object(
        "user",
        user_object(User {
            name: "Alice".into(),
            age: 30,
        }),
    );

    // `user` 是宿主对象，没有 `push` 方法。
    let err = Interpreter::eval("return user.push(1);", env).expect_err("should fail");
    assert!(
        format!("{err:?}").contains("push"),
        "the error should name the missing method: {err:?}"
    );
}

#[test]
fn an_unknown_method_is_still_a_compile_error() {
    let mut env = Environment::new();
    env.insert_host_object(
        "user",
        user_object(User {
            name: "Alice".into(),
            age: 30,
        }),
    );

    // `user` 上确实没有 `nope` 这个方法：编译期就该拒绝。
    let err = Interpreter::eval("return user.nope();", env).expect_err("should fail");
    assert!(
        matches!(err, evalit::Error::Compile(_)),
        "unknown methods must be rejected at compile time: {err:?}"
    );
}

// ---------------------------------------------------------------------------
// 延迟物化：需要堆的值
// ---------------------------------------------------------------------------

#[test]
fn a_host_value_that_needs_the_heap_is_materialized_late() {
    let mut env = Environment::new();
    // 数组 / map 是堆对象：只能在 VM 就绪之后才造出来。
    env.insert_host("items", |vm| {
        Ok(vm.new_array(vec![Value::from(1i64), Value::from(2i64)]))
    });

    let value = Interpreter::eval("return items[1];", env)
        .expect("script should evaluate")
        .expect("script should return a value");
    assert_eq!(value.as_int(), Some(2));
}

/// 宿主对象与 VM 的边界只交换 owned 数据：实参 / setter 收到快照，getter / 返回值
/// 在 VM 堆上重新物化；脚本后续修改原值不会影响宿主，反之亦然。
#[test]
fn host_object_boundary_exchanges_owned_snapshots() {
    let echo =
        HostObject::new("Echo", 0i64).method("echo", |_g: &mut i64, args: &[OwnedValue]| {
            Ok(args.first().cloned().unwrap_or(OwnedValue::Null))
        });
    let mut env = Environment::new();
    env.insert_host_object("echo", echo);
    let value = Interpreter::eval(
        "let a = [1, 2]; let b = echo.echo(a); a.push(3); return b.len() * 10 + a.len();",
        env,
    )
    .expect("run")
    .expect("value");
    assert_eq!(value, 23i64);

    let keeper = HostObject::new("Keeper", Vec::<i64>::new()).field_rw(
        "items",
        |k: &Vec<i64>| k.clone(),
        |k: &mut Vec<i64>, v: OwnedValue| {
            let Some(items) = v.as_array() else {
                return false;
            };
            let mut out = Vec::new();
            for item in items {
                let Some(n) = item.as_int() else {
                    return false;
                };
                out.push(n);
            }
            *k = out;
            true
        },
    );
    let handle = keeper.clone();
    let mut env = Environment::new();
    env.insert_host_object("keeper", keeper);
    let value = Interpreter::eval(
        "let a = [4, 5]; keeper.items = a; a.push(6); return keeper.items.len() * 10 + keeper.items[1];",
        env,
    )
    .expect("run")
    .expect("value");
    assert_eq!(value, 25i64);
    assert_eq!(
        handle.with_data::<Vec<i64>, _>(|k| k.clone()),
        Some(vec![4, 5])
    );
}
