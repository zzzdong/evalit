//! `Send` 性质断言：脚本引擎要能在 tokio 上跑。
//!
//! 这些断言是**编译期**的：如果将来有人往 `Value` / `Object` / `VM` 里加了
//! `!Send` 的字段（例如 `Rc`、裸的 `RefCell` 跨线程共享），这里会直接编译失败。
use std::sync::Arc;

use evalit::{Environment, Module, VM, Value};

fn assert_send<T: Send>() {}

#[test]
fn value_is_send() {
    assert_send::<Value>();
}

#[test]
fn object_is_send() {
    assert_send::<evalit::Object>();
}

#[test]
fn environment_is_send() {
    assert_send::<Environment>();
}

#[test]
fn vm_is_send() {
    assert_send::<VM>();
}

#[test]
fn module_is_send() {
    assert_send::<Module>();
}

/// `Value` 能在线程之间移动，且移动后仍然可用。
///
/// 这条是「宿主 future 在别的线程完成、结果送回脚本」的基础。
#[test]
fn values_can_cross_thread_boundaries() {
    let value = Value::String(Arc::from("hello"));
    let handle = std::thread::spawn(move || value);
    let returned = handle.join().expect("thread should not panic");
    assert_eq!(returned.as_string().map(|s| s.as_ref()), Some("hello"));
}
