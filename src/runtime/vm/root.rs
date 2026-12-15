//! 根守卫：把 `Gc` 句柄钉在 VM 的根集合里。
//!
//! # 为什么需要它
//!
//! 精确 GC 只知道「VM 当前可见」的引用。宿主注册的**异步**函数会把 future
//! 挂进任务表，而 future 可能捕获了 `Value`（里面带 `Gc` 句柄）。脚本在
//! `await` 之前还会继续执行，GC 也照常运行——此时 future 捕获的那些句柄
//! 并不在根集合里，对象可能被回收，future 恢复后就会拿到悬垂指针。
//!
//! biujs 用同样的办法解决（`Scope` 根栈 + `Root` / `Roots` RAII 守卫），
//! 这里沿用其思路，但把根栈换成 `Arc<Mutex<..>>`，让守卫可以跨线程移动
//! （宿主 future 可能在别的线程完成）。
//!
//! # 用法
//!
//! ```ignore
//! let guard = vm.root(&value);      // 期间 value 不会被回收
//! async move { /* 用 value 的地方 */ }
//! // guard drop 时自动解除
//! ```
use std::sync::{Arc, Mutex};

use crate::runtime::Object;
use crate::runtime::Value;
use crate::runtime::gc::Gc;

/// VM 的根栈：GC 期间要保活的对象。
pub type RootStack = Arc<Mutex<Vec<Gc<Object>>>>;

/// 新建一个根栈。
pub fn new_root_stack() -> RootStack {
    Arc::new(Mutex::new(Vec::new()))
}

/// 根守卫：持有期间，对应的对象不会被 GC 回收。
#[derive(Debug)]
pub struct Root {
    gc: Gc<Object>,
    stack: RootStack,
}

impl Root {
    /// 把一个值钉成根。非对象值（数字、字符串等）不需要根，返回 `None`。
    pub fn new(value: &Value, stack: RootStack) -> Option<Self> {
        let Value::Object(gc) = value else {
            return None;
        };
        {
            let mut guard = lock(&stack);
            guard.push(*gc);
        }
        Some(Root { gc: *gc, stack })
    }

    /// 被钉住的值。
    pub fn value(&self) -> Value {
        Value::Object(self.gc)
    }
}

impl Drop for Root {
    fn drop(&mut self) {
        let mut guard = lock(&self.stack);
        // 按值移除：守卫可能不按后进先出的顺序 drop（例如被 future 捕获）。
        if let Some(pos) = guard.iter().position(|gc| Gc::ptr_eq(gc, &self.gc)) {
            guard.remove(pos);
        }
    }
}

/// 锁住根栈。锁中毒时取回内部值（毒化意味着某次 panic 穿过了一次 GC，
/// 根集合仍然是可用的数据，取回比直接 panic 更安全）。
fn lock(stack: &RootStack) -> std::sync::MutexGuard<'_, Vec<Gc<Object>>> {
    stack
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
}
