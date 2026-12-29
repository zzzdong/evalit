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
//! async move { /* 在同一 VM 存活期内使用 value */ }
//! // guard drop 时自动解除
//! ```
//!
//! `Root` 只是「保活订阅」（registrar）：它**不提供**重新取回 `Value` 的访问器，
//! 因此无法在 VM 销毁后从守卫里构造悬垂 `Gc`。需要使用时请保留创建守卫时传入
//! 的 `Value`（并遵守 `Value`/`Gc` 不得活过所属 VM 的契约）；`Root` 可以在别的
//! 线程 drop，但只能做根集合的增删，不能读取任何对象。
use std::sync::{Arc, Mutex};

use crate::runtime::Object;
use crate::runtime::Value;
use crate::runtime::gc::Gc;

/// 根栈中的一项：被钉住的对象与可选的可读名字（用于诊断/观测）。
#[derive(Debug, Clone)]
pub struct RootEntry {
    pub gc: Gc<Object>,
    pub name: Option<String>,
}

/// VM 的根栈：GC 期间要保活的对象。
pub type RootStack = Arc<Mutex<Vec<RootEntry>>>;

/// 新建一个根栈。
pub fn new_root_stack() -> RootStack {
    Arc::new(Mutex::new(Vec::new()))
}

/// 根守卫：持有期间，对应的对象不会被 GC 回收。
#[derive(Debug)]
pub struct Root {
    gc: Gc<Object>,
    stack: RootStack,
    name: Option<String>,
}

impl Root {
    /// 把一个值钉成根。非对象值（数字、字符串等）不需要根，返回 `None`。
    pub(crate) fn new(value: &Value, stack: RootStack) -> Option<Self> {
        Self::new_inner(value, stack, None)
    }

    /// 带名字的根守卫（诊断/GC 观测用，例如 `"host-future-arg"`）。
    pub(crate) fn named(value: &Value, stack: RootStack, name: impl Into<String>) -> Option<Self> {
        Self::new_inner(value, stack, Some(name.into()))
    }

    fn new_inner(value: &Value, stack: RootStack, name: Option<String>) -> Option<Self> {
        let Value::Object(gc) = value else {
            return None;
        };
        {
            let mut guard = lock(&stack);
            guard.push(RootEntry {
                gc: *gc,
                name: name.clone(),
            });
        }
        Some(Root {
            gc: *gc,
            stack,
            name,
        })
    }

    /// 根守卫的名字（未命名时为 `None`）。
    pub fn name(&self) -> Option<&str> {
        self.name.as_deref()
    }
}

impl Drop for Root {
    fn drop(&mut self) {
        let mut guard = lock(&self.stack);
        // 按值移除：守卫可能不按后进先出的顺序 drop（例如被 future 捕获）。
        if let Some(pos) = guard
            .iter()
            .position(|entry| Gc::ptr_eq(&entry.gc, &self.gc))
        {
            guard.remove(pos);
        }
    }
}

/// 锁住根栈。锁中毒时取回内部值（毒化意味着某次 panic 穿过了一次 GC，
/// 根集合仍然是可用的数据，取回比直接 panic 更安全）。
fn lock(stack: &RootStack) -> std::sync::MutexGuard<'_, Vec<RootEntry>> {
    stack
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
}
