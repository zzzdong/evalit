//! 任务表：VM 拥有的「挂起 future」存储。
//!
//! # 为什么 promise 不放在 GC 堆里
//!
//! `Pin<Box<dyn Future>>` 是自引用结构：它不能被移动，而且轮询它需要
//! `Pin<&mut dyn Future>`。把它塞进 `RefCell`（GC 堆的槽位）会遇到两个问题：
//!
//! 1. **借用冲突**：轮询时需要 `borrow_mut()`，而 future 自己的 poll 可能
//!    再次触碰同一个对象；
//! 2. **pin 稳定性**：GC 回收 / 复用槽位会让 `Pin` 指向的地址失效。
//!
//! 所以任务表由 `VM` **独占**，不参与 GC：
//!
//! - 挂起中的 future 不会被 GC 看见（它不持有 `Gc` 句柄时）；
//! - 已经完成的任务里存放的 `Value` 由根集合（`VMRoots`）追踪，
//!   否则结果值里的 `Gc` 句柄会在下一次 GC 时失效。

use std::future::Future;
use std::pin::Pin;

use crate::RuntimeError;
use crate::runtime::Value;

/// 任务 id：脚本侧看到的 promise 句柄。
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct TaskId(pub u32);

impl TaskId {
    pub fn as_usize(self) -> usize {
        self.0 as usize
    }
}

impl std::fmt::Display for TaskId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "promise#{}", self.0)
    }
}

/// 任务槽位：一个挂起的 future，或者已经完成的结果。
pub enum TaskSlot {
    /// 尚未完成。
    Pending(Pin<Box<dyn Future<Output = Result<Value, RuntimeError>> + Send + 'static>>),
    /// 已经完成：成功。
    Ready(Value),
    /// 已经完成：失败。
    Failed(RuntimeError),
}

impl TaskSlot {
    /// 是否已经完成。
    pub fn is_ready(&self) -> bool {
        matches!(self, TaskSlot::Ready(_) | TaskSlot::Failed(_))
    }
}

impl std::fmt::Debug for TaskSlot {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            TaskSlot::Pending(_) => f.write_str("Pending"),
            TaskSlot::Ready(_) => f.write_str("Ready"),
            TaskSlot::Failed(_) => f.write_str("Failed"),
        }
    }
}

/// VM 拥有的任务表。
#[derive(Debug, Default)]
pub struct TaskTable {
    slots: Vec<TaskSlot>,
}

impl TaskTable {
    pub fn new() -> Self {
        Self::default()
    }

    /// 登记一个新的挂起任务，返回它的句柄。
    pub fn spawn(
        &mut self,
        future: impl Future<Output = Result<Value, RuntimeError>> + Send + 'static,
    ) -> TaskId {
        self.slots.push(TaskSlot::Pending(Box::pin(future)));
        TaskId((self.slots.len() - 1) as u32)
    }

    /// 取得任务槽位。
    pub fn get(&self, id: TaskId) -> Option<&TaskSlot> {
        self.slots.get(id.as_usize())
    }

    /// 取得任务槽位（可变）。
    pub fn get_mut(&mut self, id: TaskId) -> Option<&mut TaskSlot> {
        self.slots.get_mut(id.as_usize())
    }

    /// 任务总数。
    pub fn len(&self) -> usize {
        self.slots.len()
    }

    pub fn is_empty(&self) -> bool {
        self.slots.is_empty()
    }

    /// 枚举所有**已完成**任务里存放的值，供 GC 根集合追踪。
    pub fn ready_values(&self) -> impl Iterator<Item = &Value> {
        self.slots.iter().filter_map(|slot| match slot {
            TaskSlot::Ready(value) => Some(value),
            _ => None,
        })
    }
}
