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

use super::State;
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

/// 挂起中的脚本任务：持有自己的执行上下文（栈、寄存器、帧、pc）。
#[derive(Debug)]
pub struct ScriptTask {
    pub(crate) state: Option<Box<State>>,
    /// 正在等待的任务/promise；None 表示就绪（在 ready 队列里）。
    pub(crate) waiting_on: Option<TaskId>,
}

/// 任务槽位：宿主 future、脚本任务，或者已经完成的结果。
pub enum TaskSlot {
    /// 宿主 future，尚未完成。
    Pending(Pin<Box<dyn Future<Output = Result<Value, RuntimeError>> + Send + 'static>>),
    /// 脚本任务（挂起或等待队列中）。
    Script(ScriptTask),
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
            TaskSlot::Script(task) => write!(f, "Script(waiting_on={:?})", task.waiting_on),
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

    fn push_slot(&mut self, slot: TaskSlot) -> TaskId {
        self.slots.push(slot);
        TaskId((self.slots.len() - 1) as u32)
    }

    /// 登记一个新的挂起任务，返回它的句柄。
    pub fn spawn(
        &mut self,
        future: impl Future<Output = Result<Value, RuntimeError>> + Send + 'static,
    ) -> TaskId {
        self.push_slot(TaskSlot::Pending(Box::pin(future)))
    }

    /// 登记一个脚本任务，返回它的句柄。
    pub fn spawn_script(&mut self, state: State) -> TaskId {
        self.push_slot(TaskSlot::Script(ScriptTask {
            state: Some(Box::new(state)),
            waiting_on: None,
        }))
    }

    /// 登记一个已就绪任务（例如立即完成的 native 调用）。
    pub fn spawn_ready(&mut self, value: Value) -> TaskId {
        self.push_slot(TaskSlot::Ready(value))
    }

    /// 取出就绪脚本任务的执行上下文。
    pub(crate) fn take_ready_script_state(&mut self, id: TaskId) -> Option<State> {
        match self.get_mut(id)? {
            TaskSlot::Script(task) if task.waiting_on.is_none() => {
                task.state.take().map(|state| *state)
            }
            _ => None,
        }
    }

    /// 把挂起脚本任务的执行上下文放回槽位。
    pub(crate) fn put_script_state(
        &mut self,
        id: TaskId,
        state: State,
        waiting_on: Option<TaskId>,
    ) {
        if let Some(TaskSlot::Script(task)) = self.get_mut(id) {
            task.state = Some(Box::new(state));
            task.waiting_on = waiting_on;
        }
    }

    pub(crate) fn set_script_waiting(&mut self, id: TaskId, waiting_on: Option<TaskId>) {
        if let Some(TaskSlot::Script(task)) = self.get_mut(id) {
            task.waiting_on = waiting_on;
        }
    }

    pub(crate) fn complete(&mut self, id: TaskId, result: Result<Value, RuntimeError>) {
        if let Some(slot) = self.get_mut(id) {
            *slot = match result {
                Ok(value) => TaskSlot::Ready(value),
                Err(err) => TaskSlot::Failed(err),
            };
        }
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
    ///
    /// 失败任务里的 `RuntimeError` 已改为 owned（`Thrown(OwnedValue)` 不含 `Gc`），
    /// 因此只有成功结果需要追踪。
    pub fn ready_values(&self) -> impl Iterator<Item = &Value> {
        self.slots.iter().filter_map(|slot| match slot {
            TaskSlot::Ready(value) => Some(value),
            _ => None,
        })
    }

    pub(crate) fn has_waiting_script(&self) -> bool {
        self.slots
            .iter()
            .any(|slot| matches!(slot, TaskSlot::Script(task) if task.waiting_on.is_some()))
    }

    /// 取消所有尚未完成的脚本任务（主脚本结束时调用）。
    pub(crate) fn cancel_scripts(&mut self) {
        for slot in &mut self.slots {
            if matches!(slot, TaskSlot::Script(_)) {
                *slot = TaskSlot::Failed(RuntimeError::internal(
                    "script task cancelled: main script finished",
                ));
            }
        }
    }

    /// 追踪挂起脚本任务的执行上下文（数据栈/寄存器/闭包帧）。
    pub(crate) fn trace_suspended_states(
        &self,
        worklist: &mut Vec<crate::runtime::gc::Gc<crate::runtime::Object>>,
    ) {
        for slot in &self.slots {
            if let TaskSlot::Script(task) = slot
                && let Some(state) = &task.state
            {
                state.trace_into(worklist);
            }
        }
    }

    /// 所有挂起脚本任务当前等待的目标。
    pub(crate) fn waiting_scripts(&self) -> Vec<(TaskId, TaskId)> {
        self.slots
            .iter()
            .enumerate()
            .filter_map(|(index, slot)| match slot {
                TaskSlot::Script(task) => {
                    task.waiting_on.map(|target| (TaskId(index as u32), target))
                }
                _ => None,
            })
            .collect()
    }
}
