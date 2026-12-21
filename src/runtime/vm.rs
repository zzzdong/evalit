//! VM 运行时：单栈 + 显式帧 + 精确 GC + 三档护栏。
//!
//! 设计要点：
//! - `State.data_stack: Box<[Value]>`：值、实参、局部槽、寄存器备份统一存放
//!   （放堆上：`VM` 要能被廉价地移动，才能在 tokio 工作线程上跑）
//! - `Value` 为 Copy 枚举，栈操作零开销
//! - 控制信息收进 `Frame { return_pc, base }`，无独立 ctrl_stack
//! - GC 安全点在指令边界：`gc_safepoint()` + 三档护栏（step/timeout/memory）
//! - `VM` 实现 `Trace`，枚举 `data_stack[0..rsp]`/`registers`/全局对象

pub mod builtin;
pub mod gc;
pub mod native;
pub mod root;
pub mod stdlib;
pub mod task;

use std::{
    collections::{BTreeMap, VecDeque},
    fmt,
    future::Future,
    sync::Arc,
    task::{Context, Poll},
    time::Instant,
};

use super::{
    Enumerator, EnvVariable, Environment, Object, OwnedValue, Range, RuntimeError, Value,
    gc::{Gc, Heap, Trace},
    object::{ArrayObject, EnumObject, MapObject, StructObject, TableObject, TupleObject},
};
use crate::bytecode::{
    Bytecode, Constant, FunctionId, Module, Opcode, Operand, RETURN_REGISTER, Register,
};
use log::debug;
use root::{Root, RootStack};
use task::{TaskId, TaskSlot, TaskTable};

pub const STACK_MAX: usize = 0x0FFF;
const GUARD_CHECK_INTERVAL: u64 = 1024;
/// 同步回调（内建方法 / `pcall` 通过 `call_value` 重入脚本）的最大嵌套层数。
///
/// 每一层重入都会在 Rust 栈上递归一次 `call_value -> invoke_script_sync ->
/// run_sync_until_depth`；没有上限时脚本可以用 `[n].map(|x| rec(x - 1))` 在
/// 2MB 的 tokio 工作线程上把 Rust 栈打爆（abort，而非可捕获错误）。
const MAX_NATIVE_CALL_DEPTH: usize = 128;

fn guard_env_usize(name: &str) -> Option<usize> {
    std::env::var(name).ok()?.trim().parse().ok()
}

fn guard_env_enabled(name: &str) -> bool {
    match std::env::var(name) {
        Ok(value) => !matches!(value.trim(), "" | "0" | "false" | "False" | "FALSE"),
        Err(_) => false,
    }
}

#[derive(Debug)]
enum ActiveStop {
    MainDone(Option<Value>),
    TaskDone(Value),
    Suspended,
    TimeSlice,
}

#[derive(Debug)]
pub struct VM {
    state: State,
    program: Arc<Module>,
    env: Environment,
    heap: Heap,
    global_object: Gc<Object>,
    /// 静态函数值缓存：同一 FunctionId 的无捕获函数值必须是同一对象，
    /// 以保证函数身份稳定（`f == f`）并避免每次取函数值都分配新对象。
    function_cache: BTreeMap<FunctionId, Gc<Object>>,
    /// 任务表：挂起的宿主 future 与已完成的结果。
    tasks: TaskTable,
    /// 根栈：宿主异步函数用 `VM::root` 钉住的对象。
    roots: RootStack,
    step_limit: Option<u64>,
    deadline: Option<Instant>,
    memory_limit_bytes: Option<usize>,
    /// `EVALIT_GC_STRESS=1` 时在每条指令边界都尝试 GC。
    gc_stress: bool,
    /// 调度器：当前正在执行的脚本任务；None 表示主任务。
    current_task: Option<TaskId>,
    /// 可运行脚本任务队列。
    ready_tasks: VecDeque<TaskId>,
    /// 主任务挂起时的执行上下文。
    suspended_main: Option<State>,
    main_waiting_on: Option<TaskId>,
    main_ready: bool,
    main_completed: bool,
    scheduler_initialized: bool,
    /// 切换上下文时复用的占位执行栈，避免每次切换都重新分配 100KB 栈。
    spare_state: Option<State>,
    /// 当前 `call_value` 的 Rust 递归深度。
    native_call_depth: usize,
    /// 环境里的 owned / deferred 宿主值是否已物化到本 VM 的堆上。
    prepared: bool,
    guard_steps: u64,
    next_guard_check: u64,
}

impl VM {
    pub fn new(program: Arc<Module>, env: Environment) -> Self {
        let mut heap = Heap::new();
        let global_obj = heap.alloc(Object::Ordinary(super::object::OrdinaryObject::new()));
        Self {
            state: State::new(),
            program,
            env,
            heap,
            global_object: global_obj,
            function_cache: BTreeMap::new(),
            tasks: TaskTable::new(),
            roots: root::new_root_stack(),
            step_limit: guard_env_usize("EVALIT_STEP_LIMIT").map(|v| v as u64),
            deadline: guard_env_usize("EVALIT_TIMEOUT_MS")
                .map(|ms| Instant::now() + std::time::Duration::from_millis(ms as u64)),
            memory_limit_bytes: guard_env_usize("EVALIT_MEMORY_MB")
                .map(|mb| mb.saturating_mul(1024 * 1024)),
            gc_stress: guard_env_enabled("EVALIT_GC_STRESS"),
            current_task: None,
            ready_tasks: VecDeque::new(),
            suspended_main: None,
            main_waiting_on: None,
            main_ready: false,
            main_completed: false,
            scheduler_initialized: false,
            spare_state: None,
            native_call_depth: 0,
            prepared: false,
            guard_steps: 0,
            next_guard_check: GUARD_CHECK_INTERVAL,
        }
    }

    /// 设置步数限制（用于测试/防无限循环）。
    pub fn with_step_limit(mut self, limit: u64) -> Self {
        self.step_limit = Some(limit);
        self
    }

    /// 设置超时截止时间。
    pub fn with_timeout(mut self, duration: std::time::Duration) -> Self {
        self.deadline = Some(Instant::now() + duration);
        self
    }

    /// 设置内存限制（字节）。
    pub fn with_memory_limit(mut self, bytes: usize) -> Self {
        self.memory_limit_bytes = Some(bytes);
        self
    }

    /// 执行 VM，返回结果值。
    ///
    /// 这是**同步**入口：脚本里的 `await` 只能等待已经就绪的任务。
    /// 碰到还没就绪的 future 会直接报错——同步上下文里没有事件循环，
    /// 等待它就等于把工作线程堵死。
    ///
    /// 需要真正的异步等待时用 [`VM::run_async`]。
    pub fn run(&mut self) -> Result<Option<Value>, RuntimeError> {
        // 用一次性 waker 驱动核心循环：没有 await 点时一次跑完；
        // 有未就绪的 await 时核心循环返回 Pending，这里翻译成明确错误。
        let mut core = Box::pin(self.run_core());
        let waker = std::task::Waker::noop();
        let mut cx = std::task::Context::from_waker(waker);
        match core.as_mut().poll(&mut cx) {
            std::task::Poll::Ready(result) => result,
            std::task::Poll::Pending => Err(RuntimeError::RangeError(
                "script awaits a pending promise; use run_async (or run_blocking)".into(),
            )),
        }
    }

    /// 同步执行并在返回前把结果快照成 [`OwnedValue`]（不泄漏 `Gc`）。
    ///
    /// 安全的宿主入口；`run` 保留为「VM 仍存活时直接拿原始值并回调脚本」的
    /// 低层接口。
    pub fn run_blocking(&mut self) -> Result<Option<OwnedValue>, RuntimeError> {
        let ret = self.run()?;
        match ret {
            Some(value) => Ok(Some(value.to_owned_value()?)),
            None => Ok(None),
        }
    }

    /// 异步执行 VM，返回结果值。
    ///
    /// 脚本 `await` 一个未就绪的 promise 时，本 future 会**挂起**并把控制权
    /// 交还调度器（tokio 等），宿主 future 就绪后再继续执行。
    ///
    /// 返回的 future 是 `Send` 的（`VM` 是 `Send`），因此可以直接
    /// `tokio::spawn`：
    ///
    /// ```ignore
    /// let handle = tokio::spawn(async move { script.run().await });
    /// ```
    pub async fn run_async(&mut self) -> Result<Option<Value>, RuntimeError> {
        self.run_core().await
    }

    /// 从宿主或内建函数同步调用一个脚本可调用值。
    ///
    /// 会完整保存/恢复寄存器、栈指针与 PC；脚本函数在独立帧中执行，
    /// 执行期间的临时值都压在数据栈上，能被 GC 精确追踪。
    /// 同步调用无法挂起未就绪的 promise：遇到 pending `await` 会返回错误。
    pub fn call_value(&mut self, callable: Value, args: &[Value]) -> Result<Value, RuntimeError> {
        if self.native_call_depth >= MAX_NATIVE_CALL_DEPTH {
            return Err(RuntimeError::StackOverflow);
        }
        self.native_call_depth += 1;
        let result = self.call_value_inner(callable, args);
        self.native_call_depth -= 1;
        result
    }

    fn call_value_inner(&mut self, callable: Value, args: &[Value]) -> Result<Value, RuntimeError> {
        self.ensure_prepared()?;
        let gc = match callable {
            Value::Object(gc) => gc,
            other => {
                return Err(RuntimeError::invalid_operation(
                    crate::bytecode::OperateKind::Call,
                    format!("value is not callable: {other:?}"),
                ));
            }
        };
        let script_id = {
            let borrowed = gc.borrow();
            match &*borrowed {
                Object::Function(func) => Some(func.id),
                Object::NativeFunction(_) => None,
                other => {
                    return Err(RuntimeError::invalid_operation(
                        crate::bytecode::OperateKind::Call,
                        format!("{} is not callable", other.type_name()),
                    ));
                }
            }
        };

        if let Some(func_id) = script_id {
            return self.invoke_script_sync(gc, func_id, args);
        }

        let native = {
            let borrowed = gc.borrow();
            match &*borrowed {
                Object::NativeFunction(nf) => nf.clone(),
                _ => unreachable!("function kind checked above"),
            }
        };
        let program = self.program.clone();
        native.call(self, Value::Null, args, &program)
    }

    fn invoke_script_sync(
        &mut self,
        closure: Gc<Object>,
        func_id: FunctionId,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let entry =
            *self
                .program
                .symtab
                .get(&func_id)
                .ok_or_else(|| RuntimeError::SymbolNotFound {
                    name: format!("{func_id}"),
                })?;

        let saved_pc = self.state.pc;
        let saved_rsp = self.state.rsp;
        let saved_rbp = self.state.rbp;
        let saved_registers = self.state.registers.clone();
        let base_depth = self.state.frames.len();

        // 把旧寄存器压进数据栈，作为嵌套执行期间的 GC 根。
        for value in &saved_registers {
            self.state.push(value.clone())?;
        }
        for arg in args.iter().rev() {
            self.state.push(arg.clone())?;
        }

        let result = (|| -> Result<Value, RuntimeError> {
            self.state.open_frame_with_closure(entry, Some(closure))?;
            self.run_sync_until_depth(base_depth)
        })();

        self.state.frames.truncate(base_depth);
        self.state.rsp = saved_rsp;
        self.state.rbp = saved_rbp;
        self.state.pc = saved_pc;
        self.state.registers = saved_registers;

        match result {
            Ok(value) => {
                // 结果也放进 R0：调用点会立即写入结果寄存器，在此之前
                // 它是 GC 根（返回对象不会在分配时被误回收）。
                let _ = self.state.set_register(RETURN_REGISTER, value.clone());
                Ok(value)
            }
            Err(err) => Err(err),
        }
    }

    /// 同步执行到帧深度回到 `base_depth`（供 `call_value` / `pcall` 使用）。
    fn run_sync_until_depth(&mut self, base_depth: usize) -> Result<Value, RuntimeError> {
        let mut steps = 0u64;
        let mut next_guard_check = GUARD_CHECK_INTERVAL;

        loop {
            if self.gc_stress || self.heap.should_collect() {
                self.gc_collect();
            }
            steps += 1;
            if steps >= next_guard_check {
                next_guard_check = steps + GUARD_CHECK_INTERVAL;
                if self.step_limit.map_or(false, |lim| steps > lim) {
                    return Err(RuntimeError::RangeError("step limit exceeded".into()));
                }
                if self.deadline.map_or(false, |dl| Instant::now() >= dl) {
                    return Err(RuntimeError::RangeError("timeout".into()));
                }
                if self.memory_pressure() {
                    return Err(RuntimeError::RangeError("memory limit exceeded".into()));
                }
            }

            let inst = self
                .program
                .instructions
                .get(self.state.pc)
                .cloned()
                .ok_or_else(|| RuntimeError::internal("pc out of bounds during nested call"))?;

            match inst.opcode {
                Opcode::Ret => {
                    let ret = self.get_value(Operand::Register(RETURN_REGISTER))?;
                    let closed = self.state.close_frame();
                    if !closed || self.state.frames.len() <= base_depth {
                        return Ok(ret);
                    }
                }
                Opcode::Halt => {
                    return Err(RuntimeError::internal("script halted during nested call"));
                }
                Opcode::Await => {
                    let awaited = self.get_value(inst.operands[1])?;
                    let value = match awaited {
                        Value::Promise(id) => match self.tasks.get(id) {
                            Some(TaskSlot::Ready(value)) => value.clone(),
                            Some(TaskSlot::Failed(err)) => return Err(err.clone()),
                            _ => {
                                return Err(RuntimeError::RangeError(
                                    "protected call cannot suspend on a pending promise".into(),
                                ));
                            }
                        },
                        other => other,
                    };
                    self.set_value(inst.operands[0], value)?;
                    self.state.jump_offset(1);
                }
                _ => self.exec_instruction(&inst)?,
            }
        }
    }

    /// 核心执行循环：同步与异步两个入口共用。
    ///
    /// 调度器管理多个脚本任务执行上下文；`poll_scheduler` 是同步状态机，
    /// `poll_fn` 把宿主 future 的 waker 透传进来。
    async fn run_core(&mut self) -> Result<Option<Value>, RuntimeError> {
        debug!("{}", self.program);
        std::future::poll_fn(|cx| self.poll_scheduler(cx)).await
    }

    fn poll_scheduler(
        &mut self,
        cx: &mut Context<'_>,
    ) -> Poll<Result<Option<Value>, RuntimeError>> {
        if !self.scheduler_initialized {
            if let Err(err) = self.ensure_prepared() {
                return Poll::Ready(Err(err));
            }
            // 主任务栈先存进挂起槽，self.state 变成占位/活动槽。
            self.spare_state = Some(State::new());
            let placeholder = self.spare_state.take().unwrap();
            self.suspended_main = Some(std::mem::replace(&mut self.state, placeholder));
            self.main_ready = true;
            self.scheduler_initialized = true;
        }

        loop {
            if self.main_completed {
                return Poll::Ready(Ok(None));
            }

            if let Some(task_id) = self.ready_tasks.pop_front() {
                let Some(state) = self.tasks.take_ready_script_state(task_id) else {
                    continue;
                };
                self.load_active_state(state);
                self.current_task = Some(task_id);

                match self.run_active(cx) {
                    Ok(ActiveStop::TaskDone(value)) => {
                        self.finish_script_active();
                        self.tasks.complete(task_id, Ok(value));
                        self.wake_waiters(task_id);
                    }
                    Err(err) => {
                        self.finish_script_active();
                        self.tasks.complete(task_id, Err(err));
                        self.wake_waiters(task_id);
                    }
                    Ok(ActiveStop::Suspended) | Ok(ActiveStop::TimeSlice) => {}
                    Ok(ActiveStop::MainDone(_)) => {
                        unreachable!("script task returned main outcome")
                    }
                }
                continue;
            }

            if self.main_ready && self.suspended_main.is_some() {
                self.main_ready = false;
                self.current_task = None;
                let state = self.suspended_main.take().unwrap();
                self.load_active_state(state);

                match self.run_active(cx) {
                    Ok(ActiveStop::MainDone(value)) => {
                        self.main_completed = true;
                        self.cancel_remaining_scripts();
                        return Poll::Ready(Ok(value));
                    }
                    Err(err) => {
                        self.main_completed = true;
                        self.cancel_remaining_scripts();
                        return Poll::Ready(Err(err));
                    }
                    Ok(ActiveStop::Suspended) | Ok(ActiveStop::TimeSlice) => {}
                    Ok(ActiveStop::TaskDone(_)) => unreachable!("main returned task outcome"),
                }
                continue;
            }

            let progressed = self.poll_waiting_host_tasks(cx);
            if progressed {
                continue;
            }
            if self.has_waiting_on_pending_host() {
                return Poll::Pending;
            }
            if self.main_waiting_on.is_some() || self.tasks.has_waiting_script() {
                return Poll::Ready(Err(RuntimeError::RangeError(
                    "deadlock: all script tasks are suspended".into(),
                )));
            }
            return Poll::Ready(Err(RuntimeError::internal(
                "scheduler has no runnable task",
            )));
        }
    }

    fn run_active(&mut self, cx: &mut Context<'_>) -> Result<ActiveStop, RuntimeError> {
        const TASK_QUANTUM: usize = 256;
        let mut executed = 0usize;

        loop {
            if executed >= TASK_QUANTUM {
                self.time_slice_active();
                return Ok(ActiveStop::TimeSlice);
            }

            if self.gc_stress || self.heap.should_collect() {
                self.gc_collect();
            }

            self.guard_steps += 1;
            if self.guard_steps >= self.next_guard_check {
                self.next_guard_check = self.guard_steps + GUARD_CHECK_INTERVAL;
                if self.step_limit.map_or(false, |lim| self.guard_steps > lim) {
                    return Err(RuntimeError::RangeError("step limit exceeded".into()));
                }
                if self.deadline.map_or(false, |dl| Instant::now() >= dl) {
                    return Err(RuntimeError::RangeError("timeout".into()));
                }
                if self.memory_pressure() {
                    return Err(RuntimeError::RangeError("memory limit exceeded".into()));
                }
            }

            let Some(inst) = self.program.instructions.get(self.state.pc).cloned() else {
                if self.current_task.is_none() {
                    return Ok(ActiveStop::MainDone(None));
                }
                return Err(RuntimeError::internal("task pc out of bounds"));
            };
            executed += 1;

            let Bytecode { opcode, operands } = inst;
            match opcode {
                Opcode::Halt => {
                    if self.current_task.is_none() {
                        return Ok(ActiveStop::MainDone(Some(Value::Null)));
                    }
                    return Err(RuntimeError::internal(
                        "spawned task executed Halt instead of returning",
                    ));
                }
                Opcode::Ret => {
                    let ret = self.get_value(Operand::Register(RETURN_REGISTER))?;
                    let closed = self.state.close_frame();
                    if self.current_task.is_none() {
                        if !closed {
                            return Ok(ActiveStop::MainDone(Some(ret)));
                        }
                    } else if self.state.frames.is_empty() {
                        return Ok(ActiveStop::TaskDone(ret));
                    }
                }
                Opcode::Await => {
                    let awaited = self.get_value(operands[1])?;
                    match awaited {
                        Value::Promise(id) => match self.tasks.get(id) {
                            Some(TaskSlot::Ready(value)) => {
                                let value = value.clone();
                                self.set_value(operands[0], value)?;
                                self.state.jump_offset(1);
                            }
                            Some(TaskSlot::Failed(err)) => return Err(err.clone()),
                            Some(TaskSlot::Pending(_)) | Some(TaskSlot::Script(_)) => {
                                if self.current_task == Some(id) {
                                    return Err(RuntimeError::RangeError(
                                        "a script task cannot await itself".into(),
                                    ));
                                }
                                self.suspend_active(Some(id));
                                return Ok(ActiveStop::Suspended);
                            }
                            None => {
                                return Err(RuntimeError::internal(format!(
                                    "await on an unknown task: {id}"
                                )));
                            }
                        },
                        other => {
                            self.set_value(operands[0], other)?;
                            self.state.jump_offset(1);
                        }
                    }
                }
                _ => self.exec_instruction(&inst)?,
            }
        }
    }

    fn load_active_state(&mut self, state: State) {
        let placeholder = std::mem::replace(&mut self.state, state);
        debug_assert!(self.spare_state.is_none());
        self.spare_state = Some(placeholder);
    }

    fn take_active_state(&mut self) -> State {
        let placeholder = self
            .spare_state
            .take()
            .expect("active state placeholder missing");
        std::mem::replace(&mut self.state, placeholder)
    }

    fn suspend_active(&mut self, waiting_on: Option<TaskId>) {
        if let Some(task_id) = self.current_task.take() {
            let active = self.take_active_state();
            self.tasks.put_script_state(task_id, active, waiting_on);
        } else {
            let active = self.take_active_state();
            self.suspended_main = Some(active);
            self.main_waiting_on = waiting_on;
            self.main_ready = false;
        }
    }

    fn time_slice_active(&mut self) {
        if let Some(task_id) = self.current_task.take() {
            let active = self.take_active_state();
            self.tasks.put_script_state(task_id, active, None);
            self.ready_tasks.push_back(task_id);
        } else {
            let active = self.take_active_state();
            self.suspended_main = Some(active);
            self.main_waiting_on = None;
            self.main_ready = true;
        }
    }

    fn finish_script_active(&mut self) {
        let placeholder = self
            .spare_state
            .take()
            .expect("active state placeholder missing");
        let finished = std::mem::replace(&mut self.state, placeholder);
        drop(finished);
        self.current_task = None;
    }

    fn cancel_remaining_scripts(&mut self) {
        self.ready_tasks.clear();
        self.tasks.cancel_scripts();
        self.suspended_main = None;
        self.main_waiting_on = None;
    }

    fn wake_waiters(&mut self, target: TaskId) {
        if self.main_waiting_on == Some(target) {
            self.main_waiting_on = None;
            self.main_ready = true;
        }
        let waiting = self.tasks.waiting_scripts();
        for (task_id, waiting_on) in waiting {
            if waiting_on == target {
                self.tasks.set_script_waiting(task_id, None);
                self.ready_tasks.push_back(task_id);
            }
        }
    }

    fn waiting_targets(&self) -> std::collections::BTreeSet<TaskId> {
        let mut targets = std::collections::BTreeSet::new();
        if let Some(target) = self.main_waiting_on {
            targets.insert(target);
        }
        for (_, target) in self.tasks.waiting_scripts() {
            targets.insert(target);
        }
        targets
    }

    fn poll_waiting_host_tasks(&mut self, cx: &mut Context<'_>) -> bool {
        let targets = self.waiting_targets();
        let mut completed = Vec::new();

        for id in targets {
            let outcome = match self.tasks.get_mut(id) {
                Some(TaskSlot::Pending(future)) => match future.as_mut().poll(cx) {
                    Poll::Ready(Ok(value)) => Some(Ok(value)),
                    Poll::Ready(Err(err)) => Some(Err(err)),
                    Poll::Pending => None,
                },
                _ => None,
            };
            if let Some(result) = outcome {
                self.tasks.complete(id, result);
                completed.push(id);
            }
        }

        let mut woke_any = false;
        for id in completed {
            woke_any = true;
            self.wake_waiters(id);
        }
        woke_any
    }

    fn has_waiting_on_pending_host(&self) -> bool {
        self.waiting_targets()
            .iter()
            .any(|id| matches!(self.tasks.get(*id), Some(TaskSlot::Pending(_))))
    }

    /// 登记一个挂起的宿主 future，返回脚本侧的 promise 句柄。
    ///
    /// 宿主函数用它把「异步操作」交给脚本：脚本拿到句柄后 `await` 它，
    /// 引擎会在 future 就绪时恢复执行。
    pub fn spawn_task(
        &mut self,
        future: impl std::future::Future<Output = Result<Value, RuntimeError>> + Send + 'static,
    ) -> Value {
        Value::Promise(self.tasks.spawn(future))
    }

    /// 任务表（供宿主查询任务状态）。
    pub fn tasks(&self) -> &TaskTable {
        &self.tasks
    }

    /// 创建一个脚本任务并加入调度队列，返回可 `await` 的任务句柄。
    ///
    /// 脚本函数拥有独立执行上下文；native 可调用值会同步执行并包装成已完成任务。
    pub fn spawn_script_call(
        &mut self,
        callable: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let gc = match callable {
            Value::Object(gc) => gc,
            other => {
                return Err(RuntimeError::invalid_operation(
                    crate::bytecode::OperateKind::Call,
                    format!("value is not callable: {other:?}"),
                ));
            }
        };
        let script_id = {
            let borrowed = gc.borrow();
            match &*borrowed {
                Object::Function(func) => Some(func.id),
                Object::NativeFunction(_) => None,
                other => {
                    return Err(RuntimeError::invalid_operation(
                        crate::bytecode::OperateKind::Call,
                        format!("{} is not callable", other.type_name()),
                    ));
                }
            }
        };

        if let Some(func_id) = script_id {
            let entry =
                *self
                    .program
                    .symtab
                    .get(&func_id)
                    .ok_or_else(|| RuntimeError::SymbolNotFound {
                        name: format!("{func_id}"),
                    })?;
            let mut state = State::new();
            for arg in args.iter().rev() {
                state.push(arg.clone())?;
            }
            state.open_frame_with_closure(entry, Some(gc))?;
            let task_id = self.tasks.spawn_script(state);
            self.ready_tasks.push_back(task_id);
            return Ok(Value::Promise(task_id));
        }

        let native = {
            let borrowed = gc.borrow();
            match &*borrowed {
                Object::NativeFunction(nf) => nf.clone(),
                _ => unreachable!("function kind checked above"),
            }
        };
        let program = self.program.clone();
        let value = native.call(self, Value::Null, args, &program)?;
        if let Value::Promise(inner) = value {
            return Ok(Value::Promise(inner));
        }
        let task_id = self.tasks.spawn_ready(value);
        Ok(Value::Promise(task_id))
    }

    /// 把宿主注入的 owned / deferred 值物化到本 VM 的堆上（幂等）。
    fn ensure_prepared(&mut self) -> Result<(), RuntimeError> {
        if self.prepared {
            return Ok(());
        }
        // 先物化 owned 数据：每个 VM 拿到独立的一份脚本对象。
        let owned: Vec<(String, OwnedValue)> = self
            .env
            .symbols
            .iter()
            .filter_map(|(name, var)| match var {
                EnvVariable::Owned(value) => Some((name.clone(), value.clone())),
                _ => None,
            })
            .collect();
        for (name, value) in owned {
            let materialized = value.to_value(self)?;
            self.env.set_value(&name, materialized);
        }
        // 再调用延迟工厂（serde / host object 等）。
        let pending = self.env.take_deferred();
        for (name, deferred) in pending {
            let value = (deferred.factory())(self)?;
            self.env.set_value(&name, value);
        }
        self.prepared = true;
        Ok(())
    }

    /// 把一个值钉成根，直到返回的守卫被 drop。
    ///
    /// 宿主注册的异步函数若捕获了 `Value`，必须用它在 future 存活期间保住对象
    /// ——否则脚本在 `await` 之前继续执行时，GC 可能回收它。
    pub fn root(&self, value: &Value) -> Option<Root> {
        Root::new(value, Arc::clone(&self.roots))
    }

    /// 在堆上分配一个数组。
    pub fn new_array(&mut self, items: Vec<Value>) -> Value {
        let array = self
            .heap
            .alloc(Object::Array(ArrayObject::from_items(items)));
        Value::Object(array)
    }

    /// 在堆上分配一个映射。
    pub fn new_map(&mut self, entries: std::collections::BTreeMap<String, Value>) -> Value {
        let map = self
            .heap
            .alloc(Object::Map(MapObject::from_entries(entries)));
        Value::Object(map)
    }

    /// 在堆上分配一个元组。
    pub fn new_tuple(&mut self, items: Vec<Value>) -> Value {
        let tuple = self.heap.alloc(Object::Tuple(TupleObject::new(items)));
        Value::Object(tuple)
    }

    /// 在堆上分配一个 Lua 风格动态表。
    pub fn new_table(&mut self, entries: Vec<(Value, Value)>) -> Result<Value, RuntimeError> {
        let mut table = TableObject::new();
        for (key, value) in entries {
            table.set(&key, value)?;
        }
        let table = self.heap.alloc(Object::Table(table));
        Ok(Value::Object(table))
    }

    /// 在堆上分配一个结构体实例。
    pub fn new_struct(
        &mut self,
        type_name: Arc<str>,
        fields: std::collections::BTreeMap<String, Value>,
    ) -> Value {
        let mut object = StructObject::with_type(type_name);
        for (key, value) in fields {
            object.make_field(key, value);
        }
        let object = self.heap.alloc(Object::Struct(object));
        Value::Object(object)
    }

    /// 在堆上分配一个枚举变体实例。
    pub fn new_enum(&mut self, tag: Arc<str>, fields: Vec<Value>) -> Value {
        let object = self
            .heap
            .alloc(Object::Enum(EnumObject::new(tag, fields)));
        Value::Object(object)
    }

    /// 在堆上分配一个普通对象（属性映射）。
    pub fn new_object(&mut self, fields: std::collections::BTreeMap<String, Value>) -> Value {
        let mut ordinary = super::object::OrdinaryObject::new();
        for (key, value) in fields {
            ordinary.set_property(key, value);
        }
        let object = self.heap.alloc(Object::Ordinary(ordinary));
        Value::Object(object)
    }

    /// 在堆上分配一个宿主对象。
    pub fn new_host_object(&mut self, host: super::host::HostObject) -> Value {
        let object = self.heap.alloc(Object::Host(host));
        Value::Object(object)
    }

    /// 调用宿主对象上的方法。
    fn call_host_method(
        &mut self,
        receiver: Value,
        name: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let Value::Object(gc) = receiver else {
            return Err(RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::PropertyCall,
                format!("not callable: {receiver:?}"),
            ));
        };
        let mut obj = gc.borrow_mut();
        match &mut *obj {
            Object::Host(host) => host.call_method(name, args),
            other => Err(RuntimeError::MissingMethod {
                object: other.type_name().to_string(),
                method: name.to_string(),
            }),
        }
    }

    fn gc_collect(&mut self) {
        // VM 自身实现 Trace，作为根集合
        // 使用分离借用：heap 和其他字段分别借用
        let VM {
            state,
            heap,
            global_object,
            function_cache,
            env,
            tasks,
            roots,
            suspended_main,
            ..
        } = self;
        let mut roots_guard = VMRoots {
            state,
            global_object,
            function_cache,
            env,
            tasks,
            roots,
            suspended_main,
        };
        heap.collect(&mut roots_guard);
    }

    fn memory_pressure(&self) -> bool {
        self.memory_limit_bytes
            .map_or(false, |lim| self.heap.bytes_allocated() > lim)
    }

    /// 单条指令分派。
    ///
    /// 把会**回调脚本**的两类调用指令（`CallMethod`/`CallNative`）在进入
    /// `run_instruction` 之前分流到独立的小函数：`run_instruction` 的 match
    /// 很大，debug 构建下栈帧约 50KB；若内建方法回调脚本时它仍在栈上，
    /// 每层 `map`/`pcall` 重入都会占用约 50KB Rust 栈，2MB 线程只能撑几十层。
    /// 分流后重入链上不再有大栈帧，`MAX_NATIVE_CALL_DEPTH` 才有实用空间。
    fn exec_instruction(&mut self, inst: &Bytecode) -> Result<(), RuntimeError> {
        match inst.opcode {
            Opcode::CallMethod => {
                self.exec_call_method(&inst.operands)?;
                self.state.jump_offset(1);
                Ok(())
            }
            Opcode::CallNative => {
                self.exec_call_native(&inst.operands)?;
                self.state.jump_offset(1);
                Ok(())
            }
            _ => self.run_instruction(inst),
        }
    }

    fn run_instruction(&mut self, inst: &Bytecode) -> Result<(), RuntimeError> {
        let Bytecode { opcode, operands } = inst;

        match opcode {
            // Control Flow Instructions
            Opcode::Call => {
                let func = operands[0].as_immd();
                match self.program.symtab.get(&FunctionId::new(func as u32)) {
                    Some(location) => {
                        self.state.open_frame(*location)?;
                        return Ok(());
                    }
                    None => {
                        return Err(RuntimeError::SymbolNotFound {
                            name: format!("{func}"),
                        });
                    }
                }
            }
            Opcode::CallEx => match operands[0] {
                Operand::Symbol(sym) => match self.program.symtab.get(&FunctionId::new(sym)) {
                    Some(location) => {
                        self.state.open_frame(*location)?;
                        return Ok(());
                    }
                    None => {
                        return Err(RuntimeError::SymbolNotFound {
                            name: format!("{sym}"),
                        });
                    }
                },
                Operand::Register(_) | Operand::Stack(_) => {
                    let value = self.get_value(operands[0])?;
                    if let Value::Object(obj) = value {
                        // 先复制 FunctionId 并释放 borrow，再开帧：函数对象本身
                        // 作为闭包句柄绑定在新帧上，供 LoadCapture 读取。
                        let func_id = {
                            let borrowed = obj.borrow();
                            match &*borrowed {
                                Object::Function(func) => Some(func.id),
                                _ => None,
                            }
                        };
                        if let Some(func_id) = func_id {
                            match self.program.symtab.get(&func_id) {
                                Some(location) => {
                                    self.state.open_frame_with_closure(*location, Some(obj))?;
                                    return Ok(());
                                }
                                None => {
                                    return Err(RuntimeError::SymbolNotFound {
                                        name: format!("{func_id:?}"),
                                    });
                                }
                            }
                        }
                    }
                    return Err(RuntimeError::invalid_operand(operands[0]));
                }
                _ => return Err(RuntimeError::invalid_operand(operands[0])),
            },

            Opcode::Jump => {
                let offset = operands[0].as_immd();
                self.state.jump_offset(offset);
                return Ok(());
            }

            Opcode::BrIf => {
                let cond = self.get_value(operands[0])?;
                let offset = if cond.is_truthy() {
                    operands[1].as_immd()
                } else {
                    operands[2].as_immd()
                };
                self.state.jump_offset(offset);
                return Ok(());
            }

            // Stack and Register Manipulation
            Opcode::Mov => {
                let value = self.get_value(operands[1])?;
                match operands[0] {
                    Operand::Register(reg) => {
                        self.state.set_register(reg, value)?;
                    }
                    Operand::Stack(offset) => {
                        self.state.set_value_to_stack(offset, value)?;
                    }
                    op => return Err(RuntimeError::invalid_operand(op)),
                }
            }
            Opcode::Push => {
                let value = self.get_value(operands[0])?;
                self.state.push(value)?;
            }
            Opcode::Pop => {
                let value = self.state.pop()?;
                self.set_value(operands[0], value)?;
            }

            Opcode::AddC => match (operands[0], operands[1]) {
                (Operand::Register(Register::Rsp), Operand::Register(Register::Rsp)) => {
                    let next = self.state.rsp() as isize + operands[2].as_immd();
                    if next < 0 || next as usize > STACK_MAX {
                        return Err(RuntimeError::StackOverflow);
                    }
                    *self.state.rsp_mut() = next as usize;
                }
                _ => {
                    return Err(RuntimeError::internal(format!(
                        "unsupported instruction: {inst:?}"
                    )));
                }
            },
            Opcode::SubC => match (operands[0], operands[1]) {
                (Operand::Register(Register::Rsp), Operand::Register(Register::Rsp)) => {
                    let next = self.state.rsp() as isize - operands[2].as_immd();
                    if next < 0 || next as usize > STACK_MAX {
                        return Err(RuntimeError::StackOverflow);
                    }
                    *self.state.rsp_mut() = next as usize;
                }
                _ => {
                    return Err(RuntimeError::internal(format!(
                        "unsupported instruction: {inst:?}"
                    )));
                }
            },

            // Arithmetic Operations
            Opcode::Addx => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let value = self.add_values(lhs, rhs)?;
                self.set_value(operands[0], value)?;
            }
            Opcode::Subx => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let value = self.sub_values(lhs, rhs)?;
                self.set_value(operands[0], value)?;
            }
            Opcode::Mulx => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let value = self.mul_values(lhs, rhs)?;
                self.set_value(operands[0], value)?;
            }
            Opcode::Divx => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let value = self.div_values(lhs, rhs)?;
                self.set_value(operands[0], value)?;
            }
            Opcode::Remx => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let value = self.rem_values(lhs, rhs)?;
                self.set_value(operands[0], value)?;
            }

            // Logical Operations
            Opcode::Not => {
                let value = self.get_value(operands[1])?;
                self.set_value(operands[0], Value::Bool(!value.is_truthy()))?;
            }
            Opcode::Neg => {
                let value = self.get_value(operands[1])?;
                let value = self.negate_value(value)?;
                self.set_value(operands[0], value)?;
            }
            Opcode::Len => {
                let value = self.get_value(operands[1])?;
                let len = value.len()?;
                self.set_value(operands[0], Value::Int(len))?;
            }
            Opcode::And => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let value = Value::Bool(lhs.is_truthy() && rhs.is_truthy());
                self.set_value(operands[0], value)?;
            }
            Opcode::Or => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let value = Value::Bool(lhs.is_truthy() || rhs.is_truthy());
                self.set_value(operands[0], value)?;
            }

            // Comparison Operations
            Opcode::Greater => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let ordering = self.compare_values(lhs, rhs)?;
                self.set_value(
                    operands[0],
                    Value::Bool(ordering == std::cmp::Ordering::Greater),
                )?;
            }
            Opcode::GreaterEqual => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let ordering = self.compare_values(lhs, rhs)?;
                self.set_value(
                    operands[0],
                    Value::Bool(
                        ordering == std::cmp::Ordering::Greater
                            || ordering == std::cmp::Ordering::Equal,
                    ),
                )?;
            }
            Opcode::Less => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let ordering = self.compare_values(lhs, rhs)?;
                self.set_value(
                    operands[0],
                    Value::Bool(ordering == std::cmp::Ordering::Less),
                )?;
            }
            Opcode::LessEqual => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let ordering = self.compare_values(lhs, rhs)?;
                self.set_value(
                    operands[0],
                    Value::Bool(
                        ordering == std::cmp::Ordering::Less
                            || ordering == std::cmp::Ordering::Equal,
                    ),
                )?;
            }
            Opcode::Equal => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let eq = self.equal_values(lhs, rhs)?;
                self.set_value(operands[0], Value::Bool(eq))?;
            }
            Opcode::NotEqual => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let eq = self.equal_values(lhs, rhs)?;
                self.set_value(operands[0], Value::Bool(!eq))?;
            }

            // Load Instructions
            Opcode::LoadConst => {
                let const_index = operands[1].as_immd();
                let value = Value::from_constant(
                    &self.program.constants[const_index as usize],
                    &mut self.heap,
                );
                self.set_value(operands[0], value)?;
            }

            Opcode::LoadEnv => {
                let name = operands[1].as_immd();
                let name = &self.program.constants[name as usize];
                match name {
                    Constant::String(name) => match self.env.get(name.as_str()) {
                        Some(EnvVariable::Value(value)) => {
                            self.set_value(operands[0], value.clone())?;
                        }
                        Some(EnvVariable::Owned(_)) => {
                            return Err(RuntimeError::internal(
                                "host owned value was not materialized before execution",
                            ));
                        }
                        Some(EnvVariable::Function(function)) => {
                            let nf_obj = function.clone();
                            let nf_gc = self.heap.alloc(Object::NativeFunction(nf_obj));
                            self.set_value(operands[0], Value::Object(nf_gc))?;
                        }
                        // 延迟值在 VM 启动时已经物化；走到这里说明环境被改过了。
                        Some(EnvVariable::Deferred(_)) => {
                            return Err(RuntimeError::internal(
                                "host value was not materialized before execution",
                            ));
                        }
                        None => {
                            return Err(RuntimeError::internal("undefined variable"));
                        }
                    },
                };
            }

            Opcode::LoadCapture => {
                let index = operands[1].as_immd();
                if index < 0 {
                    return Err(RuntimeError::internal("negative capture index"));
                }
                let closure = self.state.current_closure().ok_or_else(|| {
                    RuntimeError::internal("load_capture outside a closure frame")
                })?;
                let value = {
                    let borrowed = closure.borrow();
                    let Object::Function(func) = &*borrowed else {
                        return Err(RuntimeError::internal(
                            "closure frame is not a function object",
                        ));
                    };
                    func.closure
                        .get(index as usize)
                        .cloned()
                        .ok_or_else(|| RuntimeError::internal("capture index out of bounds"))?
                };
                self.set_value(operands[0], value)?;
            }

            Opcode::LoadCurrentClosure => {
                let closure = self.state.current_closure().ok_or_else(|| {
                    RuntimeError::internal("load_current_closure outside a closure frame")
                })?;
                self.set_value(operands[0], Value::Object(closure))?;
            }

            Opcode::MakeFuncObj => {
                let func_id = FunctionId::new(operands[1].as_immd() as u32);
                let count = operands[2].as_immd();
                if count < 0 {
                    return Err(RuntimeError::internal("negative capture count"));
                }
                let mut closure = Vec::with_capacity(count as usize);
                for _ in 0..count {
                    closure.push(self.state.pop()?);
                }
                closure.reverse();
                let function = super::object::FunctionObject::with_closure(func_id, closure);
                let gc = self.heap.alloc(Object::Function(function));
                self.set_value(operands[0], Value::Object(gc))?;
            }

            // Collection / Structural Operations
            Opcode::MakeArray => {
                let array = self
                    .heap
                    .alloc(Object::Array(super::object::ArrayObject::new()));
                self.set_value(operands[0], Value::Object(array))?;
            }

            Opcode::ArrayPush => {
                let array_val = self.get_value(operands[0])?;
                let value = self.get_value(operands[1])?;
                if let Value::Object(array_obj) = array_val {
                    if let Object::Array(arr) = &mut *array_obj.borrow_mut() {
                        arr.push(value);
                    } else {
                        return Err(RuntimeError::invalid_type::<super::object::ArrayObject>(
                            &array_val,
                        ));
                    }
                } else {
                    return Err(RuntimeError::invalid_operand(operands[0]));
                }
            }

            Opcode::MakeMap => {
                let map = self
                    .heap
                    .alloc(Object::Map(super::object::MapObject::new()));
                self.set_value(operands[0], Value::Object(map))?;
            }

            Opcode::MakeTable => {
                let table = self
                    .heap
                    .alloc(Object::Table(super::object::TableObject::new()));
                self.set_value(operands[0], Value::Object(table))?;
            }

            Opcode::MakeSlice => {
                let object = self.get_value(operands[1])?;
                let range = self.get_value(operands[2])?;
                let slice = object.make_slice(range)?;
                self.set_value(operands[0], slice)?;
            }

            Opcode::MakeStruct => {
                let name = self.load_string(operands[1])?;
                let struct_obj = self
                    .heap
                    .alloc(Object::Struct(super::object::StructObject::with_type(name)));
                self.set_value(operands[0], Value::Object(struct_obj))?;
            }

            Opcode::MakeStructField => {
                let struct_val = self.get_value(operands[0])?;
                let field_value = self.get_value(operands[2])?;
                let field_name = self.load_string(operands[1])?;
                if let Value::Object(struct_obj) = struct_val {
                    if let Object::Struct(st) = &mut *struct_obj.borrow_mut() {
                        st.make_field(field_name.to_string(), field_value);
                    } else {
                        return Err(RuntimeError::invalid_type::<super::object::StructObject>(
                            &struct_val,
                        ));
                    }
                } else {
                    return Err(RuntimeError::invalid_operand(operands[0]));
                }
            }

            Opcode::MakeEnum => {
                let tag = self.load_string(operands[1])?;
                let count = operands[2].as_immd();
                if count < 0 {
                    return Err(RuntimeError::internal("negative enum field count"));
                }
                let mut fields = Vec::with_capacity(count as usize);
                for _ in 0..count {
                    fields.push(self.state.pop()?);
                }
                let enum_obj = self
                    .heap
                    .alloc(Object::Enum(super::object::EnumObject::new(tag, fields)));
                self.set_value(operands[0], Value::Object(enum_obj))?;
            }

            Opcode::TypeTag => {
                let value = self.get_value(operands[1])?;
                let tag: Arc<str> = match value {
                    Value::Object(obj) => match &*obj.borrow() {
                        Object::Struct(st) => st.type_name_arc(),
                        Object::Enum(en) => en.tag_arc(),
                        _ => Arc::from(""),
                    },
                    _ => Arc::from(""),
                };
                self.set_value(operands[0], Value::String(tag))?;
            }

            Opcode::EnumField => {
                let index = operands[2].as_immd();
                if index < 0 {
                    return Err(RuntimeError::internal("negative enum field index"));
                }
                let value = self.get_value(operands[1])?;
                let field = match value {
                    Value::Object(obj) => match &*obj.borrow() {
                        Object::Enum(en) => en.get_field(index as usize),
                        _ => None,
                    },
                    _ => None,
                };
                let field = field.ok_or_else(|| {
                    RuntimeError::invalid_operation(
                        crate::bytecode::OperateKind::IndexGet,
                        format!("enum field {index} is not available"),
                    )
                })?;
                self.set_value(operands[0], field)?;
            }

            Opcode::Trap => {
                let message = self.load_string(operands[0])?;
                return Err(RuntimeError::MatchError(message.to_string()));
            }

            Opcode::IndexSet => {
                let mut object = self.get_value(operands[0])?;
                let index = self.get_value(operands[1])?;
                let value = self.get_value(operands[2])?;
                object.index_set(&index, value)?;
            }

            Opcode::IndexGet => {
                let object = self.get_value(operands[1])?;
                let index = self.get_value(operands[2])?;
                let value = object.index_get(&index)?;
                self.set_value(operands[0], value)?;
            }

            Opcode::PropGet => {
                let object = self.get_value(operands[1])?;
                let prop = self.load_string(operands[2])?;
                let value = object.property_get(&prop)?;
                self.set_value(operands[0], value)?;
            }
            Opcode::PropSet => {
                let mut object = self.get_value(operands[0])?;
                let prop = self.load_string(operands[1])?;
                let value = self.get_value(operands[2])?;
                object.property_set(&prop, value)?;
            }

            // Range Operations
            Opcode::Range => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let range = Range::new(lhs, rhs)?;
                let range_obj = self.heap.alloc(Object::Range(range));
                self.set_value(operands[0], Value::Object(range_obj))?;
            }
            Opcode::RangeInclusive => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let range = Range::inclusive(lhs, rhs)?;
                let range_obj = self.heap.alloc(Object::Range(range));
                self.set_value(operands[0], Value::Object(range_obj))?;
            }
            Opcode::RangeFull => {
                let range = Range::range_full();
                let range_obj = self.heap.alloc(Object::Range(range));
                self.set_value(operands[0], Value::Object(range_obj))?;
            }
            Opcode::RangeFrom => {
                let lhs = self.get_value(operands[1])?;
                let range = Range::range_from(lhs)?;
                let range_obj = self.heap.alloc(Object::Range(range));
                self.set_value(operands[0], Value::Object(range_obj))?;
            }
            Opcode::RangeTo => {
                let lhs = self.get_value(operands[1])?;
                let range = Range::range_to(lhs)?;
                let range_obj = self.heap.alloc(Object::Range(range));
                self.set_value(operands[0], Value::Object(range_obj))?;
            }
            Opcode::RangeToInclusive => {
                let lhs = self.get_value(operands[1])?;
                let range = Range::range_to_inclusive(lhs)?;
                let range_obj = self.heap.alloc(Object::Range(range));
                self.set_value(operands[0], Value::Object(range_obj))?;
            }

            // Iteration Support
            Opcode::MakeIter => {
                let obj = self.get_value(operands[1])?;
                let iter = obj.make_iterator()?;
                let enum_obj = self.heap.alloc(Object::Enumerator(Enumerator::new(iter)));
                self.set_value(operands[0], Value::Object(enum_obj))?;
            }

            Opcode::IterNext => {
                let iterator = self.get_value(operands[2])?;
                if let Value::Object(enum_obj) = iterator {
                    if let Object::Enumerator(enum_) = &mut *enum_obj.borrow_mut() {
                        let (next, has_next) = match enum_.next() {
                            Some(next) => (next, true),
                            None => (Value::Null, false),
                        };
                        self.set_value(operands[0], next)?;
                        self.set_value(operands[1], Value::Bool(has_next))?;
                    } else {
                        return Err(RuntimeError::invalid_type::<Enumerator>(&iterator));
                    }
                } else {
                    return Err(RuntimeError::invalid_type::<Enumerator>(&iterator));
                }
            }

            // Object Method Call
            Opcode::CallMethod => self.exec_call_method(operands)?,

            // Native method call
            Opcode::CallNative => self.exec_call_native(operands)?,

            opcode => {
                return Err(RuntimeError::internal(format!(
                    "unsupported opcode: {opcode:?}"
                )));
            }
        }

        self.state.jump_offset(1);
        Ok(())
    }

    /// 执行 `CallMethod` 的调用动作（不推进 pc，由调用方推进）。
    fn exec_call_method(&mut self, operands: &[Operand; 3]) -> Result<(), RuntimeError> {
        let object = self.get_value(operands[0])?;
        // 方法键：非负是内建方法 id（零名字分派），负数是宿主方法
        // （编码的是常量池下标的补码）。
        let method_key = operands[1].as_immd();
        let arg_count = operands[2].as_immd() as usize;
        // 从栈上取实参（按 rsp-1-i 逆序入栈，这里按顺序读回）。
        let mut args = Vec::with_capacity(arg_count);
        for i in 0..arg_count {
            let arg = self.state.call_arg(i, arg_count)?;
            args.push(arg);
        }

        let ret = if method_key >= 0 {
            let index = method_key as usize;
            if index >= builtin::BUILTIN_METHODS.len() {
                return Err(RuntimeError::internal(format!(
                    "invalid builtin method id {method_key}"
                )));
            }
            let spec = builtin::BUILTIN_METHODS[index].spec;
            // NativeSpec 零名字分派：直接取静态入口。
            let program = self.program.clone();
            (spec.call)(self, object, &args, &program)?
        } else {
            // 宿主方法：按名字在**接收者**的方法表里找。
            let const_index = (-(method_key + 1)) as usize;
            let name = self.load_string(Operand::new_immd(const_index as isize))?;
            self.call_host_method(object, &name, &args)?
        };
        self.state.set_register(RETURN_REGISTER, ret)?;
        Ok(())
    }

    /// 执行 `CallNative` 的调用动作（不推进 pc，由调用方推进）。
    fn exec_call_native(&mut self, operands: &[Operand; 3]) -> Result<(), RuntimeError> {
        let func = self.get_value(operands[0])?;
        let arg_count = operands[1].as_immd() as usize;
        let Value::Object(native_obj) = func else {
            return Err(RuntimeError::invalid_operand(operands[0]));
        };
        let mut args = Vec::with_capacity(arg_count);
        for i in 0..arg_count {
            let arg = self.state.call_arg(i, arg_count)?;
            args.push(arg);
        }
        let ret = {
            let obj = native_obj.borrow();
            if let Object::NativeFunction(nf) = &*obj {
                // NativeSpec 零名字分派：直接调用 spec.call
                let program = self.program.clone();
                nf.call(self, Value::Null, &args, &program)?
            } else {
                return Err(RuntimeError::invalid_operand(operands[0]));
            }
        };
        self.state.set_register(RETURN_REGISTER, ret)?;
        Ok(())
    }

    fn get_value(&mut self, operand: Operand) -> Result<Value, RuntimeError> {
        match operand {
            Operand::Primitive(primitive) => Ok(Value::from_primitive(primitive)),
            Operand::Register(reg) => self.state.get_register(reg),
            Operand::Stack(offset) => self.state.get_value_from_stack(offset),
            Operand::Immd(immd) => Ok(Value::Int(immd as i64)),
            Operand::Symbol(symbol) => {
                let func_id = FunctionId::new(symbol);
                if let Some(cached) = self.function_cache.get(&func_id) {
                    return Ok(Value::Object(*cached));
                }
                let gc = self
                    .heap
                    .alloc(Object::Function(super::object::FunctionObject::new(func_id)));
                self.function_cache.insert(func_id, gc);
                Ok(Value::Object(gc))
            }
        }
    }

    fn set_value(&mut self, operand: Operand, value: Value) -> Result<(), RuntimeError> {
        match operand {
            Operand::Register(reg) => self.state.set_register(reg, value),
            Operand::Stack(offset) => self.state.set_value_to_stack(offset, value),
            op => Err(RuntimeError::invalid_operand(op)),
        }
    }

    fn load_string(&self, operand: Operand) -> Result<Arc<str>, RuntimeError> {
        let const_id = operand.as_immd();
        let name = &self.program.constants[const_id as usize];
        match name {
            Constant::String(name) => Ok(Arc::from(name.as_str())),
        }
    }

    // 值运算辅助方法（委托给 Object）
    fn add_values(&self, lhs: Value, rhs: Value) -> Result<Value, RuntimeError> {
        match (&lhs, &rhs) {
            (Value::Int(a), Value::Int(b)) => Ok(Value::Int(a.saturating_add(*b))),
            (Value::Float(a), Value::Float(b)) => Ok(Value::Float(a + b)),
            (Value::Int(a), Value::Float(b)) => Ok(Value::Float(*a as f64 + b)),
            (Value::Float(a), Value::Int(b)) => Ok(Value::Float(a + *b as f64)),
            (Value::String(a), Value::String(b)) => Ok(Value::String(Arc::from(format!("{a}{b}")))),
            (Value::String(a), Value::Int(b)) => Ok(Value::String(Arc::from(format!("{a}{b}")))),
            (Value::String(a), Value::Float(b)) => Ok(Value::String(Arc::from(format!("{a}{b}")))),
            (Value::Object(obj), _) => obj.borrow().add(&rhs),
            _ => Err(RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::Add,
                format!("lhs: {lhs:?}, rhs: {rhs:?}"),
            )),
        }
    }

    fn sub_values(&self, lhs: Value, rhs: Value) -> Result<Value, RuntimeError> {
        match (&lhs, &rhs) {
            (Value::Int(a), Value::Int(b)) => Ok(Value::Int(a.saturating_sub(*b))),
            (Value::Float(a), Value::Float(b)) => Ok(Value::Float(a - b)),
            (Value::Int(a), Value::Float(b)) => Ok(Value::Float(*a as f64 - b)),
            (Value::Float(a), Value::Int(b)) => Ok(Value::Float(a - *b as f64)),
            (Value::Object(obj), _) => obj.borrow().sub(&rhs),
            _ => Err(RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::Subtract,
                format!("lhs: {lhs:?}, rhs: {rhs:?}"),
            )),
        }
    }

    fn mul_values(&self, lhs: Value, rhs: Value) -> Result<Value, RuntimeError> {
        match (&lhs, &rhs) {
            (Value::Int(a), Value::Int(b)) => Ok(Value::Int(a.saturating_mul(*b))),
            (Value::Float(a), Value::Float(b)) => Ok(Value::Float(a * b)),
            (Value::Int(a), Value::Float(b)) => Ok(Value::Float(*a as f64 * b)),
            (Value::Float(a), Value::Int(b)) => Ok(Value::Float(a * *b as f64)),
            (Value::Object(obj), _) => obj.borrow().mul(&rhs),
            _ => Err(RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::Multiply,
                format!("lhs: {lhs:?}, rhs: {rhs:?}"),
            )),
        }
    }

    fn div_values(&self, lhs: Value, rhs: Value) -> Result<Value, RuntimeError> {
        match (&lhs, &rhs) {
            (Value::Int(a), Value::Int(b)) => match a.checked_div(*b) {
                Some(value) => Ok(Value::Int(value)),
                None => Err(RuntimeError::Overflow),
            },
            (Value::Float(a), Value::Float(b)) => Ok(Value::Float(a / b)),
            (Value::Int(a), Value::Float(b)) => Ok(Value::Float(*a as f64 / b)),
            (Value::Float(a), Value::Int(b)) => Ok(Value::Float(a / *b as f64)),
            (Value::Object(obj), _) => obj.borrow().div(&rhs),
            _ => Err(RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::Divide,
                format!("lhs: {lhs:?}, rhs: {rhs:?}"),
            )),
        }
    }

    fn rem_values(&self, lhs: Value, rhs: Value) -> Result<Value, RuntimeError> {
        match (&lhs, &rhs) {
            (Value::Int(a), Value::Int(b)) => match a.checked_rem(*b) {
                Some(value) => Ok(Value::Int(value)),
                None => Err(RuntimeError::Overflow),
            },
            (Value::Float(a), Value::Float(b)) => Ok(Value::Float(a % b)),
            (Value::Object(obj), _) => obj.borrow().rem(&rhs),
            _ => Err(RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::Remainder,
                format!("lhs: {lhs:?}, rhs: {rhs:?}"),
            )),
        }
    }

    /// 数值取负。`Not` 走独立的 truthiness 分支，不再共用这个实现。
    fn negate_value(&self, value: Value) -> Result<Value, RuntimeError> {
        match value {
            Value::Int(i) => Ok(Value::Int(i.saturating_neg())),
            Value::Float(f) => Ok(Value::Float(-f)),
            Value::Object(obj) => obj.borrow().negate(),
            _ => Err(RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::Negate,
                format!("rhs: {value:?}"),
            )),
        }
    }

    fn compare_values(&self, lhs: Value, rhs: Value) -> Result<std::cmp::Ordering, RuntimeError> {
        match (&lhs, &rhs) {
            (Value::Int(a), Value::Int(b)) => Ok(a.cmp(b)),
            (Value::Float(a), Value::Float(b)) => {
                a.partial_cmp(b).ok_or(RuntimeError::invalid_operation(
                    crate::bytecode::OperateKind::Compare,
                    format!("cannot compare NaN"),
                ))
            }
            (Value::Int(a), Value::Float(b)) => {
                (*a as f64)
                    .partial_cmp(b)
                    .ok_or(RuntimeError::invalid_operation(
                        crate::bytecode::OperateKind::Compare,
                        format!("cannot compare NaN"),
                    ))
            }
            (Value::Float(a), Value::Int(b)) => {
                a.partial_cmp(&(*b as f64))
                    .ok_or(RuntimeError::invalid_operation(
                        crate::bytecode::OperateKind::Compare,
                        format!("cannot compare NaN"),
                    ))
            }
            (Value::String(a), Value::String(b)) => Ok(a.as_ref().cmp(b.as_ref())),
            (Value::Object(obj), _) => obj.borrow().compare(&rhs),
            _ => Err(RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::Compare,
                format!("lhs: {lhs:?}, rhs: {rhs:?}"),
            )),
        }
    }

    fn equal_values(&self, lhs: Value, rhs: Value) -> Result<bool, RuntimeError> {
        match (&lhs, &rhs) {
            (Value::Null, Value::Null) => Ok(true),
            (Value::Bool(a), Value::Bool(b)) => Ok(a == b),
            (Value::Int(a), Value::Int(b)) => Ok(a == b),
            (Value::Float(a), Value::Float(b)) => Ok(a == b),
            (Value::Char(a), Value::Char(b)) => Ok(a == b),
            (Value::String(a), Value::String(b)) => Ok(a == b),
            (Value::Object(a), Value::Object(b)) => {
                if Gc::ptr_eq(a, b) {
                    return Ok(true);
                }
                let pair: Option<(Arc<str>, Vec<Value>, Arc<str>, Vec<Value>)> = {
                    let left = a.borrow();
                    let right = b.borrow();
                    match (&*left, &*right) {
                        (Object::Enum(left), Object::Enum(right)) => Some((
                            left.tag_arc(),
                            left.fields().to_vec(),
                            right.tag_arc(),
                            right.fields().to_vec(),
                        )),
                        _ => None,
                    }
                };
                let Some((left_tag, left_fields, right_tag, right_fields)) = pair else {
                    return Ok(false);
                };
                if left_tag != right_tag || left_fields.len() != right_fields.len() {
                    return Ok(false);
                }
                for (left, right) in left_fields.into_iter().zip(right_fields) {
                    if !self.equal_values(left, right)? {
                        return Ok(false);
                    }
                }
                Ok(true)
            }
            (Value::Object(obj), _) => obj
                .borrow()
                .equal(&rhs)
                .map(|v| v.as_bool().unwrap_or(false)),
            _ => Ok(false),
        }
    }
}

/// VM 根集合，用于 GC 追踪。
struct VMRoots<'a> {
    state: &'a mut State,
    global_object: &'a mut Gc<Object>,
    function_cache: &'a BTreeMap<FunctionId, Gc<Object>>,
    env: &'a Environment,
    tasks: &'a TaskTable,
    roots: &'a RootStack,
    suspended_main: &'a Option<State>,
}

impl Trace for VMRoots<'_> {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        self.state.trace_into(worklist);
        if let Some(state) = self.suspended_main {
            state.trace_into(worklist);
        }
        self.tasks.trace_suspended_states(worklist);
        // 全局对象
        self.global_object.trace(worklist);
        for gc in self.function_cache.values() {
            gc.trace(worklist);
        }
        // 环境变量
        for var in self.env.symbols.values() {
            if let EnvVariable::Value(v) = var {
                if let Value::Object(gc) = v {
                    gc.trace(worklist);
                }
            }
        }
        // 已完成任务里存放的结果值：它们可能持有 Gc 句柄，必须是根。
        for value in self.tasks.ready_values() {
            if let Value::Object(gc) = value {
                gc.trace(worklist);
            }
        }
        // 宿主异步函数用 `VM::root` 钉住的对象。
        {
            let guard = self
                .roots
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner());
            for gc in guard.iter() {
                gc.trace(worklist);
            }
        }
    }
}

/// 帧元数据：返回地址与帧窗口。
#[derive(Debug, Clone, Copy)]
struct Frame {
    return_pc: usize,
    /// 开帧时的 rsp：既是被调帧的 rbp，也是退帧时 rsp 的回退点。
    base: usize,
    /// 当前帧绑定的闭包对象（普通函数调用为 None）。
    /// 捕获值由 FunctionObject::closure 持有并参与 GC trace。
    closure: Option<Gc<Object>>,
}

/// State
/// note: the stack is from bottom to top
#[derive(Debug)]
pub struct State {
    /// 数据栈：值、实参、局部槽、寄存器备份统一存放。
    ///
    /// **放在堆上**（`Box<[Value]>` 而不是 `[Value; STACK_MAX]`）：这个数组有
    /// 4095 个 `Value`，内联进 `State` 意味着 `VM` 有 ~100KB 大小——每移动一次
    /// VM（`VM::new` 的返回值、`Script::build_vm`、异步 future 的状态机……）
    /// 都要在栈上拷贝这么多，直接把 tokio 工作线程的 2MB 栈撑爆。
    pub data_stack: Box<[Value]>,
    /// 16 个通用寄存器（R0..R15）；Rsp/Rbp 是栈寻址伪寄存器，不在寄存器文件里。
    pub registers: [Value; 16],
    frames: Vec<Frame>,
    pub rsp: usize,
    pub rbp: usize,
    pub pc: usize,
}

impl Default for State {
    fn default() -> Self {
        Self::new()
    }
}

impl State {
    pub fn new() -> Self {
        Self {
            // 用 `vec!` 而不是 `[Value::Null; STACK_MAX]`：前者直接在堆上建数组，
            // 后者会先在栈上建好再搬进 Box。
            data_stack: vec![Value::Null; STACK_MAX].into_boxed_slice(),
            registers: std::array::from_fn(|_| Value::Null),
            frames: Vec::new(),
            rsp: 0,
            rbp: 0,
            pc: 0,
        }
    }

    /// 把执行上下文中的 GC 根（数据栈/寄存器/闭包帧）加入 worklist。
    pub(crate) fn trace_into(&self, worklist: &mut Vec<Gc<Object>>) {
        let end = self.rsp.min(STACK_MAX);
        for value in &self.data_stack[..end] {
            if let Value::Object(gc) = value {
                gc.trace(worklist);
            }
        }
        for reg in &self.registers {
            if let Value::Object(gc) = reg {
                gc.trace(worklist);
            }
        }
        for frame in &self.frames {
            if let Some(gc) = frame.closure {
                gc.trace(worklist);
            }
        }
    }

    pub fn jump(&mut self, offset: usize) {
        self.pc = offset;
    }

    pub fn jump_offset(&mut self, offset: isize) {
        self.pc = (self.pc as isize + offset) as usize;
    }

    pub fn rsp(&self) -> usize {
        self.rsp
    }

    pub fn rsp_mut(&mut self) -> &mut usize {
        &mut self.rsp
    }

    /// 开帧：保存返回地址与帧基址，rbp 指向参数顶（= 当前 rsp）。
    /// 之后 callee 的 AddC 只推进 rsp，局部槽落在 `[rbp+slot]`。
    pub fn open_frame(&mut self, callee_pc: usize) -> Result<(), RuntimeError> {
        self.open_frame_with_closure(callee_pc, None)
    }

    /// 开帧并绑定闭包；`LoadCapture` 从当前帧的这个对象读取捕获值。
    pub fn open_frame_with_closure(
        &mut self,
        callee_pc: usize,
        closure: Option<Gc<Object>>,
    ) -> Result<(), RuntimeError> {
        if self.frames.len() >= STACK_MAX {
            return Err(RuntimeError::StackOverflow);
        }
        self.frames.push(Frame {
            return_pc: self.pc + 1,
            base: self.rsp,
            closure,
        });
        self.rbp = self.rsp;
        self.jump(callee_pc);
        Ok(())
    }

    pub fn current_closure(&self) -> Option<Gc<Object>> {
        self.frames.last().and_then(|frame| frame.closure)
    }

    /// 收帧：一次回退 rsp/rbp 并恢复 pc；返回 false 表示已是最外层。
    pub fn close_frame(&mut self) -> bool {
        match self.frames.pop() {
            Some(frame) => {
                // rsp 回到参数顶（丢弃 callee 的 AddC 局部帧），调用方随后
                // 用 SubC 清参数、Pop 恢复备份寄存器。
                self.rsp = frame.base;
                self.rbp = self.frames.last().map(|f| f.base).unwrap_or(0);
                self.jump(frame.return_pc);
                true
            }
            None => false,
        }
    }

    /// 实参按逆序压栈，arg0 最后入栈：`arg[i]` 位于 `rsp - 1 - i`
    /// （等价于旧实现建帧后的 `[rbp - (i+1)]`）。
    pub fn call_arg(&self, index: usize, argc: usize) -> Result<Value, RuntimeError> {
        if index >= argc {
            return Err(RuntimeError::internal("argument index out of range"));
        }
        let Some(pos) = self.rsp.checked_sub(index + 1) else {
            return Err(RuntimeError::StackOverflow);
        };
        if pos >= STACK_MAX {
            return Err(RuntimeError::StackOverflow);
        }
        Ok(self.data_stack[pos].clone())
    }

    pub fn get_register(&self, reg: Register) -> Result<Value, RuntimeError> {
        match reg {
            Register::Rsp => Err(RuntimeError::InvalidRegisterAccess(reg)),
            Register::Rbp => Err(RuntimeError::InvalidRegisterAccess(reg)),
            _ => {
                let index = reg.as_usize();
                if index >= self.registers.len() {
                    return Err(RuntimeError::InvalidRegisterAccess(reg));
                }
                Ok(self.registers[index].clone())
            }
        }
    }

    pub fn set_register(&mut self, reg: Register, value: Value) -> Result<(), RuntimeError> {
        match reg {
            Register::Rsp => Err(RuntimeError::InvalidRegisterAccess(reg)),
            Register::Rbp => Err(RuntimeError::InvalidRegisterAccess(reg)),
            _ => {
                let index = reg.as_usize();
                if index >= self.registers.len() {
                    return Err(RuntimeError::InvalidRegisterAccess(reg));
                }
                self.registers[index] = value;
                Ok(())
            }
        }
    }

    pub fn push(&mut self, value: Value) -> Result<(), RuntimeError> {
        if self.rsp >= STACK_MAX {
            return Err(RuntimeError::StackOverflow);
        }
        self.data_stack[self.rsp] = value;
        self.rsp += 1;
        Ok(())
    }

    pub fn pop(&mut self) -> Result<Value, RuntimeError> {
        if self.rsp == 0 {
            return Err(RuntimeError::StackOverflow);
        }
        self.rsp -= 1;
        Ok(self.data_stack[self.rsp].clone())
    }

    pub fn get_value_from_stack(&self, offset: isize) -> Result<Value, RuntimeError> {
        let index = self.rbp as isize + offset;
        if index < 0 || index as usize >= STACK_MAX {
            return Err(RuntimeError::StackOverflow);
        }
        Ok(self.data_stack[index as usize].clone())
    }

    pub fn set_value_to_stack(&mut self, offset: isize, value: Value) -> Result<(), RuntimeError> {
        let index = self.rbp as isize + offset;
        if index < 0 || index as usize >= STACK_MAX {
            return Err(RuntimeError::StackOverflow);
        }
        self.data_stack[index as usize] = value;
        Ok(())
    }
}

impl fmt::Display for State {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(
            f,
            "VM: rsp: {}, rbp: {}, frames: {}, pc: {}",
            self.rsp,
            self.rbp,
            self.frames.len(),
            self.pc
        )?;
        let end = self.rsp.min(STACK_MAX);
        writeln!(f, "Data Stack: {:?}", &self.data_stack[0..end])?;
        writeln!(f, "=== Registers ===")?;
        for chunk in self.registers.chunks(8) {
            let start = chunk.as_ptr() as usize - self.registers.as_ptr() as usize;
            let start_idx = start / std::mem::size_of::<Value>();
            for offset in 0..chunk.len() {
                write!(f, "r{:<3} ", start_idx + offset)?;
            }
            writeln!(f)?;
            for reg in chunk {
                write!(f, "{:<15} ", reg)?;
            }
            writeln!(f)?;
        }
        Ok(())
    }
}

#[cfg(test)]
mod state_tests {
    use super::*;

    #[test]
    fn register_file_is_sixteen_general_registers() {
        let mut state = State::new();
        assert_eq!(state.registers.len(), 16);
        assert_eq!(RETURN_REGISTER, Register::R0);
        assert!(matches!(
            state.get_register(Register::Rsp),
            Err(RuntimeError::InvalidRegisterAccess(_))
        ));
        assert!(matches!(
            state.set_register(Register::Rbp, Value::Null),
            Err(RuntimeError::InvalidRegisterAccess(_))
        ));
        assert!(state.set_register(Register::R15, Value::Int(5)).is_ok());
        assert_eq!(
            format!("{}", state.get_register(Register::R15).unwrap()),
            "5"
        );
    }

    #[test]
    fn push_pop_and_empty_stack_bounds() {
        let mut state = State::new();
        state.push(Value::Int(9)).unwrap();
        assert_eq!(state.rsp, 1);
        let value = state.pop().unwrap();
        assert_eq!(format!("{value}"), "9");
        assert_eq!(state.rsp, 0);
        assert!(matches!(state.pop(), Err(RuntimeError::StackOverflow)));
    }

    #[test]
    fn stack_slots_are_rbp_relative() {
        let mut state = State::new();
        assert!(matches!(
            state.get_value_from_stack(-1),
            Err(RuntimeError::StackOverflow)
        ));
        state.set_value_to_stack(2, Value::Int(7)).unwrap();
        assert_eq!(format!("{}", state.get_value_from_stack(2).unwrap()), "7");

        state.rbp = 100;
        assert_eq!(
            format!("{}", state.get_value_from_stack(2).unwrap()),
            "null"
        );
        state.set_value_to_stack(2, Value::Int(8)).unwrap();
        assert_eq!(format!("{}", state.get_value_from_stack(2).unwrap()), "8");
    }

    #[test]
    fn call_args_are_rsp_relative_and_bounded() {
        let mut state = State::new();
        for i in 1..=3i64 {
            state.push(Value::Int(i)).unwrap();
        }
        // arg0 最后入栈，因此位于 rsp-1。
        assert_eq!(format!("{}", state.call_arg(0, 3).unwrap()), "3");
        assert_eq!(format!("{}", state.call_arg(1, 3).unwrap()), "2");
        assert_eq!(format!("{}", state.call_arg(2, 3).unwrap()), "1");
        assert!(state.call_arg(3, 3).is_err());
    }

    #[test]
    fn open_and_close_frame_restore_state() {
        let mut state = State::new();
        state.push(Value::Int(1)).unwrap();
        let base = state.rsp;

        state.open_frame(42).unwrap();
        assert_eq!(state.pc, 42);
        assert_eq!(state.rbp, base);
        assert_eq!(state.frames.len(), 1);

        // 模拟被调函数推进栈指针、执行到别的 pc。
        state.rsp += 5;
        state.jump(50);
        assert!(state.close_frame());
        assert_eq!(state.rsp, base, "callee frame is discarded");
        assert_eq!(state.rbp, 0);
        assert_eq!(state.pc, 1, "return_pc is the instruction after Call");
        assert!(!state.close_frame(), "outermost frame has no caller");
    }

    #[test]
    fn frame_depth_is_bounded() {
        let mut state = State::new();
        for _ in 0..STACK_MAX {
            state.open_frame(0).unwrap();
        }
        assert!(matches!(
            state.open_frame(0),
            Err(RuntimeError::StackOverflow)
        ));
    }

    #[test]
    fn jump_offset_moves_pc() {
        let mut state = State::new();
        state.jump(10);
        state.jump_offset(-3);
        assert_eq!(state.pc, 7);
        state.jump_offset(5);
        assert_eq!(state.pc, 12);
    }
}
