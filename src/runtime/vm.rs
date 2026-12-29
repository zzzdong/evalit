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

use std::{
    collections::{BTreeMap, BTreeSet},
    fmt,
    sync::Arc,
    task::{Context, Poll},
    time::Instant,
};

use super::{
    Enumerator, EnvVariable, Environment, NativeFunctionObject, Object, OwnedValue, Range,
    RuntimeError, RuntimeFrame, RuntimeTrace, Value,
    gc::{Gc, Heap, Trace},
    object::{ArrayObject, EnumObject, MapObject, StructObject, TableObject, TupleObject},
};
use crate::bytecode::{
    ARG_REGISTER_COUNT, ARG_REGISTERS, Bytecode, Constant, FunctionId, Module, Opcode, Operand,
    RETURN_REGISTER, Register, decode_field_access,
};
use root::{Root, RootStack};

pub const STACK_MAX: usize = 0x0FFF;
const GUARD_CHECK_INTERVAL: u64 = 1024;
/// 同步回调（内建方法 / `pcall` 通过 `call_value` 重入脚本）的最大嵌套层数。
///
/// 每一层重入都会在 Rust 栈上递归一次 `call_value -> invoke_script_sync ->
/// run_sync_until_depth`；没有上限时脚本可以用 `[n].map(|x| rec(x - 1))` 在
/// 2MB 的 tokio 工作线程上把 Rust 栈打爆（abort，而非可捕获错误）。
const MAX_NATIVE_CALL_DEPTH: usize = 128;

/// 显式执行预算：VM 不再隐式读取 `EVALIT_*` 环境变量，护栏必须由调用方
/// 通过 `VM::with_limits` / `Script::with_limits` 或各 `with_*` 构建器配置。
/// 公开的 GC 观测快照（`VM::gc_stats`）。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct GcStats {
    /// 当前存活对象数（堆槽位）。
    pub live_objects: usize,
    /// 从 VM 根可达对象的近似内存占用（字节，与内存护栏同一套计费）。
    pub live_bytes: usize,
    /// 存活对象槽位字节数（`live_objects * size_of::<Object>()`）。
    pub slot_bytes: usize,
    /// 下次触发 GC 的阈值。
    pub next_collect_threshold: usize,
    /// GC 阈值下限。
    pub min_collect_threshold: usize,
    /// 累计 GC 次数。
    pub collections: u64,
    /// 累计分配次数。
    pub allocations: u64,
    /// 当前根守卫数量（`VM::root` / `VM::root_named`）。
    pub roots: usize,
}

#[derive(Debug, Clone, Copy, Default)]
pub struct Limits {
    /// 最大执行步数（粗粒度检查：每 `GUARD_CHECK_INTERVAL` 步检查一次）。
    pub step_limit: Option<u64>,
    /// 墙钟超时（从应用 Limits 的时刻起算）。
    pub timeout: Option<std::time::Duration>,
    /// 可达对象的近似内存上限（字节）。
    pub memory_limit_bytes: Option<usize>,
    /// GC 触发阈值（字节）；只影响回收时机，不限制活对象上限。
    pub gc_threshold_bytes: Option<usize>,
    /// 每条指令边界都尝试 GC（debug / 回归用）。
    pub gc_stress: bool,
}

impl Limits {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn with_step_limit(mut self, limit: u64) -> Self {
        self.step_limit = Some(limit);
        self
    }

    pub fn with_timeout(mut self, timeout: std::time::Duration) -> Self {
        self.timeout = Some(timeout);
        self
    }

    pub fn with_memory_limit(mut self, bytes: usize) -> Self {
        self.memory_limit_bytes = Some(bytes);
        self
    }

    pub fn with_gc_threshold(mut self, bytes: usize) -> Self {
        self.gc_threshold_bytes = Some(bytes);
        self
    }

    pub fn with_gc_stress(mut self, enabled: bool) -> Self {
        self.gc_stress = enabled;
        self
    }
}

/// 把单个根 `Value` 计入内存预算：字符串直接计字节，`Gc` 对象入队等待遍历。
fn account_value(
    value: &Value,
    bytes: &mut usize,
    worklist: &mut Vec<Gc<Object>>,
    visited: &mut BTreeSet<Gc<Object>>,
) {
    match value {
        Value::String(text) => {
            *bytes += text.len() + std::mem::size_of::<Value>();
        }
        Value::Object(gc) if visited.insert(*gc) => {
            worklist.push(*gc);
        }
        _ => {}
    }
}

/// 小实参数组：≤4 个实参时不分配 `Vec`，减少宿主/内建调用每次的堆分配。
const INLINE_CALL_ARGS: usize = 4;

enum CallArgs {
    Inline([Value; INLINE_CALL_ARGS], usize),
    Heap(Vec<Value>),
}

impl CallArgs {
    fn as_slice(&self) -> &[Value] {
        match self {
            Self::Inline(values, len) => &values[..*len],
            Self::Heap(values) => values,
        }
    }

    fn into_vec(self) -> Vec<Value> {
        match self {
            Self::Inline(values, len) => values[..len].to_vec(),
            Self::Heap(values) => values,
        }
    }
}

/// 扁平函数表上限：编译产物函数 id 连续且远小于此；超过时退回 `BTreeMap`，
/// 避免畸形 `Module` 用超大 FunctionId 逼出巨额分配。
const MAX_FLAT_FUNCTIONS: usize = 1 << 16;

/// 从 `Module.symtab` / `param_counts` 构建按 FunctionId 索引的扁平表。
fn build_function_tables(program: &Module) -> (Vec<Option<usize>>, Vec<Option<usize>>) {
    let max_id = program
        .symtab
        .keys()
        .chain(program.param_counts.keys())
        .map(FunctionId::as_usize)
        .max()
        .map(|id| id.saturating_add(1))
        .unwrap_or(0);
    if max_id == 0 || max_id > MAX_FLAT_FUNCTIONS {
        return (Vec::new(), Vec::new());
    }
    let mut entries = vec![None; max_id];
    for (id, entry) in &program.symtab {
        entries[id.as_usize()] = Some(*entry);
    }
    let mut param_counts = vec![None; max_id];
    for (id, count) in &program.param_counts {
        param_counts[id.as_usize()] = Some(*count);
    }
    (entries, param_counts)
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
    /// 按 `FunctionId` 直接索引的函数入口 pc / 参数个数，避免每次调用都查
    /// `Module.symtab` / `param_counts` 的 `BTreeMap`。索引缺失时回退到原表
    /// （手写/稀疏 `Module` 或函数数超过扁平表上限）。
    function_entries: Vec<Option<usize>>,
    function_param_counts: Vec<Option<usize>>,
    /// 环境槽位（下标与 `Module.env_names` 对齐）：启动时按名字从 `env`
    /// 预物化，`LoadEnv` 直接读槽；函数型全局只分配一次 `NativeFunction`
    /// 对象并在这里保持身份稳定（同时是 GC 根）。
    env_slots: Vec<Option<Value>>,
    /// 环境变量名 → 槽位下标（`Session::set_global` 同步更新已编译的槽）。
    env_slot_indices: BTreeMap<String, usize>,
    /// 根栈：内建方法回调等同步重入期间用 `VM::root` 钉住的对象。
    roots: RootStack,
    /// 内建回调（pcall / 数组高阶方法）的显式续体栈；最内层在末尾。
    /// 续体里的 `Value` 是 GC 根（见 `VMRoots`/`heap_live_bytes`）。
    continuations: Vec<Continuation>,
    step_limit: Option<u64>,
    deadline: Option<Instant>,
    memory_limit_bytes: Option<usize>,
    /// 为 true 时在每条指令边界都尝试 GC（调试 / 回归用）。
    gc_stress: bool,
    /// 当前 `call_value` 的 Rust 递归深度。
    native_call_depth: usize,
    /// 环境里的 owned / deferred 宿主值是否已物化到本 VM 的堆上。
    prepared: bool,
    /// 主脚本是否已经结束（完成或报错）；结束后再次 poll 属于调用方错误。
    completed: bool,
    guard_steps: u64,
    next_guard_check: u64,
}

impl VM {
    /// 先验证字节码再构造 VM（宿主自行构造/反序列化 `Module` 时使用）。
    ///
    /// 编译入口（`compile` / `Script::compile`）产出的模块已经验证过；
    /// [`VM::new`] 保留为低层 unchecked 构造器，调用方需自行保证模块已通过
    /// [`Module::verify`]（否则 VM 可能执行畸形字节码）。
    pub fn try_new(program: Arc<Module>, env: Environment) -> Result<Self, crate::VerifyError> {
        program.verify()?;
        Ok(Self::new(program, env))
    }

    /// 低层构造器（不重新验证 `Module`）；安全入口用 [`VM::try_new`]。
    pub fn new(program: Arc<Module>, env: Environment) -> Self {
        let mut heap = Heap::new();
        let global_obj = heap.alloc(Object::Ordinary(super::object::OrdinaryObject::new()));
        let (function_entries, function_param_counts) = build_function_tables(&program);
        let env_slot_indices: BTreeMap<String, usize> = program
            .env_names
            .iter()
            .enumerate()
            .map(|(index, name)| (name.to_string(), index))
            .collect();
        Self {
            state: State::new(),
            program,
            env,
            heap,
            global_object: global_obj,
            function_cache: BTreeMap::new(),
            function_entries,
            function_param_counts,
            env_slots: Vec::new(),
            env_slot_indices,
            roots: root::new_root_stack(),
            continuations: Vec::new(),
            step_limit: None,
            deadline: None,
            memory_limit_bytes: None,
            gc_stress: false,
            native_call_depth: 0,
            prepared: false,
            completed: false,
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
    ///
    /// 同时调低 GC 触发阈值：垃圾对象会在触及上限前先被回收，内存检查统计的是
    /// 从 VM 根可达对象的真实字节（对象头 + 容器容量 + 字符串 + 迭代器快照等）。
    pub fn with_memory_limit(mut self, bytes: usize) -> Self {
        self.memory_limit_bytes = Some(bytes);
        self.heap.set_min_collect_threshold(bytes);
        self
    }

    /// 显式开启 / 关闭 GC stress（每条指令边界都尝试回收），供测试确定性地
    /// 暴露 rooting 缺陷。
    pub fn with_gc_threshold(mut self, bytes: usize) -> Self {
        self.heap.set_gc_threshold(bytes);
        self
    }

    pub fn with_gc_stress(mut self, enabled: bool) -> Self {
        self.gc_stress = enabled;
        self
    }

    /// 一次性应用显式 [`Limits`] 配置（全量替换语义：`None` 字段清除既有配置，
    /// 不会残留之前的 deadline / memory limit / GC 阈值）。
    pub fn with_limits(mut self, limits: Limits) -> Self {
        self.step_limit = limits.step_limit;
        self.deadline = limits.timeout.map(|timeout| Instant::now() + timeout);
        self.memory_limit_bytes = limits.memory_limit_bytes;
        self.gc_stress = limits.gc_stress;
        if let Some(bytes) = limits.gc_threshold_bytes {
            self.heap.set_gc_threshold(bytes);
        } else if let Some(bytes) = limits.memory_limit_bytes {
            self.heap.set_min_collect_threshold(bytes);
        } else {
            self.heap.reset_collect_threshold();
        }
        self
    }

    /// **同步**执行 VM 并返回原始值（低层接口；调用方必须保持 VM 存活）。
    ///
    /// 脚本 `await` 未完成的 host awaitable 时返回 `CannotSuspend` 错误——
    /// 同步上下文没有事件循环，等待它等于把工作线程堵死。需要真正等待异步
    /// 结果时用 [`VM::run_async`] 或 [`VM::poll_run`]。
    pub fn run(&mut self) -> Result<Option<Value>, RuntimeError> {
        let waker = std::task::Waker::noop();
        let mut cx = std::task::Context::from_waker(waker);
        match self.poll_run_value(&mut cx) {
            Poll::Ready(result) => result,
            Poll::Pending => {
                let pc = self.state.pc;
                Err(self.attach_trace(
                    RuntimeError::CannotSuspend {
                        message: "script is waiting on a pending host awaitable; use run_async() or poll_run()"
                            .into(),
                    },
                    pc,
                ))
            }
        }
    }

    /// **同步**执行 VM，并在返回前把结果快照成 [`OwnedValue`]（不泄漏 `Gc`）。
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

    /// **异步**执行 VM，返回 owned 结果。
    ///
    /// 脚本 `await` 一个未完成的 host awaitable 时，本 future 会登记 waker 并
    /// **挂起**，把控制权交还宿主 executor（tokio 等）；Resolver 完成后被唤醒
    /// 继续执行。返回的 future 是 `Send` 的（`VM` 是 `Send`），可以直接
    /// `tokio::spawn`。
    pub async fn run_async(&mut self) -> Result<Option<OwnedValue>, RuntimeError> {
        let value = std::future::poll_fn(|cx| self.poll_run_value(cx)).await?;
        match value {
            Some(value) => Ok(Some(value.to_owned_value()?)),
            None => Ok(None),
        }
    }

    /// 内部：异步执行并返回原始 `Value`，供 `run_*_as` / serde 在 VM 存活期间转换。
    pub(crate) async fn run_async_value(&mut self) -> Result<Option<Value>, RuntimeError> {
        std::future::poll_fn(|cx| self.poll_run_value(cx)).await
    }

    /// 宿主调度入口：推进 VM 一次。
    ///
    /// - 脚本完成：`Ready(Ok(Some(owned)))`；无返回值时 `Ready(Ok(None))`；
    /// - 等待未完成 awaitable：登记 waker 后返回 `Pending`（不 self-wake）；
    /// - 无 await 的 CPU 执行不在 poll 内主动让出：一次 poll 会执行到完成或
    ///   返回错误；需要按 CPU 时间片抢占的宿主应改用同步入口
    ///   （`run_blocking` + `spawn_blocking`）或给 VM 配置
    ///   `with_timeout` / `with_step_limit`；
    /// - 完成后再次 poll：返回 `Ready(Err(Internal))`（调用方错误）。
    pub fn poll_run(
        &mut self,
        cx: &mut Context<'_>,
    ) -> Poll<Result<Option<OwnedValue>, RuntimeError>> {
        match self.poll_run_value(cx) {
            Poll::Ready(Ok(Some(value))) => Poll::Ready(value.to_owned_value().map(Some)),
            Poll::Ready(Ok(None)) => Poll::Ready(Ok(None)),
            Poll::Ready(Err(err)) => Poll::Ready(Err(err)),
            Poll::Pending => Poll::Pending,
        }
    }

    /// 核心执行状态机：单 `State`，无任务表 / 无时间片。
    fn poll_run_value(
        &mut self,
        cx: &mut Context<'_>,
    ) -> Poll<Result<Option<Value>, RuntimeError>> {
        // `gc_stress` 是测试专用模式（每条指令边界都 GC）；用 const 泛型把
        // 这个每指令检查从正常热循环里彻底去掉，正常路径只在安全点检查
        // `Heap::gc_pending`。
        if self.gc_stress {
            self.poll_run_value_inner::<true>(cx)
        } else {
            self.poll_run_value_inner::<false>(cx)
        }
    }

    fn poll_run_value_inner<const GC_STRESS: bool>(
        &mut self,
        cx: &mut Context<'_>,
    ) -> Poll<Result<Option<Value>, RuntimeError>> {
        if self.completed {
            return Poll::Ready(Err(RuntimeError::internal(
                "VM has already completed; create a new VM/Session for another run",
            )));
        }
        if !self.prepared
            && let Err(err) = self.ensure_prepared()
        {
            self.completed = true;
            return Poll::Ready(Err(err));
        }

        // 热循环把护栏计数放在局部变量：每条指令只做寄存器自增/比较，而不是
        // 对 self 做内存 RMW。只在检查点、可能重入宿主的调用点与返回路径同步
        // 回 self（run_sync_until_depth 读取 self 上的全局计数）。
        let mut guard_steps = self.guard_steps;
        let mut next_guard_check = self.next_guard_check;
        loop {
            if GC_STRESS {
                self.gc_collect_inner();
            }

            guard_steps += 1;
            if guard_steps >= next_guard_check {
                self.guard_steps = guard_steps;
                self.next_guard_check = next_guard_check;
                if let Err(err) = self.guard_check_slow() {
                    let pc = self.state.pc;
                    if let Err(err) = self.handle_error(err, pc) {
                        self.completed = true;
                        return Poll::Ready(Err(err));
                    }
                    guard_steps = self.guard_steps;
                    next_guard_check = self.next_guard_check;
                    continue;
                }
                guard_steps = self.guard_steps;
                next_guard_check = self.next_guard_check;
            }

            let inst_pc = self.state.pc;
            let Some(inst) = self.program.instructions.get(inst_pc).cloned() else {
                self.completed = true;
                self.guard_steps = guard_steps;
                self.next_guard_check = next_guard_check;
                return Poll::Ready(Ok(None));
            };
            let Bytecode { opcode, operands } = inst;
            match opcode {
                Opcode::Halt => {
                    self.completed = true;
                    self.continuations.clear();
                    self.state.clear_after_completion();
                    self.guard_steps = guard_steps;
                    self.next_guard_check = next_guard_check;
                    return Poll::Ready(Ok(Some(Value::Null)));
                }
                Opcode::Ret => {
                    let ret = match self.get_value(Operand::Register(RETURN_REGISTER)) {
                        Ok(ret) => ret,
                        Err(err) => {
                            if let Err(err) = self.handle_error(err, inst_pc) {
                                self.completed = true;
                                self.guard_steps = guard_steps;
                                self.next_guard_check = next_guard_check;
                                return Poll::Ready(Err(err));
                            }
                            continue;
                        }
                    };
                    // 函数返回是基本块/调用边界：此时结果在 R0（GC 根），栈帧
                    // 仍完整，是安全点；回收 callee 内分配出的垃圾。
                    self.gc_safepoint();
                    let was_callback = self.state.frames.last().is_some_and(|frame| frame.callback);
                    let closed = self.state.close_frame();
                    if was_callback {
                        // 进入回调帧的一定是脚本函数：原生回调在 open_cont_callback
                        // 里同步完成，不产生 frame/callback Ret；因此这里恢复续体只会
                        // 打开下一个脚本帧或写回结果，不会重入宿主，无需同步护栏计数。
                        if let Err(err) = self.resume_continuation(ret)
                            && let Err(err) = self.handle_error(err, inst_pc)
                        {
                            self.completed = true;
                            self.guard_steps = guard_steps;
                            self.next_guard_check = next_guard_check;
                            return Poll::Ready(Err(err));
                        }
                        continue;
                    }
                    if !closed {
                        self.completed = true;
                        self.continuations.clear();
                        self.state.clear_after_completion();
                        self.guard_steps = guard_steps;
                        self.next_guard_check = next_guard_check;
                        return Poll::Ready(Ok(Some(ret)));
                    }
                }
                Opcode::Await => {
                    let awaited = match self.get_value(operands[1]) {
                        Ok(awaited) => awaited,
                        Err(err) => {
                            if let Err(err) = self.handle_error(err, inst_pc) {
                                self.completed = true;
                                self.guard_steps = guard_steps;
                                self.next_guard_check = next_guard_check;
                                return Poll::Ready(Err(err));
                            }
                            continue;
                        }
                    };
                    match awaited {
                        Value::HostAwaitable(awaitable) => {
                            match awaitable.poll_value(Some(cx.waker())) {
                                Poll::Ready(Ok(owned)) => match owned.to_value(self) {
                                    Ok(value) => {
                                        if let Err(err) = self.set_value(operands[0], value) {
                                            if let Err(err) = self.handle_error(err, inst_pc) {
                                                self.completed = true;
                                                self.guard_steps = guard_steps;
                                                self.next_guard_check = next_guard_check;
                                                return Poll::Ready(Err(err));
                                            }
                                            continue;
                                        }
                                        self.state.jump_offset(1);
                                        self.gc_safepoint();
                                    }
                                    Err(err) => {
                                        if let Err(err) = self.handle_error(err, inst_pc) {
                                            self.completed = true;
                                            self.guard_steps = guard_steps;
                                            self.next_guard_check = next_guard_check;
                                            return Poll::Ready(Err(err));
                                        }
                                        continue;
                                    }
                                },
                                Poll::Ready(Err(err)) => {
                                    if let Err(err) = self.handle_error(err, inst_pc) {
                                        self.completed = true;
                                        self.guard_steps = guard_steps;
                                        self.next_guard_check = next_guard_check;
                                        return Poll::Ready(Err(err));
                                    }
                                    continue;
                                }
                                Poll::Pending => {
                                    if self.continuations.is_empty() {
                                        // 挂起前也是安全点：等待 host 期间可回收
                                        // 之前分配出的垃圾，避免空等时占着内存。
                                        self.gc_safepoint();
                                        self.guard_steps = guard_steps;
                                        self.next_guard_check = next_guard_check;
                                        return Poll::Pending;
                                    }
                                    // 回调续体内不能挂起（与同步路径同一错误语义）。
                                    let err = RuntimeError::CannotSuspend {
                                        message: "cannot await a pending host awaitable inside a native callback; return to the host executor and await outside the callback".to_string(),
                                    };
                                    if let Err(err) = self.handle_error(err, inst_pc) {
                                        self.completed = true;
                                        self.guard_steps = guard_steps;
                                        self.next_guard_check = next_guard_check;
                                        return Poll::Ready(Err(err));
                                    }
                                    continue;
                                }
                            }
                        }
                        other => {
                            let err = RuntimeError::InvalidAwaitable {
                                got: other.type_name().to_string(),
                            };
                            if let Err(err) = self.handle_error(err, inst_pc) {
                                self.completed = true;
                                self.guard_steps = guard_steps;
                                self.next_guard_check = next_guard_check;
                                return Poll::Ready(Err(err));
                            }
                            continue;
                        }
                    }
                }
                _ => {
                    // 只有可能进入宿主/native 代码的调用指令才需要在执行前后同步：
                    // 纯 VM 指令与脚本直接调用不会重入 run_sync_until_depth。
                    let reentrant = matches!(
                        inst.opcode,
                        Opcode::CallNative | Opcode::CallMethod | Opcode::CallEx
                    );
                    if reentrant {
                        self.guard_steps = guard_steps;
                        self.next_guard_check = next_guard_check;
                    }
                    let result = self.exec_instruction(&inst);
                    if reentrant {
                        guard_steps = self.guard_steps;
                        next_guard_check = self.next_guard_check;
                        // native/host 调用、pcall/回调可能分配对象；结果写回后
                        // 是安全点（与原先下一轮循环顶部的 GC 检查状态一致）。
                        if result.is_ok() {
                            self.gc_safepoint();
                        }
                    }
                    if let Err(err) = result
                        && let Err(err) = self.handle_error(err, inst_pc)
                    {
                        self.completed = true;
                        self.guard_steps = guard_steps;
                        self.next_guard_check = next_guard_check;
                        return Poll::Ready(Err(err));
                    }
                }
            }
        }
    }

    /// 从宿主或内建函数同步调用一个脚本可调用值。
    ///
    /// 会完整保存/恢复寄存器、栈指针与 PC；脚本函数在独立帧中执行，
    /// 执行期间的临时值都压在数据栈上，能被 GC 精确追踪。
    /// 同步调用无法挂起未完成的 host awaitable：遇到 pending `await` 会返回
    /// `CannotSuspend` 错误；已完成的 awaitable 会正常物化结果。
    pub fn call_value(&mut self, callable: Value, args: &[Value]) -> Result<Value, RuntimeError> {
        if self.native_call_depth >= MAX_NATIVE_CALL_DEPTH {
            return Err(RuntimeError::StackOverflow);
        }
        self.native_call_depth += 1;
        let result = self.call_value_inner(callable, args);
        self.native_call_depth -= 1;
        result
    }

    /// 内建高阶方法（map/filter/reduce/...）调用回调时的实参适配。
    ///
    /// 脚本回调按声明的 `param_count` 截断多余实参（例如 `map(|x| ...)` 只接收
    /// 元素、不接收索引）；声明参数多于可提供实参时仍由 `call_value` 报缺参错误。
    /// 原生回调保持原样（由其自身 arity 规则检查）。
    fn callback_args(&self, callable: &Value, args: &[Value]) -> Vec<Value> {
        if let Value::Object(gc) = callable
            && let Object::Function(func) = &*gc.borrow()
        {
            let count = func.param_count.min(args.len());
            return args[..count].to_vec();
        }
        args.to_vec()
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
        if matches!(&native, NativeFunctionObject::Builtin(spec) if spec.name == "pcall") {
            return self.pcall_host_sync(args);
        }
        let program = self.program.clone();
        native.call(self, Value::Null, args, &program)
    }

    /// 同步执行 `pcall(callable, args...)`：供宿主 `VM::call_value` 调用 pcall
    /// 函数值、以及 pcall 作为参数/回调被其它调用路径（如 `pcall(pcall, f)`、
    /// `[...].map(pcall)`）调用时使用。脚本内的直接 pcall 调用仍优先走续体。
    pub(crate) fn pcall_host_sync(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let Some(callable) = args.first().cloned() else {
            return Err(RuntimeError::invalid_argument_count(1, 0));
        };
        let outcome = self.call_value(callable, &args[1..]);
        let result = match outcome {
            Ok(value) => vec![Value::Bool(true), value],
            Err(err) => vec![Value::Bool(false), stdlib::error_value(self, err)?],
        };
        Ok(self.new_array(result))
    }

    fn invoke_script_sync(
        &mut self,
        closure: Gc<Object>,
        func_id: FunctionId,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let param_count = {
            let borrowed = closure.borrow();
            match &*borrowed {
                Object::Function(func) => func.param_count,
                _ => {
                    return Err(RuntimeError::internal(
                        "invoke_script_sync called with non-script closure",
                    ));
                }
            }
        };
        if param_count != args.len() {
            return Err(RuntimeError::invalid_argument_count(
                param_count,
                args.len(),
            ));
        }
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
        let cont_base = self.continuations.len();

        // 先一次性检查保存寄存器 + 溢出实参所需栈空间，避免中途 `?` 返回时
        // rsp/寄存器已半写入、调用者现场被破坏；通过预检后下面的 push/set_register
        // 不会失败（set_register 只校验寄存器编号，ARG_REGISTERS 恒合法）。
        let overflow = args.len().saturating_sub(ARG_REGISTER_COUNT);
        let needed = saved_registers.len() + overflow;
        if self.state.rsp.saturating_add(needed) > STACK_MAX {
            return Err(RuntimeError::StackOverflow);
        }

        // 把旧寄存器压进数据栈，作为嵌套执行期间的 GC 根。
        for value in &saved_registers {
            self.state.push(value.clone())?;
        }
        // 寄存器传参 ABI：溢出实参逆序压栈，前 8 个写入 R1..R8。
        for arg in args.iter().skip(ARG_REGISTER_COUNT).rev() {
            self.state.push(arg.clone())?;
        }
        for (index, arg) in args.iter().take(ARG_REGISTER_COUNT).enumerate() {
            self.state.set_register(ARG_REGISTERS[index], arg.clone())?;
        }

        let result = (|| -> Result<Value, RuntimeError> {
            self.state.open_frame_with_closure(entry, Some(closure))?;
            self.run_sync_until_depth(base_depth, cont_base)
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

    /// 同步执行到帧深度回到 `base_depth`（供宿主 `call_value` 重入使用）。
    ///
    /// 宿主主动调用的脚本函数仍带着外层调用者的 `cont_base`；错误只会展开本层
    /// 新建的续体（`continuations.len() > cont_base`），不会误触发外层脚本的 pcall。
    fn run_sync_until_depth(
        &mut self,
        base_depth: usize,
        cont_base: usize,
    ) -> Result<Value, RuntimeError> {
        if self.gc_stress {
            self.run_sync_until_depth_inner::<true>(base_depth, cont_base)
        } else {
            self.run_sync_until_depth_inner::<false>(base_depth, cont_base)
        }
    }

    fn run_sync_until_depth_inner<const GC_STRESS: bool>(
        &mut self,
        base_depth: usize,
        cont_base: usize,
    ) -> Result<Value, RuntimeError> {
        loop {
            if GC_STRESS {
                self.gc_collect_inner();
            }
            let inst_pc = self.state.pc;
            // 与主循环共享同一份 guard_steps / 阈值：重入里的指令同样计入全局
            // 步数、超时与内存预算，不能靠重入绕过护栏。
            if let Err(err) = self.tick_guard() {
                self.handle_error_until(err, inst_pc, cont_base)?;
                continue;
            }

            let Some(inst) = self.program.instructions.get(inst_pc).cloned() else {
                self.handle_error_until(
                    RuntimeError::internal("pc out of bounds during nested call"),
                    inst_pc,
                    cont_base,
                )?;
                continue;
            };

            match inst.opcode {
                Opcode::Ret => {
                    let ret = match self.get_value(Operand::Register(RETURN_REGISTER)) {
                        Ok(ret) => ret,
                        Err(err) => {
                            self.handle_error_until(err, inst_pc, cont_base)?;
                            continue;
                        }
                    };
                    // 与主循环一致：返回前是安全点（结果在 R0，帧仍完整）。
                    self.gc_safepoint();
                    let was_callback = self.state.frames.len() > base_depth
                        && self.state.frames.last().is_some_and(|frame| frame.callback);
                    let closed = self.state.close_frame();
                    if was_callback {
                        if let Err(err) = self.resume_continuation(ret) {
                            self.handle_error_until(err, inst_pc, cont_base)?;
                        }
                        continue;
                    }
                    if !closed || self.state.frames.len() <= base_depth {
                        return Ok(ret);
                    }
                }
                Opcode::Halt => {
                    self.handle_error_until(
                        RuntimeError::internal("script halted during nested call"),
                        inst_pc,
                        cont_base,
                    )?;
                    continue;
                }
                Opcode::Await => {
                    let awaited = match self.get_value(inst.operands[1]) {
                        Ok(awaited) => awaited,
                        Err(err) => {
                            self.handle_error_until(err, inst_pc, cont_base)?;
                            continue;
                        }
                    };
                    let owned = match awaited {
                        Value::HostAwaitable(awaitable) => {
                            match awaitable.poll_blocking(
                                "cannot await a pending host awaitable inside a native callback; return to the host executor and await outside the callback",
                            ) {
                                Ok(owned) => owned,
                                Err(err) => {
                                    self.handle_error_until(err, inst_pc, cont_base)?;
                                    continue;
                                }
                            }
                        }
                        other => {
                            let err = RuntimeError::InvalidAwaitable {
                                got: other.type_name().to_string(),
                            };
                            self.handle_error_until(err, inst_pc, cont_base)?;
                            continue;
                        }
                    };
                    let value = match owned.to_value(self) {
                        Ok(value) => value,
                        Err(err) => {
                            self.handle_error_until(err, inst_pc, cont_base)?;
                            continue;
                        }
                    };
                    if let Err(err) = self.set_value(inst.operands[0], value) {
                        self.handle_error_until(err, inst_pc, cont_base)?;
                        continue;
                    }
                    self.state.jump_offset(1);
                    self.gc_safepoint();
                }
                _ => {
                    let reentrant = matches!(
                        inst.opcode,
                        Opcode::CallNative | Opcode::CallMethod | Opcode::CallEx
                    );
                    if let Err(err) = self.exec_instruction(&inst) {
                        self.handle_error_until(err, inst_pc, cont_base)?;
                        continue;
                    }
                    // 与主循环一致：进入 native/host 调用或回调后，结果写回
                    // 时补一个安全点；下一轮 tick_guard 仍按 1024 检查点兜底。
                    if reentrant {
                        self.gc_safepoint();
                    }
                }
            }
        }
    }

    /// 给错误贴上源码位置与当前调用栈；已经带位置的错误原样返回（只在最内层包装）。
    fn attach_trace(&self, error: RuntimeError, pc: usize) -> RuntimeError {
        if error.trace().is_some() {
            return error;
        }
        let mut frames = Vec::new();
        let mut current_pc = Some(pc);
        for frame in self.state.frames.iter().rev() {
            if let Some(frame_pc) = current_pc.take() {
                frames.push(RuntimeFrame::from_pc(&self.program, frame_pc));
            }
            // `return_pc` 是调用指令的下一条；调用点取 `return_pc - 1`。
            frames.push(RuntimeFrame::from_pc(
                &self.program,
                frame.return_pc.saturating_sub(1),
            ));
        }
        if let Some(frame_pc) = current_pc {
            frames.push(RuntimeFrame::from_pc(&self.program, frame_pc));
        }
        let location = frames.first().and_then(|frame| frame.location.clone());
        error.with_trace(RuntimeTrace { location, frames })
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
        self.prepare_env_slots()?;
        self.prepared = true;
        Ok(())
    }

    /// 按 `Module.env_names` 把环境变量预物化为槽位值：
    /// - 普通值克隆到槽（保持与 `env` 同步）；
    /// - 函数型全局分配**一次** `NativeFunction` GC 对象并缓存，后续 `LoadEnv`
    ///   只克隆 Gc 句柄（旧实现每次 `LoadEnv` 都 `heap.alloc` 一个新对象）；
    /// - 环境缺失的槽保持 `None`，执行到对应 `LoadEnv` 时报 `undefined variable`。
    ///
    /// 注意：槽位边构建边写入 `self.env_slots`，`VMRoots` 会追踪已写入的槽，
    /// 因此过程中触发 GC 不会回收前面刚分配的函数对象。
    fn prepare_env_slots(&mut self) -> Result<(), RuntimeError> {
        let names = self.program.env_names.clone();
        self.env_slots = vec![None; names.len()];
        for (index, name) in names.iter().enumerate() {
            let value = match self.env.get(name) {
                Some(EnvVariable::Value(value)) => Some(value.clone()),
                Some(EnvVariable::Function(function)) => {
                    let function = function.clone();
                    let gc = self.heap.alloc(Object::NativeFunction(function));
                    Some(Value::Object(gc))
                }
                Some(EnvVariable::Owned(_)) | Some(EnvVariable::Deferred(_)) | None => None,
            };
            self.env_slots[index] = value;
        }
        Ok(())
    }

    /// 把一个值钉成根，直到返回的守卫被 drop。
    ///
    /// 宿主注册的异步函数若捕获了 `Value`，必须用它在 future 存活期间保住对象
    /// ——否则脚本在 `await` 之前继续执行时，GC 可能回收它。守卫只负责保活，
    /// 不提供取回 `Value` 的访问器（避免 VM 销毁后构造悬垂 `Gc`）；调用方应使用
    /// 创建守卫时的原 `Value`，并保证它在所属 VM 存活期内使用。
    pub fn root(&self, value: &Value) -> Option<Root> {
        Root::new(value, Arc::clone(&self.roots))
    }

    /// 带名字的根守卫（诊断/GC 观测；名字只用于展示，不参与 GC 逻辑）。
    pub fn root_named(&self, name: impl Into<String>, value: &Value) -> Option<Root> {
        Root::named(value, Arc::clone(&self.roots), name)
    }

    /// 当前根守卫的名字列表（未命名的为 `None`），用于诊断/测试。
    pub fn root_names(&self) -> Vec<Option<String>> {
        self.roots
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .iter()
            .map(|entry| entry.name.clone())
            .collect()
    }

    /// 显式执行一次完整 GC（标记-清除），并返回 GC 前/后可观测统计。
    pub fn gc_collect(&mut self) {
        self.gc_collect_inner();
    }

    /// 当前 GC 观测快照：堆对象数/阈值/累计次数/根守卫数，以及从 VM 根可达的
    /// 近似 live bytes（与内存护栏使用同一套计费）。
    pub fn gc_stats(&self) -> GcStats {
        let heap = self.heap.stats();
        GcStats {
            live_objects: heap.live_objects,
            live_bytes: self.heap_live_bytes(),
            slot_bytes: heap.slot_bytes,
            next_collect_threshold: heap.next_collect_threshold,
            min_collect_threshold: heap.min_collect_threshold,
            collections: heap.collections,
            allocations: heap.allocations,
            roots: self
                .roots
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .len(),
        }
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

    /// 在堆上分配一个结构体实例（宿主/serde 路径）。
    ///
    /// 若 `type_name` 与脚本声明的某个封闭 struct 布局同名且字段都在布局内，则按该
    /// 布局构造固定槽位实例（缺失字段为 `null`），使 `FieldGet/FieldSet` 快路径也能
    /// 处理宿主提供的同类型结构体；存在布局外字段时退回开放动态 struct，保留数据。
    pub fn new_struct(
        &mut self,
        type_name: Arc<str>,
        fields: std::collections::BTreeMap<String, Value>,
    ) -> Value {
        let matching_layout = self
            .program
            .struct_layouts
            .iter()
            .find(|layout| {
                layout.name == type_name && fields.keys().all(|key| layout.slot(key).is_some())
            })
            .cloned();
        let object = if let Some(layout) = matching_layout {
            let mut object = StructObject::with_layout(Arc::new(layout));
            for (key, value) in fields {
                if let Err(err) = object.set_field(&key, value) {
                    debug_assert!(false, "layout field missing after check: {err}");
                }
            }
            object
        } else {
            let mut object = StructObject::with_type(type_name);
            for (key, value) in fields {
                object.make_field(key, value);
            }
            object
        };
        let object = self.heap.alloc(Object::Struct(object));
        Value::Object(object)
    }

    /// 在堆上分配一个枚举变体实例。
    pub fn new_enum(&mut self, tag: Arc<str>, fields: Vec<Value>) -> Value {
        let object = self.heap.alloc(Object::Enum(EnumObject::new(tag, fields)));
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
    ///
    /// 参数在边界上快照成 owned 数据，返回值再在 VM 堆上物化；宿主侧永远
    /// 拿不到属于本 VM 的 `Gc`。先 clone 出 `HostObject`（Arc 共享数据）再
    /// 释放 GC 槽位借用，避免参数/返回值里再次访问同一宿主对象时 `RefCell` 冲突。
    fn call_host_method(
        &mut self,
        receiver: Value,
        name: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let host = match &receiver {
            Value::Object(gc) => match &*gc.borrow() {
                Object::Host(host) => host.clone(),
                other => {
                    return Err(RuntimeError::MissingMethod {
                        object: other.type_name().to_string(),
                        method: name.to_string(),
                    });
                }
            },
            _ => {
                return Err(RuntimeError::invalid_operation(
                    crate::bytecode::OperateKind::PropertyCall,
                    format!("not callable: {receiver:?}"),
                ));
            }
        };
        let mut owned_args = Vec::with_capacity(args.len());
        for arg in args {
            owned_args.push(arg.to_owned_value()?);
        }
        let mut host = host;
        let owned = host.call_method(name, &owned_args)?;
        owned.to_value(self)
    }

    /// GC 安全点：只有分配越过阈值、`Heap::gc_pending` 已置位时才真正回收。
    ///
    /// 调用点必须保证当前所有 VM 存活值都已在根里（结果已写入寄存器/栈、
    /// 没有只存在于 Rust 局部变量中的 `Gc`）。当前布局：
    /// - 基本块/循环回边边界：`Jump`/`BrIf` 后、`Ret` 前；
    /// - 分配指令之后：`Make*`/`Range*`/`MakeIter` 把结果写入目标后；
    /// - 调用/回调边界：`Call*` 之后、续体 `finish_continuation` 写回 R0 后；
    /// - 长直线基本块兜底：`guard_check_slow` 的 1024 步检查点（同时先回收再查
    ///   内存护栏）；
    /// - `Await` 挂起/恢复边界。
    ///
    /// `gc_stress` 模式不依赖它：两条执行循环用 const 泛型保留每指令 GC。
    #[inline]
    fn gc_safepoint(&mut self) {
        if self.heap.should_collect() {
            self.gc_collect_inner();
        }
    }

    fn gc_collect_inner(&mut self) {
        // VM 自身实现 Trace，作为根集合
        // 使用分离借用：heap 和其他字段分别借用
        let VM {
            state,
            heap,
            global_object,
            function_cache,
            env,
            roots,
            program,
            continuations,
            env_slots,
            ..
        } = self;
        let mut roots_guard = VMRoots {
            state,
            global_object,
            function_cache,
            env,
            env_slots,
            roots,
            program,
            continuations,
        };
        heap.collect(&mut roots_guard);
    }

    /// 推进全局步数计数，并在检查间隔上执行三档护栏。
    ///
    /// 主循环与 `run_sync_until_depth`（`pcall` / native 回调重入）共用它，因此
    /// 重入路径不会重置步数或超时预算。
    #[inline]
    fn tick_guard(&mut self) -> Result<(), RuntimeError> {
        self.guard_steps += 1;
        if self.guard_steps < self.next_guard_check {
            return Ok(());
        }
        self.guard_check_slow()
    }

    /// 到达检查点后执行三档护栏；由 `tick_guard` 与主循环的局部计数路径共用。
    ///
    /// 失败时不推进 `next_guard_check`：若 `pcall` 捕获了限流错误，下一条指令
    /// 的检查会立即再次触发，脚本不能靠捕获继续执行。
    #[cold]
    #[inline(never)]
    fn guard_check_slow(&mut self) -> Result<(), RuntimeError> {
        // 长直线基本块兜底：每 1024 步检查点先回收待处理垃圾，再做内存护栏
        // 的 live-bytes 统计，避免垃圾在检查点之间累积或误报内存超限。
        self.gc_safepoint();
        if let Some(limit) = self.step_limit
            && self.guard_steps > limit
        {
            // 预算已经耗尽：不推进检查点。若 `pcall` 捕获了这次限流错误，
            // 下一条指令的 tick 会立即再次触发，脚本不能靠捕获继续执行。
            return Err(RuntimeError::limit_exceeded(
                "step",
                format!(
                    "step limit {limit} exceeded ({} steps executed)",
                    self.guard_steps
                ),
            ));
        }
        if let Some(deadline) = self.deadline
            && Instant::now() >= deadline
        {
            return Err(RuntimeError::limit_exceeded(
                "timeout",
                "execution time limit exceeded",
            ));
        }
        if let Some(limit) = self.memory_limit_bytes {
            let used = self.heap_live_bytes();
            if used > limit {
                return Err(RuntimeError::limit_exceeded(
                    "memory",
                    format!("memory limit {limit} bytes exceeded (live {used} bytes)"),
                ));
            }
        }
        self.next_guard_check = self.guard_steps.saturating_add(GUARD_CHECK_INTERVAL);
        Ok(())
    }

    /// 统计从 VM 根可达对象的近似内存占用（字节）。
    ///
    /// 计入：每个可达 `Gc` 对象的 `Slot` 成本 + 对象 payload（容器容量、键、
    /// 字符串、`Enumerator` 快照等）；根/对象内直接持有的字符串字节；以及
    /// `FunctionObject` 闭包捕获、全局对象、函数缓存、环境物化值和 `Root` 守卫。
    /// 不可达垃圾对象不计入（内存护栏会调低 GC 阈值先回收它们）；宿主对象私有
    /// 数据在堆外，由宿主管理。
    fn heap_live_bytes(&self) -> usize {
        let mut bytes = 0usize;
        let mut worklist: Vec<Gc<Object>> = Vec::new();
        let mut visited: BTreeSet<Gc<Object>> = BTreeSet::new();

        for index in live_stack_indices(&self.state, &self.program) {
            account_value(
                &self.state.data_stack[index],
                &mut bytes,
                &mut worklist,
                &mut visited,
            );
        }
        for value in &self.state.registers {
            account_value(value, &mut bytes, &mut worklist, &mut visited);
        }
        for continuation in &self.continuations {
            continuation.trace_values(&mut |value| {
                account_value(value, &mut bytes, &mut worklist, &mut visited);
            });
        }
        for frame in &self.state.frames {
            if let Some(gc) = frame.closure
                && visited.insert(gc)
            {
                worklist.push(gc);
            }
        }
        account_value(
            &Value::Object(self.global_object),
            &mut bytes,
            &mut worklist,
            &mut visited,
        );
        for gc in self.function_cache.values() {
            if visited.insert(*gc) {
                worklist.push(*gc);
            }
        }
        for var in self.env.values() {
            if let EnvVariable::Value(value) = var {
                account_value(value, &mut bytes, &mut worklist, &mut visited);
            }
        }
        for value in self.env_slots.iter().flatten() {
            account_value(value, &mut bytes, &mut worklist, &mut visited);
        }
        {
            let guard = self
                .roots
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner());
            for entry in guard.iter() {
                let gc = entry.gc;
                if visited.insert(gc) {
                    worklist.push(gc);
                }
            }
        }

        while let Some(gc) = worklist.pop() {
            let Some(object) = gc.try_borrow_live() else {
                continue;
            };
            bytes += gc::SLOT_BYTES + object.payload_bytes();
            let mut children: Vec<Gc<Object>> = Vec::new();
            object.trace(&mut children);
            drop(object);
            for child in children {
                if visited.insert(child) {
                    worklist.push(child);
                }
            }
        }
        bytes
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
            // 两类会执行回调的调用指令在这里分流：内建 pcall/数组高阶方法走显式
            // 续体（不开 Rust 递归），由 step 函数自行推进 pc 或打开回调帧。
            Opcode::CallMethod => self.exec_call_method_step(&inst.operands),
            Opcode::CallNative => self.exec_call_native_step(&inst.operands),
            Opcode::CallEx => {
                if self.try_start_call_ex_pcall(inst)? {
                    return Ok(());
                }
                self.run_instruction(inst)
            }
            _ => self.run_instruction(inst),
        }
    }

    /// 查函数入口 pc：优先扁平表，缺失时回退 `Module.symtab`。
    #[inline]
    fn function_entry(&self, func_id: FunctionId) -> Option<usize> {
        if let Some(slot) = self.function_entries.get(func_id.as_usize()) {
            return *slot;
        }
        self.program.symtab.get(&func_id).copied()
    }

    /// 查函数声明参数个数：优先扁平表，缺失时回退 `Module.param_counts`。
    #[inline]
    fn function_param_count(&self, func_id: FunctionId) -> Option<usize> {
        if let Some(slot) = self.function_param_counts.get(func_id.as_usize()) {
            return *slot;
        }
        self.program.param_counts.get(&func_id).copied()
    }

    fn run_instruction(&mut self, inst: &Bytecode) -> Result<(), RuntimeError> {
        let Bytecode { opcode, operands } = inst;

        match opcode {
            // Control Flow Instructions
            Opcode::Call => {
                let func = operands[0].as_immd();
                match self.function_entry(FunctionId::new(func as u32)) {
                    Some(location) => {
                        // 调用边界（进入被调函数的新基本块前）：实参已在 R1..R8/
                        // 溢出栈、callable 在 R0，是安全点。
                        self.gc_safepoint();
                        self.state.open_frame(location)?;
                        return Ok(());
                    }
                    None => {
                        return Err(RuntimeError::SymbolNotFound {
                            name: format!("{func}"),
                        });
                    }
                }
            }
            Opcode::CallEx => {
                // 操作数：argc；callable 在 R0，实参在 R1..R8 / 溢出栈。
                let argc = operands[0].as_immd();
                if argc < 0 {
                    return Err(RuntimeError::internal("negative argument count"));
                }
                let argc = argc as usize;
                let value = self.get_value(Operand::Register(RETURN_REGISTER))?;
                let Value::Object(obj) = value else {
                    return Err(RuntimeError::invalid_operation(
                        crate::bytecode::OperateKind::Call,
                        format!("value is not callable: {value:?}"),
                    ));
                };
                // 先复制函数信息并释放 borrow；脚本函数开帧，原生函数直接调用。
                let mut script_fn: Option<(FunctionId, usize)> = None;
                let mut native_fn = None;
                {
                    let borrowed = obj.borrow();
                    match &*borrowed {
                        Object::Function(func) => {
                            script_fn = Some((func.id, func.param_count));
                        }
                        Object::NativeFunction(nf) => native_fn = Some(nf.clone()),
                        other => {
                            return Err(RuntimeError::invalid_operation(
                                crate::bytecode::OperateKind::Call,
                                format!("{} is not callable", other.type_name()),
                            ));
                        }
                    }
                }
                if let Some((func_id, param_count)) = script_fn {
                    if param_count != argc {
                        return Err(RuntimeError::invalid_argument_count(param_count, argc));
                    }
                    match self.function_entry(func_id) {
                        Some(location) => {
                            self.gc_safepoint();
                            self.state.open_frame_with_closure(location, Some(obj))?;
                            return Ok(());
                        }
                        None => {
                            return Err(RuntimeError::SymbolNotFound {
                                name: format!("{func_id:?}"),
                            });
                        }
                    }
                }
                if let Some(nf) = native_fn {
                    let args = self.take_call_args(argc)?;
                    let program = self.program.clone();
                    let ret = nf.call(self, Value::Null, args.as_slice(), &program)?;
                    self.state.set_register(RETURN_REGISTER, ret)?;
                    self.gc_safepoint();
                }
            }

            Opcode::Jump => {
                let offset = operands[0].as_immd();
                self.state.jump_offset(offset);
                // 基本块边界 / 循环回边安全点。
                self.gc_safepoint();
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
                self.gc_safepoint();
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
                    let delta = operands[2].as_immd();
                    let current = self.state.rsp();
                    let next = current as isize + delta;
                    if delta < 0 || next < current as isize || next as usize > STACK_MAX {
                        return Err(RuntimeError::StackOverflow);
                    }
                    let frame_size = next as usize - current;
                    *self.state.rsp_mut() = next as usize;
                    // 函数入口 AddC 分配局部槽：记录帧窗口大小，GC 按活跃槽扫描。
                    if let Some(frame) = self.state.frames.last_mut() {
                        frame.stack_size = frame_size;
                    } else {
                        self.state.main_stack_size = frame_size;
                    }
                }
                _ => {
                    return Err(RuntimeError::internal(format!(
                        "unsupported instruction: {inst:?}"
                    )));
                }
            },
            Opcode::SubC => match (operands[0], operands[1]) {
                (Operand::Register(Register::Rsp), Operand::Register(Register::Rsp)) => {
                    let delta = operands[2].as_immd();
                    if delta < 0 {
                        return Err(RuntimeError::StackOverflow);
                    }
                    let next = self.state.rsp() as isize - delta;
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
                let slot = operands[1].as_immd();
                if slot < 0 || slot as usize >= self.env_slots.len() {
                    return Err(RuntimeError::internal("invalid env slot"));
                }
                match self.env_slots[slot as usize].clone() {
                    Some(value) => self.set_value(operands[0], value)?,
                    None => return Err(RuntimeError::internal("undefined variable")),
                }
            }

            Opcode::StoreEnv => {
                let slot = operands[0].as_immd();
                if slot < 0 || slot as usize >= self.env_slots.len() {
                    return Err(RuntimeError::internal("invalid env slot"));
                }
                let value = self.get_value(operands[1])?;
                self.store_env_slot(slot as usize, value)?;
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
                // 栈约定与 MakeEnum 一致：codegen 按 captures.iter().rev() 逆序压栈，
                // 因此这里按 pop 顺序收集即为 captures 的正序（capture 0 在最上面）。
                let mut closure = Vec::with_capacity(count as usize);
                for _ in 0..count {
                    closure.push(self.state.pop()?);
                }
                let param_count = self
                    .program
                    .param_counts
                    .get(&func_id)
                    .copied()
                    .unwrap_or(0);
                let function =
                    super::object::FunctionObject::with_closure(func_id, param_count, closure);
                let gc = self.heap.alloc(Object::Function(function));
                self.set_value(operands[0], Value::Object(gc))?;
                self.gc_safepoint();
            }

            // Collection / Structural Operations
            Opcode::MakeArray => {
                let array = self
                    .heap
                    .alloc(Object::Array(super::object::ArrayObject::new()));
                self.set_value(operands[0], Value::Object(array))?;
                self.gc_safepoint();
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
                self.gc_safepoint();
            }

            Opcode::MakeTable => {
                let table = self
                    .heap
                    .alloc(Object::Table(super::object::TableObject::new()));
                self.set_value(operands[0], Value::Object(table))?;
                self.gc_safepoint();
            }

            Opcode::MakeSlice => {
                let object = self.get_value(operands[1])?;
                let range = self.get_value(operands[2])?;
                let slice = self.make_slice_value(object, range)?;
                self.set_value(operands[0], slice)?;
                self.gc_safepoint();
            }

            Opcode::MakeStruct => {
                // operands[1] = layout id（封闭脚本 struct 固定布局）。
                let layout_id = operands[1].as_immd();
                if layout_id < 0 || layout_id as usize >= self.program.struct_layouts.len() {
                    return Err(RuntimeError::internal(format!(
                        "invalid struct layout id {layout_id}"
                    )));
                }
                let layout = Arc::new(self.program.struct_layouts[layout_id as usize].clone());
                let struct_obj =
                    self.heap
                        .alloc(Object::Struct(super::object::StructObject::with_layout(
                            layout,
                        )));
                self.set_value(operands[0], Value::Object(struct_obj))?;
                self.gc_safepoint();
            }

            Opcode::MakeStructField => {
                // operands: object, packed(layout, slot), value
                let struct_val = self.get_value(operands[0])?;
                let packed = operands[1].as_immd();
                let field_value = self.get_value(operands[2])?;
                if packed < 0 {
                    return Err(RuntimeError::internal(format!(
                        "invalid field access operand {packed}"
                    )));
                }
                let (layout_id, slot) = decode_field_access(packed);
                if let Value::Object(struct_obj) = struct_val {
                    if let Object::Struct(st) = &mut *struct_obj.borrow_mut() {
                        st.set_slot(layout_id, slot, field_value)?;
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
                self.gc_safepoint();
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
                let host = match &object {
                    Value::Object(gc) => match &*gc.borrow() {
                        Object::Host(host) => Some(host.clone()),
                        _ => None,
                    },
                    _ => None,
                };
                let value = match host {
                    Some(host) => match host.get_field(prop.as_ref()) {
                        Some(owned) => owned.to_value(self)?,
                        None => {
                            return Err(RuntimeError::MissingProperty {
                                object: host.type_name().to_string(),
                                property: prop.to_string(),
                            });
                        }
                    },
                    None => object.property_get(&prop)?,
                };
                self.set_value(operands[0], value)?;
            }
            Opcode::PropSet => {
                let object = self.get_value(operands[0])?;
                let prop = self.load_string(operands[1])?;
                let value = self.get_value(operands[2])?;
                let host = match &object {
                    Value::Object(gc) => match &*gc.borrow() {
                        Object::Host(host) => Some(host.clone()),
                        _ => None,
                    },
                    _ => None,
                };
                if let Some(mut host) = host {
                    let owned = value.to_owned_value()?;
                    if !host.set_field(prop.as_ref(), owned) {
                        return Err(RuntimeError::MissingPropertySetter {
                            object: host.type_name().to_string(),
                            property: prop.to_string(),
                        });
                    }
                } else {
                    let mut object = object;
                    object.property_set(&prop, value)?;
                }
            }

            Opcode::FieldGet => {
                // operands: dst, object, packed(layout, slot)
                let object = self.get_value(operands[1])?;
                let packed = operands[2].as_immd();
                if packed < 0 {
                    return Err(RuntimeError::internal(format!(
                        "invalid field access operand {packed}"
                    )));
                }
                let (layout_id, slot) = decode_field_access(packed);
                let Value::Object(gc) = object else {
                    return Err(RuntimeError::invalid_operation(
                        crate::bytecode::OperateKind::PropertyGet,
                        format!("field access requires a struct object, got {object:?}"),
                    ));
                };
                let value = {
                    let borrowed = gc.borrow();
                    let Object::Struct(st) = &*borrowed else {
                        return Err(RuntimeError::invalid_operation(
                            crate::bytecode::OperateKind::PropertyGet,
                            format!(
                                "field access requires a struct object, got {}",
                                borrowed.type_name()
                            ),
                        ));
                    };
                    st.get_slot(layout_id, slot)?
                };
                self.set_value(operands[0], value)?;
            }

            Opcode::FieldSet => {
                // operands: object, value, packed(layout, slot)
                let object = self.get_value(operands[0])?;
                let value = self.get_value(operands[1])?;
                let packed = operands[2].as_immd();
                if packed < 0 {
                    return Err(RuntimeError::internal(format!(
                        "invalid field access operand {packed}"
                    )));
                }
                let (layout_id, slot) = decode_field_access(packed);
                let Value::Object(gc) = object else {
                    return Err(RuntimeError::invalid_operation(
                        crate::bytecode::OperateKind::PropertySet,
                        format!("field write requires a struct object, got {object:?}"),
                    ));
                };
                let mut borrowed = gc.borrow_mut();
                let Object::Struct(st) = &mut *borrowed else {
                    return Err(RuntimeError::invalid_operation(
                        crate::bytecode::OperateKind::PropertySet,
                        format!(
                            "field write requires a struct object, got {}",
                            borrowed.type_name()
                        ),
                    ));
                };
                st.set_slot(layout_id, slot, value)?;
            }

            // Range Operations
            Opcode::Range => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let range = Range::new(lhs, rhs)?;
                let range_obj = self.heap.alloc(Object::Range(range));
                self.set_value(operands[0], Value::Object(range_obj))?;
                self.gc_safepoint();
            }
            Opcode::RangeInclusive => {
                let lhs = self.get_value(operands[1])?;
                let rhs = self.get_value(operands[2])?;
                let range = Range::inclusive(lhs, rhs)?;
                let range_obj = self.heap.alloc(Object::Range(range));
                self.set_value(operands[0], Value::Object(range_obj))?;
                self.gc_safepoint();
            }
            Opcode::RangeFull => {
                let range = Range::range_full();
                let range_obj = self.heap.alloc(Object::Range(range));
                self.set_value(operands[0], Value::Object(range_obj))?;
                self.gc_safepoint();
            }
            Opcode::RangeFrom => {
                let lhs = self.get_value(operands[1])?;
                let range = Range::range_from(lhs)?;
                let range_obj = self.heap.alloc(Object::Range(range));
                self.set_value(operands[0], Value::Object(range_obj))?;
                self.gc_safepoint();
            }
            Opcode::RangeTo => {
                let lhs = self.get_value(operands[1])?;
                let range = Range::range_to(lhs)?;
                let range_obj = self.heap.alloc(Object::Range(range));
                self.set_value(operands[0], Value::Object(range_obj))?;
                self.gc_safepoint();
            }
            Opcode::RangeToInclusive => {
                let lhs = self.get_value(operands[1])?;
                let range = Range::range_to_inclusive(lhs)?;
                let range_obj = self.heap.alloc(Object::Range(range));
                self.set_value(operands[0], Value::Object(range_obj))?;
                self.gc_safepoint();
            }

            // Iteration Support
            Opcode::MakeIter => {
                let obj = self.get_value(operands[1])?;
                let iter = obj.make_iterator()?;
                let enum_obj = self.heap.alloc(Object::Enumerator(iter));
                self.set_value(operands[0], Value::Object(enum_obj))?;
                self.gc_safepoint();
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

            // Object Method Call / Native call：正常由 `exec_instruction` 分流；
            // 这里保留防御性分派，避免直接调用 `run_instruction` 时误落到 unsupported。
            Opcode::CallMethod => return self.exec_call_method_step(operands),

            Opcode::CallNative => return self.exec_call_native_step(operands),

            opcode => {
                return Err(RuntimeError::internal(format!(
                    "unsupported opcode: {opcode:?}"
                )));
            }
        }

        self.state.jump_offset(1);
        Ok(())
    }

    /// 当前调用指令处的调用者状态快照（必须在推进 pc / 压回调实参之前取）。
    fn caller_state(&self) -> CallerState {
        CallerState {
            pc: self.state.pc,
            rsp: self.state.rsp,
            rbp: self.state.rbp,
            depth: self.state.frames.len(),
        }
    }

    /// 续体完成：恢复调用者栈指针/帧基址，把结果放进 R0 并跳到调用指令下一条。
    fn finish_continuation(
        &mut self,
        caller: CallerState,
        result: Value,
    ) -> Result<(), RuntimeError> {
        self.state.rsp = caller.rsp;
        self.state.rbp = caller.rbp;
        self.state.set_register(RETURN_REGISTER, result)?;
        self.state.pc = caller.pc + 1;
        // 续体完成（pcall/数组高阶方法）可能刚分配结果数组；R0 已写入，
        // 调用者栈/帧已恢复，是安全点。
        self.gc_safepoint();
        Ok(())
    }

    /// pcall 完成：`[ok, value]`。
    fn finish_pcall(
        &mut self,
        caller: CallerState,
        ok: bool,
        value: Value,
    ) -> Result<(), RuntimeError> {
        let result = self.new_array(vec![Value::Bool(ok), value]);
        self.finish_continuation(caller, result)
    }

    /// 打开回调：脚本函数打开 `callback` 帧并返回 `None`；原生函数同步执行并返回
    /// `Some(value)`（不产生 Rust 递归，除非宿主原生函数自己调用 `VM::call_value`）。
    fn open_cont_callback(
        &mut self,
        callable: &Value,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        let Value::Object(obj) = callable else {
            return Err(RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::Call,
                format!("value is not callable: {callable:?}"),
            ));
        };
        enum Kind {
            Script(FunctionId, usize),
            Native(NativeFunctionObject),
        }
        let kind = {
            let borrowed = obj.borrow();
            match &*borrowed {
                Object::Function(func) => Kind::Script(func.id, func.param_count),
                Object::NativeFunction(nf) => Kind::Native(nf.clone()),
                other => {
                    return Err(RuntimeError::invalid_operation(
                        crate::bytecode::OperateKind::Call,
                        format!("{} is not callable", other.type_name()),
                    ));
                }
            }
        };
        match kind {
            Kind::Script(func_id, param_count) => {
                if param_count != args.len() {
                    return Err(RuntimeError::invalid_argument_count(
                        param_count,
                        args.len(),
                    ));
                }
                let Some(entry) = self.function_entry(func_id) else {
                    return Err(RuntimeError::SymbolNotFound {
                        name: format!("{func_id:?}"),
                    });
                };
                let saved_rsp = self.state.rsp;
                // 溢出实参先逆序压栈（arg[8] 位于栈顶），再把前 8 个装入实参寄存器。
                for arg in args.iter().skip(ARG_REGISTER_COUNT).rev() {
                    if let Err(err) = self.state.push(arg.clone()) {
                        self.state.rsp = saved_rsp;
                        return Err(err);
                    }
                }
                for (index, arg) in args.iter().take(ARG_REGISTER_COUNT).enumerate() {
                    if let Err(err) = self.state.set_register(ARG_REGISTERS[index], arg.clone()) {
                        self.state.rsp = saved_rsp;
                        return Err(err);
                    }
                }
                if let Err(err) = self.state.open_callback_frame(entry, Some(*obj)) {
                    self.state.rsp = saved_rsp;
                    return Err(err);
                }
                Ok(None)
            }
            Kind::Native(nf) => {
                let program = self.program.clone();
                let ret = nf.call(self, Value::Null, args, &program)?;
                Ok(Some(ret))
            }
        }
    }

    /// 回调返回后恢复内建操作；可能继续发起下一个回调（原生回调同步完成时循环），
    /// 直到操作结束并写回结果，或打开下一个脚本回调帧。
    fn resume_continuation(&mut self, ret: Value) -> Result<(), RuntimeError> {
        let mut ret = ret;
        loop {
            let Some(mut continuation) = self.continuations.pop() else {
                return Err(RuntimeError::internal(
                    "callback returned without an active continuation",
                ));
            };
            let caller = continuation.caller();
            self.state.rsp = caller.rsp;
            self.state.rbp = caller.rbp;

            let Continuation::Array {
                op,
                predicate,
                elements,
                index,
                acc,
                results,
                ..
            } = &mut continuation
            else {
                // pcall 回调成功返回：[true, value]。
                return self.finish_pcall(caller, true, ret);
            };
            let op = *op;

            let done_result: Option<Value> = match op {
                CallbackOp::Map => {
                    results.push(ret);
                    *index += 1;
                    if *index >= elements.len() {
                        Some(self.new_array(std::mem::take(results)))
                    } else {
                        None
                    }
                }
                CallbackOp::Filter => {
                    if ret.is_truthy() {
                        results.push(elements[*index].clone());
                    }
                    *index += 1;
                    if *index >= elements.len() {
                        Some(self.new_array(std::mem::take(results)))
                    } else {
                        None
                    }
                }
                CallbackOp::Find => {
                    if ret.is_truthy() {
                        Some(elements[*index].clone())
                    } else {
                        *index += 1;
                        if *index >= elements.len() {
                            Some(Value::Null)
                        } else {
                            None
                        }
                    }
                }
                CallbackOp::FindIndex => {
                    if ret.is_truthy() {
                        Some(Value::Int(*index as i64))
                    } else {
                        *index += 1;
                        if *index >= elements.len() {
                            Some(Value::Int(-1))
                        } else {
                            None
                        }
                    }
                }
                CallbackOp::ForEach => {
                    *index += 1;
                    if *index >= elements.len() {
                        Some(Value::Null)
                    } else {
                        None
                    }
                }
                CallbackOp::Every => {
                    if !ret.is_truthy() {
                        Some(Value::Bool(false))
                    } else {
                        *index += 1;
                        if *index >= elements.len() {
                            Some(Value::Bool(true))
                        } else {
                            None
                        }
                    }
                }
                CallbackOp::Some => {
                    if ret.is_truthy() {
                        Some(Value::Bool(true))
                    } else {
                        *index += 1;
                        if *index >= elements.len() {
                            Some(Value::Bool(false))
                        } else {
                            None
                        }
                    }
                }
                CallbackOp::Reduce => {
                    *acc = ret;
                    *index += 1;
                    if *index >= elements.len() {
                        Some(acc.clone())
                    } else {
                        None
                    }
                }
            };
            if let Some(result) = done_result {
                return self.finish_continuation(caller, result);
            }

            // 继续下一个回调：回调实参按声明参数个数适配（map 可只声明 |x|）。
            let callback_args = match op {
                CallbackOp::Reduce => vec![
                    acc.clone(),
                    elements[*index].clone(),
                    Value::Int(*index as i64),
                ],
                _ => vec![elements[*index].clone(), Value::Int(*index as i64)],
            };
            let adapted = self.callback_args(predicate, &callback_args);
            let callable = predicate.clone();
            self.continuations.push(continuation);
            match self.open_cont_callback(&callable, &adapted)? {
                Some(value) => {
                    ret = value;
                    continue;
                }
                None => return Ok(()),
            }
        }
    }

    /// 错误传播/捕获：按续体栈从内到外展开。`pcall` 续体捕获错误并变成
    /// `[false, message]` 继续执行；数组高阶方法不捕获，丢弃续体并继续向外传播。
    fn handle_error(&mut self, error: RuntimeError, pc: usize) -> Result<(), RuntimeError> {
        self.handle_error_until(error, pc, 0)
    }

    fn handle_error_until(
        &mut self,
        error: RuntimeError,
        pc: usize,
        cont_base: usize,
    ) -> Result<(), RuntimeError> {
        let mut traced = self.attach_trace(error, pc);
        while self.continuations.len() > cont_base {
            let Some(continuation) = self.continuations.pop() else {
                break;
            };
            let caller = continuation.caller();
            self.state.frames.truncate(caller.depth);
            self.state.rsp = caller.rsp;
            self.state.rbp = caller.rbp;
            if matches!(continuation, Continuation::Pcall { .. }) {
                let value = match super::vm::stdlib::error_value(self, traced.clone()) {
                    Ok(value) => value,
                    Err(next) => {
                        traced = self.attach_trace(next, caller.pc);
                        continue;
                    }
                };
                return self.finish_pcall(caller, false, value);
            }
            // 数组高阶方法错误向上冒泡：回到调用点（outer pcall 仍可捕获）。
            self.state.pc = caller.pc.saturating_add(1);
        }
        Err(traced)
    }

    /// 启动 `pcall(callable, args...)`：脚本可调用值走回调帧 + 续体；原生/不可调用
    /// 值同步执行并直接得到 `[bool, value]`。
    fn start_pcall(&mut self, args: Vec<Value>) -> Result<(), RuntimeError> {
        let caller = self.caller_state();
        if args.is_empty() {
            return Err(RuntimeError::invalid_argument_count(1, 0));
        }
        let callable = args[0].clone();
        let call_args = args[1..].to_vec();

        let Value::Object(obj) = &callable else {
            let err = RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::Call,
                format!("value is not callable: {callable:?}"),
            );
            let value = stdlib::error_value(self, err)?;
            return self.finish_pcall(caller, false, value);
        };
        enum Kind {
            Script(usize),
            Native(NativeFunctionObject),
            NotCallable(String),
        }
        let kind = {
            let borrowed = obj.borrow();
            match &*borrowed {
                Object::Function(func) => Kind::Script(func.param_count),
                Object::NativeFunction(nf) => Kind::Native(nf.clone()),
                other => Kind::NotCallable(other.type_name().to_string()),
            }
        };
        match kind {
            Kind::NotCallable(type_name) => {
                let err = RuntimeError::invalid_operation(
                    crate::bytecode::OperateKind::Call,
                    format!("{type_name} is not callable"),
                );
                let value = stdlib::error_value(self, err)?;
                self.finish_pcall(caller, false, value)
            }
            Kind::Native(nf) => {
                let program = self.program.clone();
                let outcome = nf.call(self, Value::Null, &call_args, &program);
                match outcome {
                    Ok(value) => self.finish_pcall(caller, true, value),
                    Err(err) => {
                        let value = stdlib::error_value(self, err)?;
                        self.finish_pcall(caller, false, value)
                    }
                }
            }
            Kind::Script(param_count) => {
                if param_count != call_args.len() {
                    let err = RuntimeError::invalid_argument_count(param_count, call_args.len());
                    let value = stdlib::error_value(self, err)?;
                    return self.finish_pcall(caller, false, value);
                }
                self.continuations.push(Continuation::Pcall {
                    caller,
                    callable: callable.clone(),
                    args: call_args.clone(),
                });
                // 打开失败（如栈溢出）留给 handle_error 的 pcall 分支捕获。
                match self.open_cont_callback(&callable, &call_args)? {
                    Some(value) => {
                        // 不应出现（脚本函数只会开帧），防御性处理为成功结果。
                        self.resume_continuation(value)
                    }
                    None => Ok(()),
                }
            }
        }
    }

    /// 启动数组高阶方法：校验 arity/receiver，快照元素并建立续体，随后发起第一次回调。
    fn start_array_continuation(
        &mut self,
        op: CallbackOp,
        receiver: Value,
        args: &[Value],
    ) -> Result<(), RuntimeError> {
        let caller = self.caller_state();
        let (predicate, initial) = match op {
            CallbackOp::Reduce => {
                if args.is_empty() {
                    return Err(RuntimeError::invalid_argument_count(1, 0));
                }
                (args[0].clone(), args.get(1).cloned())
            }
            _ => {
                if args.len() != 1 {
                    return Err(RuntimeError::invalid_argument_count(1, args.len()));
                }
                (args[0].clone(), None)
            }
        };
        let elements = match &receiver {
            Value::Object(gc) => {
                let borrowed = gc.borrow();
                match &*borrowed {
                    Object::Array(arr) => arr.as_slice().to_vec(),
                    _ => return Err(builtin::wrong_receiver_for(&receiver, "Array")),
                }
            }
            _ => return Err(builtin::wrong_receiver_for(&receiver, "Array")),
        };

        let (index, acc) = match op {
            CallbackOp::Reduce => match initial {
                Some(value) => (0, value),
                None => {
                    if let Some(first) = elements.first() {
                        (1, first.clone())
                    } else {
                        (0, Value::Null)
                    }
                }
            },
            _ => (0, Value::Null),
        };

        if elements.is_empty() {
            let result = match op {
                CallbackOp::Reduce => acc,
                CallbackOp::Map | CallbackOp::Filter => self.new_array(Vec::new()),
                CallbackOp::Find | CallbackOp::ForEach => Value::Null,
                CallbackOp::FindIndex => Value::Int(-1),
                CallbackOp::Every => Value::Bool(true),
                CallbackOp::Some => Value::Bool(false),
            };
            return self.finish_continuation(caller, result);
        }
        // reduce 无 initial 且只有一个元素：start_idx=1，直接返回首元素。
        if op == CallbackOp::Reduce && index >= elements.len() {
            return self.finish_continuation(caller, acc);
        }

        let callback_args = match op {
            CallbackOp::Reduce => vec![
                acc.clone(),
                elements[index].clone(),
                Value::Int(index as i64),
            ],
            _ => vec![elements[index].clone(), Value::Int(index as i64)],
        };
        let adapted = self.callback_args(&predicate, &callback_args);
        let mut continuation = Continuation::Array {
            caller,
            op,
            predicate: predicate.clone(),
            elements,
            index,
            acc,
            results: Vec::new(),
        };
        // `acc` 可能在回调中变化；第一组实参已按当前值构造。
        let _ = &mut continuation;
        self.continuations.push(continuation);
        match self.open_cont_callback(&predicate, &adapted)? {
            Some(value) => self.resume_continuation(value),
            None => Ok(()),
        }
    }

    /// `CallMethod` 执行：内建回调方法转续体；其余同步调用后推进 pc。
    fn exec_call_method_step(&mut self, operands: &[Operand; 3]) -> Result<(), RuntimeError> {
        // 操作数：method_key, argc；receiver 在 R0，实参在 R1..R8 / 溢出栈。
        let object = self.get_value(Operand::Register(RETURN_REGISTER))?;
        let method_key = operands[0].as_immd();
        let raw_arg_count = operands[1].as_immd();
        if raw_arg_count < 0 {
            return Err(RuntimeError::internal("negative argument count"));
        }
        let arg_count = raw_arg_count as usize;
        let args = self.take_call_args(arg_count)?;

        if method_key >= 0 {
            let index = method_key as usize;
            if index >= builtin::BUILTIN_METHODS.len() {
                return Err(RuntimeError::internal(format!(
                    "invalid builtin method id {method_key}"
                )));
            }
            let method = builtin::BUILTIN_METHODS[index].method;
            if let Some(op) = CallbackOp::from_method(method) {
                return self.start_array_continuation(op, object, args.as_slice());
            }
            let spec = builtin::BUILTIN_METHODS[index].spec;
            let program = self.program.clone();
            let ret = (spec.call)(self, object, args.as_slice(), &program)?;
            self.state.set_register(RETURN_REGISTER, ret)?;
            self.state.jump_offset(1);
            Ok(())
        } else {
            // 宿主方法：按名字在接收者的方法表里找。
            let const_index = (-(method_key + 1)) as usize;
            let name = self.load_string(Operand::new_immd(const_index as isize))?;
            let ret = self.call_host_method(object, &name, args.as_slice())?;
            self.state.set_register(RETURN_REGISTER, ret)?;
            self.state.jump_offset(1);
            Ok(())
        }
    }

    /// `CallNative` 执行：内建 `pcall` 转续体；其余同步调用后推进 pc。
    fn exec_call_native_step(&mut self, operands: &[Operand; 3]) -> Result<(), RuntimeError> {
        // 操作数：argc；callable 在 R0，实参在 R1..R8 / 溢出栈。
        let func = self.get_value(Operand::Register(RETURN_REGISTER))?;
        let raw_arg_count = operands[0].as_immd();
        if raw_arg_count < 0 {
            return Err(RuntimeError::internal("negative argument count"));
        }
        let arg_count = raw_arg_count as usize;
        let Value::Object(native_obj) = func else {
            return Err(RuntimeError::invalid_operand(operands[0]));
        };
        let args = self.take_call_args(arg_count)?;
        let native = {
            let obj = native_obj.borrow();
            match &*obj {
                Object::NativeFunction(nf) => nf.clone(),
                _ => return Err(RuntimeError::invalid_operand(operands[0])),
            }
        };
        if matches!(&native, NativeFunctionObject::Builtin(spec) if spec.name == "pcall") {
            return self.start_pcall(args.into_vec());
        }
        let program = self.program.clone();
        let ret = native.call(self, Value::Null, args.as_slice(), &program)?;
        self.state.set_register(RETURN_REGISTER, ret)?;
        self.state.jump_offset(1);
        Ok(())
    }

    /// `CallEx` 的原生 `pcall` 值调用也走续体；不是则返回 `false` 交给常规路径。
    fn try_start_call_ex_pcall(&mut self, inst: &Bytecode) -> Result<bool, RuntimeError> {
        let argc = inst.operands[0].as_immd();
        if argc < 0 {
            return Err(RuntimeError::internal("negative argument count"));
        }
        let argc = argc as usize;
        // 操作数：argc；callable 在 R0。
        let callable = self.get_value(Operand::Register(RETURN_REGISTER))?;
        let Value::Object(obj) = &callable else {
            return Ok(false);
        };
        let is_pcall = {
            let borrowed = obj.borrow();
            matches!(&*borrowed, Object::NativeFunction(NativeFunctionObject::Builtin(spec)) if spec.name == "pcall")
        };
        if !is_pcall {
            return Ok(false);
        }
        let args = self.take_call_args(argc)?;
        self.start_pcall(args.into_vec())?;
        Ok(true)
    }

    /// 按 `FunctionId` 构造脚本函数值（用于宿主 `Session::call_function` /
    /// 低层 `VM::call_value`）；函数必须在 `symtab` 里。
    pub fn function_value(&mut self, func_id: FunctionId) -> Result<Value, RuntimeError> {
        if !self.program.symtab.contains_key(&func_id) {
            return Err(RuntimeError::SymbolNotFound {
                name: format!("function `{func_id}`"),
            });
        }
        self.get_value(Operand::Symbol(func_id.as_usize() as u32))
    }

    /// 读取宿主全局（`Environment` 变量）的当前值，快照成 `OwnedValue`。
    ///
    /// `Session::get_global` 的底层实现；函数型全局不能快照成 owned 值，返回错误。
    pub(crate) fn get_global_owned(
        &mut self,
        name: &str,
    ) -> Result<Option<OwnedValue>, RuntimeError> {
        self.ensure_prepared()?;
        match self.env.get(name) {
            None => Ok(None),
            Some(EnvVariable::Owned(value)) => Ok(Some(value.clone())),
            Some(EnvVariable::Value(value)) => value.to_owned_value().map(Some),
            Some(EnvVariable::Function(_)) => Err(RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::Call,
                format!("global `{name}` is a function; use Session::call_function"),
            )),
            Some(EnvVariable::Deferred(_)) => Err(RuntimeError::internal(format!(
                "global `{name}` was not materialized before execution"
            ))),
        }
    }

    /// 写入宿主全局（`Environment` 变量）的当前值；脚本里的 `load_env` 会读到新值。
    pub(crate) fn set_global_owned(
        &mut self,
        name: &str,
        value: OwnedValue,
    ) -> Result<(), RuntimeError> {
        self.ensure_prepared()?;
        let value = value.to_value(self)?;
        if let Some(index) = self.env_slot_indices.get(name).copied() {
            // 先写入槽位（GC 根），再同步 env 快照。
            self.env_slots[index] = Some(value.clone());
        }
        self.env
            .symbols
            .insert(name.to_string(), EnvVariable::Value(value));
        Ok(())
    }

    /// 写入环境变量槽位（脚本 `store_env`）：先更新 GC 根 `env_slots`，再同步
    /// `env` 快照，使 `Session::get_global` 能看到脚本写入的新值。
    fn store_env_slot(&mut self, slot: usize, value: Value) -> Result<(), RuntimeError> {
        let name = self
            .program
            .env_names
            .get(slot)
            .cloned()
            .ok_or_else(|| RuntimeError::internal("invalid env slot"))?;
        self.env_slots[slot] = Some(value.clone());
        self.env
            .symbols
            .insert(name.to_string(), EnvVariable::Value(value));
        Ok(())
    }

    /// 执行切片：数组返回新数组（从堆分配），字符串返回子串；范围越界报 RangeError。
    fn make_slice_value(&mut self, object: Value, range: Value) -> Result<Value, RuntimeError> {
        let Value::Object(range_obj) = range else {
            return Err(RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::MakeSlice,
                "not a range",
            ));
        };
        let get_range = |len: usize| -> Result<(usize, usize), RuntimeError> {
            let borrowed = range_obj.borrow();
            match &*borrowed {
                Object::Range(r) => r.get_range(len),
                _ => Err(RuntimeError::invalid_operation(
                    crate::bytecode::OperateKind::MakeSlice,
                    "not a range",
                )),
            }
        };
        let mut elements: Option<Vec<Value>> = None;
        let mut text: Option<String> = None;
        match &object {
            Value::String(s) => {
                let chars: Vec<char> = s.chars().collect();
                let (start, end) = get_range(chars.len())?;
                text = Some(chars[start..end].iter().collect());
            }
            Value::Object(gc) => {
                let borrowed = gc.borrow();
                match &*borrowed {
                    Object::Array(arr) => {
                        let (start, end) = get_range(arr.len())?;
                        elements =
                            Some(arr.iter().skip(start).take(end - start).cloned().collect());
                    }
                    Object::String(s) => {
                        let chars: Vec<char> = s.as_str().chars().collect();
                        let (start, end) = get_range(chars.len())?;
                        text = Some(chars[start..end].iter().collect());
                    }
                    other => {
                        return Err(RuntimeError::invalid_operation(
                            crate::bytecode::OperateKind::MakeSlice,
                            format!("not sliceable: {}", other.type_name()),
                        ));
                    }
                }
            }
            other => {
                return Err(RuntimeError::invalid_operation(
                    crate::bytecode::OperateKind::MakeSlice,
                    format!("not sliceable: {}", other.type_name()),
                ));
            }
        }
        if let Some(elements) = elements {
            return Ok(self.new_array(elements));
        }
        Ok(Value::String(Arc::from(text.unwrap_or_default())))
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
                let param_count = self.function_param_count(func_id).unwrap_or(0);
                let gc = self
                    .heap
                    .alloc(Object::Function(super::object::FunctionObject::new(
                        func_id,
                        param_count,
                    )));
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

    /// 从数据栈取当前调用的实参；小实参（≤4）用栈上数组，避免 Vec 分配。
    fn take_call_args(&self, argc: usize) -> Result<CallArgs, RuntimeError> {
        if argc > STACK_MAX {
            return Err(RuntimeError::StackOverflow);
        }
        if argc <= INLINE_CALL_ARGS {
            let mut values = std::array::from_fn(|_| Value::Null);
            for (index, slot) in values.iter_mut().enumerate().take(argc) {
                *slot = self.state.call_arg(index, argc)?;
            }
            Ok(CallArgs::Inline(values, argc))
        } else {
            let mut values = Vec::with_capacity(argc);
            for index in 0..argc {
                values.push(self.state.call_arg(index, argc)?);
            }
            Ok(CallArgs::Heap(values))
        }
    }

    fn load_string(&self, operand: Operand) -> Result<Arc<str>, RuntimeError> {
        let const_id = operand.as_immd();
        let name = &self.program.constants[const_id as usize];
        match name {
            Constant::String(name) => Ok(name.clone()),
        }
    }

    // 值运算辅助方法（委托给 Object）
    fn add_values(&self, lhs: Value, rhs: Value) -> Result<Value, RuntimeError> {
        match (&lhs, &rhs) {
            // 整数运算统一 checked：溢出返回 Overflow（与除法/取余/abs 一致），
            // 浮点遵循 IEEE 754（可产生 inf/NaN）。
            (Value::Int(a), Value::Int(b)) => a
                .checked_add(*b)
                .map(Value::Int)
                .ok_or(RuntimeError::Overflow),
            (Value::Float(a), Value::Float(b)) => Ok(Value::Float(a + b)),
            (Value::String(a), Value::String(b)) => Ok(Value::String(Arc::from(format!("{a}{b}")))),
            (Value::Object(obj), _) => obj.borrow().add(&rhs),
            _ => Err(RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::Add,
                format!("lhs: {lhs:?}, rhs: {rhs:?}"),
            )),
        }
    }

    fn sub_values(&self, lhs: Value, rhs: Value) -> Result<Value, RuntimeError> {
        match (&lhs, &rhs) {
            (Value::Int(a), Value::Int(b)) => a
                .checked_sub(*b)
                .map(Value::Int)
                .ok_or(RuntimeError::Overflow),
            (Value::Float(a), Value::Float(b)) => Ok(Value::Float(a - b)),
            (Value::Object(obj), _) => obj.borrow().sub(&rhs),
            _ => Err(RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::Subtract,
                format!("lhs: {lhs:?}, rhs: {rhs:?}"),
            )),
        }
    }

    fn mul_values(&self, lhs: Value, rhs: Value) -> Result<Value, RuntimeError> {
        match (&lhs, &rhs) {
            (Value::Int(a), Value::Int(b)) => a
                .checked_mul(*b)
                .map(Value::Int)
                .ok_or(RuntimeError::Overflow),
            (Value::Float(a), Value::Float(b)) => Ok(Value::Float(a * b)),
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
            Value::Int(i) => i
                .checked_neg()
                .map(Value::Int)
                .ok_or(RuntimeError::Overflow),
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
                    "cannot compare NaN".to_string(),
                ))
            }
            (Value::String(a), Value::String(b)) => Ok(a.as_ref().cmp(b.as_ref())),
            // Char 按 Unicode 标量值排序；与相等比较（==/!=）策略一致。
            (Value::Char(a), Value::Char(b)) => Ok(a.cmp(b)),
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
                type EnumPair = (Arc<str>, Vec<Value>, Arc<str>, Vec<Value>);
                let pair: Option<EnumPair> = {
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

/// 调用内建回调前的调用者状态快照（pc/rsp/rbp/帧深度）。
#[derive(Debug, Clone, Copy)]
struct CallerState {
    /// 触发内建操作的字节码指令 pc（CallNative/CallMethod/CallEx）。
    pc: usize,
    /// 调用指令处的 rsp（实参/备份已压栈，尚未清理）。
    rsp: usize,
    /// 调用指令处的 rbp（当前脚本帧基址）。
    rbp: usize,
    /// 调用指令处的帧深度；错误展开时回退到这里。
    depth: usize,
}

/// 数组高阶方法（由 VM 续体驱动，不再经 Rust 递归重入脚本）。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum CallbackOp {
    Map,
    Filter,
    Find,
    FindIndex,
    ForEach,
    Every,
    Some,
    Reduce,
}

impl CallbackOp {
    fn from_method(method: builtin::BuiltinMethod) -> Option<Self> {
        use builtin::BuiltinMethod;
        match method {
            BuiltinMethod::Map => Some(CallbackOp::Map),
            BuiltinMethod::Filter => Some(CallbackOp::Filter),
            BuiltinMethod::Find => Some(CallbackOp::Find),
            BuiltinMethod::FindIndex => Some(CallbackOp::FindIndex),
            BuiltinMethod::ForEach => Some(CallbackOp::ForEach),
            BuiltinMethod::Every => Some(CallbackOp::Every),
            BuiltinMethod::Some => Some(CallbackOp::Some),
            BuiltinMethod::Reduce => Some(CallbackOp::Reduce),
            _ => None,
        }
    }
}

/// 内建回调的显式续体：替代 native 回调里 `call_value` 的 Rust 递归。
///
/// 每次需要调用脚本回调时，续体保存快照/中间值并打开一个 `callback` 帧；回调
/// `Ret` 后由 `resume_continuation` 恢复并继续，直到操作完成，再把结果写入 R0
/// 并跳到调用指令的下一条。续体里的 `Value` 都是 GC 根。
#[derive(Debug)]
enum Continuation {
    /// `pcall(callable, args...)`：成功/失败都汇成 `[bool, value]`。
    Pcall {
        caller: CallerState,
        callable: Value,
        args: Vec<Value>,
    },
    /// 数组高阶方法：map/filter/find/find_index/for_each/every/some/reduce。
    Array {
        caller: CallerState,
        op: CallbackOp,
        predicate: Value,
        elements: Vec<Value>,
        /// 下一次要回调的元素下标。
        index: usize,
        /// reduce 累加器；其它操作未使用。
        acc: Value,
        /// map 结果 / filter 保留元素。
        results: Vec<Value>,
    },
}

impl Continuation {
    fn caller(&self) -> CallerState {
        match self {
            Continuation::Pcall { caller, .. } | Continuation::Array { caller, .. } => *caller,
        }
    }

    fn trace_values(&self, f: &mut impl FnMut(&Value)) {
        match self {
            Continuation::Pcall {
                callable,
                args,
                caller: _,
            } => {
                f(callable);
                for arg in args {
                    f(arg);
                }
            }
            Continuation::Array {
                op: _,
                predicate,
                elements,
                index: _,
                acc,
                results,
                caller: _,
            } => {
                f(predicate);
                for element in elements {
                    f(element);
                }
                f(acc);
                for result in results {
                    f(result);
                }
            }
        }
    }
}

/// 计算当前状态下需要作为 GC 根扫描的数据栈下标。
///
/// 每个帧（含主程序）有局部窗口 `[base, base + stack_size)`：只扫描该帧当前/
/// 挂起 pc 处活跃的槽位；窗口之外（调用实参、寄存器备份、临时 push、host 同步
/// 调用保存的寄存器等）全部扫描。这样死亡局部槽不会长期保活大对象，同时
/// 跨帧实参/备份/挂起值仍是精确根。
fn live_stack_indices(state: &State, program: &Module) -> Vec<usize> {
    let end = state.rsp.min(STACK_MAX);
    if end == 0 {
        return Vec::new();
    }
    let frames = &state.frames;
    let main_pc = match frames.first() {
        Some(first) => first.return_pc.saturating_sub(1),
        None => state.pc,
    };
    let main_end = state.main_stack_size.min(end);

    let mut active: BTreeSet<usize> = BTreeSet::new();
    let mut windows: Vec<(usize, usize)> = Vec::new();
    if main_end > 0 {
        windows.push((0, main_end));
        if let Some(slots) = program.live_slots.get(&main_pc) {
            for &slot in slots {
                if slot < main_end {
                    active.insert(slot);
                }
            }
        }
    }
    for (index, frame) in frames.iter().enumerate() {
        let frame_pc = if index + 1 == frames.len() {
            state.pc
        } else {
            frames[index + 1].return_pc.saturating_sub(1)
        };
        let start = frame.base.min(end);
        let window_end = (frame.base + frame.stack_size).min(end);
        if window_end <= start {
            continue;
        }
        windows.push((start, window_end));
        if let Some(slots) = program.live_slots.get(&frame_pc) {
            for &slot in slots {
                let idx = start + slot;
                if idx < window_end {
                    active.insert(idx);
                }
            }
        }
    }

    let mut indices: Vec<usize> = active.into_iter().collect();
    for idx in 0..end {
        if windows
            .iter()
            .any(|&(start, end)| idx >= start && idx < end)
        {
            continue;
        }
        indices.push(idx);
    }
    indices.sort_unstable();
    indices.dedup();
    indices
}

/// VM 根集合，用于 GC 追踪。
struct VMRoots<'a> {
    state: &'a mut State,
    global_object: &'a mut Gc<Object>,
    function_cache: &'a BTreeMap<FunctionId, Gc<Object>>,
    env: &'a Environment,
    env_slots: &'a [Option<Value>],
    roots: &'a RootStack,
    program: &'a Module,
    continuations: &'a [Continuation],
}

impl Trace for VMRoots<'_> {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        self.state.trace_into(self.program, worklist);
        // 内建回调续体里的快照元素 / 回调对象 / 累加器 / 中间结果都是 GC 根。
        for continuation in self.continuations {
            continuation.trace_values(&mut |value| {
                if let Value::Object(gc) = value {
                    gc.trace(worklist);
                }
            });
        }
        // 全局对象
        self.global_object.trace(worklist);
        for gc in self.function_cache.values() {
            gc.trace(worklist);
        }
        // 环境变量（仅物化后的 `Value` 可能持有 Gc；Owned 不含 Gc）
        for var in self.env.symbols.values() {
            if let EnvVariable::Value(v) = var
                && let Value::Object(gc) = v
            {
                gc.trace(worklist);
            }
        }
        // 环境槽位里的预物化值（函数型全局的 NativeFunction 只在这里持有）。
        for slot in self.env_slots {
            if let Some(Value::Object(gc)) = slot {
                gc.trace(worklist);
            }
        }
        // 内建回调等同步重入期间用 `VM::root` 钉住的对象。
        {
            let guard = self
                .roots
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner());
            for entry in guard.iter() {
                entry.gc.trace(worklist);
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
    /// 帧入口 `AddC rsp += n` 分配的局部槽数量；GC 只扫描该窗口内的活跃槽。
    stack_size: usize,
    /// 该帧是否是内建回调（pcall / 数组高阶方法）的脚本回调帧；返回时恢复续体。
    callback: bool,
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
    /// 32 个通用寄存器（R0..R31）；Rsp/Rbp 是栈寻址伪寄存器，不在寄存器文件里。
    /// R1..R8 是调用约定实参寄存器，R0 是返回值/callable，其余为分配池。
    pub registers: [Value; 32],
    frames: Vec<Frame>,
    /// 主程序入口 `AddC rsp += n` 分配的局部槽数量（主程序没有 Frame）。
    main_stack_size: usize,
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
            main_stack_size: 0,
            rsp: 0,
            rbp: 0,
            pc: 0,
        }
    }

    /// 把执行上下文中的 GC 根（活跃/临时数据栈槽、寄存器、闭包帧）加入 worklist。
    ///
    /// 帧内局部窗口只扫描该 pc 活跃的槽位（`Module::live_slots`），死槽位不再
    /// 保活对象；局部窗口之外的实参、备份、临时 push 区域全量扫描。
    pub(crate) fn trace_into(&self, program: &Module, worklist: &mut Vec<Gc<Object>>) {
        for index in live_stack_indices(self, program) {
            if let Value::Object(gc) = &self.data_stack[index] {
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

    /// 顶层脚本完成（Ret/Halt）后清理执行上下文：栈/寄存器里的旧值不再作为
    /// GC 根长期保活对象（返回值已由调用方 clone 出去；后续 host 调用会重新保存/恢复）。
    fn clear_after_completion(&mut self) {
        self.registers = std::array::from_fn(|_| Value::Null);
        self.frames.clear();
        self.rsp = 0;
        self.rbp = 0;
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
            stack_size: 0,
            callback: false,
        });
        self.rbp = self.rsp;
        self.jump(callee_pc);
        Ok(())
    }

    /// 打开一个由 VM 续体驱动的脚本回调帧；`Ret` 时不会直接返回字节码调用方，
    /// 而是交给 `resume_continuation` 恢复内建操作。
    pub fn open_callback_frame(
        &mut self,
        callee_pc: usize,
        closure: Option<Gc<Object>>,
    ) -> Result<(), RuntimeError> {
        self.open_frame_with_closure(callee_pc, closure)?;
        if let Some(frame) = self.frames.last_mut() {
            frame.callback = true;
        }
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

    /// 读取当前调用的第 `index` 个实参。
    ///
    /// 寄存器传参 ABI：`arg[i]`（i < 8）在 `ARG_REGISTERS[i]`（R1..R8）；超出
    /// 8 个的溢出实参按逆序压栈，arg[8] 位于 `rsp - 1`，arg[i] 位于
    /// `rsp - 1 - (i - 8)`。调用方/被调帧的 `rbp` 在溢出实参之上。
    pub fn call_arg(&self, index: usize, argc: usize) -> Result<Value, RuntimeError> {
        if index >= argc {
            return Err(RuntimeError::internal("argument index out of range"));
        }
        if let Some(register) = ARG_REGISTERS.get(index) {
            return self.get_register(*register);
        }
        let overflow = index - ARG_REGISTER_COUNT;
        let Some(pos) = self.rsp.checked_sub(overflow + 1) else {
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
    fn register_file_is_thirty_two_general_registers() {
        let mut state = State::new();
        assert_eq!(state.registers.len(), 32);
        assert_eq!(RETURN_REGISTER, Register::R0);
        assert!(matches!(
            state.get_register(Register::Rsp),
            Err(RuntimeError::InvalidRegisterAccess(_))
        ));
        assert!(matches!(
            state.set_register(Register::Rbp, Value::Null),
            Err(RuntimeError::InvalidRegisterAccess(_))
        ));
        assert!(state.set_register(Register::R31, Value::Int(5)).is_ok());
        assert_eq!(
            format!("{}", state.get_register(Register::R31).unwrap()),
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
    fn call_args_use_argument_registers_with_stack_overflow() {
        let mut state = State::new();
        for (index, register) in ARG_REGISTERS.iter().enumerate() {
            state
                .set_register(*register, Value::Int(index as i64 + 1))
                .unwrap();
        }
        // 溢出实参按逆序压栈：arg9 先入栈，arg8 后入栈（位于 rsp-1）。
        state.push(Value::Int(90)).unwrap();
        state.push(Value::Int(80)).unwrap();

        for index in 0..ARG_REGISTER_COUNT {
            assert_eq!(
                format!("{}", state.call_arg(index, 10).unwrap()),
                format!("{}", index + 1)
            );
        }
        assert_eq!(format!("{}", state.call_arg(8, 10).unwrap()), "80");
        assert_eq!(format!("{}", state.call_arg(9, 10).unwrap()), "90");
        assert!(state.call_arg(10, 10).is_err());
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
