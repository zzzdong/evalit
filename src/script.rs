//! 脚本任务：把「编译」和「执行」打包成一个可独立移动的单元。
//!
//! # 为什么需要它
//!
//! `eval::eval` / `eval::eval_async` 是「一次性」入口：编译 + 执行 + 返回。
//! 但在 HTTP 网关这类场景里，宿主通常想：
//!
//! - **先编译、后执行**（同一段脚本被多个请求复用）；
//! - 给执行加上护栏（步数 / 超时 / 内存）；
//! - 把执行放到 tokio 的阻塞线程池上，**不占用工作线程**。
//!
//! `Script` 就是为此准备的：它持有编译产物与环境，可以自由移动
//! （`Send`），既能同步执行，也能异步执行。
//!
//! # 推荐用法：先编译，后执行
//!
//! 这是 evalit 的**推荐用法**。先把源码编译成字节码 `Module`，得到
//! `Script`，然后可以重复执行而无需重新编译：
//!
//! ```rust
//! use evalit::{Environment, Script};
//!
//! let env = Environment::new();
//!
//! // 1️⃣ 编译：源码 → 字节码 Module（一次即可，可缓存复用）
//! let script = Script::compile(
//!     "let s = 0; for i in 0..=100 { s += i; } return s;",
//!     env.clone(),
//! )?;
//!
//! // 2️⃣ 执行：字节码 → 值（可重复执行，可挂护栏）
//! let ret = script.run_blocking()?;
//! assert_eq!(ret, Some(evalit::OwnedValue::Int(5050)));
//! # Ok::<_, evalit::Error<'static>>(())
//! ```
//!
//! # 护栏：步数 / 超时 / 内存
//!
//! `Script::compile` 之后可以挂上执行护栏，防止脚本死循环或耗尽资源：
//!
//! ```rust
//! # use evalit::{Environment, Script};
//! # let env = Environment::new();
//! let script = Script::compile("loop { }", env.clone())?
//!     .with_step_limit(10_000)   // 最多执行 1 万步
//!     .with_timeout(std::time::Duration::from_secs(1)); // 最多运行 1 秒
//! # let _ = script;
//! # Ok::<_, evalit::Error<'static>>(())
//! ```
//!
//! # 构造方式
//!
//! - [`Script::compile`]：从源码字符串编译，推荐方式；
//! - [`Script::from_module`]：从已有的编译产物 `Arc<Module>` 构造（会重新做字节码
//!   验证，坏模块返回 `VerifyError`），适合跨线程共享同一份编译产物；
//!
//! # 执行方式
//!
//! - [`Script::run_blocking`]：同步阻塞执行，适合 CPU 密集脚本（配合
//!   `tokio::task::spawn_blocking`）；
//! - [`Script::run`]：异步执行，返回的 future 是 `Send` + `'static`，
//!   可直接交给 `tokio::spawn`；
//! - [`Script::run_blocking_as`] / [`Script::run_as`]：执行并把结果
//!   转换成 Rust 类型 `T: FromValue`；
//! - [`Script::run_blocking_serde`] / [`Script::run_serde`]：执行并用
//!   serde 把结果反序列化为 `T: DeserializeOwned`。
//!
//! # 线程安全
//!
//! `Script` 实现 `Send`（**不**实现 `Sync`：`Environment` 可以持有 VM 内部
//! `Value`/`Gc` 句柄，`Gc` 只在所属 VM/线程内可解引用），可在线程间移动。
//! 执行入口 `run` / `run_blocking` 及 `run_*_as` / `run_*_serde` 只借用 `&self`，
//! 可在同一 `Script` 上重复调用（每次执行各自物化环境与 VM，共享 `Arc<Module>`
//! 字节码）；需要跨线程共享编译产物时用 `Arc<Module>` + `Script::from_module`
//! 分别构造。

use std::sync::Arc;
use std::time::Duration;

use crate::compiler::Compiler;
use crate::runtime::{Environment, Limits, VM};
use crate::{Error, OwnedValue};

/// 一个已编译的脚本。
///
/// 持有编译产物 `Arc<Module>` 与执行环境 `Environment`，可独立移动
///（`Send`，不含 `Sync`）。既能同步执行，也能异步执行；`run*` 只借用
/// `&self`，同一脚本可重复执行。
#[derive(Debug, Clone)]
pub struct Script {
    module: Arc<crate::bytecode::Module>,
    env: Environment,
    limits: Limits,
}

impl Script {
    /// 编译脚本。
    ///
    /// 编译阶段已经包含字节码验证（栈模拟、寄存器活跃、跳转目标、
    /// phi 参数、函数边界），不通过的话这里就会报错。
    ///
    /// 这是**推荐的入口**：先编译得到 `Script`，再通过
    /// [`Script::run_blocking`] 或 [`Script::run`] 执行。
    pub fn compile(source: &str, env: Environment) -> Result<Self, Error<'_>> {
        let module = Compiler::new().compile(source, &env)?;
        Ok(Script {
            module: module.clone(),
            env,
            limits: Limits::default(),
        })
    }

    /// 从已有的编译产物 [`Module`](crate::Module) 构造 `Script`（先做字节码静态验证）。
    ///
    /// 适合跨线程共享同一份编译产物，或在编译与执行分离的场景中
    /// 使用（例如先在编译期把脚本编译成 `Module`，运行期再
    /// 用不同的 `Environment` 执行）。宿主自行构造的 `Module` 不会被信任：
    /// 验证失败返回 [`crate::VerifyError`]。
    pub fn from_module(
        module: Arc<crate::bytecode::Module>,
        env: Environment,
    ) -> Result<Self, crate::VerifyError> {
        module.verify()?;
        Ok(Script {
            module,
            env,
            limits: Limits::default(),
        })
    }

    /// 限制执行步数（防止死循环）。
    pub fn with_step_limit(mut self, limit: u64) -> Self {
        self.limits.step_limit = Some(limit);
        self
    }

    /// 限制执行墙钟时间。
    pub fn with_timeout(mut self, duration: Duration) -> Self {
        self.limits.timeout = Some(duration);
        self
    }

    /// 限制可达对象内存占用（字节）。
    pub fn with_memory_limit(mut self, bytes: usize) -> Self {
        self.limits.memory_limit_bytes = Some(bytes);
        self
    }

    /// 每条指令边界都尝试 GC（调试 / 回归用）。
    pub fn with_gc_threshold(mut self, bytes: usize) -> Self {
        self.limits.gc_threshold_bytes = Some(bytes);
        self
    }

    pub fn with_gc_stress(mut self, enabled: bool) -> Self {
        self.limits.gc_stress = enabled;
        self
    }

    /// 一次性应用显式 [`Limits`] 配置。
    pub fn with_limits(mut self, limits: Limits) -> Self {
        self.limits = limits;
        self
    }

    /// 编译产物。
    pub fn module(&self) -> &Arc<crate::bytecode::Module> {
        &self.module
    }

    /// 拆出模块、环境与护栏配置，供 `Session::from_script` 接管。
    pub(crate) fn into_parts(self) -> (Arc<crate::bytecode::Module>, Environment, Limits) {
        (self.module, self.env, self.limits)
    }

    /// 构造带护栏的 VM。
    fn build_vm(&self) -> VM {
        VM::new(self.module.clone(), self.env.clone()).with_limits(self.limits)
    }

    /// **同步**执行，阻塞当前线程。
    ///
    /// 适合 CPU 密集脚本：在 tokio 里请配合 `spawn_blocking` 使用，
    /// 否则会占住工作线程。
    pub fn run_blocking(&self) -> Result<Option<OwnedValue>, Error<'static>> {
        let mut vm = self.build_vm();
        // 运行时错误不借用脚本源码，因此可以给一个 'static 的生命周期；
        // 必须原样保留错误变体，宿主才能按 `RuntimeError` 分支处理。
        // 返回值在 VM 销毁前快照成 owned 数据，宿主拿不到悬垂的 `Gc`。
        vm.run_blocking().map_err(Error::from)
    }

    /// **异步**执行。
    ///
    /// 脚本 `await` 未完成的 host awaitable 时，本 future 会挂起并把控制权
    /// 交还调度器。返回的 future 是 `Send` + `'static` 的（内部先克隆
    /// `Arc<Module>` 与 `Environment`，不借用 `self`），可以直接交给
    /// `tokio::spawn`。
    pub fn run(
        &self,
    ) -> impl std::future::Future<Output = Result<Option<OwnedValue>, Error<'static>>> + Send + 'static
    {
        let module = Arc::clone(&self.module);
        let env = self.env.clone();
        let limits = self.limits;
        async move {
            let mut vm = VM::new(module, env).with_limits(limits);
            vm.run_async().await.map_err(Error::from)
        }
    }

    /// 同步执行并把结果转换成目标类型。
    ///
    /// 转换在 VM 析构**之前**完成：返回值里的对象持有指向 VM 堆的 GC 句柄，
    /// VM 一旦被丢弃，句柄就不能再解引用。
    pub fn run_blocking_as<T: crate::runtime::FromValue + 'static>(
        &self,
    ) -> Result<Option<T>, Error<'static>> {
        let mut vm = self.build_vm();
        let value = vm.run().map_err(Error::from)?;
        value
            .map(|value| T::from_value(&value).map_err(Error::from))
            .transpose()
    }

    /// 异步执行并把结果转换成目标类型（转换时 VM 仍然存活）。
    pub fn run_as<T: crate::runtime::FromValue + 'static>(
        &self,
    ) -> impl std::future::Future<Output = Result<Option<T>, Error<'static>>> + 'static {
        let module = Arc::clone(&self.module);
        let env = self.env.clone();
        let limits = self.limits;
        async move {
            let mut vm = VM::new(module, env).with_limits(limits);
            let value = vm.run_async_value().await.map_err(Error::from)?;
            value
                .map(|value| T::from_value(&value).map_err(Error::from))
                .transpose()
        }
    }

    /// 同步执行并用 serde 把结果反序列化为任意 `T: DeserializeOwned`。
    ///
    /// 反序列化在 VM 析构前完成（对象值持有 VM 堆上的 GC 句柄）。
    #[cfg(feature = "serde")]
    pub fn run_blocking_serde<T: serde::de::DeserializeOwned + 'static>(
        &self,
    ) -> Result<Option<T>, Error<'static>> {
        let mut vm = self.build_vm();
        let value = vm.run().map_err(Error::from)?;
        value
            .map(|value| crate::runtime::from_value(&value).map_err(Error::from))
            .transpose()
    }

    /// 异步执行并用 serde 把结果反序列化为任意 `T: DeserializeOwned`。
    #[cfg(feature = "serde")]
    pub fn run_serde<T: serde::de::DeserializeOwned + 'static>(
        &self,
    ) -> impl std::future::Future<Output = Result<Option<T>, Error<'static>>> + 'static {
        let module = Arc::clone(&self.module);
        let env = self.env.clone();
        let limits = self.limits;
        async move {
            let mut vm = VM::new(module, env).with_limits(limits);
            let value = vm.run_async_value().await.map_err(Error::from)?;
            value
                .map(|value| crate::runtime::from_value(&value).map_err(Error::from))
                .transpose()
        }
    }
}
