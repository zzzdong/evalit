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
//! - [`Script::from_module`]：从已有的编译产物 `Arc<Module>` 构造，
//!   适合跨线程共享同一份编译产物；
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
//! `Script` 实现 `Send` + `Sync`，可安全地在线程间传递和共享。
//! 编译产物 `Module` 是 `Arc` 包装，多个 `Script` 可以共享同一份
//! 字节码，每次执行会复制一份 `Environment`，互不干扰。

use std::sync::Arc;
use std::time::Duration;

use crate::compiler::Compiler;
use crate::runtime::{Environment, VM};
use crate::{Error, OwnedValue};

/// 一个已编译的脚本。
///
/// 持有编译产物 `Arc<Module>` 与执行环境 `Environment`，可独立移动
///（`Send` + `Sync`）。既能同步执行，也能异步执行。
#[derive(Debug, Clone)]
pub struct Script {
    module: Arc<crate::bytecode::Module>,
    env: Environment,
    step_limit: Option<u64>,
    timeout: Option<Duration>,
    memory_limit: Option<usize>,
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
            step_limit: None,
            timeout: None,
            memory_limit: None,
        })
    }

    /// 从已有的编译产物 [`Module`] 构造 `Script`。
    ///
    /// 适合跨线程共享同一份编译产物，或在编译与执行分离的场景中
    /// 使用（例如先在编译期把脚本编译成 `Module`，运行期再
    /// 用不同的 `Environment` 执行）。
    pub fn from_module(module: Arc<crate::bytecode::Module>, env: Environment) -> Self {
        Script {
            module,
            env,
            step_limit: None,
            timeout: None,
            memory_limit: None,
        }
    }

    /// 限制执行步数（防止死循环）。
    pub fn with_step_limit(mut self, limit: u64) -> Self {
        self.step_limit = Some(limit);
        self
    }

    /// 限制执行墙钟时间。
    pub fn with_timeout(mut self, duration: Duration) -> Self {
        self.timeout = Some(duration);
        self
    }

    /// 限制堆分配字节数。
    pub fn with_memory_limit(mut self, bytes: usize) -> Self {
        self.memory_limit = Some(bytes);
        self
    }

    /// 编译产物。
    pub fn module(&self) -> &Arc<crate::bytecode::Module> {
        &self.module
    }

    /// 构造带护栏的 VM。
    fn build_vm(&self) -> VM {
        let mut vm = VM::new(self.module.clone(), self.env.clone());
        if let Some(limit) = self.step_limit {
            vm = vm.with_step_limit(limit);
        }
        if let Some(timeout) = self.timeout {
            vm = vm.with_timeout(timeout);
        }
        if let Some(bytes) = self.memory_limit {
            vm = vm.with_memory_limit(bytes);
        }
        vm
    }

    /// **同步**执行，阻塞当前线程。
    ///
    /// 适合 CPU 密集脚本：在 tokio 里请配合 `spawn_blocking` 使用，
    /// 否则会占住工作线程。
    pub fn run_blocking(self) -> Result<Option<OwnedValue>, Error<'static>> {
        let mut vm = self.build_vm();
        // 运行时错误不借用脚本源码，因此可以给一个 'static 的生命周期；
        // 必须原样保留错误变体，宿主才能按 `RuntimeError` 分支处理。
        // 返回值在 VM 销毁前快照成 owned 数据，宿主拿不到悬垂的 `Gc`。
        let value = vm.run().map_err(Error::from)?;
        match value {
            Some(value) => value.to_owned_value().map(Some).map_err(Error::from),
            None => Ok(None),
        }
    }

    /// **异步**执行。
    ///
    /// 脚本 `await` 未就绪的 promise 时，本 future 会挂起并把控制权
    /// 交还调度器。返回的 future 是 `Send` + `'static` 的，可以直接
    /// 交给 `tokio::spawn`。
    pub async fn run(self) -> Result<Option<OwnedValue>, Error<'static>> {
        let mut vm = self.build_vm();
        let value = vm.run_async().await.map_err(Error::from)?;
        match value {
            Some(value) => value.to_owned_value().map(Some).map_err(Error::from),
            None => Ok(None),
        }
    }

    /// 同步执行并把结果转换成目标类型。
    ///
    /// 转换在 VM 析构**之前**完成：返回值里的对象持有指向 VM 堆的 GC 句柄，
    /// VM 一旦被丢弃，句柄就不能再解引用。
    pub fn run_blocking_as<T: crate::runtime::FromValue + 'static>(
        self,
    ) -> Result<Option<T>, Error<'static>> {
        let mut vm = self.build_vm();
        let value = vm
            .run()
            .map_err(Error::from)?;
        value
            .map(|value| T::from_value(&value).map_err(Error::from))
            .transpose()
    }

    /// 异步执行并把结果转换成目标类型（转换时 VM 仍然存活）。
    pub async fn run_as<T: crate::runtime::FromValue + 'static>(
        self,
    ) -> Result<Option<T>, Error<'static>> {
        let mut vm = self.build_vm();
        let value = vm
            .run_async()
            .await
            .map_err(Error::from)?;
        value
            .map(|value| T::from_value(&value).map_err(Error::from))
            .transpose()
    }

    /// 同步执行并用 serde 把结果反序列化为任意 `T: DeserializeOwned`。
    ///
    /// 反序列化在 VM 析构前完成（对象值持有 VM 堆上的 GC 句柄）。
    #[cfg(feature = "serde")]
    pub fn run_blocking_serde<T: serde::de::DeserializeOwned + 'static>(
        self,
    ) -> Result<Option<T>, Error<'static>> {
        let mut vm = self.build_vm();
        let value = vm
            .run()
            .map_err(Error::from)?;
        value
            .map(|value| crate::runtime::from_value(&value).map_err(Error::from))
            .transpose()
    }

    /// 异步执行并用 serde 把结果反序列化为任意 `T: DeserializeOwned`。
    #[cfg(feature = "serde")]
    pub async fn run_serde<T: serde::de::DeserializeOwned + 'static>(
        self,
    ) -> Result<Option<T>, Error<'static>> {
        let mut vm = self.build_vm();
        let value = vm
            .run_async()
            .await
            .map_err(Error::from)?;
        value
            .map(|value| crate::runtime::from_value(&value).map_err(Error::from))
            .transpose()
    }
}
