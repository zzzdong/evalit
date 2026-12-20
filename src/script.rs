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
//! ```ignore
//! // 网关里的典型用法
//! let script = Script::compile(source, env)?;
//!
//! // CPU 密集脚本：丢到阻塞线程池，工作线程不被占住
//! let out = tokio::task::spawn_blocking(move || script.run_blocking()).await??;
//!
//! // 需要 await 宿主 I/O 的脚本：future 是 Send 的，可以直接 spawn
//! let out = tokio::spawn(async move { script.run().await }).await??;
//! ```

use std::sync::Arc;
use std::time::Duration;

use crate::compiler::Compiler;
use crate::runtime::{Environment, VM};
use crate::{Error, RuntimeError, Value};

/// 一个已编译的脚本。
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
    pub fn run_blocking(self) -> Result<Option<Value>, Error<'static>> {
        let mut vm = self.build_vm();
        vm.run().map_err(|err| {
            // 运行时错误不借用脚本源码，因此可以给一个 'static 的生命周期。
            RuntimeError::internal(format!("{err:?}")).into()
        })
    }

    /// **异步**执行。
    ///
    /// 脚本 `await` 未就绪的 promise 时，本 future 会挂起并把控制权交还
    /// 调度器。返回的 future 是 `Send` + `'static` 的，可以直接交给
    /// `tokio::spawn`。
    pub async fn run(self) -> Result<Option<Value>, Error<'static>> {
        let mut vm = self.build_vm();
        vm.run_async()
            .await
            .map_err(|err| RuntimeError::internal(format!("{err:?}")).into())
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
