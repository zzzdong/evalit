//! 脚本求值的入口。
//!
//! # 同步与异步
//!
//! - [`eval`] / [`Interpreter::eval`]：**同步**执行，阻塞当前线程。
//!   适合 CPU 密集脚本（配合 `tokio::task::spawn_blocking` 使用）。
//! - [`eval_async`] / [`Interpreter::eval_async`]：**异步**执行，脚本 `await`
//!   未就绪的 promise 时挂起，把控制权交还调度器（tokio 等）。返回的
//!   future 是 `Send` 的。
//!
//! 两个入口共用同一套编译器与 VM，**没有 feature 开关**——过去 `async`
//! feature 会让 `VM::run` 在两种配置下签名不同，对使用者是陷阱。
//!
//! # 推荐用法：使用 [`Script`]
//!
//! [`Interpreter::eval`] / [`eval`] / [`eval_async`] 会在每次调用时都
//! 重新编译脚本，不适合同一脚本重复执行的场景。对于生产环境（HTTP
//! 网关、长期运行的服务等），推荐使用 [`Script`]：
//!
//! 先 [`Script::compile`] 把源码编译成字节码 `Module`（一次即可，可
//! 缓存复用），再通过 [`Script::run_blocking`] 或 [`Script::run`] 执行。
//! 这样可以：
//!
//! - **避免重复编译**：同一脚本多次执行只编译一次；
//! - **挂执行护栏**：步数 / 超时 / 内存限制；
//! - **复用编译产物**：`Arc<Module>` 可在多个 `Script` 间共享。
use crate::compiler::Compiler;
use crate::runtime::{Environment, FromValue, VM};
use crate::{Error, OwnedValue, Value};

/// 同步求值：编译并执行脚本，返回 `T`。
///
/// 脚本里如果 `await` 了一个尚未就绪的 promise，会返回错误——同步上下文里
/// 没有事件循环，等待它等于把工作线程堵死。
///
/// 生产环境推荐改用 [`Script::compile`] + [`Script::run_blocking`]，
/// 避免重复编译并可挂执行护栏。
pub fn eval<'s, T: FromValue + 'static>(
    script: &'s str,
    env: Environment,
) -> Result<Option<T>, Error<'s>> {
    let module = Compiler::new().compile(script, &env)?;

    let mut vm = VM::new(module, env);
    let ret = vm.run()?;

    match ret {
        Some(v) => extract_value(v),
        None => Ok(None),
    }
}

/// 异步求值：编译并执行脚本，返回 `T`。
///
/// 脚本 `await` 未就绪的 promise 时，本 future 会挂起；宿主 future 就绪后继续。
/// 返回的 future 是 `Send` 的，可以直接交给 `tokio::spawn`。
///
/// 生产环境推荐改用 [`Script::compile`] + [`Script::run`]，
/// 避免重复编译并可挂执行护栏。
pub async fn eval_async<'s, T: FromValue + 'static>(
    script: &'s str,
    env: Environment,
) -> Result<Option<T>, Error<'s>> {
    let module = Compiler::new().compile(script, &env)?;

    let mut vm = VM::new(module, env);
    let ret = vm.run_async().await?;

    match ret {
        Some(v) => extract_value(v),
        None => Ok(None),
    }
}

/// 从运行时 Value 中提取泛型类型 T。
fn extract_value<'a, T: FromValue + 'static>(v: Value) -> Result<Option<T>, Error<'a>> {
    match T::from_value(&v) {
        Ok(t) => Ok(Some(t)),
        Err(err) => Err(err.into()),
    }
}

/// 脚本求值的门面。
///
/// 与自由函数 [`eval`] / [`eval_async`] 等价，只是把「编译」和「执行」拆开，
/// 便于复用编译产物或挂上超时 / 步数 / 内存护栏。
///
/// 生产环境推荐直接使用 [`Script`] 而非 `Interpreter`，
/// 因为 `Script` 的 API 更完整（支持护栏、类型转换、serde 等）。
pub struct Interpreter {}

impl Interpreter {
    /// 同步求值。
    ///
    /// 生产环境推荐改用 [`Script::compile`] + [`Script::run_blocking`]，
    /// 避免重复编译并可挂执行护栏。
    pub fn eval<'s>(
        script: &'s str,
        env: Environment,
    ) -> Result<Option<OwnedValue>, Error<'s>> {
        let module = Compiler::new().compile(script, &env)?;

        let mut vm = VM::new(module, env);
        let value = vm.run().map_err(Error::from)?;
        // 在 VM 销毁前快照：宿主拿到的 `OwnedValue` 不含任何 `Gc` 句柄。
        match value {
            Some(value) => value.to_owned_value().map(Some).map_err(Error::from),
            None => Ok(None),
        }
    }

    /// 异步求值。
    ///
    /// 生产环境推荐改用 [`Script::compile`] + [`Script::run`]，
    /// 避免重复编译并可挂执行护栏。
    pub async fn eval_async<'s>(
        script: &'s str,
        env: Environment,
    ) -> Result<Option<OwnedValue>, Error<'s>> {
        let module = Compiler::new().compile(script, &env)?;

        let mut vm = VM::new(module, env);
        let value = vm.run_async().await.map_err(Error::from)?;
        match value {
            Some(value) => value.to_owned_value().map(Some).map_err(Error::from),
            None => Ok(None),
        }
    }
}
