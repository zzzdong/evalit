//! Host awaitable 与 Resolver（P0-B）。
//!
//! # 模型
//!
//! 脚本引擎**不提供**语言层 Promise，也不做任务调度。真实异步工作由 host 自己
//! 调度；host 函数在 VM 线程上调用 [`HostContext::create_awaitable`] 拿到一对
//! `(HostAwaitable, Resolver)`，把 `HostAwaitable` 返回给脚本，把 `Resolver`
//! 带到任意线程 / 任务里；完成后调用 `resolve` / `reject` / `cancel`（或直接
//! drop 触发取消）唤醒等待中的 VM。
//!
//! 状态机（one-shot）：
//!
//! ```text
//! Pending ── resolve(OwnedValue) ──> Resolved ── VM await ──> Consumed
//!         ── reject(RuntimeError) ─> Failed   ── VM await ──> Consumed
//!         ── cancel / Resolver drop ─> Cancelled ─ VM await ──> Consumed
//! ```
//!
//! 关键不变量：
//! - 状态与 waker 在同一把 `Mutex` 下检查 / 登记 / 转换（不丢 wake）；
//! - waker 在释放锁之后调用；
//! - `HostAwaitable` 只含 `Arc<Mutex<..>>`，不持有 VM 指针或 `Gc`，VM 销毁后
//!   仍可安全 resolve；
//! - 一个 awaitable 只能成功 await 一次。

use std::fmt;
use std::marker::PhantomData;
use std::sync::{Arc, Mutex, MutexGuard};
use std::task::{Poll, Waker};

use super::{OwnedValue, RuntimeError, Value};
use crate::runtime::vm::VM;

type StateResult = Result<OwnedValue, RuntimeError>;

enum AwaitableState {
    Pending,
    Resolved(OwnedValue),
    Failed(RuntimeError),
    Cancelled,
    Consumed,
}

struct AwaitableInner {
    state: AwaitableState,
    waker: Option<Waker>,
}

/// host 提供的 opaque 异步值。
///
/// 脚本只能持有 / 传递 / `await` 它；它不是语言层 Promise，不提供组合器，
/// 也不能由脚本构造。结果只在 VM 线程上物化为 [`Value`]。
#[derive(Clone)]
pub struct HostAwaitable {
    inner: Arc<Mutex<AwaitableInner>>,
}

/// host 持有的控制端：一次性地 resolve / reject / cancel 一个等待中的 awaitable。
///
/// 不实现 `Clone`；消费自身的方法保证 one-shot。未消费即 drop 等价于 `cancel`。
pub struct Resolver {
    inner: Arc<Mutex<AwaitableInner>>,
}

fn lock(inner: &Mutex<AwaitableInner>) -> MutexGuard<'_, AwaitableInner> {
    inner
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
}

impl HostAwaitable {
    /// 创建一对 `(awaitable, resolver)`。
    pub(crate) fn new_pair() -> (Self, Resolver) {
        let inner = Arc::new(Mutex::new(AwaitableInner {
            state: AwaitableState::Pending,
            waker: None,
        }));
        (
            HostAwaitable {
                inner: Arc::clone(&inner),
            },
            Resolver { inner },
        )
    }

    /// 是否指向同一个 awaitable（`==` 语义）。
    pub fn ptr_eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.inner, &other.inner)
    }

    /// 是否已经进入终态（resolved / failed / cancelled / consumed）。
    pub fn is_ready(&self) -> bool {
        !matches!(lock(&self.inner).state, AwaitableState::Pending)
    }

    /// 是否已经被 `await` 消费。
    pub fn is_consumed(&self) -> bool {
        matches!(lock(&self.inner).state, AwaitableState::Consumed)
    }

    /// 轮询等待结果；`Pending` 时把 `waker` 登记到状态机里。
    ///
    /// 状态检查与 waker 登记在同一把锁内完成；终态转换时在锁外唤醒。
    pub(crate) fn poll_value(&self, waker: Option<&Waker>) -> Poll<StateResult> {
        let mut inner = lock(&self.inner);
        match &inner.state {
            AwaitableState::Pending => {
                if let Some(waker) = waker {
                    inner.waker = Some(waker.clone());
                }
                Poll::Pending
            }
            AwaitableState::Resolved(_) => {
                let AwaitableState::Resolved(value) =
                    std::mem::replace(&mut inner.state, AwaitableState::Consumed)
                else {
                    unreachable!("state checked above");
                };
                Poll::Ready(Ok(value))
            }
            AwaitableState::Failed(_) => {
                let AwaitableState::Failed(error) =
                    std::mem::replace(&mut inner.state, AwaitableState::Consumed)
                else {
                    unreachable!("state checked above");
                };
                Poll::Ready(Err(error))
            }
            AwaitableState::Cancelled => {
                inner.state = AwaitableState::Consumed;
                Poll::Ready(Err(RuntimeError::AwaitableCancelled))
            }
            AwaitableState::Consumed => Poll::Ready(Err(RuntimeError::AwaitableConsumed)),
        }
    }

    /// 同步上下文（同步入口 / native 回调）里尝试 await：
    /// 未完成时返回 `CannotSuspend` 错误而不是挂起。
    pub(crate) fn poll_blocking(&self, context: &'static str) -> Result<OwnedValue, RuntimeError> {
        match self.poll_value(None) {
            Poll::Ready(result) => result,
            Poll::Pending => Err(RuntimeError::CannotSuspend {
                message: context.to_string(),
            }),
        }
    }
}

impl fmt::Debug for HostAwaitable {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let state = {
            let inner = lock(&self.inner);
            match inner.state {
                AwaitableState::Pending => "pending",
                AwaitableState::Resolved(_) => "resolved",
                AwaitableState::Failed(_) => "failed",
                AwaitableState::Cancelled => "cancelled",
                AwaitableState::Consumed => "consumed",
            }
        };
        write!(f, "HostAwaitable({state})")
    }
}

impl fmt::Display for HostAwaitable {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "<awaitable>")
    }
}

impl Resolver {
    /// 写入成功结果并唤醒等待中的 VM。
    pub fn resolve(self, value: impl Into<OwnedValue>) {
        self.finish(AwaitableState::Resolved(value.into()));
    }

    /// 写入失败结果（owned 错误，不含 `Gc`）并唤醒等待中的 VM。
    pub fn reject(self, error: RuntimeError) {
        self.finish(AwaitableState::Failed(error));
    }

    /// 取消 awaitable 并唤醒等待中的 VM（VM 会收到 `AwaitableCancelled`）。
    pub fn cancel(self) {
        self.finish(AwaitableState::Cancelled);
    }

    fn finish(self, state: AwaitableState) {
        let waker = {
            let mut inner = lock(&self.inner);
            if !matches!(inner.state, AwaitableState::Pending) {
                // 只可能发生在状态被异常共享的路径；保持幂等，不覆盖终态。
                return;
            }
            inner.state = state;
            inner.waker.take()
        };
        // 锁外唤醒：waker 可能会立即 poll VM，而 VM 的 await 路径会重新加锁。
        if let Some(waker) = waker {
            waker.wake();
        }
    }
}

impl Drop for Resolver {
    fn drop(&mut self) {
        let waker = {
            let mut inner = lock(&self.inner);
            if matches!(inner.state, AwaitableState::Pending) {
                inner.state = AwaitableState::Cancelled;
                inner.waker.take()
            } else {
                None
            }
        };
        if let Some(waker) = waker {
            waker.wake();
        }
    }
}

impl fmt::Debug for Resolver {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Resolver").finish_non_exhaustive()
    }
}

/// host 异步函数在 VM 线程上拿到的上下文。
///
/// 生命周期绑定到当前执行，不能保存到 host future 里。提供：
/// - [`HostContext::create_awaitable`]：创建 `(HostAwaitable, Resolver)`；
/// - [`HostContext::resolved`]：创建一个已经 resolve 的 awaitable（语法上仍需
///   `await`，用于统一接口）。
pub struct HostContext<'a> {
    _marker: PhantomData<&'a mut VM>,
}

impl<'a> HostContext<'a> {
    pub(crate) fn new(_vm: &'a mut VM) -> Self {
        Self {
            _marker: PhantomData,
        }
    }

    /// 创建一对 `(HostAwaitable, Resolver)`；`Resolver` 可移动到任意线程 / 任务。
    pub fn create_awaitable(&mut self) -> (HostAwaitable, Resolver) {
        HostAwaitable::new_pair()
    }

    /// 创建一个立刻处于 `Resolved` 状态的 awaitable。
    pub fn resolved(&mut self, value: impl Into<OwnedValue>) -> HostAwaitable {
        let (awaitable, resolver) = self.create_awaitable();
        resolver.resolve(value);
        awaitable
    }
}

impl fmt::Debug for HostContext<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("HostContext").finish_non_exhaustive()
    }
}

// ---------------------------------------------------------------------------
// host 异步函数调用约定
// ---------------------------------------------------------------------------

/// host 异步函数的返回值：`HostAwaitable` 或 `Result<HostAwaitable, RuntimeError>`。
pub trait IntoAwaitableResult {
    fn into_awaitable_result(self) -> Result<HostAwaitable, RuntimeError>;
}

impl IntoAwaitableResult for HostAwaitable {
    fn into_awaitable_result(self) -> Result<HostAwaitable, RuntimeError> {
        Ok(self)
    }
}

impl IntoAwaitableResult for Result<HostAwaitable, RuntimeError> {
    fn into_awaitable_result(self) -> Result<HostAwaitable, RuntimeError> {
        self
    }
}

/// 异步宿主函数的实参类型：只能是 owned / 可安全复制的数据，**不能**是
/// [`Value`]（避免 host 把 `Gc` 捕获进自己的 future）。
pub trait HostArg: Sized + 'static {
    fn from_host_arg(value: &Value) -> Result<Self, RuntimeError>;
}

macro_rules! impl_host_arg_from_value {
    ($($ty:ty),* $(,)?) => {
        $(
            impl HostArg for $ty {
                fn from_host_arg(value: &Value) -> Result<Self, RuntimeError> {
                    <$ty as crate::runtime::FromValue>::from_value(value)
                }
            }
        )*
    };
}

impl_host_arg_from_value!(bool, i64, i32, f64, char, String);

impl HostArg for OwnedValue {
    fn from_host_arg(value: &Value) -> Result<Self, RuntimeError> {
        value.to_owned_value()
    }
}

impl<T: HostArg> HostArg for Option<T> {
    fn from_host_arg(value: &Value) -> Result<Self, RuntimeError> {
        match value {
            Value::Null => Ok(None),
            other => Ok(Some(T::from_host_arg(other)?)),
        }
    }
}

impl<T: HostArg> HostArg for Vec<T> {
    fn from_host_arg(value: &Value) -> Result<Self, RuntimeError> {
        let items = value
            .as_array()
            .ok_or_else(|| RuntimeError::invalid_type::<Vec<T>>(value))?;
        items.iter().map(T::from_host_arg).collect()
    }
}

impl<T: HostArg> HostArg for std::collections::BTreeMap<String, T> {
    fn from_host_arg(value: &Value) -> Result<Self, RuntimeError> {
        let entries = value.as_map().ok_or_else(|| {
            RuntimeError::invalid_type::<std::collections::BTreeMap<String, T>>(value)
        })?;
        entries
            .iter()
            .map(|(key, item)| Ok((key.clone(), T::from_host_arg(item)?)))
            .collect()
    }
}

impl<T: HostArg> HostArg for std::collections::HashMap<String, T> {
    fn from_host_arg(value: &Value) -> Result<Self, RuntimeError> {
        let entries = value.as_map().ok_or_else(|| {
            RuntimeError::invalid_type::<std::collections::HashMap<String, T>>(value)
        })?;
        entries
            .iter()
            .map(|(key, item)| Ok((key.clone(), T::from_host_arg(item)?)))
            .collect()
    }
}

/// host 异步函数对象（类型擦除后由 `NativeFunctionObject::AsyncHost` 持有）。
pub trait AsyncHostFunction: Send + Sync + 'static {
    fn call(&self, cx: &mut HostContext<'_>, args: &[Value])
    -> Result<HostAwaitable, RuntimeError>;
}

/// 异步宿主函数的调用约定：`Args` 区分参数形态。
///
/// 闭包形态：`Fn(&mut HostContext, A, B, ...) -> impl IntoAwaitableResult`，
/// 每个参数类型实现 [`HostArg`]（owned 数据，不接收裸 `Value`）。
pub trait AsyncHostCallable<Args>: Send + Sync + Sized + 'static {
    fn call(&self, cx: &mut HostContext<'_>, args: &[Value])
    -> Result<HostAwaitable, RuntimeError>;

    fn into_async_host_function(self) -> IntoAsyncHostFunction<Self, Args> {
        IntoAsyncHostFunction {
            func: self,
            _marker: PhantomData,
        }
    }
}

/// 把 [`AsyncHostCallable`] 适配成 [`AsyncHostFunction`]。
pub struct IntoAsyncHostFunction<F, Args> {
    func: F,
    _marker: PhantomData<fn(Args) -> ()>,
}

impl<F, Args> AsyncHostFunction for IntoAsyncHostFunction<F, Args>
where
    F: AsyncHostCallable<Args>,
    Args: 'static,
{
    fn call(
        &self,
        cx: &mut HostContext<'_>,
        args: &[Value],
    ) -> Result<HostAwaitable, RuntimeError> {
        self.func.call(cx, args)
    }
}

impl<F, R> AsyncHostCallable<()> for F
where
    F: Fn(&mut HostContext<'_>) -> R + Send + Sync + 'static,
    R: IntoAwaitableResult,
{
    fn call(
        &self,
        cx: &mut HostContext<'_>,
        args: &[Value],
    ) -> Result<HostAwaitable, RuntimeError> {
        if !args.is_empty() {
            return Err(RuntimeError::invalid_argument_count(0, args.len()));
        }
        (self)(cx).into_awaitable_result()
    }
}

macro_rules! impl_async_host_callable {
    ($($idx: expr => $arg: ident),+) => {
        #[allow(non_snake_case)]
        impl<F, R, $($arg,)*> AsyncHostCallable<($($arg,)*)> for F
        where
            F: Fn(&mut HostContext<'_>, $($arg,)*) -> R + Send + Sync + 'static,
            R: IntoAwaitableResult,
            $( $arg: HostArg, )*
        {
            fn call(
                &self,
                cx: &mut HostContext<'_>,
                args: &[Value],
            ) -> Result<HostAwaitable, RuntimeError> {
                const ARITY: usize = 0 $(+ { let _ = stringify!($arg); 1 })*;
                if args.len() != ARITY {
                    return Err(RuntimeError::invalid_argument_count(ARITY, args.len()));
                }
                $(
                    let $arg = <$arg as HostArg>::from_host_arg(
                        args.get($idx).ok_or_else(|| RuntimeError::invalid_argument_count(ARITY, args.len()))?,
                    )?;
                )*
                (self)(cx, $($arg,)*).into_awaitable_result()
            }
        }
    }
}

impl_async_host_callable!(0 => A0);
impl_async_host_callable!(0 => A0, 1 => A1);
impl_async_host_callable!(0 => A0, 1 => A1, 2 => A2);
impl_async_host_callable!(0 => A0, 1 => A1, 2 => A2, 3 => A3);
impl_async_host_callable!(0 => A0, 1 => A1, 2 => A2, 3 => A3, 4 => A4);
impl_async_host_callable!(0 => A0, 1 => A1, 2 => A2, 3 => A3, 4 => A4, 5 => A5);
impl_async_host_callable!(0 => A0, 1 => A1, 2 => A2, 3 => A3, 4 => A4, 5 => A5, 6 => A6);
impl_async_host_callable!(0 => A0, 1 => A1, 2 => A2, 3 => A3, 4 => A4, 5 => A5, 6 => A6, 7 => A7);
impl_async_host_callable!(0 => A0, 1 => A1, 2 => A2, 3 => A3, 4 => A4, 5 => A5, 6 => A6, 7 => A7, 8 => A8);
impl_async_host_callable!(0 => A0, 1 => A1, 2 => A2, 3 => A3, 4 => A4, 5 => A5, 6 => A6, 7 => A7, 8 => A8, 9 => A9);
impl_async_host_callable!(0 => A0, 1 => A1, 2 => A2, 3 => A3, 4 => A4, 5 => A5, 6 => A6, 7 => A7, 8 => A8, 9 => A9, 10 => A10);
impl_async_host_callable!(0 => A0, 1 => A1, 2 => A2, 3 => A3, 4 => A4, 5 => A5, 6 => A6, 7 => A7, 8 => A8, 9 => A9, 10 => A10, 11 => A11);
impl_async_host_callable!(0 => A0, 1 => A1, 2 => A2, 3 => A3, 4 => A4, 5 => A5, 6 => A6, 7 => A7, 8 => A8, 9 => A9, 10 => A10, 11 => A11, 12 => A12);
impl_async_host_callable!(0 => A0, 1 => A1, 2 => A2, 3 => A3, 4 => A4, 5 => A5, 6 => A6, 7 => A7, 8 => A8, 9 => A9, 10 => A10, 11 => A11, 12 => A12, 13 => A13);
impl_async_host_callable!(0 => A0, 1 => A1, 2 => A2, 3 => A3, 4 => A4, 5 => A5, 6 => A6, 7 => A7, 8 => A8, 9 => A9, 10 => A10, 11 => A11, 12 => A12, 13 => A13, 14 => A14);
impl_async_host_callable!(0 => A0, 1 => A1, 2 => A2, 3 => A3, 4 => A4, 5 => A5, 6 => A6, 7 => A7, 8 => A8, 9 => A9, 10 => A10, 11 => A11, 12 => A12, 13 => A13, 14 => A14, 15 => A15);
