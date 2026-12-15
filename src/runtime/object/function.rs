use std::fmt;
use std::future::Future;
use std::marker::PhantomData;
use std::pin::Pin;

use crate::{RuntimeError, Value, bytecode::FunctionId};

#[derive(Debug, Clone, Copy)]
pub struct UserFunction(FunctionId);

impl UserFunction {
    pub fn new(id: FunctionId) -> Self {
        Self(id)
    }

    pub fn id(&self) -> FunctionId {
        self.0
    }
}

/// NativeFunction - 用于宿主函数注册
pub struct NativeFunction {
    pub name: String,
    pub func: Box<dyn Function + Send + Sync + 'static>,
}

impl NativeFunction {
    pub fn new(name: impl ToString, func: Box<dyn Function + Send + Sync + 'static>) -> Self {
        Self {
            name: name.to_string(),
            func,
        }
    }
}

impl fmt::Debug for NativeFunction {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "<NativeFunction`{}`>", self.name)
    }
}

/// Function trait for external functions.
///
/// 要求 `Send + Sync`：宿主函数被 `Arc<dyn Function>` 持有，而 `Arc<dyn T>`
/// 只有在 `T: Send + Sync` 时才是 `Send`——脚本引擎（`VM`）需要能跨线程移动，
/// 这样宿主 future 在别的线程完成后，结果值才能送回持有堆的那一侧。
pub trait Function: Send + Sync + 'static {
    fn call(&self, args: &[Value]) -> Result<Option<Value>, RuntimeError>;
}

pub struct IntoFunction<F, Args> {
    func: F,
    _marker: PhantomData<fn(Args) -> ()>,
}

impl<F, Args> Function for IntoFunction<F, Args>
where
    F: Callable<Args> + Clone + Send + Sync,
    Args: 'static,
{
    fn call(&self, args: &[Value]) -> Result<Option<Value>, RuntimeError> {
        self.func.call(args)
    }
}

pub trait IntoRet {
    fn into_ret(self) -> Result<Option<Value>, RuntimeError>;
}

impl<T> IntoRet for T
where
    T: Into<Value>,
{
    fn into_ret(self) -> Result<Option<Value>, RuntimeError> {
        Ok(Some(self.into()))
    }
}

impl<T> IntoRet for Result<T, RuntimeError>
where
    T: Into<Value>,
{
    fn into_ret(self) -> Result<Option<Value>, RuntimeError> {
        self.map(|v| Some(v.into()))
    }
}

/// 宿主函数的实参转换：用统一的 [`crate::runtime::convert::FromValue`]。
pub use crate::runtime::convert::FromValue;

/// 异步宿主函数。
///
/// 调用它会**立刻**返回一个 promise 句柄；future 在后台推进，脚本 `await`
/// 这个句柄时引擎会挂起，等 future 就绪再继续。
///
/// # 约束
///
/// - future 会被挂进 VM 的任务表，因此必须 `'static`，**不能借用 VM**；
/// - future 若捕获了 `Value`（含 `Gc` 句柄），必须用 [`crate::runtime::vm::root::Root`]
///   守卫把它钉住，否则脚本在 `await` 之前继续执行时 GC 可能回收它；
/// - 建议 future 只捕获普通 Rust 数据（`String`、配置等），这样最省心。
pub trait AsyncFunction: Send + Sync + 'static {
    /// 启动一次调用，返回 future。
    fn start(
        &self,
        vm: &mut crate::runtime::VM,
        args: &[Value],
    ) -> Result<
        Pin<Box<dyn Future<Output = Result<Value, RuntimeError>> + Send + 'static>>,
        RuntimeError,
    >;
}

/// 异步宿主函数的调用约定：`Args` 只是用来区分不同的参数形态。
pub trait AsyncCallable<Args>: Clone + Send + Sync + Sized + 'static {
    fn start(
        &self,
        vm: &mut crate::runtime::VM,
        args: &[Value],
    ) -> Result<
        Pin<Box<dyn Future<Output = Result<Value, RuntimeError>> + Send + 'static>>,
        RuntimeError,
    >;

    fn into_async_function(self) -> IntoAsyncFunction<Self, Args> {
        IntoAsyncFunction {
            func: self,
            _marker: PhantomData,
        }
    }
}

/// 把 [`AsyncCallable`] 适配成 [`AsyncFunction`]。
pub struct IntoAsyncFunction<F, Args> {
    func: F,
    _marker: PhantomData<fn(Args) -> ()>,
}

impl<F, Args> AsyncFunction for IntoAsyncFunction<F, Args>
where
    F: AsyncCallable<Args>,
    Args: 'static,
{
    fn start(
        &self,
        vm: &mut crate::runtime::VM,
        args: &[Value],
    ) -> Result<
        Pin<Box<dyn Future<Output = Result<Value, RuntimeError>> + Send + 'static>>,
        RuntimeError,
    > {
        self.func.start(vm, args)
    }
}

/// 最原始的异步宿主函数形态：自己取实参、自己拿 VM。
impl<F, Fut> AsyncCallable<&[Value]> for F
where
    F: Fn(&mut crate::runtime::VM, &[Value]) -> Fut + Clone + Send + Sync + 'static,
    Fut: Future<Output = Result<Value, RuntimeError>> + Send + 'static,
{
    fn start(
        &self,
        vm: &mut crate::runtime::VM,
        args: &[Value],
    ) -> Result<
        Pin<Box<dyn Future<Output = Result<Value, RuntimeError>> + Send + 'static>>,
        RuntimeError,
    > {
        Ok(Box::pin((self)(vm, args)))
    }
}

/// 带类型参数的异步宿主函数：`Fn(&mut VM, A, B, ...) -> Future`。
macro_rules! impl_async_callable {
    ($($idx: expr => $arg: ident),+) => {
        #[allow(non_snake_case)]
        impl<F, Fut, $($arg,)*> AsyncCallable<($($arg,)*)> for F
        where
            F: Fn(&mut crate::runtime::VM, $($arg,)*) -> Fut + Clone + Send + Sync + 'static,
            Fut: Future<Output = Result<Value, RuntimeError>> + Send + 'static,
            $( $arg: FromValue + 'static, )*
        {
            fn start(
                &self,
                vm: &mut crate::runtime::VM,
                args: &[Value],
            ) -> Result<
                Pin<Box<dyn Future<Output = Result<Value, RuntimeError>> + Send + 'static>>,
                RuntimeError,
            > {
                $(
                    let $arg = <$arg>::from_value(
                        args.get($idx).ok_or_else(|| RuntimeError::invalid_argument_count($idx + 1, args.len()))?,
                    )?;
                )*
                Ok(Box::pin((self)(vm, $($arg,)*)))
            }
        }
    }
}

impl_async_callable!(0=>T0);
impl_async_callable!(0=>T0, 1=>T1);
impl_async_callable!(0=>T0, 1=>T1, 2=>T2);
impl_async_callable!(0=>T0, 1=>T1, 2=>T2, 3=>T3);
impl_async_callable!(0=>T0, 1=>T1, 2=>T2, 3=>T3, 4=>T4);

pub trait Callable<Args>: Clone + Send + Sync + Sized + 'static {
    fn call(&self, args: &[Value]) -> Result<Option<Value>, RuntimeError>;

    fn into_function(self) -> IntoFunction<Self, Args> {
        IntoFunction {
            func: self,
            _marker: PhantomData,
        }
    }
}

impl<F, Ret> Callable<&[Value]> for F
where
    F: Fn(&[Value]) -> Ret + Clone + Send + Sync + 'static,
    Ret: IntoRet,
{
    fn call(&self, args: &[Value]) -> Result<Option<Value>, RuntimeError> {
        (self)(args).into_ret()
    }
}

impl<F, Ret> Callable<()> for F
where
    F: Fn() -> Ret + Clone + Send + Sync + 'static,
    Ret: IntoRet,
{
    fn call(&self, _args: &[Value]) -> Result<Option<Value>, RuntimeError> {
        self().into_ret()
    }
}

macro_rules! impl_callable {
    ($($idx: expr => $arg: ident),+) => {
        #[allow(non_snake_case)]
        impl<F, Ret, $($arg,)*> Callable<($($arg,)*)> for F
        where
            F: Fn($($arg,)*) -> Ret + Clone + Send + Sync + 'static,
            Ret: IntoRet,
            $( $arg: FromValue + 'static, )*
        {
            fn call(&self, args: &[Value]) -> Result<Option<Value>, RuntimeError> {
                // 实参个数先按 arity 校验：少传/多传都报「参数个数不对」，
                // 比落到某个参数的类型错误更准确。
                const ARITY: usize = 0 $(+ { let _ = stringify!($arg); 1 })*;
                if args.len() != ARITY {
                    return Err(RuntimeError::invalid_argument_count(ARITY, args.len()));
                }
                $(
                    let $arg = <$arg>::from_value(args.get($idx).ok_or(RuntimeError::invalid_argument::<$arg>($idx, "NoThing"))?)?;
                )*
                (self)($($arg,)*).into_ret()
            }
        }
    }
}

impl_callable!(0=>T0);
impl_callable!(0=>T0, 1=>T1);
impl_callable!(0=>T0, 1=>T1, 2=>T2);
impl_callable!(0=>T0, 1=>T1, 2=>T2, 3=>T3);
impl_callable!(0=>T0, 1=>T1, 2=>T2, 3=>T3, 4=>T4);
impl_callable!(0=>T0, 1=>T1, 2=>T2, 3=>T3, 4=>T4, 5=>T5);
impl_callable!(0=>T0, 1=>T1, 2=>T2, 3=>T3, 4=>T4, 5=>T5, 6=>T6);
impl_callable!(0=>T0, 1=>T1, 2=>T2, 3=>T3, 4=>T4, 5=>T5, 6=>T6, 7=>T7);
impl_callable!(0=>T0, 1=>T1, 2=>T2, 3=>T3, 4=>T4, 5=>T5, 6=>T6, 7=>T7, 8=>T8);
impl_callable!(0=>T0, 1=>T1, 2=>T2, 3=>T3, 4=>T4, 5=>T5, 6=>T6, 7=>T7, 8=>T8, 9=>T9);
impl_callable!(0=>T0, 1=>T1, 2=>T2, 3=>T3, 4=>T4, 5=>T5, 6=>T6, 7=>T7, 8=>T8, 9=>T9, 10=>T10);
impl_callable!(0=>T0, 1=>T1, 2=>T2, 3=>T3, 4=>T4, 5=>T5, 6=>T6, 7=>T7, 8=>T8, 9=>T9, 10=>T10, 11=>T11);
impl_callable!(0=>T0, 1=>T1, 2=>T2, 3=>T3, 4=>T4, 5=>T5, 6=>T6, 7=>T7, 8=>T8, 9=>T9, 10=>T10, 11=>T11, 12=>T12);
impl_callable!(0=>T0, 1=>T1, 2=>T2, 3=>T3, 4=>T4, 5=>T5, 6=>T6, 7=>T7, 8=>T8, 9=>T9, 10=>T10, 11=>T11, 12=>T12, 13=>T13);
impl_callable!(0=>T0, 1=>T1, 2=>T2, 3=>T3, 4=>T4, 5=>T5, 6=>T6, 7=>T7, 8=>T8, 9=>T9, 10=>T10, 11=>T11, 12=>T12, 13=>T13, 14=>T14);
impl_callable!(0=>T0, 1=>T1, 2=>T2, 3=>T3, 4=>T4, 5=>T5, 6=>T6, 7=>T7, 8=>T8, 9=>T9, 10=>T10, 11=>T11, 12=>T12, 13=>T13, 14=>T14, 15=>T15);
