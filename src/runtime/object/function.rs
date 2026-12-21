use std::fmt;
use std::marker::PhantomData;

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
