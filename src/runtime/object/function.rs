use std::{fmt, marker::PhantomData};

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
pub trait Function: Send + 'static {
    fn call(&self, args: &[Value]) -> Result<Option<Value>, RuntimeError>;
}

pub struct IntoFunction<F, Args> {
    func: F,
    _marker: PhantomData<fn(Args) -> ()>,
}

impl<F, Args> Function for IntoFunction<F, Args>
where
    F: Callable<Args> + Clone + Send,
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

pub trait FromValue: Sized {
    fn from_value(value: &Value) -> Result<Self, RuntimeError>;
}

pub trait Callable<Args>: Clone + Sized + 'static {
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
    F: Fn(&[Value]) -> Ret + Clone + 'static,
    Ret: IntoRet,
{
    fn call(&self, args: &[Value]) -> Result<Option<Value>, RuntimeError> {
        (self)(args).into_ret()
    }
}

impl<F, Ret> Callable<()> for F
where
    F: Fn() -> Ret + Clone + 'static,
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
            F: Fn($($arg,)*) -> Ret + Clone  + 'static,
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

impl FromValue for i64 {
    fn from_value(value: &Value) -> Result<Self, RuntimeError> {
        value
            .as_int()
            .ok_or_else(|| RuntimeError::invalid_type::<i64>(value))
    }
}

impl FromValue for f64 {
    fn from_value(value: &Value) -> Result<Self, RuntimeError> {
        value
            .as_float()
            .ok_or_else(|| RuntimeError::invalid_type::<f64>(value))
    }
}

impl FromValue for bool {
    fn from_value(value: &Value) -> Result<Self, RuntimeError> {
        value
            .as_bool()
            .ok_or_else(|| RuntimeError::invalid_type::<bool>(value))
    }
}

impl FromValue for String {
    fn from_value(value: &Value) -> Result<Self, RuntimeError> {
        value
            .as_string()
            .map(|s| s.as_ref().to_string())
            .ok_or_else(|| RuntimeError::invalid_type::<String>(value))
    }
}

impl FromValue for Value {
    fn from_value(value: &Value) -> Result<Self, RuntimeError> {
        Ok(value.clone())
    }
}
