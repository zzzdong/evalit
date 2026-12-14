use crate::compiler::Compiler;
use crate::runtime::{Environment, VM};
use crate::{Error, RuntimeError, Value};

#[cfg(feature = "async")]
pub fn eval<'s, T: FromValue + 'static>(
    script: &'s str,
    env: Environment,
) -> Result<Option<T>, Error<'s>> {
    let compiler = Compiler::new();
    let module = compiler.compile(script, &env)?;

    let mut vm = VM::new(module, env);

    let ret = futures::executor::block_on(async { vm.run().await })?;

    match ret {
        Some(v) => extract_value(v),
        None => Ok(None),
    }
}

#[cfg(feature = "async")]
pub async fn eval_async<'s, T: FromValue + 'static>(
    script: &'s str,
    env: Environment,
) -> Result<Option<T>, Error<'s>> {
    let compiler = Compiler::new();
    let module = compiler.compile(script, &env)?;

    let mut vm = VM::new(module, env);

    let ret = vm.run().await?;

    match ret {
        Some(v) => extract_value(v),
        None => Ok(None),
    }
}

#[cfg(not(feature = "async"))]
pub fn eval<'s, T: FromValue + 'static>(
    script: &'s str,
    env: Environment,
) -> Result<Option<T>, Error<'s>> {
    let compiler = Compiler::new();
    let module = compiler.compile(script, &env)?;

    let mut vm = VM::new(module, env);

    let ret = vm.run()?;

    match ret {
        Some(v) => extract_value(v),
        None => Ok(None),
    }
}

/// 从运行时 Value 中提取泛型类型 T。
fn extract_value<'a, T: FromValue + 'static>(v: Value) -> Result<Option<T>, Error<'a>> {
    match T::from_value(v.clone()) {
        Some(t) => Ok(Some(t)),
        None => Err(RuntimeError::invalid_type::<T>(v).into()),
    }
}

/// 从 Value 到目标类型的转换 trait。
trait FromValue: Sized {
    fn from_value(v: Value) -> Option<Self>;
}

impl FromValue for i64 {
    fn from_value(v: Value) -> Option<Self> {
        match v {
            Value::Int(i) => Some(i),
            _ => None,
        }
    }
}

impl FromValue for bool {
    fn from_value(v: Value) -> Option<Self> {
        match v {
            Value::Bool(b) => Some(b),
            _ => None,
        }
    }
}

impl FromValue for f64 {
    fn from_value(v: Value) -> Option<Self> {
        match v {
            Value::Float(f) => Some(f),
            _ => None,
        }
    }
}

impl FromValue for char {
    fn from_value(v: Value) -> Option<Self> {
        match v {
            Value::Char(c) => Some(c),
            _ => None,
        }
    }
}

impl FromValue for String {
    fn from_value(v: Value) -> Option<Self> {
        match v {
            Value::String(s) => Some(s.to_string()),
            _ => None,
        }
    }
}

impl FromValue for crate::runtime::Null {
    fn from_value(v: Value) -> Option<Self> {
        match v {
            Value::Null => Some(crate::runtime::Null),
            _ => None,
        }
    }
}

pub struct Interpreter {}

impl Interpreter {
    #[cfg(feature = "async")]
    pub fn eval<'s>(
        script: &'s str,
        env: Environment,
    ) -> Result<Option<Value>, Error<'s>> {
        let compiler = Compiler::new();
        let module = compiler.compile(script, &env)?;

        let mut vm = VM::new(module, env);

        let ret = futures::executor::block_on(async { vm.run().await })?;

        Ok(ret)
    }

    #[cfg(not(feature = "async"))]
    pub fn eval<'s>(
        script: &'s str,
        env: Environment,
    ) -> Result<Option<Value>, Error<'s>> {
        let compiler = Compiler::new();
        let module = compiler.compile(script, &env)?;

        let mut vm = VM::new(module, env);

        let ret = vm.run()?;

        Ok(ret)
    }
}