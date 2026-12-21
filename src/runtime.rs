use std::any::type_name_of_val;

mod awaitable;
mod convert;
mod environment;
mod host;
mod json;
mod object;
mod owned;
#[cfg(feature = "serde")]
mod serde_bridge;
mod value;
pub mod vm;

use crate::bytecode::{Operand, OperateKind, Register};

pub use awaitable::{AsyncHostCallable, AsyncHostFunction, HostAwaitable, HostContext, Resolver};
pub use convert::{FromValue, ToValue};
pub use environment::{EnvVariable, Environment};
pub use host::HostObject;
pub use object::{Callable, Enumerator, Null, Object, Range};
pub use owned::OwnedValue;
#[cfg(feature = "serde")]
pub use serde_bridge::{from_value, json_to_value, to_value, value_to_json};
pub use value::Value;
pub use vm::Limits;
pub use vm::PollBudget;
pub use vm::VM;
pub use vm::gc;
pub use vm::native::NativeFunctionObject;

#[derive(Debug, PartialEq, Clone)]
pub enum RuntimeError {
    StackOverflow,
    InvalidRegisterAccess(Register),
    InvalidOperation {
        kind: OperateKind,
        message: String,
    },
    InvalidType {
        expected: &'static str,
        got: String,
    },
    InvalidArgumentCount {
        expected: usize,
        got: usize,
    },
    InvalidArgument {
        index: usize,
        expected: &'static str,
        cause: String,
    },
    SymbolNotFound {
        name: String,
    },
    Overflow,
    RangeError(String),
    /// 执行预算耗尽：`resource` 为 `"step"` / `"timeout"` / `"memory"`。
    ///
    /// 与脚本自身的 `RangeError` 分离，宿主可以区分「脚本逻辑错误」与
    /// 「沙箱护栏触发」，并在错误文本里拿到具体预算信息。
    LimitExceeded {
        resource: &'static str,
        message: String,
    },
    MatchError(String),
    IndexOutOfBounds {
        index: i64,
        length: i64,
    },
    KeyNotFound {
        key: String,
    },
    Internal {
        message: String,
    },
    InvalidOperand {
        operand: Operand,
    },
    MissingMethod {
        object: String,
        method: String,
    },
    MissingProperty {
        object: String,
        property: String,
    },
    MissingPropertyGetter {
        object: String,
        property: String,
    },
    MissingPropertySetter {
        object: String,
        property: String,
    },
    /// `await` 的操作数不是 host awaitable。
    InvalidAwaitable {
        got: String,
    },
    /// awaitable 已被 `await` 消费（one-shot，只能成功 await 一次）。
    AwaitableConsumed,
    /// awaitable 被 `Resolver::cancel` / `Resolver` drop 取消。
    AwaitableCancelled,
    /// 在不能挂起的上下文（同步入口 / native 回调）里等待未完成的 awaitable。
    CannotSuspend {
        message: String,
    },
    /// 脚本主动抛出的错误值（`error(value)` / `assert(false, msg)`）。
    ///
    /// 用 [`OwnedValue`] 而非 `Value`：`RuntimeError` 可以安全地跨出 VM 边界
    /// （宿主线程、`pcall`、awaitable reject），不持有任何 `Gc` 句柄。
    Thrown(OwnedValue),
}

impl RuntimeError {
    pub fn invalid_operation(kind: OperateKind, message: impl Into<String>) -> Self {
        RuntimeError::InvalidOperation {
            kind,
            message: message.into(),
        }
    }

    pub fn invalid_type<T: std::any::Any>(got: impl std::fmt::Debug) -> Self {
        RuntimeError::InvalidType {
            expected: std::any::type_name::<T>(),
            got: format!("type:{}, value:{:?}", type_name_of_val(&got), got),
        }
    }

    pub fn invalid_argument_count(expected: usize, got: usize) -> Self {
        RuntimeError::InvalidArgumentCount { expected, got }
    }

    pub fn invalid_argument<T: std::any::Any>(index: usize, got: impl std::fmt::Debug) -> Self {
        RuntimeError::InvalidArgument {
            index,
            expected: std::any::type_name::<T>(),
            cause: format!("{got:?}"),
        }
    }

    pub fn symbol_not_found(name: impl ToString) -> Self {
        RuntimeError::SymbolNotFound {
            name: name.to_string(),
        }
    }

    pub fn index_out_of_bound(index: i64, length: i64) -> Self {
        RuntimeError::IndexOutOfBounds { index, length }
    }

    pub fn key_not_found(key: impl std::fmt::Debug) -> Self {
        RuntimeError::KeyNotFound {
            key: format!("{key:?}"),
        }
    }

    pub fn internal(message: impl ToString) -> Self {
        RuntimeError::Internal {
            message: message.to_string(),
        }
    }

    pub fn limit_exceeded(resource: &'static str, message: impl Into<String>) -> Self {
        RuntimeError::LimitExceeded {
            resource,
            message: message.into(),
        }
    }

    pub fn invalid_operand(operand: Operand) -> Self {
        RuntimeError::InvalidOperand { operand }
    }

    pub fn missing_method<T>(method: impl ToString) -> Self {
        RuntimeError::MissingMethod {
            object: std::any::type_name::<T>().to_string(),
            method: method.to_string(),
        }
    }

    pub fn missing_property<T>(property: impl ToString) -> Self {
        RuntimeError::MissingProperty {
            object: std::any::type_name::<T>().to_string(),
            property: property.to_string(),
        }
    }

    pub fn missing_property_getter<T>(property: impl ToString) -> Self {
        RuntimeError::MissingPropertyGetter {
            object: std::any::type_name::<T>().to_string(),
            property: property.to_string(),
        }
    }

    pub fn missing_property_setter<T>(property: impl ToString) -> Self {
        RuntimeError::MissingPropertySetter {
            object: std::any::type_name::<T>().to_string(),
            property: property.to_string(),
        }
    }
}

impl std::fmt::Display for RuntimeError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            RuntimeError::StackOverflow => write!(f, "Stack overflow"),
            RuntimeError::InvalidRegisterAccess(register) => {
                write!(f, "Invalid register access: {register:?}")
            }
            RuntimeError::InvalidOperation { kind, message } => {
                write!(f, "Invalid `{kind}` operation: {message}")
            }
            RuntimeError::InvalidType { expected, got } => {
                write!(f, "Invalid type: expected type `{expected}`, got `{got}`")
            }
            RuntimeError::InvalidArgumentCount { expected, got } => {
                write!(
                    f,
                    "Invalid argument count: expected `{expected}`, got `{got}`"
                )
            }
            RuntimeError::InvalidArgument {
                index,
                expected,
                cause,
            } => {
                write!(
                    f,
                    "Invalid argument[{index}] type: expected type `{expected}`, cause `{cause}`"
                )
            }
            RuntimeError::SymbolNotFound { name } => {
                write!(f, "Symbol `{name}` not found")
            }
            RuntimeError::IndexOutOfBounds { index, length } => {
                write!(f, "Index out of bounds: index `{index}`, length `{length}`")
            }
            RuntimeError::KeyNotFound { key } => {
                write!(f, "Key `{key}` not found")
            }
            RuntimeError::Overflow => write!(f, "Overflow"),
            RuntimeError::RangeError(message) => write!(f, "Range error: {message}"),
            RuntimeError::LimitExceeded { resource, message } => {
                write!(f, "Resource limit exceeded ({resource}): {message}")
            }
            RuntimeError::MatchError(message) => write!(f, "Match error: {message}"),
            RuntimeError::Internal { message } => write!(f, "Internal error: {message}"),
            RuntimeError::InvalidOperand { operand } => {
                write!(f, "Invalid operand: {operand:?}")
            }
            RuntimeError::MissingMethod { object, method } => {
                write!(f, "Missing method: {method} for {object}")
            }
            RuntimeError::MissingProperty { object, property } => {
                write!(f, "Missing property: {property} for {object}")
            }
            RuntimeError::MissingPropertyGetter { object, property } => {
                write!(f, "Missing property getter: {property} for {object}")
            }
            RuntimeError::MissingPropertySetter { object, property } => {
                write!(f, "Missing property setter: {property} for {object}")
            }
            RuntimeError::InvalidAwaitable { got } => {
                write!(f, "Invalid awaitable: cannot await a value of type `{got}`")
            }
            RuntimeError::AwaitableConsumed => write!(f, "Awaitable has already been consumed"),
            RuntimeError::AwaitableCancelled => write!(f, "Awaitable was cancelled"),
            RuntimeError::CannotSuspend { message } => write!(f, "Cannot suspend: {message}"),
            RuntimeError::Thrown(value) => write!(f, "Thrown: {value}"),
        }
    }
}

impl std::error::Error for RuntimeError {}
