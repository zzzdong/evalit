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

use crate::bytecode::{FunctionId, Module, Operand, OperateKind, Register, SourceLocation};

pub use awaitable::{AsyncHostCallable, AsyncHostFunction, HostAwaitable, HostContext, Resolver};
pub use convert::{FromValue, ToValue};
pub use environment::{EnvVariable, Environment};
pub use host::HostObject;
pub use json::{json_to_value, value_to_json};
pub use object::{Callable, Enumerator, Null, Object, Range};
pub use owned::OwnedValue;
#[cfg(feature = "serde")]
pub use serde_bridge::{from_value, to_value};
pub use value::Value;
pub use vm::VM;
pub use vm::gc;
pub use vm::gc::Gc;
pub use vm::native::{NativeCall, NativeFunctionObject, NativeSpec};
pub use vm::root::Root;
pub use vm::{GcStats, Limits};

/// 运行时调用栈的一帧（最内层在前）。
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RuntimeFrame {
    /// 所在函数；`None` 表示主程序。
    pub function: Option<FunctionId>,
    /// 函数内当前/调用点指令的 pc。
    pub pc: usize,
    /// 对应的源码位置（无源码表时为 `None`）。
    pub location: Option<SourceLocation>,
}

impl RuntimeFrame {
    /// 从模块的源码映射与函数表构造一帧。
    pub fn from_pc(program: &Module, pc: usize) -> Self {
        let location = program.location(pc);
        let function = program.function_at_pc(pc);
        Self {
            function,
            pc,
            location,
        }
    }

    fn label(&self) -> String {
        match self.function {
            Some(id) => id.to_string(),
            None => "main".to_string(),
        }
    }
}

/// 运行时错误位置与调用栈（最内层帧在前，`frames[0]` 是出错点）。
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RuntimeTrace {
    /// 出错指令的位置。
    pub location: Option<SourceLocation>,
    /// 完整调用栈；至少包含出错帧。
    pub frames: Vec<RuntimeFrame>,
}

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
    /// 带源码位置与调用栈的运行时错误；VM 在错误冒泡到宿主边界时包装
    /// （`inner()` 取回原始错误类型，`trace()` 取位置/栈）。
    Located {
        error: Box<RuntimeError>,
        trace: RuntimeTrace,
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

impl RuntimeError {
    /// 位置/调用栈信息；未经过 VM 包装的错误返回 `None`。
    pub fn trace(&self) -> Option<&RuntimeTrace> {
        match self {
            RuntimeError::Located { trace, .. } => Some(trace),
            _ => None,
        }
    }

    /// 去掉位置包装后的原始错误。
    pub fn inner(&self) -> &RuntimeError {
        match self {
            RuntimeError::Located { error, .. } => error.inner(),
            other => other,
        }
    }

    /// 消耗自身并去掉位置包装。
    pub fn into_inner(self) -> RuntimeError {
        match self {
            RuntimeError::Located { error, .. } => error.into_inner(),
            other => other,
        }
    }

    /// VM 边界使用：只在尚未带位置时包一层 `Located`。
    pub(crate) fn with_trace(self, trace: RuntimeTrace) -> RuntimeError {
        match self {
            RuntimeError::Located { .. } => self,
            error => RuntimeError::Located {
                error: Box::new(error),
                trace,
            },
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
            RuntimeError::Located { error, trace } => {
                write!(f, "{error}")?;
                if let Some(location) = &trace.location {
                    write!(f, "\n  at {location}")?;
                } else if let Some(frame) = trace.frames.first() {
                    write!(f, "\n  at {} (pc {})", frame.label(), frame.pc)?;
                }
                if trace.frames.len() > 1 {
                    write!(f, "\n  stack:")?;
                    for (depth, frame) in trace.frames.iter().enumerate() {
                        write!(f, "\n    #{depth} {}", frame.label())?;
                        match &frame.location {
                            Some(location) => write!(
                                f,
                                " (line {}, col {}, pc {})",
                                location.line, location.col, location.pc
                            )?,
                            None => write!(f, " (pc {})", frame.pc)?,
                        }
                    }
                }
                Ok(())
            }
        }
    }
}

impl std::error::Error for RuntimeError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            RuntimeError::Located { error, .. } => Some(error.as_ref()),
            _ => None,
        }
    }
}
