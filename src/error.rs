use std::fmt;

use crate::{compiler::CompileError, runtime::RuntimeError};

#[derive(Debug)]
pub enum Error<'i> {
    Compile(CompileError<'i>),
    Runtime(RuntimeError),
}

impl<'i> From<CompileError<'i>> for Error<'i> {
    fn from(error: CompileError<'i>) -> Self {
        Error::Compile(error)
    }
}

impl From<RuntimeError> for Error<'_> {
    fn from(error: RuntimeError) -> Self {
        Error::Runtime(error)
    }
}

impl fmt::Display for Error<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Error::Compile(error) => write!(f, "{error}"),
            Error::Runtime(error) => write!(f, "{error}"),
        }
    }
}

impl std::error::Error for Error<'_> {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            // `CompileError` 借用输入源码（非 'static），不能作为 `source` 返回；
            // 运行期错误是 owned 的，可以自然参与 `?` / `Box<dyn Error>` 链。
            Error::Compile(_) => None,
            Error::Runtime(error) => Some(error),
        }
    }
}
