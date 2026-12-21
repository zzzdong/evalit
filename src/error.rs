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

impl std::error::Error for Error<'_> {}
