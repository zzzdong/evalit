mod bytecode;
mod compiler;
mod error;
mod interpreter;
mod runtime;

pub use bytecode::{Bytecode, Constant, FunctionId, Module, Opcode, Operand, Primitive, Register};
pub use compiler::{Compiler, VerifyError, compile, verify, verify_phi_arguments};
pub use error::Error;
#[cfg(feature = "async")]
pub use interpreter::eval_async;
pub use interpreter::{Interpreter, eval};

#[cfg(feature = "async")]
pub use runtime::Promise;
pub use runtime::{Environment, NativeFunctionObject, Null, Object, RuntimeError, VM, Value};
