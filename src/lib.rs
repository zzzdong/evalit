mod bytecode;
mod compiler;
mod error;
mod interpreter;
mod runtime;
mod script;

pub use bytecode::{Bytecode, Constant, FunctionId, Module, Opcode, Operand, Primitive, Register};
pub use compiler::{Compiler, VerifyError, compile, verify, verify_phi_arguments};
pub use error::Error;
pub use interpreter::{Interpreter, eval, eval_async};
pub use script::Script;

pub use runtime::vm::task::TaskId;
pub use runtime::{Environment, NativeFunctionObject, Null, Object, RuntimeError, VM, Value};
pub use runtime::{FromValue, HostObject, ToValue};
#[cfg(feature = "serde")]
pub use runtime::{from_value, json_to_value, to_value, value_to_json};
