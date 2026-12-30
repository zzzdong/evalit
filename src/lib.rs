//! # evalit
//!
//! A toy interpreter (edition 2024). Core pipeline:
//!
//! ```text
//! source code → Compiler → Module (bytecode) → VM → Value
//! ```
//!
//! # Recommended usage: compile once, run many times
//!
//! The recommended way to use evalit is to **compile the script once into a
//! [`Module`] (bytecode), then run it as many times as needed** through a
//! [`Script`]. This avoids recompiling the same source repeatedly and lets you
//! attach execution guards (step limit, timeout, memory limit).
//!
//! ```rust
//! use evalit::{Environment, Script};
//!
//! let env = Environment::new();
//!
//! // 1️⃣ 编译：源码 → 字节码 Module（一次即可，可缓存复用）
//! let script = Script::compile(
//!     "let s = 0; for i in 0..=100 { s += i; } return s;",
//!     env,
//! )?;
//!
//! // 2️⃣ 执行：字节码 → 值（可重复执行，可挂护栏）
//! let ret = script.run_blocking()?;
//! assert_eq!(ret, Some(evalit::OwnedValue::Int(5050)));
//! # Ok::<_, evalit::Error<'static>>(())
//! ```
//!
//! # Two-step API
//!
//! | Step | API | Description |
//! |------|-----|-------------|
//! | Compile | [`Script::compile`] | `&str` + `Environment` → `Script` (holds `Arc<Module>`) |
//! | Run (sync) | [`Script::run_blocking`] | Blocking, returns `Result<Option<OwnedValue>, Error>` |
//! | Run (async) | [`Script::run`] | `async`, `Send` future, suitable for `tokio::spawn` |
//! | Run + convert | [`Script::run_blocking_as`] / [`Script::run_as`] | Convert result to `T: FromValue` |
//! | Run + serde | [`Script::run_blocking_serde`] / [`Script::run_serde`] | Deserialize to `T: DeserializeOwned` |
//!
//! # Convenience API (not recommended for production)
//!
//! [`Interpreter::eval`] / [`eval`] / [`eval_async`] combine compile + run in a
//! single call. They are handy for one-off scripts and REPL-like usage, but
//! they recompile on every invocation and do not let you attach execution
//! guards. For HTTP gateways, long-running services, or any scenario where the
//! same script is executed repeatedly, prefer [`Script`].
//!
//! # Public exports
//!
//! - [`Compiler`] / [`compile`] — lower-level compiler API, returns `Arc<Module>`
//! - [`Script`] — recommended high-level API (compile + run)
//! - [`Interpreter`] / [`eval`] / [`eval_async`] — convenience one-shot API
//! - [`Environment`] — host variables & native function registry
//! - [`VM`] — virtual machine (usually used via `Script`, not directly)
//! - [`Value`] — runtime value representation (VM-internal, may hold GC handles)
//! - [`OwnedValue`] — VM-independent owned snapshot safe to hand to the host
//! - [`Error`] / [`RuntimeError`] — error types
//! - [`FromValue`] / [`ToValue`] — Rust type ↔ script value conversion
//!
//! [`Module`]: crate::bytecode::Module

mod bytecode;
mod compiler;
mod error;
mod interpreter;
mod runtime;
mod script;
mod session;

pub use bytecode::{
    Bytecode, Constant, FunctionId, Module, Opcode, Operand, Primitive, Register, SourceLocation,
    SourceSpan, StructLayout,
};
pub use compiler::{CompileError, CompileErrorKind, Compiler, VerifyError, compile, verify};
pub use error::Error;
pub use interpreter::{Interpreter, eval, eval_async};
pub use script::Script;
pub use session::Session;

pub use runtime::{
    Callable, EnvVariable, Environment, Gc, GcStats, HostAwaitable, HostContext, Limits,
    NativeCall, NativeFunctionObject, NativeSpec, Null, Object, OwnedValue, Resolver, Root,
    RuntimeError, RuntimeFrame, RuntimeTrace, VM, Value, json_to_value, value_to_json,
};
pub use runtime::{FromValue, HostObject, ToValue};
#[cfg(feature = "serde")]
pub use runtime::{from_value, to_value};
