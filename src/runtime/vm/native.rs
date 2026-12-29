//! NativeSpec 零名字分派：原生函数与内建方法通过静态 spec 直接调用。
//!
//! 设计要点：
//! - `NativeSpec` 持有静态函数指针，调用点直接取入口，不做任何名字匹配
//! - `NativeFunctionObject::Builtin` 只持有 `&'static NativeSpec`，不可变、无分配
//! - `NativeFunctionObject::Host` 承载宿主注册的闭包（闭包带捕获状态，
//!   无法表示成 `&'static NativeSpec`）
//! - 内建方法的「名字 → spec」在**编译期**完成（见 `builtin::BuiltinMethod`），
//!   字节码只携带方法 id，运行期是数组下标而不是字符串比较
//!
//! 调用约定：`fn(&mut VM, Value, &[Value], &Module) -> Result<Value, RuntimeError>`
//! - `receiver`：内建方法传被调对象；普通原生函数传 `Value::Null`
//! - `args`：实参（不含接收者）
//! - `module`：当前模块，native 需要读取常量/符号表时使用

use std::sync::Arc;

use crate::{
    RuntimeError,
    bytecode::Module,
    runtime::{
        VM, Value,
        awaitable::{AsyncHostFunction, HostContext},
        gc::{Gc, Trace},
        object::{Function, Object},
    },
};

/// 原生调用入口类型。
pub type NativeCall = fn(&mut VM, Value, &[Value], &Module) -> Result<Value, RuntimeError>;

/// 原生函数规格：零名字分派入口。
///
/// `call` 和 `construct` 是静态函数指针，调用时直接取入口，
/// 消除字符串名称匹配的开销和维护成本。
#[derive(Debug, Clone, Copy)]
pub struct NativeSpec {
    /// 规范名（用于诊断与注册表）。
    pub name: &'static str,
    /// 调用入口。`receiver` 见模块级说明。
    pub call: NativeCall,
    /// 构造入口（`new` 操作符）。
    pub construct: NativeCall,
    /// 最少实参个数（`args.len() < min_args` 报 `InvalidArgumentCount`）。
    pub min_args: usize,
    /// 最多实参个数；`None` 表示不限制（旧行为的 0 参数 spec）。
    pub max_args: Option<usize>,
    /// 展示名。
    pub display_name: &'static str,
}

impl NativeSpec {
    pub const fn new(
        name: &'static str,
        call: NativeCall,
        construct: NativeCall,
        length: usize,
        display_name: &'static str,
    ) -> Self {
        let (min_args, max_args) = if length == 0 {
            (0, None)
        } else {
            (length, Some(length))
        };
        Self {
            name,
            call,
            construct,
            min_args,
            max_args,
            display_name,
        }
    }

    /// 构造一个不支持 `new` 的 spec；`length > 0` 要求精确实参个数，
    /// `length == 0` 保持旧行为（不检查实参个数）。
    pub const fn function(name: &'static str, call: NativeCall, length: usize) -> Self {
        let (min_args, max_args) = if length == 0 {
            (0, None)
        } else {
            (length, Some(length))
        };
        Self {
            name,
            call,
            construct: unsupported_construct,
            min_args,
            max_args,
            display_name: name,
        }
    }

    /// 构造一个带可选实参的原生函数：`min_args <= args.len() <= max_args`。
    pub const fn function_range(
        name: &'static str,
        call: NativeCall,
        min_args: usize,
        max_args: Option<usize>,
    ) -> Self {
        Self {
            name,
            call,
            construct: unsupported_construct,
            min_args,
            max_args,
            display_name: name,
        }
    }
}

/// 默认的 `construct` 实现：内建函数不支持 `new`。
pub fn unsupported_construct(
    _vm: &mut VM,
    _receiver: Value,
    _args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    Err(RuntimeError::internal(
        "native function is not constructible",
    ))
}

/// 原生函数对象。
#[derive(Clone)]
pub enum NativeFunctionObject {
    /// 内建：静态 spec。调用点直接取 `spec.call`，零名字分派。
    Builtin(&'static NativeSpec),
    /// 宿主注册：带捕获的闭包。
    ///
    /// 闭包无法表示成 `&'static NativeSpec`（fn 指针不能带捕获状态），
    /// 所以宿主函数保留这一条 trait 分派路径；内建路径没有这条。
    Host {
        name: String,
        callable: Arc<dyn Function>,
    },
    /// 宿主注册的**异步**函数。
    ///
    /// 调用它在 VM 线程上执行 host 闭包，返回一个 opaque `HostAwaitable`；
    /// 真实异步工作与调度由 host 自己负责，完成后通过 `Resolver` 唤醒 VM。
    AsyncHost {
        name: String,
        callable: Arc<dyn AsyncHostFunction>,
    },
}

impl NativeFunctionObject {
    pub(crate) fn payload_bytes(&self) -> usize {
        std::mem::size_of::<Self>()
    }

    /// 构造一个持有静态 spec 的内建原生函数。
    pub const fn builtin(spec: &'static NativeSpec) -> Self {
        NativeFunctionObject::Builtin(spec)
    }

    /// 构造一个宿主注册的原生函数。
    pub fn host(name: impl Into<String>, callable: Arc<dyn Function>) -> Self {
        NativeFunctionObject::Host {
            name: name.into(),
            callable,
        }
    }

    /// 构造一个宿主注册的异步原生函数。
    pub fn async_host(name: impl Into<String>, callable: Arc<dyn AsyncHostFunction>) -> Self {
        NativeFunctionObject::AsyncHost {
            name: name.into(),
            callable,
        }
    }

    /// 规范名。
    pub fn name(&self) -> &str {
        match self {
            NativeFunctionObject::Builtin(spec) => spec.name,
            NativeFunctionObject::Host { name, .. } => name,
            NativeFunctionObject::AsyncHost { name, .. } => name,
        }
    }

    /// 调用原生函数。
    pub fn call(
        &self,
        vm: &mut VM,
        receiver: Value,
        args: &[Value],
        module: &Module,
    ) -> Result<Value, RuntimeError> {
        match self {
            NativeFunctionObject::Builtin(spec) => (spec.call)(vm, receiver, args, module),
            NativeFunctionObject::Host { callable, .. } => callable
                .call(args)
                .map(|value| value.unwrap_or(Value::Null)),
            NativeFunctionObject::AsyncHost { callable, .. } => {
                // host 闭包在 VM 线程上同步执行：创建 awaitable 并自行调度真实工作。
                let mut cx = HostContext::new(vm);
                let awaitable = callable.call(&mut cx, args)?;
                Ok(Value::HostAwaitable(awaitable))
            }
        }
    }

    /// 构造原生对象（`new` 操作符）。
    pub fn construct(
        &self,
        vm: &mut VM,
        receiver: Value,
        args: &[Value],
        module: &Module,
    ) -> Result<Value, RuntimeError> {
        match self {
            NativeFunctionObject::Builtin(spec) => (spec.construct)(vm, receiver, args, module),
            NativeFunctionObject::Host { name, .. } => Err(RuntimeError::internal(format!(
                "host native function `{name}` is not constructible"
            ))),
            NativeFunctionObject::AsyncHost { name, .. } => Err(RuntimeError::internal(format!(
                "host async native function `{name}` is not constructible"
            ))),
        }
    }
}

impl std::fmt::Debug for NativeFunctionObject {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            NativeFunctionObject::Builtin(spec) => {
                write!(f, "<NativeFunction`{}`>", spec.display_name)
            }
            NativeFunctionObject::Host { name, .. } => write!(f, "<NativeFunction`{name}`>"),
            NativeFunctionObject::AsyncHost { name, .. } => {
                write!(f, "<AsyncNativeFunction`{name}`>")
            }
        }
    }
}

impl Trace for NativeFunctionObject {
    fn trace(&self, _worklist: &mut Vec<Gc<Object>>) {
        // NativeSpec 是静态的；宿主闭包不持有 Gc 句柄。
    }
}

/// 注册宏：编译期生成 spec 并返回其引用。
///
/// 用法：
/// ```ignore
/// register_native!(my_func, |vm, receiver, args, module| { Ok(Value::Null) }, 0);
/// ```
#[macro_export]
macro_rules! register_native {
    ($name:ident, $call:expr, $len:expr) => {{
        static SPEC: $crate::runtime::vm::native::NativeSpec =
            $crate::runtime::vm::native::NativeSpec::function(stringify!($name), $call, $len);
        &SPEC
    }};
    ($name:ident, $call:expr, $construct:expr, $len:expr) => {{
        static SPEC: $crate::runtime::vm::native::NativeSpec =
            $crate::runtime::vm::native::NativeSpec::new(
                stringify!($name),
                $call,
                $construct,
                $len,
                stringify!($name),
            );
        &SPEC
    }};
}
