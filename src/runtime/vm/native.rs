//! NativeSpec 零名字分派：原生函数通过静态 spec 直接调用，消除字符串匹配。
//!
//! 设计要点：
//! - `NativeSpec` 包含静态函数指针，调用时直接取入口，无需按名字查找
//! - `NativeFunctionObject` 持有 `&'static NativeSpec`，不可变、无分配
//! - `register_native!` 宏在编译期生成 spec 并注册
//! - 调用约定：`fn(&mut VM, &[Value], &Module) -> Result<Value, RuntimeError>`

use crate::{
    bytecode::Module,
    runtime::{
        gc::{Gc, Trace},
        object::Object,
        Value, VM,
    },
    RuntimeError,
};

/// 原生函数规格：零名字分派入口。
///
/// `call` 和 `construct` 是静态函数指针，调用时直接取入口，
/// 消除字符串名称匹配的开销和维护成本。
#[derive(Debug, Clone, Copy)]
pub struct NativeSpec {
    pub name: &'static str,
    pub call: fn(&mut VM, &[Value], &Module) -> Result<Value, RuntimeError>,
    pub construct: fn(&mut VM, &[Value], &Module) -> Result<Value, RuntimeError>,
    pub length: usize,
    pub display_name: &'static str,
}

impl NativeSpec {
    pub const fn new(
        name: &'static str,
        call: fn(&mut VM, &[Value], &Module) -> Result<Value, RuntimeError>,
        construct: fn(&mut VM, &[Value], &Module) -> Result<Value, RuntimeError>,
        length: usize,
        display_name: &'static str,
    ) -> Self {
        Self {
            name,
            call,
            construct,
            length,
            display_name,
        }
    }
}

/// 原生函数对象：持有 NativeSpec 静态入口。
#[derive(Debug, Clone, Copy)]
pub struct NativeFunctionObject {
    pub spec: &'static NativeSpec,
}

impl NativeFunctionObject {
    pub fn new(spec: &'static NativeSpec) -> Self {
        Self { spec }
    }

    /// 调用原生函数：直接通过 spec.call 入口，无需名字匹配
    pub fn call(&self, vm: &mut VM, args: &[Value], module: &Module) -> Result<Value, RuntimeError> {
        (self.spec.call)(vm, args, module)
    }

    /// 构造原生函数（用于 new 操作符）
    pub fn construct(&self, vm: &mut VM, args: &[Value], module: &Module) -> Result<Value, RuntimeError> {
        (self.spec.construct)(vm, args, module)
    }
}

impl Trace for NativeFunctionObject {
    fn trace(&self, _worklist: &mut Vec<Gc<Object>>) {
        // NativeSpec 是静态的，无需追踪
    }
}

/// 内建函数注册表：编译期通过 register_native! 注册，运行期直接查找。
#[derive(Default)]
pub struct NativeRegistry {
    specs: Vec<&'static NativeSpec>,
}

impl NativeRegistry {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn register(&mut self, spec: &'static NativeSpec) {
        self.specs.push(spec);
    }

    pub fn find_by_name(&self, name: &str) -> Option<&'static NativeSpec> {
        self.specs.iter().find(|s| s.name == name).copied()
    }

    pub fn find_by_index(&self, index: usize) -> Option<&'static NativeSpec> {
        self.specs.get(index).copied()
    }

    pub fn len(&self) -> usize {
        self.specs.len()
    }

    pub fn is_empty(&self) -> bool {
        self.specs.is_empty()
    }
}

/// 注册宏：编译期生成 spec 并返回其引用。
///
/// 用法：
/// ```ignore
/// register_native!(my_func, |vm, args, module| { Ok(Value::Null) }, |vm, args, module| { Ok(Value::Null) }, 0);
/// ```
#[macro_export]
macro_rules! register_native {
    ($name:ident, $call:expr, $construct:expr, $len:expr) => {
        {
            static SPEC: NativeSpec = NativeSpec {
                name: stringify!($name),
                call: $call,
                construct: $construct,
                length: $len,
                display_name: stringify!($name),
            };
            &SPEC
        }
    };
    ($name:ident, $call:expr, $len:expr) => {
        register_native!($name, $call, |vm, args, module| Ok(Value::Null), $len)
    };
}
