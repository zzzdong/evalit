use std::collections::BTreeMap;

use super::Value;
use crate::runtime::Object;
use crate::runtime::object::{Function, NativeFunctionObject};
use crate::runtime::vm::native::NativeSpec;

#[derive(Debug, Clone)]
pub enum EnvVariable {
    Value(Value),
    Function(NativeFunctionObject),
}

pub struct Environment {
    pub(crate) symbols: BTreeMap<String, EnvVariable>,
    /// 用户自定义的 native 函数，按名称存储
    pub(crate) native_functions: BTreeMap<String, Box<dyn Function>>,
}

impl Default for Environment {
    fn default() -> Self {
        Self::new()
    }
}

impl Environment {
    pub fn new() -> Self {
        Environment {
            symbols: BTreeMap::new(),
            native_functions: BTreeMap::new(),
        }
    }

    pub fn keys(&self) -> impl Iterator<Item = &String> {
        self.symbols.keys()
    }

    pub fn values(&self) -> impl Iterator<Item = &EnvVariable> {
        self.symbols.values()
    }

    pub fn native_function_names(&self) -> impl Iterator<Item = &String> {
        self.native_functions.keys()
    }

    pub fn with_variable(mut self, name: impl ToString, value: Value) -> Self {
        self.insert(name, value);
        self
    }

    pub fn with_function<Args: 'static>(
        mut self,
        name: impl ToString,
        callable: impl super::Callable<Args> + Send + Sync + 'static,
    ) -> Self {
        self.define_function(name, callable);
        self
    }

    pub fn insert<T: Into<Value>>(&mut self, name: impl ToString, value: T) {
        self.symbols
            .insert(name.to_string(), EnvVariable::Value(value.into()));
    }

    pub fn define_function<Args: 'static>(
        &mut self,
        name: impl ToString,
        callable: impl super::Callable<Args> + Send + Sync + 'static,
    ) {
        let name_str = name.to_string();
        let spec_obj = NativeFunctionObject::new(&NATIVE_PLACEHOLDER_SPEC);
        self.symbols.insert(name_str.clone(), EnvVariable::Function(spec_obj));
        // 存储实际的 callable
        let boxed: Box<dyn Function> = Box::new(callable.into_function());
        self.native_functions.insert(name_str, boxed);
    }

    pub fn get(&self, name: impl AsRef<str>) -> Option<&EnvVariable> {
        self.symbols.get(name.as_ref())
    }

    pub fn get_native_function(&self, name: &str) -> Option<&Box<dyn Function>> {
        self.native_functions.get(name)
    }

    pub fn remove_as<T: std::any::Any + Clone>(&mut self, name: impl AsRef<str>) -> Option<T> {
        match self.symbols.remove(name.as_ref()) {
            Some(EnvVariable::Value(value)) => {
                if let Value::Object(gc) = value {
                    let obj = gc.borrow();
                    (&*obj as &dyn std::any::Any)
                        .downcast_ref::<T>()
                        .cloned()
                } else {
                    None
                }
            }
            _ => None,
        }
    }
}

impl Clone for Environment {
    fn clone(&self) -> Self {
        Environment {
            symbols: self.symbols.clone(),
            native_functions: BTreeMap::new(), // Box<dyn Function> 不可 Clone
        }
    }
}

impl std::fmt::Debug for Environment {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Environment")
            .field("symbols", &self.symbols)
            .field("native_functions", &format!("<{} functions>", self.native_functions.len()))
            .finish()
    }
}

/// 占位 spec，用于用户定义的 native 函数（实际调用通过 Object::NativeFn 变体处理）
static NATIVE_PLACEHOLDER_SPEC: NativeSpec = NativeSpec {
    name: "<user_fn>",
    call: |_vm, _args, _module| Err(crate::RuntimeError::internal("user native function uses NativeFn variant")),
    construct: |_vm, _args, _module| Err(crate::RuntimeError::internal("user native construct uses NativeFn variant")),
    length: 0,
    display_name: "<user_fn>",
};
