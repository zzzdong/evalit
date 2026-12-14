use std::collections::BTreeMap;
use std::rc::Rc;

use super::Value;
use crate::runtime::object::Function;
use crate::runtime::vm::native::{NativeFunctionObject, NativeSpec};

#[derive(Debug, Clone)]
pub enum EnvVariable {
    Value(Value),
    Function(NativeFunctionObject),
}

pub struct Environment {
    pub(crate) symbols: BTreeMap<String, EnvVariable>,
    /// 用户自定义的 native 函数，按名称索引。
    ///
    /// 内建原生函数不需要这张表：它们是 `NativeFunctionObject::Builtin`，
    /// 直接持有 `&'static NativeSpec`，调用点是纯函数指针调用。
    pub(crate) native_functions: BTreeMap<String, Rc<dyn Function>>,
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

    /// 注册宿主原生函数。
    ///
    /// 闭包可能带捕获状态，无法表示成 `&'static NativeSpec`（fn 指针不能带捕获），
    /// 因此这里用 `NativeFunctionObject::Host` 承载它；内建原生函数走
    /// `NativeFunctionObject::Builtin`，那条路径是零名字分派的纯函数指针调用。
    pub fn define_function<Args: 'static>(
        &mut self,
        name: impl ToString,
        callable: impl super::Callable<Args> + Send + Sync + 'static,
    ) {
        let name_str = name.to_string();
        let boxed: Rc<dyn Function> = Rc::new(callable.into_function());
        self.symbols.insert(
            name_str.clone(),
            EnvVariable::Function(NativeFunctionObject::host(&name_str, boxed.clone())),
        );
        self.native_functions.insert(name_str, boxed);
    }

    /// 注册一个持有静态 spec 的内建原生函数（零名字分派）。
    pub fn define_builtin_function(&mut self, name: impl ToString, spec: &'static NativeSpec) {
        self.symbols.insert(
            name.to_string(),
            EnvVariable::Function(NativeFunctionObject::builtin(spec)),
        );
    }

    pub fn get(&self, name: impl AsRef<str>) -> Option<&EnvVariable> {
        self.symbols.get(name.as_ref())
    }

    pub fn get_native_function(&self, name: &str) -> Option<&Rc<dyn Function>> {
        self.native_functions.get(name)
    }

    pub fn remove_as<T: std::any::Any + Clone>(&mut self, name: impl AsRef<str>) -> Option<T> {
        match self.symbols.remove(name.as_ref()) {
            Some(EnvVariable::Value(value)) => {
                if let Value::Object(gc) = value {
                    let obj = gc.borrow();
                    (&*obj as &dyn std::any::Any).downcast_ref::<T>().cloned()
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
            // Rc<dyn Function> 是 Clone 的（共享同一份闭包）。
            native_functions: self.native_functions.clone(),
        }
    }
}

impl std::fmt::Debug for Environment {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Environment")
            .field("symbols", &self.symbols)
            .field(
                "native_functions",
                &format!("<{} functions>", self.native_functions.len()),
            )
            .finish()
    }
}
