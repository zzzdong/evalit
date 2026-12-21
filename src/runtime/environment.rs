use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;

use super::{OwnedValue, Value};
use crate::RuntimeError;
use crate::runtime::object::Function;
use crate::runtime::vm::native::{NativeFunctionObject, NativeSpec};

#[derive(Debug, Clone)]
pub enum EnvVariable {
    /// VM 启动/运行时内部使用的物化值；宿主注入走 `Owned`。
    Value(Value),
    /// 宿主注入的 owned 值；VM 启动时物化成 `Value`（每个 VM 一份）。
    Owned(OwnedValue),
    Function(NativeFunctionObject),
    /// 延迟物化的值：VM 就绪之后才算出来。
    Deferred(DeferredValue),
}

/// 延迟物化的值。
///
/// 环境在 VM **之前**就存在（编译期要先知道有哪些宿主变量名），而堆在 VM
/// 构造时才诞生。因此需要堆分配的值（数组、map、宿主对象）不能提前算好，
/// 只能延迟到 VM 就绪之后再物化。
#[derive(Clone)]
pub struct DeferredValue {
    /// 该值提供的方法名（宿主对象用）：编译期据此判断方法名是否合法。
    host_methods: Vec<String>,
    /// 物化工厂：拿到 VM 后算出真正的值。
    factory: Arc<dyn Fn(&mut crate::runtime::VM) -> Result<Value, RuntimeError> + Send + Sync>,
}

impl DeferredValue {
    pub fn new(
        host_methods: Vec<String>,
        factory: Arc<dyn Fn(&mut crate::runtime::VM) -> Result<Value, RuntimeError> + Send + Sync>,
    ) -> Self {
        DeferredValue {
            host_methods,
            factory,
        }
    }

    /// 该值提供的方法名。
    pub fn host_methods(&self) -> &[String] {
        &self.host_methods
    }

    /// 物化工厂：拿到 VM 后算出真正的值。
    pub(crate) fn factory(
        &self,
    ) -> &Arc<dyn Fn(&mut crate::runtime::VM) -> Result<Value, RuntimeError> + Send + Sync> {
        &self.factory
    }
}

impl std::fmt::Debug for DeferredValue {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("DeferredValue")
            .field("host_methods", &self.host_methods)
            .finish()
    }
}

pub struct Environment {
    pub(crate) symbols: BTreeMap<String, EnvVariable>,
    /// 用户自定义的 native 函数，按名称索引。
    ///
    /// 内建原生函数不需要这张表：它们是 `NativeFunctionObject::Builtin`，
    /// 直接持有 `&'static NativeSpec`，调用点是纯函数指针调用。
    pub(crate) native_functions: BTreeMap<String, Arc<dyn Function>>,
}

impl Default for Environment {
    fn default() -> Self {
        Self::new()
    }
}

impl Environment {
    pub fn new() -> Self {
        let mut env = Environment {
            symbols: BTreeMap::new(),
            native_functions: BTreeMap::new(),
        };
        crate::runtime::vm::stdlib::install_builtins(&mut env);
        env
    }

    /// 不安装任何默认全局函数（能力最小化环境）。
    ///
    /// 宿主可再用 `define_function` / `with_function` / `define_builtin_function`
    /// 显式授予能力；`print` / `pcall` 等默认全部不可见。
    pub fn empty() -> Self {
        Environment {
            symbols: BTreeMap::new(),
            native_functions: BTreeMap::new(),
        }
    }

    /// 只安装白名单里的默认全局函数。
    ///
    /// 白名单名字必须存在于默认内建函数表，否则返回 `RuntimeError::SymbolNotFound`。
    /// 例如 `Environment::with_builtins(["len", "assert", "error"])?` 会禁用
    /// `print` / `println` / `panic` / `pcall` 等能力。
    pub fn with_builtins<I, S>(names: I) -> Result<Self, RuntimeError>
    where
        I: IntoIterator<Item = S>,
        S: AsRef<str>,
    {
        let mut env = Self::empty();
        let wanted: BTreeSet<String> = names
            .into_iter()
            .map(|name| name.as_ref().to_string())
            .collect();
        crate::runtime::vm::stdlib::install_builtins_subset(&mut env, &wanted)?;
        Ok(env)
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

    pub fn with_variable(
        mut self,
        name: impl ToString,
        value: impl Into<OwnedValue>,
    ) -> Self {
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

    /// 注入一个宿主数据值（owned 快照，不含 `Gc`）。
    ///
    /// 值在 VM 启动时物化；每个 VM 拿到独立的一份脚本对象，脚本对它的修改
    /// 不会写回宿主。需要共享可变数据请用 [`Environment::insert_host`] /
    /// [`Environment::insert_host_object`]。
    pub fn insert<T: Into<OwnedValue>>(&mut self, name: impl ToString, value: T) {
        self.symbols
            .insert(name.to_string(), EnvVariable::Owned(value.into()));
    }

    /// 注入任意 `T: Serialize` 作为脚本字段映射。
    ///
    /// 宿主不需要提前拿到 VM：数组 / map 会在 VM 就绪后物化（每执行一次脚本
    /// 都重新物化一次）。字段名与 `rename` / `rename_all` / `skip` 按 serde 规则。
    ///
    /// ```ignore
    /// let env = Environment::new().with_serde("user", user);
    /// let script = Script::compile("return user.name;", env)?;
    /// ```
    #[cfg(feature = "serde")]
    pub fn insert_serde<T: serde::Serialize + Send + Sync + 'static>(
        &mut self,
        name: impl ToString,
        value: T,
    ) {
        let factory = move |vm: &mut crate::runtime::VM| super::serde_bridge::to_value(&value, vm);
        self.symbols.insert(
            name.to_string(),
            EnvVariable::Deferred(DeferredValue::new(Vec::new(), Arc::new(factory))),
        );
    }

    /// [`Environment::insert_serde`] 的链式版本。
    #[cfg(feature = "serde")]
    pub fn with_serde<T: serde::Serialize + Send + Sync + 'static>(
        mut self,
        name: impl ToString,
        value: T,
    ) -> Self {
        self.insert_serde(name, value);
        self
    }

    /// 注入一个**需要堆**的宿主值。
    ///
    /// 值在 VM 就绪之后才物化（那时堆才存在），因此工厂拿到的是 `&mut VM`。
    ///
    /// ```ignore
    /// env.insert_host("items", |vm| Ok(items.to_value(vm)?));
    /// ```
    pub fn insert_host<F>(&mut self, name: impl ToString, factory: F)
    where
        F: Fn(&mut crate::runtime::VM) -> Result<Value, RuntimeError> + Send + Sync + 'static,
    {
        self.symbols.insert(
            name.to_string(),
            EnvVariable::Deferred(DeferredValue::new(Vec::new(), Arc::new(factory))),
        );
    }

    /// 注入一个宿主对象。
    ///
    /// 宿主对象的方法名会登记到环境里，**编译期**据此判断 `obj.method()` 里的
    /// 方法名是否合法（内建方法名之外，宿主也可以提供自己的方法）。
    pub fn insert_host_object(
        &mut self,
        name: impl ToString,
        host: crate::runtime::host::HostObject,
    ) {
        let methods: Vec<String> = host.method_names().map(|s| s.to_string()).collect();
        let factory = move |vm: &mut crate::runtime::VM| Ok(vm.new_host_object(host.clone()));
        self.symbols.insert(
            name.to_string(),
            EnvVariable::Deferred(DeferredValue::new(methods, Arc::new(factory))),
        );
    }

    /// 环境里由宿主提供的方法名（编译期用来校验方法调用）。
    pub fn host_method_names(&self) -> BTreeSet<String> {
        let mut names = BTreeSet::new();
        for var in self.symbols.values() {
            if let EnvVariable::Deferred(deferred) = var {
                names.extend(deferred.host_methods().iter().cloned());
            }
        }
        names
    }

    /// 取出所有待物化的值（由 VM 在启动时调用）。
    pub(crate) fn take_deferred(&mut self) -> Vec<(String, DeferredValue)> {
        let names: Vec<String> = self
            .symbols
            .iter()
            .filter(|(_, var)| matches!(var, EnvVariable::Deferred(_)))
            .map(|(name, _)| name.clone())
            .collect();
        names
            .into_iter()
            .filter_map(|name| {
                let var = self.symbols.remove(&name)?;
                match var {
                    EnvVariable::Deferred(deferred) => Some((name, deferred)),
                    other => {
                        self.symbols.insert(name, other);
                        None
                    }
                }
            })
            .collect()
    }

    /// 设置一个已经物化的值。
    pub(crate) fn set_value(&mut self, name: &str, value: Value) {
        self.symbols
            .insert(name.to_string(), EnvVariable::Value(value));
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
        let boxed: Arc<dyn Function> = Arc::new(callable.into_function());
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

    /// 注册一个**异步**宿主函数（host 调度 + Resolver 模式）。
    ///
    /// 调用它会在 VM 线程上执行闭包，闭包通过 [`crate::HostContext::create_awaitable`]
    /// 创建 `(HostAwaitable, Resolver)`：把 awaitable 返回给脚本，把 `Resolver`
    /// 交给自己的 executor / 线程 / 任务；完成后 `resolve` / `reject` / `cancel`，
    /// 或在未解析时 drop（等价于取消）。引擎不拥有 future、不做调度。
    ///
    /// 闭包形如 `|cx: &mut HostContext, arg0: T0, ...| -> Result<HostAwaitable, RuntimeError>`
    /// （也允许直接返回 `HostAwaitable`）；实参类型实现 `HostArg`，只接收 owned
    /// 数据（标量 / `String` / `Vec` / map / `OwnedValue` 等），不会把 `Gc` 带进
    /// host future。
    ///
    /// ```ignore
    /// env.define_async_host("sleep_ms", |cx: &mut HostContext, ms: i64| {
    ///     let (awaitable, resolver) = cx.create_awaitable();
    ///     tokio::spawn(async move {
    ///         tokio::time::sleep(Duration::from_millis(ms as u64)).await;
    ///         resolver.resolve("slept");
    ///     });
    ///     Ok(awaitable)
    /// });
    /// ```
    pub fn define_async_host<Args: 'static>(
        &mut self,
        name: impl ToString,
        callable: impl super::AsyncHostCallable<Args> + Send + Sync + 'static,
    ) {
        let name_str = name.to_string();
        let boxed: Arc<dyn super::AsyncHostFunction> =
            Arc::new(callable.into_async_host_function());
        self.symbols.insert(
            name_str.clone(),
            EnvVariable::Function(NativeFunctionObject::async_host(&name_str, boxed)),
        );
    }

    /// [`Environment::define_async_host`] 的链式版本。
    pub fn with_async_host<Args: 'static>(
        mut self,
        name: impl ToString,
        callable: impl super::AsyncHostCallable<Args> + Send + Sync + 'static,
    ) -> Self {
        self.define_async_host(name, callable);
        self
    }

    pub fn get(&self, name: impl AsRef<str>) -> Option<&EnvVariable> {
        self.symbols.get(name.as_ref())
    }

    pub fn get_native_function(&self, name: &str) -> Option<&Arc<dyn Function>> {
        self.native_functions.get(name)
    }

    /// 移除并取回一个宿主注入的 owned 值。
    pub fn remove_owned(&mut self, name: impl AsRef<str>) -> Option<OwnedValue> {
        match self.symbols.remove(name.as_ref())? {
            EnvVariable::Owned(value) => Some(value),
            other => {
                self.symbols.insert(name.as_ref().to_string(), other);
                None
            }
        }
    }
}

impl Clone for Environment {
    fn clone(&self) -> Self {
        Environment {
            symbols: self.symbols.clone(),
            // Arc<dyn Function> 是 Clone 的（共享同一份闭包），且可跨线程移动。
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
