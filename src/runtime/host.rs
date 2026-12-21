//! 宿主对象：把 Rust 值暴露给脚本。
//!
//! # 它解决什么
//!
//! 「Rust 和脚本双向交互」有两层需求：
//!
//! 1. **数据**：把 Rust 的 struct 交给脚本，脚本能读字段、改字段，宿主能读回
//!    改动后的数据 → 用 serde 桥接（见 `runtime::serde_bridge`）。
//! 2. **行为**：Rust struct 上的方法要能在脚本里直接调用
//!    （`user.greet()`），而且方法能拿到宿主那份数据 → 用宿主对象。
//!
//! # 双向
//!
//! 字段不是拷贝：读写直接落到宿主数据上。宿主数据放在
//! `Arc<Mutex<..>>` 里，因此：
//!
//! - 宿主对象是 `Clone` 的，克隆体共享同一份数据；
//! - 脚本改了字段，宿主那边立刻能看到。
//!
//! ```ignore
//! struct User { name: String, age: u32 }
//!
//! let user = HostObject::new("User", User { name: "Alice".into(), age: 30 })
//!     .field_rw(
//!         "name",
//!         |u: &User| Value::from(u.name.clone()),
//!         |u: &mut User, v: Value| {
//!             u.name = v.as_string().map(|s| s.to_string()).unwrap_or_default();
//!             true
//!         },
//!     )
//!     .method("greet", |u: &mut User, _args| {
//!         Ok(Value::from(format!("Hi {}", u.name)))
//!     });
//!
//! env.insert_host_object("user", user);
//! ```
//!
//! 脚本里：
//!
//! ```text
//! user.name = "Bob";     // 直接改到宿主那份数据
//! return user.greet();   // 方法拿到的是同一份数据
//! ```

use std::any::Any;
use std::collections::BTreeMap;
use std::sync::{Arc, Mutex};

use crate::RuntimeError;
use crate::runtime::Value;

/// 宿主方法：接收宿主对象（可变）与脚本实参。
pub type HostMethod =
    Arc<dyn Fn(&mut dyn Any, &[Value]) -> Result<Value, RuntimeError> + Send + Sync>;

/// 宿主字段的读取器：拿到宿主数据，返回脚本可见的值。
type HostFieldGetter = Arc<dyn Fn(&dyn Any) -> Option<Value> + Send + Sync>;

/// 宿主字段的写入器：把脚本的值写回宿主数据。返回 `false` 表示不接受该值。
type HostFieldSetter = Arc<dyn Fn(&mut dyn Any, Value) -> bool + Send + Sync>;

/// 宿主字段：读取器（必需）与写入器（可选）。
#[derive(Clone)]
struct HostField {
    get: HostFieldGetter,
    set: Option<HostFieldSetter>,
}

/// 宿主对象：Rust 值 + 脚本可见的字段 + 方法。
///
/// 数据放在 `Arc<Mutex<..>>` 里：克隆体共享同一份数据，脚本的修改对宿主可见。
#[derive(Clone)]
pub struct HostObject {
    type_name: &'static str,
    data: Arc<Mutex<Box<dyn Any + Send>>>,
    fields: BTreeMap<String, HostField>,
    methods: BTreeMap<String, HostMethod>,
}

impl PartialEq for HostObject {
    /// 克隆体共享同一份宿主数据；按数据指针判等。
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.data, &other.data)
    }
}

impl Eq for HostObject {}

impl std::fmt::Debug for HostObject {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HostObject")
            .field("type_name", &self.type_name)
            .field("fields", &self.fields.keys().collect::<Vec<_>>())
            .field("methods", &self.methods.keys().collect::<Vec<_>>())
            .finish()
    }
}

impl HostObject {
    /// 新建一个宿主对象。
    pub fn new<T: Send + 'static>(type_name: &'static str, data: T) -> Self {
        HostObject {
            type_name,
            data: Arc::new(Mutex::new(Box::new(data))),
            fields: BTreeMap::new(),
            methods: BTreeMap::new(),
        }
    }

    /// 脚本侧的类型名（错误信息与 `typeof` 用）。
    pub fn type_name(&self) -> &'static str {
        self.type_name
    }

    /// 锁住宿主数据。
    fn lock(&self) -> std::sync::MutexGuard<'_, Box<dyn Any + Send>> {
        self.data
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    /// 以类型化的方式访问宿主数据（宿主侧读回脚本的修改时用）。
    pub fn with_data<T: 'static, R>(&self, f: impl FnOnce(&mut T) -> R) -> Option<R> {
        let mut guard = self.lock();
        guard.downcast_mut::<T>().map(f)
    }

    /// 注册一个**只读**字段。
    pub fn field<T, G>(mut self, name: &str, get: G) -> Self
    where
        T: Send + 'static,
        G: Fn(&T) -> Value + Send + Sync + 'static,
    {
        let get = Arc::new(get);
        self.fields.insert(
            name.to_string(),
            HostField {
                get: Arc::new(move |any| any.downcast_ref::<T>().map(|typed| get(typed))),
                set: None,
            },
        );
        self
    }

    /// 注册一个**可读写**字段。
    ///
    /// 写入器返回 `false` 表示「这个字段不接受该值」，此时脚本赋值会报错。
    pub fn field_rw<T, G, S>(mut self, name: &str, get: G, set: S) -> Self
    where
        T: Send + 'static,
        G: Fn(&T) -> Value + Send + Sync + 'static,
        S: Fn(&mut T, Value) -> bool + Send + Sync + 'static,
    {
        let get = Arc::new(get);
        let set = Arc::new(set);
        self.fields.insert(
            name.to_string(),
            HostField {
                get: Arc::new(move |any| any.downcast_ref::<T>().map(|typed| get(typed))),
                set: Some(Arc::new(move |any, value| match any.downcast_mut::<T>() {
                    Some(typed) => set(typed, value),
                    None => false,
                })),
            },
        );
        self
    }

    /// 注册一个方法。
    ///
    /// 方法签名是 `Fn(&mut T, &[Value]) -> Result<Value, RuntimeError>`：
    /// 第一个参数是宿主数据（可变），第二个是脚本实参。
    pub fn method<T, F>(mut self, name: &str, method: F) -> Self
    where
        T: Send + 'static,
        F: Fn(&mut T, &[Value]) -> Result<Value, RuntimeError> + Send + Sync + 'static,
    {
        let method = Arc::new(method);
        self.methods.insert(
            name.to_string(),
            Arc::new(move |any, args| match any.downcast_mut::<T>() {
                Some(typed) => method(typed, args),
                None => Err(RuntimeError::internal("host object type mismatch")),
            }),
        );
        self
    }

    /// 已注册的方法名（编译期要用它判断方法名是否合法）。
    pub fn method_names(&self) -> impl Iterator<Item = &str> {
        self.methods.keys().map(|s| s.as_str())
    }

    /// 已注册的字段名。
    pub fn field_names(&self) -> impl Iterator<Item = &str> {
        self.fields.keys().map(|s| s.as_str())
    }

    /// 读取字段。
    pub fn get_field(&self, name: &str) -> Option<Value> {
        let field = self.fields.get(name)?;
        let guard = self.lock();
        (field.get)(&**guard)
    }

    /// 写入字段；没有写入器或类型不匹配时返回 `false`。
    pub fn set_field(&mut self, name: &str, value: Value) -> bool {
        let Some(field) = self.fields.get(name) else {
            return false;
        };
        let Some(set) = &field.set else {
            return false;
        };
        let mut guard = self.lock();
        set(&mut **guard, value)
    }

    /// 调用方法。
    pub fn call_method(&mut self, name: &str, args: &[Value]) -> Result<Value, RuntimeError> {
        let method = self
            .methods
            .get(name)
            .ok_or_else(|| RuntimeError::MissingMethod {
                object: self.type_name.to_string(),
                method: name.to_string(),
            })?;
        let mut guard = self.lock();
        method(&mut **guard, args)
    }
}
