//! 运行时值表示：直接枚举 + Gc<Object> 句柄。
//!
//! 设计要点：
//! - `Value` 为 Clone 枚举，无堆分配开销（除了 Arc<str>/Gc<Object>）
//! - 基本类型直存：Null、Bool、Int、Float、Char
//! - 字符串使用 `Arc<str>` 共享不可变数据（后续可替换为 Wtf8Buf）
//! - 对象通过 `Gc<Object>` 精确 GC 管理
//! - 移除 `ValueRef` 双重包装层
//!
//! `Value` 是 `Send` 的：脚本引擎要能在 tokio 上跑，宿主 future 完成后需要把
//! 结果值送回持有堆的那一侧。为此字符串用 `Arc<str>`（而不是 `Rc<str>`），
//! `Gc<T>` 也实现了 `Send`（见 `vm::gc` 里的安全契约说明）。

use std::fmt;
use std::sync::Arc;

use super::awaitable::HostAwaitable;
use super::gc::Gc;
use super::object::{Object, StringObject};
use crate::RuntimeError;
use crate::bytecode::{Constant, OperateKind, Primitive};

#[derive(Debug, Clone)]
pub enum Value {
    Null,
    Bool(bool),
    Int(i64),
    Float(f64),
    Char(char),
    String(Arc<str>),
    Object(Gc<Object>),
    /// host 提供的 opaque 异步值（不是语言层 Promise，不参与 GC）。
    ///
    /// 脚本只能持有、传递并 `await` 它；真实异步工作与调度由 host 负责，
    /// 结果通过 [`HostAwaitable`] 的 `Resolver` 交回 VM。
    HostAwaitable(HostAwaitable),
}

impl Value {
    pub fn null() -> Self {
        Value::Null
    }

    pub fn from_primitive(primitive: Primitive) -> Self {
        match primitive {
            Primitive::Null => Value::Null,
            Primitive::Boolean(b) => Value::Bool(b),
            Primitive::Byte(b) => Value::Int(b as i64),
            Primitive::Integer(i) => Value::Int(i),
            Primitive::Float(f) => Value::Float(f),
            Primitive::Char(c) => Value::Char(c),
        }
    }

    pub fn from_constant(constant: &Constant, _heap: &mut super::gc::Heap) -> Self {
        match constant {
            Constant::String(s) => Value::String(Arc::from(s.as_str())),
        }
    }

    /// 尝试作为 bool 获取（用于条件判断）。
    pub fn as_bool(&self) -> Option<bool> {
        match self {
            Value::Bool(b) => Some(*b),
            _ => None,
        }
    }

    /// 尝试作为 i64 获取。
    pub fn as_int(&self) -> Option<i64> {
        match self {
            Value::Int(i) => Some(*i),
            _ => None,
        }
    }

    /// 尝试作为 f64 获取。
    pub fn as_float(&self) -> Option<f64> {
        match self {
            Value::Float(f) => Some(*f),
            _ => None,
        }
    }

    /// 尝试作为字符串获取。
    pub fn as_string(&self) -> Option<&Arc<str>> {
        match self {
            Value::String(s) => Some(s),
            _ => None,
        }
    }

    /// 尝试作为 Object 获取。
    pub fn as_object(&self) -> Option<Gc<Object>> {
        match self {
            Value::Object(obj) => Some(*obj),
            _ => None,
        }
    }

    /// 尝试作为 char 获取。
    pub fn as_char(&self) -> Option<char> {
        match self {
            Value::Char(c) => Some(*c),
            _ => None,
        }
    }

    /// 尝试作为数组获取（元素列表）。
    pub fn as_array(&self) -> Option<Vec<Value>> {
        match self {
            Value::Object(gc) => match &*gc.borrow() {
                Object::Array(arr) => Some(arr.iter().cloned().collect()),
                _ => None,
            },
            _ => None,
        }
    }

    /// 尝试作为映射获取（键值列表）。
    ///
    /// serde 桥接生成的是 `Ordinary` 对象，脚本结构体是 `Struct`：两者都能
    /// 当字段映射读回，否则 `FromValue for HashMap/BTreeMap` 会误报类型错误。
    pub fn as_map(&self) -> Option<Vec<(String, Value)>> {
        match self {
            Value::Object(gc) => match &*gc.borrow() {
                Object::Map(map) => Some(map.entries().collect()),
                Object::Table(table) => Some(table.string_entries()),
                Object::Ordinary(obj) => Some(obj.properties()),
                Object::Struct(st) => Some(st.entries().collect()),
                _ => None,
            },
            _ => None,
        }
    }

    /// 类型名称（用于调试/错误信息）。
    pub fn type_name(&self) -> &'static str {
        match self {
            Value::Null => "null",
            Value::Bool(_) => "bool",
            Value::Int(_) => "int",
            Value::Float(_) => "float",
            Value::Char(_) => "char",
            Value::String(_) => "string",
            Value::Object(_) => "object",
            Value::HostAwaitable(_) => "awaitable",
        }
    }

    /// 是否为真值（JS 语义：null/false/0/NaN/"" 为假）。
    pub fn is_truthy(&self) -> bool {
        match self {
            Value::Null => false,
            Value::Bool(b) => *b,
            Value::Int(i) => *i != 0,
            Value::Float(f) => *f != 0.0, // NaN is truthy in JS (NaN != 0.0 is true)
            Value::Char(c) => *c != '\0',
            Value::String(s) => !s.is_empty(),
            Value::Object(_) => true,
            Value::HostAwaitable(_) => true,
        }
    }
}

impl fmt::Display for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Value::Null => write!(f, "null"),
            Value::Bool(b) => write!(f, "{b}"),
            Value::Int(i) => write!(f, "{i}"),
            Value::Float(fl) => write!(f, "{fl}"),
            Value::Char(c) => write!(f, "{c}"),
            Value::String(s) => write!(f, "\"{s}\""),
            Value::Object(obj) => write!(f, "{obj}"),
            Value::HostAwaitable(awaitable) => write!(f, "{awaitable}"),
        }
    }
}

impl From<bool> for Value {
    fn from(b: bool) -> Self {
        Value::Bool(b)
    }
}

impl From<i64> for Value {
    fn from(i: i64) -> Self {
        Value::Int(i)
    }
}

impl From<f64> for Value {
    fn from(f: f64) -> Self {
        Value::Float(f)
    }
}

impl From<char> for Value {
    fn from(c: char) -> Self {
        Value::Char(c)
    }
}

impl From<&str> for Value {
    fn from(s: &str) -> Self {
        Value::String(Arc::from(s))
    }
}

impl From<String> for Value {
    fn from(s: String) -> Self {
        Value::String(Arc::from(s.as_str()))
    }
}

impl From<Gc<Object>> for Value {
    fn from(obj: Gc<Object>) -> Self {
        Value::Object(obj)
    }
}

impl From<Arc<str>> for Value {
    fn from(s: Arc<str>) -> Self {
        Value::String(s)
    }
}

impl PartialEq for Value {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Value::Null, Value::Null) => true,
            (Value::Bool(a), Value::Bool(b)) => a == b,
            (Value::Int(a), Value::Int(b)) => a == b,
            (Value::Float(a), Value::Float(b)) => a == b,
            (Value::Char(a), Value::Char(b)) => a == b,
            (Value::String(a), Value::String(b)) => a == b,
            (Value::Object(a), Value::Object(b)) => crate::runtime::gc::Gc::ptr_eq(a, b),
            (Value::HostAwaitable(a), Value::HostAwaitable(b)) => a.ptr_eq(b),
            _ => false,
        }
    }
}

impl PartialEq<bool> for Value {
    fn eq(&self, other: &bool) -> bool {
        match self {
            Value::Bool(b) => b == other,
            _ => false,
        }
    }
}

impl PartialEq<i64> for Value {
    fn eq(&self, other: &i64) -> bool {
        match self {
            Value::Int(i) => i == other,
            _ => false,
        }
    }
}

impl PartialEq<f64> for Value {
    fn eq(&self, other: &f64) -> bool {
        match self {
            Value::Float(f) => f == other,
            _ => false,
        }
    }
}

impl PartialEq<String> for Value {
    fn eq(&self, other: &String) -> bool {
        match self {
            Value::String(s) => s.as_ref() == other.as_str(),
            _ => false,
        }
    }
}

impl PartialEq<&str> for Value {
    fn eq(&self, other: &&str) -> bool {
        match self {
            Value::String(s) => s.as_ref() == *other,
            _ => false,
        }
    }
}

impl PartialEq<crate::runtime::object::Null> for Value {
    fn eq(&self, other: &crate::runtime::object::Null) -> bool {
        matches!(self, Value::Null) && matches!(other, crate::runtime::object::Null)
    }
}

impl Value {
    /// 长度：字符串按字符数，数组/映射/表/元组按元素数。
    pub fn len(&self) -> Result<i64, RuntimeError> {
        match self {
            Value::String(text) => Ok(text.chars().count() as i64),
            Value::Object(gc) => {
                let obj = gc.borrow();
                match &*obj {
                    Object::Array(array) => Ok(array.len() as i64),
                    Object::Map(map) => Ok(map.len() as i64),
                    Object::Table(table) => Ok(table.len() as i64),
                    Object::Tuple(tuple) => Ok(tuple.len() as i64),
                    Object::String(text) => Ok(text.as_str().chars().count() as i64),
                    other => Err(RuntimeError::invalid_operation(
                        OperateKind::Length,
                        format!("value of type `{}` has no length", other.type_name()),
                    )),
                }
            }
            other => Err(RuntimeError::invalid_operation(
                OperateKind::Length,
                format!("value of type `{}` has no length", other.type_name()),
            )),
        }
    }

    /// 委派到底层 Object 的 index_get。
    pub fn index_get(&self, index: &Value) -> Result<Value, RuntimeError> {
        match self {
            Value::Object(gc) => gc.borrow().index_get(index),
            Value::String(text) => {
                let Some(idx) = index.as_int() else {
                    return Err(RuntimeError::invalid_operation(
                        OperateKind::IndexGet,
                        format!("cannot index a string with {index:?}"),
                    ));
                };
                let chars: Vec<char> = text.chars().collect();
                if idx >= 0 && (idx as usize) < chars.len() {
                    Ok(Value::Char(chars[idx as usize]))
                } else {
                    Err(RuntimeError::IndexOutOfBounds {
                        index: idx,
                        length: chars.len() as i64,
                    })
                }
            }
            _ => Err(RuntimeError::invalid_operation(
                OperateKind::IndexGet,
                format!("not indexable: {self:?}"),
            )),
        }
    }

    /// 委派到底层 Object 的 index_set。
    pub fn index_set(&mut self, index: &Value, value: Value) -> Result<(), RuntimeError> {
        match self {
            Value::Object(gc) => gc.borrow_mut().index_set(index, value),
            _ => Err(RuntimeError::invalid_operation(
                OperateKind::IndexSet,
                format!("not indexable: {self:?}"),
            )),
        }
    }

    /// 委派到底层 Object 的 property_get。
    pub fn property_get(&self, property: &str) -> Result<Value, RuntimeError> {
        match self {
            Value::Object(gc) => gc.borrow().property_get(property),
            Value::String(text) => match property {
                "len" => Ok(Value::Int(text.chars().count() as i64)),
                _ => Err(RuntimeError::MissingProperty {
                    object: "String".to_string(),
                    property: property.to_string(),
                }),
            },
            _ => Err(RuntimeError::invalid_operation(
                OperateKind::PropertyGet,
                format!("no property {property} on {self:?}"),
            )),
        }
    }

    /// 委派到底层 Object 的 property_set。
    pub fn property_set(&mut self, property: &str, value: Value) -> Result<(), RuntimeError> {
        match self {
            Value::Object(gc) => gc.borrow_mut().property_set(property, value),
            _ => Err(RuntimeError::invalid_operation(
                OperateKind::PropertySet,
                format!("no property {property} on {self:?}"),
            )),
        }
    }

    /// 委派到底层 Object 的 make_iterator。
    pub fn make_iterator(&self) -> Result<Box<dyn Iterator<Item = Value> + Send>, RuntimeError> {
        match self {
            Value::Object(gc) => gc.borrow().make_iterator(),
            Value::String(text) => {
                let chars: Vec<Value> = text.chars().map(Value::Char).collect();
                Ok(Box::new(chars.into_iter()))
            }
            _ => Err(RuntimeError::invalid_operation(
                OperateKind::MakeIterator,
                format!("not iterable: {self:?}"),
            )),
        }
    }

    /// 委派到底层 Object 的 make_slice。
    pub fn make_slice(&self, range: Value) -> Result<Value, RuntimeError> {
        match self {
            Value::Object(gc) => gc.borrow().make_slice(range),
            Value::String(text) => {
                Object::String(StringObject::new(Arc::clone(text))).make_slice(range)
            }
            _ => Err(RuntimeError::invalid_operation(
                OperateKind::MakeSlice,
                format!("not sliceable: {self:?}"),
            )),
        }
    }
}

// 为了支持在 VM 栈中存储，实现 Default
impl Default for Value {
    fn default() -> Self {
        Value::Null
    }
}

/// 类型别名：ValueRef 现在是 Value 的别名，保持与现有代码的兼容性
pub type ValueRef = Value;

#[cfg(test)]
mod tests {
    use super::*;
    use crate::runtime::vm::gc::Heap;

    #[test]
    fn value_basic_construction() {
        assert_eq!(Value::null(), Value::Null);
        assert_eq!(Value::from(true), Value::Bool(true));
        assert_eq!(Value::from(42i64), Value::Int(42));
        // 用 1.5 而不是 3.14：后者是 π 的近似值，clippy 的 approx_constant 会拦。
        assert_eq!(Value::from(1.5f64), Value::Float(1.5));
        assert_eq!(Value::from('a'), Value::Char('a'));
        assert_eq!(Value::from("hello"), Value::String(Arc::from("hello")));
    }

    #[test]
    fn value_type_name() {
        assert_eq!(Value::Null.type_name(), "null");
        assert_eq!(Value::Bool(true).type_name(), "bool");
        assert_eq!(Value::Int(42).type_name(), "int");
        assert_eq!(Value::Float(1.5).type_name(), "float");
        assert_eq!(Value::Char('a').type_name(), "char");
        assert_eq!(Value::String(Arc::from("x")).type_name(), "string");
    }

    #[test]
    fn value_truthy() {
        assert!(!Value::Null.is_truthy());
        assert!(!Value::Bool(false).is_truthy());
        assert!(Value::Bool(true).is_truthy());
        assert!(!Value::Int(0).is_truthy());
        assert!(Value::Int(1).is_truthy());
        assert!(!Value::Float(0.0).is_truthy());
        assert!(Value::Float(1.0).is_truthy());
        assert!(Value::Float(f64::NAN).is_truthy()); // NaN 在 JS 中为真
        assert!(!Value::Char('\0').is_truthy());
        assert!(Value::Char('a').is_truthy());
        assert!(!Value::String(Arc::from("")).is_truthy());
        assert!(Value::String(Arc::from("x")).is_truthy());
    }

    #[test]
    fn value_from_constant() {
        let mut heap = Heap::new();
        let c = Constant::from("test");
        let v = Value::from_constant(&c, &mut heap);
        assert_eq!(v, Value::String(Arc::from("test")));
    }
}
