//! `OwnedValue`：跨 VM / host 边界的 owned 数据值。
//!
//! # 为什么需要它
//!
//! VM 内部的 [`Value`] 可以直接持有 [`Gc`] 句柄，而 `Gc` 只对所属的 `Heap`
//! （也就是所属 `VM`）有效。把 `Value` 交给宿主线程、存进 `Environment` 或
//! `RuntimeError`，一旦 VM 被销毁，句柄就会悬垂（`Gc use after free`）。
//!
//! [`OwnedValue`] 是 VM 无关的深拷贝快照：只含标量、字符串与递归容器，**不含**
//! `Gc`、`Value` 或 host awaitable。宿主 → VM 时由 VM 在堆上物化（[`OwnedValue::to_value`]）；
//! VM → 宿主时通过 [`Value::to_owned_value`] 快照。
//!
//! 快照会检测循环引用与嵌套深度上限，避免恶意脚本让宿主侧无限递归。

use std::collections::{BTreeMap, BTreeSet};
use std::fmt;
use std::sync::Arc;

use super::gc::Gc;
use super::host::HostObject;
use super::object::Object;
use super::value::Value;
use super::vm::VM;
use crate::RuntimeError;
use crate::bytecode::OperateKind;

/// `OwnedValue` 快照的最大嵌套深度。
pub const MAX_OWNED_DEPTH: usize = 128;

/// VM 无关的 owned 值，用于 host 与 VM 之间的安全数据交换。
#[derive(Debug, Clone)]
pub enum OwnedValue {
    Null,
    Bool(bool),
    Int(i64),
    Float(f64),
    Char(char),
    String(Arc<str>),
    Array(Vec<OwnedValue>),
    Tuple(Vec<OwnedValue>),
    /// 字符串键映射（`Object::Map`）。
    Map(BTreeMap<String, OwnedValue>),
    /// 普通属性对象（`Object::Ordinary`，serde 桥接产物）。
    Object(BTreeMap<String, OwnedValue>),
    /// Lua 风格动态表；键必须是标量 / 字符串。
    Table(Vec<(OwnedValue, OwnedValue)>),
    /// 结构体实例。
    Struct {
        type_name: String,
        fields: BTreeMap<String, OwnedValue>,
    },
    /// 枚举变体实例。
    Enum {
        tag: String,
        fields: Vec<OwnedValue>,
    },
    /// 宿主对象：数据本身是 `Arc<Mutex<..>>`，克隆体共享同一份宿主数据。
    HostObject(HostObject),
}

impl OwnedValue {
    pub fn null() -> Self {
        OwnedValue::Null
    }

    pub fn type_name(&self) -> &'static str {
        match self {
            OwnedValue::Null => "null",
            OwnedValue::Bool(_) => "bool",
            OwnedValue::Int(_) => "int",
            OwnedValue::Float(_) => "float",
            OwnedValue::Char(_) => "char",
            OwnedValue::String(_) => "string",
            OwnedValue::Array(_) => "array",
            OwnedValue::Tuple(_) => "tuple",
            OwnedValue::Map(_) => "map",
            OwnedValue::Object(_) => "object",
            OwnedValue::Table(_) => "table",
            OwnedValue::Struct { .. } => "struct",
            OwnedValue::Enum { .. } => "enum",
            OwnedValue::HostObject(host) => host.type_name(),
        }
    }

    pub fn is_truthy(&self) -> bool {
        match self {
            OwnedValue::Null => false,
            OwnedValue::Bool(b) => *b,
            OwnedValue::Int(i) => *i != 0,
            OwnedValue::Float(f) => !f.is_nan() && *f != 0.0,
            OwnedValue::Char(c) => *c != '\0',
            OwnedValue::String(s) => !s.is_empty(),
            _ => true,
        }
    }

    pub fn as_bool(&self) -> Option<bool> {
        match self {
            OwnedValue::Bool(b) => Some(*b),
            _ => None,
        }
    }

    pub fn as_int(&self) -> Option<i64> {
        match self {
            OwnedValue::Int(i) => Some(*i),
            _ => None,
        }
    }

    pub fn as_float(&self) -> Option<f64> {
        match self {
            OwnedValue::Float(f) => Some(*f),
            _ => None,
        }
    }

    pub fn as_char(&self) -> Option<char> {
        match self {
            OwnedValue::Char(c) => Some(*c),
            _ => None,
        }
    }

    pub fn as_string(&self) -> Option<&Arc<str>> {
        match self {
            OwnedValue::String(s) => Some(s),
            _ => None,
        }
    }

    /// 数组元素（克隆返回，与 `Value::as_array` 的形态一致）。
    pub fn as_array(&self) -> Option<Vec<OwnedValue>> {
        match self {
            OwnedValue::Array(items) | OwnedValue::Tuple(items) => Some(items.clone()),
            _ => None,
        }
    }

    /// 字符串键字段映射：`Map` / `Object` / `Struct` 都按字段表读回。
    pub fn as_map(&self) -> Option<Vec<(String, OwnedValue)>> {
        match self {
            OwnedValue::Map(entries) | OwnedValue::Object(entries) => Some(
                entries
                    .iter()
                    .map(|(key, value)| (key.clone(), value.clone()))
                    .collect(),
            ),
            OwnedValue::Struct { fields, .. } => Some(
                fields
                    .iter()
                    .map(|(key, value)| (key.clone(), value.clone()))
                    .collect(),
            ),
            // Lua 风格表：只导出字符串键（与 `TableObject::string_entries`
            // 和 JSON 边界一致）。
            OwnedValue::Table(entries) => Some(
                entries
                    .iter()
                    .filter_map(|(key, value)| match key {
                        OwnedValue::String(key) => Some((key.to_string(), value.clone())),
                        _ => None,
                    })
                    .collect(),
            ),
            _ => None,
        }
    }

    /// 长度：字符串按字符数，数组 / 元组 / 映射 / 表按元素数。
    pub fn len(&self) -> Result<i64, RuntimeError> {
        match self {
            OwnedValue::String(text) => Ok(text.chars().count() as i64),
            OwnedValue::Array(items) | OwnedValue::Tuple(items) => Ok(items.len() as i64),
            OwnedValue::Map(entries) | OwnedValue::Object(entries) => Ok(entries.len() as i64),
            OwnedValue::Table(entries) => Ok(entries.len() as i64),
            OwnedValue::Struct { fields, .. } => Ok(fields.len() as i64),
            OwnedValue::Enum { fields, .. } => Ok(fields.len() as i64),
            other => Err(RuntimeError::invalid_operation(
                OperateKind::Length,
                format!("value of type `{}` has no length", other.type_name()),
            )),
        }
    }

    pub fn is_empty(&self) -> bool {
        self.len().map(|len| len == 0).unwrap_or(true)
    }

    /// 在 `vm` 的堆上物化：容器与字符串对象按需分配；返回前所有子对象都保持
    /// GC root，避免分配中途触发 GC 时被回收。
    pub fn to_value(&self, vm: &mut VM) -> Result<Value, RuntimeError> {
        match self {
            OwnedValue::Null => Ok(Value::Null),
            OwnedValue::Bool(b) => Ok(Value::Bool(*b)),
            OwnedValue::Int(i) => Ok(Value::Int(*i)),
            OwnedValue::Float(f) => Ok(Value::Float(*f)),
            OwnedValue::Char(c) => Ok(Value::Char(*c)),
            OwnedValue::String(s) => Ok(Value::String(Arc::clone(s))),
            OwnedValue::Array(items) => {
                let mut roots = Vec::new();
                let mut values = Vec::with_capacity(items.len());
                for item in items {
                    let value = item.to_value(vm)?;
                    if let Some(root) = vm.root(&value) {
                        roots.push(root);
                    }
                    values.push(value);
                }
                let result = vm.new_array(values);
                drop(roots);
                Ok(result)
            }
            OwnedValue::Tuple(items) => {
                let mut roots = Vec::new();
                let mut values = Vec::with_capacity(items.len());
                for item in items {
                    let value = item.to_value(vm)?;
                    if let Some(root) = vm.root(&value) {
                        roots.push(root);
                    }
                    values.push(value);
                }
                let result = vm.new_tuple(values);
                drop(roots);
                Ok(result)
            }
            OwnedValue::Map(entries) => {
                let mut roots = Vec::new();
                let mut map = BTreeMap::new();
                for (key, item) in entries {
                    let value = item.to_value(vm)?;
                    if let Some(root) = vm.root(&value) {
                        roots.push(root);
                    }
                    map.insert(key.clone(), value);
                }
                let result = vm.new_map(map);
                drop(roots);
                Ok(result)
            }
            OwnedValue::Object(entries) => {
                let mut roots = Vec::new();
                let mut fields = BTreeMap::new();
                for (key, item) in entries {
                    let value = item.to_value(vm)?;
                    if let Some(root) = vm.root(&value) {
                        roots.push(root);
                    }
                    fields.insert(key.clone(), value);
                }
                let result = vm.new_object(fields);
                drop(roots);
                Ok(result)
            }
            OwnedValue::Table(entries) => {
                let mut roots = Vec::new();
                let mut pairs = Vec::with_capacity(entries.len());
                for (key, item) in entries {
                    let key_value = key.to_value(vm)?;
                    if let Some(root) = vm.root(&key_value) {
                        roots.push(root);
                    }
                    let value = item.to_value(vm)?;
                    if let Some(root) = vm.root(&value) {
                        roots.push(root);
                    }
                    pairs.push((key_value, value));
                }
                let result = vm.new_table(pairs)?;
                drop(roots);
                Ok(result)
            }
            OwnedValue::Struct { type_name, fields } => {
                let mut roots = Vec::new();
                let mut map = BTreeMap::new();
                for (key, item) in fields {
                    let value = item.to_value(vm)?;
                    if let Some(root) = vm.root(&value) {
                        roots.push(root);
                    }
                    map.insert(key.clone(), value);
                }
                let result = vm.new_struct(Arc::from(type_name.as_str()), map);
                drop(roots);
                Ok(result)
            }
            OwnedValue::Enum { tag, fields } => {
                let mut roots = Vec::new();
                let mut values = Vec::with_capacity(fields.len());
                for item in fields {
                    let value = item.to_value(vm)?;
                    if let Some(root) = vm.root(&value) {
                        roots.push(root);
                    }
                    values.push(value);
                }
                let result = vm.new_enum(Arc::from(tag.as_str()), values);
                drop(roots);
                Ok(result)
            }
            OwnedValue::HostObject(host) => Ok(vm.new_host_object(host.clone())),
        }
    }
}

impl Value {
    /// VM 内部值 → owned 快照（深拷贝，不含 `Gc`）。
    ///
    /// 函数、原生函数、range、枚举器、awaitable 等无法脱离 VM 的值会返回错误；
    /// 循环引用与超过 `MAX_OWNED_DEPTH`（128 层）的嵌套返回错误。
    pub fn to_owned_value(&self) -> Result<OwnedValue, RuntimeError> {
        let mut path = BTreeSet::new();
        self.to_owned_inner(&mut path, 0)
    }

    fn to_owned_inner(
        &self,
        path: &mut BTreeSet<Gc<Object>>,
        depth: usize,
    ) -> Result<OwnedValue, RuntimeError> {
        if depth > MAX_OWNED_DEPTH {
            return Err(RuntimeError::RangeError(format!(
                "value nesting depth exceeds {MAX_OWNED_DEPTH} when crossing the host boundary"
            )));
        }
        match self {
            Value::Null => Ok(OwnedValue::Null),
            Value::Bool(b) => Ok(OwnedValue::Bool(*b)),
            Value::Int(i) => Ok(OwnedValue::Int(*i)),
            Value::Float(f) => Ok(OwnedValue::Float(*f)),
            Value::Char(c) => Ok(OwnedValue::Char(*c)),
            Value::String(s) => Ok(OwnedValue::String(Arc::clone(s))),
            Value::HostAwaitable(_) => Err(untransferable("awaitable")),
            Value::Object(gc) => {
                if !path.insert(*gc) {
                    return Err(RuntimeError::invalid_operation(
                        OperateKind::TypeCast,
                        "circular value cannot cross the host boundary",
                    ));
                }
                let obj = gc.borrow();
                let result = match &*obj {
                    Object::Ordinary(ordinary) => {
                        let mut fields = BTreeMap::new();
                        for (key, value) in ordinary.properties() {
                            fields.insert(key, value.to_owned_inner(path, depth + 1)?);
                        }
                        Ok(OwnedValue::Object(fields))
                    }
                    Object::Array(array) => {
                        let mut items = Vec::with_capacity(array.len());
                        for value in array.iter() {
                            items.push(value.to_owned_inner(path, depth + 1)?);
                        }
                        Ok(OwnedValue::Array(items))
                    }
                    Object::Tuple(tuple) => {
                        let mut items = Vec::with_capacity(tuple.len());
                        for value in tuple.elements() {
                            items.push(value.to_owned_inner(path, depth + 1)?);
                        }
                        Ok(OwnedValue::Tuple(items))
                    }
                    Object::Map(map) => {
                        let mut entries = BTreeMap::new();
                        for (key, value) in map.entries() {
                            entries.insert(key, value.to_owned_inner(path, depth + 1)?);
                        }
                        Ok(OwnedValue::Map(entries))
                    }
                    Object::Table(table) => {
                        let mut entries = Vec::new();
                        for (key, value) in table.value_entries() {
                            let owned_key = key.to_owned_inner(path, depth + 1)?;
                            if !is_scalar_table_key(&owned_key) {
                                return Err(RuntimeError::invalid_operation(
                                    OperateKind::TypeCast,
                                    format!(
                                        "table with {} key cannot cross the host boundary",
                                        owned_key.type_name()
                                    ),
                                ));
                            }
                            entries.push((owned_key, value.to_owned_inner(path, depth + 1)?));
                        }
                        Ok(OwnedValue::Table(entries))
                    }
                    Object::Struct(st) => {
                        let mut fields = BTreeMap::new();
                        for (key, value) in st.entries() {
                            fields.insert(key, value.to_owned_inner(path, depth + 1)?);
                        }
                        Ok(OwnedValue::Struct {
                            type_name: st.type_name().to_string(),
                            fields,
                        })
                    }
                    Object::Enum(en) => {
                        let mut fields = Vec::with_capacity(en.fields().len());
                        for value in en.fields() {
                            fields.push(value.to_owned_inner(path, depth + 1)?);
                        }
                        Ok(OwnedValue::Enum {
                            tag: en.tag().to_string(),
                            fields,
                        })
                    }
                    Object::Host(host) => Ok(OwnedValue::HostObject(host.clone())),
                    Object::Boolean(b) => Ok(OwnedValue::Bool(b.0)),
                    Object::Integer(i) => Ok(OwnedValue::Int(i.0)),
                    Object::Float(f) => Ok(OwnedValue::Float(f.0)),
                    Object::String(s) => Ok(OwnedValue::String(Arc::from(s.as_str()))),
                    Object::Function(_) => Err(untransferable("function")),
                    Object::NativeFunction(_) => Err(untransferable("native function")),
                    Object::Range(_) => Err(untransferable("range")),
                    Object::Enumerator(_) => Err(untransferable("enumerator")),
                };
                path.remove(gc);
                result
            }
        }
    }
}

fn untransferable(what: &str) -> RuntimeError {
    RuntimeError::invalid_operation(
        OperateKind::TypeCast,
        format!("{what} cannot cross the host boundary"),
    )
}

fn is_scalar_table_key(value: &OwnedValue) -> bool {
    matches!(
        value,
        OwnedValue::Bool(_)
            | OwnedValue::Int(_)
            | OwnedValue::Float(_)
            | OwnedValue::Char(_)
            | OwnedValue::String(_)
    )
}

impl fmt::Display for OwnedValue {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            OwnedValue::Null => write!(f, "null"),
            OwnedValue::Bool(b) => write!(f, "{b}"),
            OwnedValue::Int(i) => write!(f, "{i}"),
            OwnedValue::Float(fl) => write!(f, "{fl}"),
            OwnedValue::Char(c) => write!(f, "{c}"),
            OwnedValue::String(s) => write!(f, "\"{s}\""),
            OwnedValue::Array(items) => {
                write!(f, "[")?;
                for (index, item) in items.iter().enumerate() {
                    if index > 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{item}")?;
                }
                write!(f, "]")
            }
            OwnedValue::Tuple(items) => {
                write!(f, "(")?;
                for (index, item) in items.iter().enumerate() {
                    if index > 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{item}")?;
                }
                write!(f, ")")
            }
            OwnedValue::Map(entries) | OwnedValue::Object(entries) => {
                write!(f, "{{")?;
                for (index, (key, value)) in entries.iter().enumerate() {
                    if index > 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{key}: {value}")?;
                }
                write!(f, "}}")
            }
            OwnedValue::Table(entries) => {
                write!(f, "{{")?;
                for (index, (key, value)) in entries.iter().enumerate() {
                    if index > 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{key}: {value}")?;
                }
                write!(f, "}}")
            }
            OwnedValue::Struct { type_name, fields } => {
                write!(f, "{type_name} {{")?;
                for (index, (key, value)) in fields.iter().enumerate() {
                    if index > 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{key}: {value}")?;
                }
                write!(f, "}}")
            }
            OwnedValue::Enum { tag, fields } => {
                write!(f, "{tag}(")?;
                for (index, value) in fields.iter().enumerate() {
                    if index > 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{value}")?;
                }
                write!(f, ")")
            }
            OwnedValue::HostObject(host) => write!(f, "{host:?}"),
        }
    }
}

impl PartialEq for OwnedValue {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (OwnedValue::Null, OwnedValue::Null) => true,
            (OwnedValue::Bool(a), OwnedValue::Bool(b)) => a == b,
            (OwnedValue::Int(a), OwnedValue::Int(b)) => a == b,
            (OwnedValue::Float(a), OwnedValue::Float(b)) => a == b,
            (OwnedValue::Char(a), OwnedValue::Char(b)) => a == b,
            (OwnedValue::String(a), OwnedValue::String(b)) => a == b,
            (OwnedValue::Array(a), OwnedValue::Array(b))
            | (OwnedValue::Tuple(a), OwnedValue::Tuple(b)) => a == b,
            (OwnedValue::Map(a), OwnedValue::Map(b))
            | (OwnedValue::Object(a), OwnedValue::Object(b)) => a == b,
            (OwnedValue::Table(a), OwnedValue::Table(b)) => a == b,
            (
                OwnedValue::Struct {
                    type_name: ta,
                    fields: fa,
                },
                OwnedValue::Struct {
                    type_name: tb,
                    fields: fb,
                },
            ) => ta == tb && fa == fb,
            (
                OwnedValue::Enum {
                    tag: ta,
                    fields: fa,
                },
                OwnedValue::Enum {
                    tag: tb,
                    fields: fb,
                },
            ) => ta == tb && fa == fb,
            (OwnedValue::HostObject(a), OwnedValue::HostObject(b)) => a == b,
            _ => false,
        }
    }
}

impl PartialEq<bool> for OwnedValue {
    fn eq(&self, other: &bool) -> bool {
        matches!(self, OwnedValue::Bool(b) if b == other)
    }
}

impl PartialEq<i64> for OwnedValue {
    fn eq(&self, other: &i64) -> bool {
        matches!(self, OwnedValue::Int(i) if i == other)
    }
}

impl PartialEq<f64> for OwnedValue {
    fn eq(&self, other: &f64) -> bool {
        matches!(self, OwnedValue::Float(f) if f == other)
    }
}

impl PartialEq<String> for OwnedValue {
    fn eq(&self, other: &String) -> bool {
        matches!(self, OwnedValue::String(s) if s.as_ref() == other.as_str())
    }
}

impl PartialEq<&str> for OwnedValue {
    fn eq(&self, other: &&str) -> bool {
        matches!(self, OwnedValue::String(s) if s.as_ref() == *other)
    }
}

impl PartialEq<super::object::Null> for OwnedValue {
    fn eq(&self, other: &super::object::Null) -> bool {
        matches!(self, OwnedValue::Null) && matches!(other, super::object::Null)
    }
}

impl From<bool> for OwnedValue {
    fn from(value: bool) -> Self {
        OwnedValue::Bool(value)
    }
}

impl From<i64> for OwnedValue {
    fn from(value: i64) -> Self {
        OwnedValue::Int(value)
    }
}

impl From<i32> for OwnedValue {
    fn from(value: i32) -> Self {
        OwnedValue::Int(value as i64)
    }
}

impl From<f64> for OwnedValue {
    fn from(value: f64) -> Self {
        OwnedValue::Float(value)
    }
}

impl From<char> for OwnedValue {
    fn from(value: char) -> Self {
        OwnedValue::Char(value)
    }
}

impl From<&str> for OwnedValue {
    fn from(value: &str) -> Self {
        OwnedValue::String(Arc::from(value))
    }
}

impl From<String> for OwnedValue {
    fn from(value: String) -> Self {
        OwnedValue::String(Arc::from(value.as_str()))
    }
}

impl From<Arc<str>> for OwnedValue {
    fn from(value: Arc<str>) -> Self {
        OwnedValue::String(value)
    }
}

impl From<()> for OwnedValue {
    fn from(_: ()) -> Self {
        OwnedValue::Null
    }
}

impl<T: Into<OwnedValue>> From<Vec<T>> for OwnedValue {
    fn from(items: Vec<T>) -> Self {
        OwnedValue::Array(items.into_iter().map(Into::into).collect())
    }
}

impl<T: Into<OwnedValue>> From<Option<T>> for OwnedValue {
    fn from(value: Option<T>) -> Self {
        match value {
            Some(value) => value.into(),
            None => OwnedValue::Null,
        }
    }
}

impl<T: Into<OwnedValue>> From<BTreeMap<String, T>> for OwnedValue {
    fn from(entries: BTreeMap<String, T>) -> Self {
        OwnedValue::Map(
            entries
                .into_iter()
                .map(|(key, value)| (key, value.into()))
                .collect(),
        )
    }
}

impl<T: Into<OwnedValue>> From<std::collections::HashMap<String, T>> for OwnedValue {
    fn from(entries: std::collections::HashMap<String, T>) -> Self {
        OwnedValue::Map(
            entries
                .into_iter()
                .map(|(key, value)| (key, value.into()))
                .collect(),
        )
    }
}
