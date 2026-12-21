//! 运行时对象模型：具体枚举，零 `dyn` trait。
//!
//! 设计要点：
//! - `Object` 为具体枚举，支持模式匹配、精确 GC 枚举
//! - 所有内建类型作为枚举变体，方法分派通过 match 实现
//! - 移除 `Object` trait 与 `Any` downcast
//! - 为后续 `NativeSpec` 零名字分派预留结构

use std::{cmp::Ordering, collections::BTreeMap, fmt, mem, sync::Arc};

use crate::{
    RuntimeError, Value,
    bytecode::{FunctionId, OperateKind},
    runtime::gc::{Gc, Trace},
    runtime::vm::native::NativeFunctionObject,
};

mod enumobject;
mod function;
mod null;
mod range;
mod structobject;
mod tableobject;

pub use enumobject::EnumObject;
pub use function::{Callable, Function};
pub use null::Null;
pub use range::Range;
pub use structobject::StructObject;
pub use tableobject::TableObject;

/// 运行时对象具体枚举。
///
/// 所有堆分配的对象类型都作为枚举变体，便于：
/// - 精确 GC 枚举（无需 dyn Any）
/// - 模式匹配分派（无虚表开销）
/// - 确定性内存布局（利于 AOT）
pub enum Object {
    /// 普通对象：Shape + properties（当前用 HashMap 近似）
    Ordinary(OrdinaryObject),
    /// 数组：单一所有者 IndexedElements
    Array(ArrayObject),
    /// 用户函数：FunctionCode + closure 环境
    Function(FunctionObject),
    /// 原生函数：NativeSpec 入口（零名字分派）
    NativeFunction(NativeFunctionObject),
    /// 宿主对象：Rust 值 + 脚本可见的字段 + 方法。
    Host(super::host::HostObject),
    /// 区间
    Range(Range),
    /// 结构体实例
    Struct(StructObject),
    /// 枚举变体实例
    Enum(EnumObject),
    /// 动态表（Lua 风格 table）
    Table(TableObject),
    /// 元组
    Tuple(TupleObject),
    /// 映射
    Map(MapObject),
    /// 布尔包装（用于方法调用）
    Boolean(BooleanObject),
    /// 整数包装
    Integer(IntegerObject),
    /// 浮点包装
    Float(FloatObject),
    /// 字符串包装（Value::String 为主，此处用于方法调用）
    String(StringObject),
    /// 迭代器
    Enumerator(Enumerator),
}

impl Trace for Object {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        match self {
            Object::Ordinary(obj) => obj.trace(worklist),
            Object::Array(obj) => obj.trace(worklist),
            Object::Function(obj) => obj.trace(worklist),
            Object::NativeFunction(obj) => obj.trace(worklist),
            // 宿主对象不持有 Gc 句柄（Rust 数据在堆外），无需追踪。
            Object::Host(_) => {}
            Object::Range(obj) => obj.trace(worklist),
            Object::Struct(obj) => obj.trace(worklist),
            Object::Enum(obj) => obj.trace(worklist),
            Object::Table(obj) => obj.trace(worklist),
            Object::Tuple(obj) => obj.trace(worklist),
            Object::Map(obj) => obj.trace(worklist),
            Object::Boolean(obj) => obj.trace(worklist),
            Object::Integer(obj) => obj.trace(worklist),
            Object::Float(obj) => obj.trace(worklist),
            Object::String(obj) => obj.trace(worklist),
            Object::Enumerator(obj) => obj.trace(worklist),
        }
    }
}

impl fmt::Display for Object {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Object::Ordinary(obj) => write!(f, "{obj:?}"),
            Object::Array(obj) => write!(f, "{obj:?}"),
            Object::Function(obj) => write!(f, "{obj:?}"),
            Object::NativeFunction(obj) => write!(f, "{obj:?}"),
            Object::Host(obj) => write!(f, "{obj:?}"),
            Object::Range(obj) => write!(f, "{obj:?}"),
            Object::Struct(obj) => write!(f, "{obj:?}"),
            Object::Enum(obj) => write!(f, "{obj:?}"),
            Object::Table(obj) => write!(f, "{obj:?}"),
            Object::Tuple(obj) => write!(f, "{obj:?}"),
            Object::Map(obj) => write!(f, "{obj:?}"),
            Object::Boolean(obj) => write!(f, "{obj:?}"),
            Object::Integer(obj) => write!(f, "{obj:?}"),
            Object::Float(obj) => write!(f, "{obj:?}"),
            Object::String(obj) => write!(f, "{obj:?}"),
            Object::Enumerator(obj) => write!(f, "{obj:?}"),
        }
    }
}

impl fmt::Debug for Object {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Object::Ordinary(obj) => write!(f, "{obj:?}"),
            Object::Array(obj) => write!(f, "{obj:?}"),
            Object::Function(obj) => write!(f, "{obj:?}"),
            Object::NativeFunction(obj) => write!(f, "{obj:?}"),
            Object::Host(obj) => write!(f, "{obj:?}"),
            Object::Range(obj) => write!(f, "{obj:?}"),
            Object::Struct(obj) => write!(f, "{obj:?}"),
            Object::Enum(obj) => write!(f, "{obj:?}"),
            Object::Table(obj) => write!(f, "{obj:?}"),
            Object::Tuple(obj) => write!(f, "{obj:?}"),
            Object::Map(obj) => write!(f, "{obj:?}"),
            Object::Boolean(obj) => write!(f, "{obj:?}"),
            Object::Integer(obj) => write!(f, "{obj:?}"),
            Object::Float(obj) => write!(f, "{obj:?}"),
            Object::String(obj) => write!(f, "{obj:?}"),
            Object::Enumerator(obj) => write!(f, "{obj:?}"),
        }
    }
}

/// 普通对象：近似 JS Object，用 BTreeMap 存储属性（迭代顺序确定性）。
#[derive(Debug)]
pub struct OrdinaryObject {
    properties: BTreeMap<String, Value>,
}

impl OrdinaryObject {
    pub fn new() -> Self {
        Self {
            properties: BTreeMap::new(),
        }
    }

    pub fn get_property(&self, name: &str) -> Option<Value> {
        self.properties.get(name).cloned()
    }

    pub fn set_property(&mut self, name: String, value: Value) {
        self.properties.insert(name, value);
    }

    /// 属性列表（serde 序列化对象时用）。
    pub fn properties(&self) -> Vec<(String, Value)> {
        self.properties
            .iter()
            .map(|(key, value)| (key.clone(), value.clone()))
            .collect()
    }
}

impl Default for OrdinaryObject {
    fn default() -> Self {
        Self::new()
    }
}

impl OrdinaryObject {
    /// 自身 + 属性表容量 + 键/内联字符串字节（子 Gc 对象单独计费）。
    pub(crate) fn payload_bytes(&self) -> usize {
        mem::size_of::<Self>()
            + self.properties.len() * (mem::size_of::<(String, Value)>() + 32)
            + self
                .properties
                .iter()
                .map(|(key, value)| key.len() + inline_value_bytes(value))
                .sum::<usize>()
    }
}

impl Trace for OrdinaryObject {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        for value in self.properties.values() {
            if let Value::Object(gc) = value {
                gc.trace(worklist);
            }
        }
    }
}

/// 数组对象：单一所有者 IndexedElements（Vec<Value>）。
#[derive(Debug)]
pub struct ArrayObject {
    elements: Vec<Value>,
}

impl ArrayObject {
    pub fn new() -> Self {
        Self {
            elements: Vec::new(),
        }
    }

    pub fn with_capacity(cap: usize) -> Self {
        Self {
            elements: Vec::with_capacity(cap),
        }
    }

    /// 用已有元素构造（宿主把 Rust 集合转成脚本数组时用）。
    pub fn from_items(items: Vec<Value>) -> Self {
        Self { elements: items }
    }

    pub fn len(&self) -> usize {
        self.elements.len()
    }

    pub fn get(&self, index: usize) -> Option<Value> {
        self.elements.get(index).cloned()
    }

    pub fn set(&mut self, index: usize, value: Value) -> Result<(), RuntimeError> {
        if index < self.elements.len() {
            self.elements[index] = value;
            Ok(())
        } else {
            Err(RuntimeError::IndexOutOfBounds {
                index: index as i64,
                length: self.elements.len() as i64,
            })
        }
    }

    pub fn push(&mut self, value: Value) {
        self.elements.push(value);
    }

    pub fn pop(&mut self) -> Option<Value> {
        self.elements.pop()
    }

    pub fn remove(&mut self, index: usize) -> Option<Value> {
        if index < self.elements.len() {
            Some(self.elements.remove(index))
        } else {
            None
        }
    }

    pub fn clear(&mut self) {
        self.elements.clear();
    }

    pub fn iter(&self) -> impl Iterator<Item = &Value> {
        self.elements.iter()
    }

    pub fn into_iter(self) -> impl Iterator<Item = Value> {
        self.elements.into_iter()
    }

    /// 切片视图（供内建方法使用）。
    pub fn as_slice(&self) -> &[Value] {
        &self.elements
    }

    /// 可变切片视图（供内建方法使用）。
    pub fn as_mut_slice(&mut self) -> &mut [Value] {
        &mut self.elements
    }

    /// 原地反转。
    pub fn reverse(&mut self) {
        self.elements.reverse();
    }

    /// 按比较函数原地排序。
    pub fn sort_by<F>(&mut self, compare: F)
    where
        F: FnMut(&Value, &Value) -> Ordering,
    {
        self.elements.sort_by(compare);
    }

    /// 在指定索引处插入元素。
    pub fn insert(&mut self, index: usize, value: Value) {
        self.elements.insert(index, value);
    }
}

impl Default for ArrayObject {
    fn default() -> Self {
        Self::new()
    }
}

impl ArrayObject {
    pub(crate) fn payload_bytes(&self) -> usize {
        mem::size_of::<Self>()
            + self.elements.capacity() * mem::size_of::<Value>()
            + values_inline_bytes(&self.elements)
    }
}

impl Trace for ArrayObject {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        for value in &self.elements {
            if let Value::Object(gc) = value {
                gc.trace(worklist);
            }
        }
    }
}

/// 函数对象：用户定义函数的运行时表示。
#[derive(Debug)]
pub struct FunctionObject {
    pub id: FunctionId,
    /// 声明参数个数；`CallEx` / `call_value` 据此做运行期参数个数检查
    /// （缺参/多参统一返回 `InvalidArgumentCount`，不能读调用者旧栈或静默忽略）。
    pub param_count: usize,
    // 闭包环境：捕获的变量（后续扩展）
    pub closure: Vec<Value>,
}

impl FunctionObject {
    pub fn new(id: FunctionId, param_count: usize) -> Self {
        Self {
            id,
            param_count,
            closure: Vec::new(),
        }
    }

    pub fn with_closure(id: FunctionId, param_count: usize, closure: Vec<Value>) -> Self {
        Self {
            id,
            param_count,
            closure,
        }
    }
}

impl FunctionObject {
    pub(crate) fn payload_bytes(&self) -> usize {
        mem::size_of::<Self>()
            + self.closure.capacity() * mem::size_of::<Value>()
            + values_inline_bytes(&self.closure)
    }
}

impl Trace for FunctionObject {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        for value in &self.closure {
            if let Value::Object(gc) = value {
                gc.trace(worklist);
            }
        }
    }
}

#[derive(Debug)]
pub struct TupleObject {
    elements: Vec<Value>,
}

impl TupleObject {
    pub fn new(elements: Vec<Value>) -> Self {
        Self { elements }
    }

    pub fn len(&self) -> usize {
        self.elements.len()
    }

    pub fn get(&self, index: usize) -> Option<Value> {
        self.elements.get(index).cloned()
    }

    /// 元素切片（跨边界快照用）。
    pub fn elements(&self) -> &[Value] {
        &self.elements
    }
}

impl TupleObject {
    pub(crate) fn payload_bytes(&self) -> usize {
        mem::size_of::<Self>()
            + self.elements.capacity() * mem::size_of::<Value>()
            + values_inline_bytes(&self.elements)
    }
}

impl Trace for TupleObject {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        for value in &self.elements {
            if let Value::Object(gc) = value {
                gc.trace(worklist);
            }
        }
    }
}

/// 映射对象。
#[derive(Debug)]
pub struct MapObject {
    // 迭代键时顺序必须稳定，因此用 BTreeMap。
    entries: BTreeMap<String, Value>,
}

impl MapObject {
    pub fn new() -> Self {
        Self {
            entries: BTreeMap::new(),
        }
    }

    pub fn len(&self) -> usize {
        self.entries.len()
    }

    /// 键值列表（宿主把 Rust 集合转成脚本映射、读回时用）。
    pub fn entries(&self) -> impl Iterator<Item = (String, Value)> + '_ {
        self.entries
            .iter()
            .map(|(key, value)| (key.clone(), value.clone()))
    }

    /// 用已有条目构造（宿主把 Rust 集合转成脚本映射时用）。
    pub fn from_entries(entries: BTreeMap<String, Value>) -> Self {
        Self {
            entries: entries.into_iter().collect(),
        }
    }

    pub fn get(&self, key: &str) -> Option<Value> {
        self.entries.get(key).cloned()
    }

    pub fn set(&mut self, key: String, value: Value) {
        self.entries.insert(key, value);
    }

    pub fn remove(&mut self, key: &str) -> Option<Value> {
        self.entries.remove(key)
    }

    pub fn contains_key(&self, key: &str) -> bool {
        self.entries.contains_key(key)
    }

    /// 清空所有键值（内建 `clear` 方法）。
    pub fn clear(&mut self) {
        self.entries.clear();
    }
}

impl Default for MapObject {
    fn default() -> Self {
        Self::new()
    }
}

impl MapObject {
    pub(crate) fn payload_bytes(&self) -> usize {
        mem::size_of::<Self>()
            + self.entries.len() * (mem::size_of::<(String, Value)>() + 32)
            + self
                .entries
                .iter()
                .map(|(key, value)| key.len() + inline_value_bytes(value))
                .sum::<usize>()
    }
}

impl Trace for MapObject {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        for value in self.entries.values() {
            if let Value::Object(gc) = value {
                gc.trace(worklist);
            }
        }
    }
}

/// 布尔包装对象（用于方法调用）。
#[derive(Debug, Clone, Copy)]
pub struct BooleanObject(pub bool);

impl Trace for BooleanObject {
    fn trace(&self, _worklist: &mut Vec<Gc<Object>>) {}
}

/// 整数包装对象。
#[derive(Debug, Clone, Copy)]
pub struct IntegerObject(pub i64);

impl Trace for IntegerObject {
    fn trace(&self, _worklist: &mut Vec<Gc<Object>>) {}
}

/// 浮点包装对象。
#[derive(Debug, Clone, Copy)]
pub struct FloatObject(pub f64);

impl Trace for FloatObject {
    fn trace(&self, _worklist: &mut Vec<Gc<Object>>) {}
}

/// 字符串包装对象（Value::String 为主存储，此处用于方法分派）。
#[derive(Debug)]
pub struct StringObject {
    value: Arc<str>,
}

impl StringObject {
    pub fn new(value: Arc<str>) -> Self {
        Self { value }
    }

    pub fn as_str(&self) -> &str {
        &self.value
    }
}

impl StringObject {
    pub(crate) fn payload_bytes(&self) -> usize {
        mem::size_of::<Self>() + self.value.len()
    }
}

impl Trace for StringObject {
    fn trace(&self, _worklist: &mut Vec<Gc<Object>>) {}
}

/// 枚举器/迭代器对象。
pub struct Enumerator {
    /// 迭代器状态必须是**可 Trace 的具体数据**：`for x in arr { arr.clear(); ... }`
    /// 时迭代器持有的是快照；若快照值不参与 GC Trace，清空接收者后下一次 GC 会
    /// 回收快照里的对象，后续迭代读到悬垂 `Gc`。
    state: EnumeratorState,
}

/// 迭代器状态：有限快照（值需要 GC root）、惰性整数 range（不持有 Gc）或
/// 无上界 range。
#[derive(Debug)]
enum EnumeratorState {
    Snapshot {
        values: Vec<Value>,
        index: usize,
    },
    Range {
        next: i64,
        end: i64,
        inclusive: bool,
        finished: bool,
    },
    RangeFrom {
        next: i64,
    },
}

impl Enumerator {
    /// 由快照值构造；快照里的对象会随 Enumerator 一起被 Trace。
    pub fn from_values(values: Vec<Value>) -> Self {
        Self {
            state: EnumeratorState::Snapshot { values, index: 0 },
        }
    }

    /// 惰性整数 range：只保存游标与上界，不预先分配/收集整数序列。
    pub fn range(begin: i64, end: i64, inclusive: bool) -> Self {
        Self {
            state: EnumeratorState::Range {
                next: begin,
                end,
                inclusive,
                finished: false,
            },
        }
    }

    /// 无上界整数 range：`begin..`，不持有 `Gc`，由外层循环 break 或步数护栏终止。
    pub fn range_from(begin: i64) -> Self {
        Self {
            state: EnumeratorState::RangeFrom { next: begin },
        }
    }

    pub fn next(&mut self) -> Option<Value> {
        match &mut self.state {
            EnumeratorState::Snapshot { values, index } => {
                let value = values.get(*index).cloned();
                if value.is_some() {
                    *index += 1;
                }
                value
            }
            EnumeratorState::Range {
                next,
                end,
                inclusive,
                finished,
            } => {
                if *finished {
                    return None;
                }
                let current = *next;
                if *inclusive {
                    if current > *end {
                        *finished = true;
                        return None;
                    }
                    if current == *end {
                        *finished = true;
                    } else {
                        *next = current.saturating_add(1);
                    }
                    Some(Value::Int(current))
                } else {
                    if current >= *end {
                        *finished = true;
                        return None;
                    }
                    *next = current.saturating_add(1);
                    Some(Value::Int(current))
                }
            }
            EnumeratorState::RangeFrom { next } => {
                let current = *next;
                *next = next.saturating_add(1);
                Some(Value::Int(current))
            }
        }
    }
}

impl fmt::Debug for Enumerator {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.state {
            EnumeratorState::Snapshot { values, index } => f
                .debug_struct("Enumerator")
                .field("remaining", &values.len().saturating_sub(*index))
                .finish(),
            EnumeratorState::Range { next, end, .. } => f
                .debug_struct("Enumerator")
                .field("range", &(*next, *end))
                .finish(),
            EnumeratorState::RangeFrom { next } => f
                .debug_struct("Enumerator")
                .field("range_from", next)
                .finish(),
        }
    }
}

impl Trace for Enumerator {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        if let EnumeratorState::Snapshot { values, .. } = &self.state {
            for value in values {
                if let Value::Object(gc) = value {
                    gc.trace(worklist);
                }
            }
        }
    }
}

impl Enumerator {
    pub(crate) fn payload_bytes(&self) -> usize {
        let base = mem::size_of::<Self>();
        match &self.state {
            EnumeratorState::Snapshot { values, .. } => {
                base + values.capacity() * mem::size_of::<Value>() + values_inline_bytes(values)
            }
            EnumeratorState::Range { .. } | EnumeratorState::RangeFrom { .. } => base,
        }
    }
}

/// `Value` 在对象 payload 里直接持有的堆外字节（当前只计字符串；子 Gc 对象
/// 由遍历单独计费，不能在这里重复计入）。
fn inline_value_bytes(value: &Value) -> usize {
    match value {
        Value::String(text) => text.len(),
        _ => 0,
    }
}

fn values_inline_bytes(values: &[Value]) -> usize {
    values.iter().map(inline_value_bytes).sum()
}

// 为 Object 枚举实现方法（直接在枚举上实现）
impl Object {
    /// 返回对象的类型名称（用于调试和错误信息）。
    pub fn type_name(&self) -> &'static str {
        match self {
            Object::Ordinary(_) => "ordinary",
            Object::Array(_) => "array",
            Object::Function(_) => "function",
            Object::NativeFunction(_) => "native_function",
            Object::Host(obj) => obj.type_name(),
            Object::Range(_) => "range",
            Object::Struct(_) => "struct",
            Object::Enum(_) => "enum",
            Object::Table(_) => "table",
            Object::Tuple(_) => "tuple",
            Object::Map(_) => "map",
            Object::Boolean(_) => "boolean",
            Object::Integer(_) => "integer",
            Object::Float(_) => "float",
            Object::String(_) => "string",
            Object::Enumerator(_) => "enumerator",
        }
    }

    /// 该对象自身占用的近似字节数：对象头 + 容器容量 + 键/内联字符串。
    ///
    /// 不含子 `Gc` 对象（由 [`VM`] 的内存计费遍历统一按 `Slot` + 对象分别计入），
    /// 也不含宿主对象私有数据（宿主侧内存由宿主管理）。
    pub fn payload_bytes(&self) -> usize {
        match self {
            Object::Ordinary(obj) => obj.payload_bytes(),
            Object::Array(obj) => obj.payload_bytes(),
            Object::Function(obj) => obj.payload_bytes(),
            Object::NativeFunction(obj) => obj.payload_bytes(),
            Object::Host(obj) => obj.payload_bytes(),
            Object::Range(obj) => obj.payload_bytes(),
            Object::Struct(obj) => obj.payload_bytes(),
            Object::Enum(obj) => obj.payload_bytes(),
            Object::Table(obj) => obj.payload_bytes(),
            Object::Tuple(obj) => obj.payload_bytes(),
            Object::Map(obj) => obj.payload_bytes(),
            Object::Boolean(_) => mem::size_of::<BooleanObject>(),
            Object::Integer(_) => mem::size_of::<IntegerObject>(),
            Object::Float(_) => mem::size_of::<FloatObject>(),
            Object::String(obj) => obj.payload_bytes(),
            Object::Enumerator(obj) => obj.payload_bytes(),
        }
    }

    pub fn index_get(&self, index: &Value) -> Result<Value, RuntimeError> {
        match self {
            Object::Array(arr) => {
                if let Some(idx) = index.as_int() {
                    if idx >= 0 && (idx as usize) < arr.len() {
                        Ok(arr.get(idx as usize).unwrap_or(Value::Null))
                    } else {
                        Err(RuntimeError::IndexOutOfBounds {
                            index: idx,
                            length: arr.len() as i64,
                        })
                    }
                } else {
                    Err(RuntimeError::invalid_operation(
                        OperateKind::IndexGet,
                        format!("cannot index with {index:?}"),
                    ))
                }
            }
            Object::Map(map) => {
                if let Some(key) = index.as_string() {
                    Ok(map.get(key.as_ref()).unwrap_or(Value::Null))
                } else {
                    Err(RuntimeError::invalid_operation(
                        OperateKind::IndexGet,
                        format!("cannot index with {index:?}"),
                    ))
                }
            }
            Object::Table(table) => table.get(index),
            Object::Tuple(tuple) => {
                if let Some(idx) = index.as_int() {
                    if idx >= 0 && (idx as usize) < tuple.len() {
                        Ok(tuple.get(idx as usize).unwrap_or(Value::Null))
                    } else {
                        Err(RuntimeError::IndexOutOfBounds {
                            index: idx,
                            length: tuple.len() as i64,
                        })
                    }
                } else {
                    Err(RuntimeError::invalid_operation(
                        OperateKind::IndexGet,
                        format!("cannot index with {index:?}"),
                    ))
                }
            }
            Object::String(s) => {
                if let Some(idx) = index.as_int() {
                    let chars: Vec<char> = s.as_str().chars().collect();
                    if idx >= 0 && (idx as usize) < chars.len() {
                        Ok(Value::Char(chars[idx as usize]))
                    } else {
                        Err(RuntimeError::IndexOutOfBounds {
                            index: idx,
                            length: chars.len() as i64,
                        })
                    }
                } else {
                    Err(RuntimeError::invalid_operation(
                        OperateKind::IndexGet,
                        format!("cannot index with {index:?}"),
                    ))
                }
            }
            _ => Err(RuntimeError::invalid_operation(
                OperateKind::IndexGet,
                "not indexable",
            )),
        }
    }

    pub fn index_set(&mut self, index: &Value, value: Value) -> Result<(), RuntimeError> {
        match self {
            Object::Array(arr) => {
                if let Some(idx) = index.as_int() {
                    if idx >= 0 && (idx as usize) < arr.len() {
                        arr.set(idx as usize, value)
                    } else {
                        Err(RuntimeError::IndexOutOfBounds {
                            index: idx,
                            length: arr.len() as i64,
                        })
                    }
                } else {
                    Err(RuntimeError::invalid_operation(
                        OperateKind::IndexSet,
                        format!("cannot index with {index:?}"),
                    ))
                }
            }
            Object::Map(map) => {
                if let Some(key) = index.as_string() {
                    map.set(key.to_string(), value);
                    Ok(())
                } else {
                    Err(RuntimeError::invalid_operation(
                        OperateKind::IndexSet,
                        format!("cannot index with {index:?}"),
                    ))
                }
            }
            Object::Table(table) => table.set(index, value),
            _ => Err(RuntimeError::invalid_operation(
                OperateKind::IndexSet,
                "not indexable",
            )),
        }
    }

    pub fn property_get(&self, property: &str) -> Result<Value, RuntimeError> {
        match self {
            Object::Ordinary(obj) => Ok(obj.get_property(property).unwrap_or(Value::Null)),
            Object::Array(arr) => match property {
                "len" => Ok(Value::Int(arr.len() as i64)),
                _ => Err(RuntimeError::MissingProperty {
                    object: "Array".to_string(),
                    property: property.to_string(),
                }),
            },
            Object::Map(map) => match property {
                "len" => Ok(Value::Int(map.len() as i64)),
                _ => Err(RuntimeError::MissingProperty {
                    object: "Map".to_string(),
                    property: property.to_string(),
                }),
            },
            Object::String(s) => match property {
                "len" => Ok(Value::Int(s.as_str().chars().count() as i64)),
                _ => Err(RuntimeError::MissingProperty {
                    object: "String".to_string(),
                    property: property.to_string(),
                }),
            },
            Object::Struct(st) => Ok(st.get_field(property).unwrap_or(Value::Null)),
            Object::Table(table) => Ok(table.get_string(property)),
            Object::Enum(_) => Err(RuntimeError::MissingProperty {
                object: "Enum".to_string(),
                property: property.to_string(),
            }),
            // 宿主对象的字段是 owned 数据，需要 VM 堆来物化；VM 在 PropGet
            // 指令里特判 Object::Host 后再调用，这里直接调用 Value API 是错误。
            Object::Host(_) => Err(RuntimeError::internal(
                "host object property access requires VM context",
            )),
            _ => Err(RuntimeError::MissingProperty {
                object: "Object".to_string(),
                property: property.to_string(),
            }),
        }
    }

    pub fn property_set(&mut self, property: &str, value: Value) -> Result<(), RuntimeError> {
        match self {
            Object::Ordinary(obj) => {
                obj.set_property(property.to_string(), value);
                Ok(())
            }
            Object::Struct(st) => {
                st.make_field(property.to_string(), value);
                Ok(())
            }
            Object::Table(table) => table.set_string(property, value),
            Object::Enum(_) => Err(RuntimeError::MissingPropertySetter {
                object: "Enum".to_string(),
                property: property.to_string(),
            }),
            // 宿主对象写入同样需要 VM 做 Value → OwnedValue 快照；见 VM PropSet。
            Object::Host(_) => Err(RuntimeError::internal(
                "host object property access requires VM context",
            )),
            _ => Err(RuntimeError::MissingPropertySetter {
                object: "Object".to_string(),
                property: property.to_string(),
            }),
        }
    }

    /// 构造可 Trace 的迭代器快照；快照里的对象由 Enumerator 自身保持 GC root。
    pub fn make_iterator(&self) -> Result<Enumerator, RuntimeError> {
        match self {
            Object::Array(arr) => Ok(Enumerator::from_values(arr.iter().cloned().collect())),
            Object::String(s) => Ok(Enumerator::from_values(
                s.as_str().chars().map(Value::Char).collect(),
            )),
            Object::Range(r) => match r {
                Range::Normal { begin, end } => Ok(Enumerator::range(*begin, *end, false)),
                Range::Inclusive { begin, end } => Ok(Enumerator::range(*begin, *end, true)),
                Range::From { begin } => Ok(Enumerator::range_from(*begin)),
                _ => Err(RuntimeError::invalid_operation(
                    OperateKind::MakeIterator,
                    format!("range {r:?} is not iterable"),
                )),
            },
            Object::Map(map) => {
                // 迭代键（按字段名字典序）；脚本可用 key 再索引取值，
                // 这样无需在 make_iterator 里访问 Heap 分配元组对象。
                let keys: Vec<Value> = map
                    .entries()
                    .map(|(key, _)| Value::String(Arc::from(key.as_str())))
                    .collect();
                Ok(Enumerator::from_values(keys))
            }
            Object::Table(table) => Ok(Enumerator::from_values(table.keys())),
            _ => Err(RuntimeError::invalid_operation(
                OperateKind::MakeIterator,
                "not iterable",
            )),
        }
    }

    pub fn make_slice(&self, range: Value) -> Result<Value, RuntimeError> {
        if let Value::Object(range_obj) = range {
            if let Object::Range(r) = &*range_obj.borrow() {
                match self {
                    Object::Array(arr) => {
                        let (start, end) = r.get_range(arr.len())?;
                        let _slice = ArrayObject {
                            elements: arr.elements[start..end].to_vec(),
                        };
                        // TODO: 需要 Heap 分配，暂时返回 null
                        Ok(Value::Null)
                    }
                    Object::String(s) => {
                        let chars: Vec<char> = s.as_str().chars().collect();
                        let (start, end) = r.get_range(chars.len())?;
                        let slice: String = chars[start..end].iter().collect();
                        Ok(Value::String(Arc::from(slice)))
                    }
                    _ => Err(RuntimeError::invalid_operation(
                        OperateKind::MakeSlice,
                        "not sliceable",
                    )),
                }
            } else {
                Err(RuntimeError::invalid_operation(
                    OperateKind::MakeSlice,
                    "not a range",
                ))
            }
        } else {
            Err(RuntimeError::invalid_operation(
                OperateKind::MakeSlice,
                "not a range",
            ))
        }
    }

    pub fn add(&self, _other: &Value) -> Result<Value, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::Add,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn sub(&self, _other: &Value) -> Result<Value, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::Subtract,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn mul(&self, _other: &Value) -> Result<Value, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::Multiply,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn div(&self, _other: &Value) -> Result<Value, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::Divide,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn rem(&self, _other: &Value) -> Result<Value, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::Remainder,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn equal(&self, _other: &Value) -> Result<Value, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::Equal,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn compare(&self, _other: &Value) -> Result<std::cmp::Ordering, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::Compare,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn logic_and(&self, _other: &Value) -> Result<Value, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::LogicAnd,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn logic_or(&self, _other: &Value) -> Result<Value, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::LogicOr,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn negate(&self) -> Result<Value, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::Negate,
            format!("rhs: {self:?}"),
        ))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::runtime::vm::gc::Heap;

    #[test]
    fn object_array_basic() {
        let mut heap = Heap::new();
        let arr = ArrayObject::new();
        let gc = heap.alloc(Object::Array(arr));
        if let Object::Array(ref mut arr) = *gc.borrow_mut() {
            arr.push(Value::Int(1));
            arr.push(Value::Int(2));
            assert_eq!(arr.len(), 2);
            assert_eq!(arr.get(0), Some(Value::Int(1)));
        } else {
            panic!("expected Array");
        }
    }

    #[test]
    fn object_map_basic() {
        let mut heap = Heap::new();
        let map = MapObject::new();
        let gc = heap.alloc(Object::Map(map));
        if let Object::Map(ref mut map) = *gc.borrow_mut() {
            map.set("key".to_string(), Value::Int(42));
            assert_eq!(map.get("key"), Some(Value::Int(42)));
            assert_eq!(map.len(), 1);
        } else {
            panic!("expected Map");
        }
    }

    #[test]
    fn object_string_wrapper() {
        let mut heap = Heap::new();
        let s = StringObject::new(Arc::from("hello"));
        let gc = heap.alloc(Object::String(s));
        if let Object::String(ref s) = *gc.borrow() {
            assert_eq!(s.as_str(), "hello");
        } else {
            panic!("expected String");
        }
    }

    #[test]
    fn object_trace() {
        let mut heap = Heap::new();
        let arr = ArrayObject::new();
        let gc = heap.alloc(Object::Array(arr));
        if let Object::Array(ref mut arr) = *gc.borrow_mut() {
            arr.push(Value::Int(1));
            arr.push(Value::Int(2));
        } else {
            panic!("expected Array");
        }

        // Gc::trace 只负责把句柄放入 worklist；字段展开由 Heap::collect 完成。
        let mut worklist = Vec::new();
        gc.trace(&mut worklist);
        assert_eq!(worklist.len(), 1);

        // 放入嵌套对象
        let inner = ArrayObject::new();
        let inner_gc = heap.alloc(Object::Array(inner));
        if let Object::Array(ref mut arr) = *gc.borrow_mut() {
            arr.push(Value::Object(inner_gc));
        }

        // Gc::trace 仍然只入队外层；展开外层对象后才会看到内层引用。
        let mut worklist = Vec::new();
        gc.trace(&mut worklist);
        assert_eq!(worklist.len(), 1);
        gc.borrow().trace(&mut worklist);
        assert!(
            worklist.contains(&inner_gc),
            "expanded object must enqueue its nested Gc"
        );
    }

    #[test]
    fn range_from_iterator_is_unbounded() {
        let object = Object::Range(Range::range_from(Value::Int(1)).unwrap());
        let mut iter = object.make_iterator().unwrap();
        for expected in 1..=150 {
            assert_eq!(iter.next(), Some(Value::Int(expected)));
        }
    }
}
