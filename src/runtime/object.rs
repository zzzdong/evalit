//! 运行时对象模型：具体枚举，零 `dyn` trait。
//!
//! 设计要点：
//! - `Object` 为具体枚举，支持模式匹配、精确 GC 枚举
//! - 所有内建类型作为枚举变体，方法分派通过 match 实现
//! - 移除 `Object` trait 与 `Any` downcast
//! - 为后续 `NativeSpec` 零名字分派预留结构

use std::{
    collections::HashMap,
    fmt,
    marker::PhantomData,
    rc::Rc,
    sync::{Arc, LazyLock},
};

use crate::{
    bytecode::{FunctionId, Opcode, OperateKind, Primitive},
    runtime::gc::{Gc, Trace},
    runtime::vm::native::NativeSpec,
    RuntimeError, Value,
};

mod function;
mod immd;
mod null;
mod range;
mod structobject;
mod tuple;

#[cfg(feature = "async")]
mod promise;

pub use function::{Callable, Function, UserFunction};
pub use immd::Immd;
pub use null::Null;
pub use range::Range;
pub use structobject::StructObject;

#[cfg(feature = "async")]
pub use promise::Promise;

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
    /// 原生函数：trait 分派（兼容旧 API，用于用户自定义 native 函数）
    NativeFn(Box<dyn Function>),
    /// 区间
    Range(Range),
    /// 结构体实例
    Struct(StructObject),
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
    /// Promise（仅 async feature）
    #[cfg(feature = "async")]
    Promise(Promise),
}

impl Trace for Object {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        match self {
            Object::Ordinary(obj) => obj.trace(worklist),
            Object::Array(obj) => obj.trace(worklist),
            Object::Function(obj) => obj.trace(worklist),
            Object::NativeFunction(obj) => obj.trace(worklist),
            Object::NativeFn(_) => {}
            Object::Range(obj) => obj.trace(worklist),
            Object::Struct(obj) => obj.trace(worklist),
            Object::Tuple(obj) => obj.trace(worklist),
            Object::Map(obj) => obj.trace(worklist),
            Object::Boolean(obj) => obj.trace(worklist),
            Object::Integer(obj) => obj.trace(worklist),
            Object::Float(obj) => obj.trace(worklist),
            Object::String(obj) => obj.trace(worklist),
            Object::Enumerator(obj) => obj.trace(worklist),
            #[cfg(feature = "async")]
            Object::Promise(obj) => obj.trace(worklist),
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
            Object::NativeFn(_) => write!(f, "<native_fn>"),
            Object::Range(obj) => write!(f, "{obj:?}"),
            Object::Struct(obj) => write!(f, "{obj:?}"),
            Object::Tuple(obj) => write!(f, "{obj:?}"),
            Object::Map(obj) => write!(f, "{obj:?}"),
            Object::Boolean(obj) => write!(f, "{obj:?}"),
            Object::Integer(obj) => write!(f, "{obj:?}"),
            Object::Float(obj) => write!(f, "{obj:?}"),
            Object::String(obj) => write!(f, "{obj:?}"),
            Object::Enumerator(obj) => write!(f, "{obj:?}"),
            #[cfg(feature = "async")]
            Object::Promise(obj) => write!(f, "{obj:?}"),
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
            Object::NativeFn(_) => write!(f, "<native_fn>"),
            Object::Range(obj) => write!(f, "{obj:?}"),
            Object::Struct(obj) => write!(f, "{obj:?}"),
            Object::Tuple(obj) => write!(f, "{obj:?}"),
            Object::Map(obj) => write!(f, "{obj:?}"),
            Object::Boolean(obj) => write!(f, "{obj:?}"),
            Object::Integer(obj) => write!(f, "{obj:?}"),
            Object::Float(obj) => write!(f, "{obj:?}"),
            Object::String(obj) => write!(f, "{obj:?}"),
            Object::Enumerator(obj) => write!(f, "{obj:?}"),
            #[cfg(feature = "async")]
            Object::Promise(obj) => write!(f, "{obj:?}"),
        }
    }
}

/// 普通对象：近似 JS Object，用 HashMap 存储属性。
#[derive(Debug)]
pub struct OrdinaryObject {
    properties: HashMap<String, Value>,
}

impl OrdinaryObject {
    pub fn new() -> Self {
        Self {
            properties: HashMap::new(),
        }
    }

    pub fn get_property(&self, name: &str) -> Option<Value> {
        self.properties.get(name).cloned()
    }

    pub fn set_property(&mut self, name: String, value: Value) {
        self.properties.insert(name, value);
    }
}

impl Default for OrdinaryObject {
    fn default() -> Self {
        Self::new()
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
}

impl Default for ArrayObject {
    fn default() -> Self {
        Self::new()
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
    // 闭包环境：捕获的变量（后续扩展）
    pub closure: Vec<Value>,
}

impl FunctionObject {
    pub fn new(id: FunctionId) -> Self {
        Self {
            id,
            closure: Vec::new(),
        }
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

/// 原生函数对象：持有 NativeSpec 静态入口。
///
/// 对于内建函数，spec 指向真实的 NativeSpec。
/// 对于用户自定义函数，spec 指向 NATIVE_PLACEHOLDER_SPEC，实际逻辑存储在 Object::NativeFn 变体中。
#[derive(Debug, Clone, Copy)]
pub struct NativeFunctionObject {
    pub spec: &'static NativeSpec,
}

impl NativeFunctionObject {
    pub fn new(spec: &'static NativeSpec) -> Self {
        Self { spec }
    }

    /// 调用原生函数：直接通过 spec.call 入口，无需名字匹配
    pub fn call(&self, vm: &mut crate::runtime::VM, args: &[Value], module: &crate::bytecode::Module) -> Result<Value, RuntimeError> {
        (self.spec.call)(vm, args, module)
    }

    /// 构造原生函数（用于 new 操作符）
    pub fn construct(&self, vm: &mut crate::runtime::VM, args: &[Value], module: &crate::bytecode::Module) -> Result<Value, RuntimeError> {
        (self.spec.construct)(vm, args, module)
    }
}

impl Trace for NativeFunctionObject {
    fn trace(&self, _worklist: &mut Vec<Gc<Object>>) {
        // NativeSpec 是静态的，无需追踪
    }
}

/// 占位 spec，用于用户定义的 native 函数（实际调用通过 Object::NativeFn 变体处理）
static NATIVE_PLACEHOLDER_SPEC: NativeSpec = NativeSpec {
    name: "<user_fn>",
    call: |vm, args, module| Err(crate::RuntimeError::internal("user native function uses NativeFn variant")),
    construct: |vm, args, module| Err(crate::RuntimeError::internal("user native construct uses NativeFn variant")),
    length: 0,
    display_name: "<user_fn>",
};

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
    entries: HashMap<String, Value>,
}

impl MapObject {
    pub fn new() -> Self {
        Self {
            entries: HashMap::new(),
        }
    }

    pub fn len(&self) -> usize {
        self.entries.len()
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
}

impl Default for MapObject {
    fn default() -> Self {
        Self::new()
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
    value: Rc<str>,
}

impl StringObject {
    pub fn new(value: Rc<str>) -> Self {
        Self { value }
    }

    pub fn as_str(&self) -> &str {
        &self.value
    }
}

impl Trace for StringObject {
    fn trace(&self, _worklist: &mut Vec<Gc<Object>>) {}
}

/// 枚举器/迭代器对象。
pub struct Enumerator {
    iter: Box<dyn Iterator<Item = Value>>,
}

impl Enumerator {
    pub fn new(iter: Box<dyn Iterator<Item = Value>>) -> Self {
        Self { iter }
    }

    pub fn next(&mut self) -> Option<Value> {
        self.iter.next()
    }
}

impl fmt::Debug for Enumerator {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Enumerator").finish()
    }
}

impl Trace for Enumerator {
    fn trace(&self, _worklist: &mut Vec<Gc<Object>>) {
        // 迭代器内部状态不可追踪（不持有 Gc）
    }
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
            Object::NativeFn(_) => "native_fn",
            Object::Range(_) => "range",
            Object::Struct(_) => "struct",
            Object::Tuple(_) => "tuple",
            Object::Map(_) => "map",
            Object::Boolean(_) => "boolean",
            Object::Integer(_) => "integer",
            Object::Float(_) => "float",
            Object::String(_) => "string",
            Object::Enumerator(_) => "enumerator",
            #[cfg(feature = "async")]
            Object::Promise(_) => "promise",
        }
    }

    fn call(&mut self, args: &[Value]) -> Result<Option<Value>, RuntimeError> {
        match self {
            Object::Function(f) => {
                // 用户函数调用需要 VM 配合，这里仅作占位
                Err(RuntimeError::invalid_operation(
                    OperateKind::Call,
                    "user function call requires VM",
                ))
            }
            Object::NativeFunction(nf) => {
                // NativeSpec 调用需要 VM 上下文，此处仅作占位
                Err(RuntimeError::invalid_operation(
                    OperateKind::Call,
                    "native function call requires VM context",
                ))
            }
            Object::NativeFn(nf) => nf.call(args),
            _ => Err(RuntimeError::invalid_operation(
                OperateKind::Call,
                "not callable",
            )),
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
                "len" => Ok(Value::Int(s.as_str().len() as i64)),
                _ => Err(RuntimeError::MissingProperty {
                    object: "String".to_string(),
                    property: property.to_string(),
                }),
            },
            Object::Struct(st) => Ok(st.get_field(property).unwrap_or(Value::Null)),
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
            _ => Err(RuntimeError::MissingPropertySetter {
                object: "Object".to_string(),
                property: property.to_string(),
            }),
        }
    }

    pub fn call_method(
        &mut self,
        method: &str,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        match self {
            Object::Array(arr) => match method {
                "len" => Ok(Some(Value::Int(arr.len() as i64))),
                "clear" => {
                    arr.clear();
                    Ok(None)
                }
                "push" => {
                    if args.len() == 1 {
                        arr.push(args[0].clone());
                        Ok(None)
                    } else {
                        Err(RuntimeError::invalid_argument_count(1, args.len()))
                    }
                }
                "pop" => {
                    if args.is_empty() {
                        Ok(arr.pop())
                    } else {
                        Err(RuntimeError::invalid_argument_count(0, args.len()))
                    }
                }
                "remove" => {
                    if args.len() == 1 {
                        if let Some(idx) = args[0].as_int() {
                            if idx >= 0 && (idx as usize) < arr.len() {
                                Ok(arr.remove(idx as usize))
                            } else {
                                Err(RuntimeError::IndexOutOfBounds {
                                    index: idx,
                                    length: arr.len() as i64,
                                })
                            }
                        } else {
                            Err(RuntimeError::invalid_argument::<i64>(
                                0,
                                format!("cannot remove with {:?}", args[0]),
                            ))
                        }
                    } else {
                        Err(RuntimeError::invalid_argument_count(1, args.len()))
                    }
                }
                _ => Err(RuntimeError::MissingMethod {
                    object: "Array".to_string(),
                    method: method.to_string(),
                }),
            },
            Object::String(s) => {
                // 字符串方法：创建新字符串返回
                match method {
                    "len" => Ok(Some(Value::Int(s.as_str().len() as i64))),
                    "to_uppercase" => Ok(Some(Value::String(Rc::from(s.as_str().to_uppercase())))),
                    "to_lowercase" => Ok(Some(Value::String(Rc::from(s.as_str().to_lowercase())))),
                    "starts_with" => {
                        if args.len() == 1 {
                            if let Some(prefix) = args[0].as_string() {
                                Ok(Some(Value::Bool(s.as_str().starts_with(prefix.as_ref()))))
                            } else {
                                Err(RuntimeError::invalid_argument::<String>(0, &args[0]))
                            }
                        } else {
                            Err(RuntimeError::invalid_argument_count(1, args.len()))
                        }
                    }
                    "ends_with" => {
                        if args.len() == 1 {
                            if let Some(suffix) = args[0].as_string() {
                                Ok(Some(Value::Bool(s.as_str().ends_with(suffix.as_ref()))))
                            } else {
                                Err(RuntimeError::invalid_argument::<String>(0, &args[0]))
                            }
                        } else {
                            Err(RuntimeError::invalid_argument_count(1, args.len()))
                        }
                    }
                    "contains" => {
                        if args.len() == 1 {
                            if let Some(substr) = args[0].as_string() {
                                Ok(Some(Value::Bool(s.as_str().contains(substr.as_ref()))))
                            } else {
                                Err(RuntimeError::invalid_argument::<String>(0, &args[0]))
                            }
                        } else {
                            Err(RuntimeError::invalid_argument_count(1, args.len()))
                        }
                    }
                    "replace" => {
                        if args.len() == 2 {
                            if let (Some(old), Some(new)) = (args[0].as_string(), args[1].as_string()) {
                                Ok(Some(Value::String(Rc::from(
                                    s.as_str().replace(old.as_ref(), new.as_ref()),
                                ))))
                            } else {
                                Err(RuntimeError::invalid_argument::<String>(0, &args[0]))
                            }
                        } else {
                            Err(RuntimeError::invalid_argument_count(2, args.len()))
                        }
                    }
                    "split" => {
                        if args.len() == 1 {
                            if let Some(delim) = args[0].as_string() {
                                // TODO: 需要 Heap 分配，暂时返回 null
                                Ok(Some(Value::Null))
                            } else {
                                Err(RuntimeError::invalid_argument::<String>(0, &args[0]))
                            }
                        } else {
                            Err(RuntimeError::invalid_argument_count(1, args.len()))
                        }
                    }
                    "trim" => Ok(Some(Value::String(Rc::from(s.as_str().trim())))),
                    "trim_start" => Ok(Some(Value::String(Rc::from(s.as_str().trim_start())))),
                    "trim_end" => Ok(Some(Value::String(Rc::from(s.as_str().trim_end())))),
                    "chars" => {
                        // TODO: 需要 Heap 分配，暂时返回 null
                        Ok(Some(Value::Null))
                    }
                    _ => Err(RuntimeError::MissingMethod {
                        object: "String".to_string(),
                        method: method.to_string(),
                    }),
                }
            }
            Object::Map(map) => match method {
                "len" => Ok(Some(Value::Int(map.len() as i64))),
                "clear" => {
                    map.entries.clear();
                    Ok(None)
                }
                "get" => {
                    if args.len() == 1 {
                        if let Some(key) = args[0].as_string() {
                            Ok(map.get(key.as_ref()))
                        } else {
                            Err(RuntimeError::invalid_argument::<String>(0, &args[0]))
                        }
                    } else {
                        Err(RuntimeError::invalid_argument_count(1, args.len()))
                    }
                }
                "set" | "insert" => {
                    if args.len() == 2 {
                        if let Some(key) = args[0].as_string() {
                            map.set(key.to_string(), args[1].clone());
                            Ok(None)
                        } else {
                            Err(RuntimeError::invalid_argument::<String>(0, &args[0]))
                        }
                    } else {
                        Err(RuntimeError::invalid_argument_count(2, args.len()))
                    }
                }
                "remove" => {
                    if args.len() == 1 {
                        if let Some(key) = args[0].as_string() {
                            Ok(map.remove(key.as_ref()))
                        } else {
                            Err(RuntimeError::invalid_argument::<String>(0, &args[0]))
                        }
                    } else {
                        Err(RuntimeError::invalid_argument_count(1, args.len()))
                    }
                }
                "has" => {
                    if args.len() == 1 {
                        if let Some(key) = args[0].as_string() {
                            Ok(Some(Value::Bool(map.contains_key(key.as_ref()))))
                        } else {
                            Err(RuntimeError::invalid_argument::<String>(0, &args[0]))
                        }
                    } else {
                        Err(RuntimeError::invalid_argument_count(1, args.len()))
                    }
                }
                _ => Err(RuntimeError::MissingMethod {
                    object: "Map".to_string(),
                    method: method.to_string(),
                }),
            },
            _ => Err(RuntimeError::MissingMethod {
                object: "Object".to_string(),
                method: method.to_string(),
            }),
        }
    }

    pub fn make_iterator(&self) -> Result<Box<dyn Iterator<Item = Value>>, RuntimeError> {
        match self {
            Object::Array(arr) => {
                let items: Vec<Value> = arr.iter().cloned().collect();
                Ok(Box::new(items.into_iter()))
            }
            Object::String(s) => {
                let chars: Vec<Value> = s.as_str().chars().map(Value::Char).collect();
                Ok(Box::new(chars.into_iter()))
            }
            Object::Range(r) => match r {
                Range::Normal { begin, end } => {
                    let values: Vec<Value> = (*begin..*end).map(Value::Int).collect();
                    Ok(Box::new(values.into_iter()))
                }
                Range::Inclusive { begin, end } => {
                    let values: Vec<Value> = (*begin..=*end).map(Value::Int).collect();
                    Ok(Box::new(values.into_iter()))
                }
                Range::From { begin } => {
                    let values: Vec<Value> = (*begin..(begin + 100)).map(Value::Int).collect();
                    Ok(Box::new(values.into_iter()))
                }
                _ => Err(RuntimeError::invalid_operation(
                    OperateKind::MakeIterator,
                    format!("range {r:?} is not iterable"),
                )),
            },
            Object::Map(map) => {
                // TODO: 需要 Heap 分配，暂时返回空迭代器
                Ok(Box::new(std::iter::empty::<Value>()))
            }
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
                        let slice = ArrayObject {
                            elements: arr.elements[start..end].to_vec(),
                        };
                        // TODO: 需要 Heap 分配，暂时返回 null
                        Ok(Value::Null)
                    }
                    Object::String(s) => {
                        let chars: Vec<char> = s.as_str().chars().collect();
                        let (start, end) = r.get_range(chars.len())?;
                        let slice: String = chars[start..end].iter().collect();
                        Ok(Value::String(Rc::from(slice)))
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

    pub fn add(&self, other: &Value) -> Result<Value, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::Add,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn sub(&self, other: &Value) -> Result<Value, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::Subtract,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn mul(&self, other: &Value) -> Result<Value, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::Multiply,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn div(&self, other: &Value) -> Result<Value, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::Divide,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn rem(&self, other: &Value) -> Result<Value, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::Remainder,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn equal(&self, other: &Value) -> Result<Value, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::Equal,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn compare(&self, other: &Value) -> Result<std::cmp::Ordering, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::Compare,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn logic_and(&self, other: &Value) -> Result<Value, RuntimeError> {
        Err(RuntimeError::invalid_operation(
            OperateKind::LogicAnd,
            format!("lhs: {self:?}"),
        ))
    }

    pub fn logic_or(&self, other: &Value) -> Result<Value, RuntimeError> {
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
        let s = StringObject::new(Rc::from("hello"));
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

        // 调用 gc.trace 会将 gc 本身压入 worklist（因为它是 live 的）
        let mut worklist = Vec::new();
        gc.trace(&mut worklist);
        assert_eq!(worklist.len(), 1);

        // 放入嵌套对象
        let inner = ArrayObject::new();
        let inner_gc = heap.alloc(Object::Array(inner));
        if let Object::Array(ref mut arr) = *gc.borrow_mut() {
            arr.push(Value::Object(inner_gc));
        }

        // 再次 trace，现在应该有 2 个 Gc（外层和内层数组）
        let mut worklist = Vec::new();
        gc.trace(&mut worklist);
        assert!(worklist.len() >= 2, "expected at least 2, got {}", worklist.len());
    }
}