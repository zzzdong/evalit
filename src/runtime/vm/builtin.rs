//! 内建方法表：方法名在**编译期**解析成 id，字节码只携带 id。
//!
//! 旧实现把方法体写在 `Object::call_method` 的大 `match method { ... }` 里，
//! 每次调用都要按字符串逐臂比较。这里把每个方法体搬进一个 `NativeSpec`，
//! 运行期通过 id 直接取函数指针，**不再有任何名字匹配**。
//!
//! 解析链路：
//! - 语义分析阶段把方法名解析成 [`BuiltinMethod`]，解析不到就是编译错误；
//! - lowering 把 id 带进 MIR（`MirInstKind::CallMethod`）；
//! - codegen 把 id 编码进 `call_method` 指令的操作数；
//! - VM 用 id 做数组下标，取出 spec 直接调用。
//!
//! 一个 id 可以对应多个接收者类型（例如 `len` 对数组 / map / 字符串都存在）：
//! 这种情况下 spec 内部按**接收者类型**分派，而不是按方法名分派。

use std::sync::Arc;

use crate::{
    RuntimeError,
    bytecode::Module,
    runtime::{VM, Value, object::Object},
};

use super::native::{NativeCall, NativeSpec};

/// 内建方法 id。
///
/// 编译期把方法名解析成这个枚举；id 同时是静态表的下标。
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum BuiltinMethod {
    Len,
    Clear,
    Push,
    Pop,
    Remove,
    Get,
    Set,
    Has,
    ToUppercase,
    ToLowercase,
    StartsWith,
    EndsWith,
    Contains,
    Replace,
    Split,
    Trim,
    TrimStart,
    TrimEnd,
    Chars,
}

impl BuiltinMethod {
    /// 方法 id 的数值形式（字节码里编码的就是它）。
    pub fn as_usize(self) -> usize {
        self as usize
    }

    /// 由数值形式还原 id。
    pub fn from_usize(index: usize) -> Option<Self> {
        BUILTIN_METHODS.get(index).map(|entry| entry.method)
    }

    /// 方法名。
    pub fn name(self) -> &'static str {
        BUILTIN_METHODS[self.as_usize()].name
    }
}

/// 内建方法表项。
pub struct BuiltinMethodEntry {
    pub method: BuiltinMethod,
    pub name: &'static str,
    pub spec: &'static NativeSpec,
}

/// 全部内建方法。顺序即 id，必须与 `BuiltinMethod` 的判别值一致。
pub static BUILTIN_METHODS: &[BuiltinMethodEntry] = &[
    BuiltinMethodEntry {
        method: BuiltinMethod::Len,
        name: "len",
        spec: &SPEC_LEN,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Clear,
        name: "clear",
        spec: &SPEC_CLEAR,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Push,
        name: "push",
        spec: &SPEC_PUSH,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Pop,
        name: "pop",
        spec: &SPEC_POP,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Remove,
        name: "remove",
        spec: &SPEC_REMOVE,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Get,
        name: "get",
        spec: &SPEC_GET,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Set,
        name: "set",
        spec: &SPEC_SET,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Has,
        name: "has",
        spec: &SPEC_HAS,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::ToUppercase,
        name: "to_uppercase",
        spec: &SPEC_TO_UPPERCASE,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::ToLowercase,
        name: "to_lowercase",
        spec: &SPEC_TO_LOWERCASE,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::StartsWith,
        name: "starts_with",
        spec: &SPEC_STARTS_WITH,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::EndsWith,
        name: "ends_with",
        spec: &SPEC_ENDS_WITH,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Contains,
        name: "contains",
        spec: &SPEC_CONTAINS,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Replace,
        name: "replace",
        spec: &SPEC_REPLACE,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Split,
        name: "split",
        spec: &SPEC_SPLIT,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Trim,
        name: "trim",
        spec: &SPEC_TRIM,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::TrimStart,
        name: "trim_start",
        spec: &SPEC_TRIM_START,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::TrimEnd,
        name: "trim_end",
        spec: &SPEC_TRIM_END,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Chars,
        name: "chars",
        spec: &SPEC_CHARS,
    },
];

/// 编译期：方法名 → 内建方法 id。
///
/// `set` 与 `insert` 是别名，映射到同一个 id。
pub fn builtin_method(name: &str) -> Option<BuiltinMethod> {
    match name {
        "set" | "insert" => Some(BuiltinMethod::Set),
        _ => BUILTIN_METHODS
            .iter()
            .find(|entry| entry.name == name)
            .map(|entry| entry.method),
    }
}

/// 全部可用的方法名（按表顺序）。
pub fn builtin_method_names() -> impl Iterator<Item = &'static str> {
    BUILTIN_METHODS.iter().map(|entry| entry.name)
}

// ---------------------------------------------------------------------------
// 接收者辅助
// ---------------------------------------------------------------------------

/// 取出接收者的类型名，用于错误信息。
fn receiver_type(receiver: &Value) -> &'static str {
    match receiver {
        Value::Object(gc) => match &*gc.borrow() {
            Object::Array(_) => "Array",
            Object::Map(_) => "Map",
            Object::String(_) => "String",
            Object::Ordinary(_) => "Object",
            Object::Function(_) => "Function",
            Object::Struct(_) => "Struct",
            Object::Enum(_) => "Enum",
            Object::Table(_) => "Table",
            _ => "Object",
        },
        _ => "Object",
    }
}

/// 接收者不是期望的类型时报错。
///
/// `type_name` 必须在**取得可变借用之前**算好：可变借用期间再借用同一个
/// `RefCell` 会 panic（"RefCell already mutably borrowed"）。
fn wrong_receiver(type_name: &str, expected: &str) -> RuntimeError {
    RuntimeError::MissingMethod {
        object: type_name.to_string(),
        method: expected.to_string(),
    }
}

/// 取出字符串接收者的文本。
///
/// 字符串有两种表示：`Value::String`（字面量的直存形式，运行期实际用的是它）
/// 与 `Object::String`（方法调用用的包装形式）。旧实现只写了后者，
/// 于是字符串方法实际上永远调不到——这里两种都支持。
fn string_text<R>(receiver: &Value, f: impl FnOnce(&str) -> R) -> Option<R> {
    match receiver {
        Value::String(text) => Some(f(text.as_ref())),
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::String(text) => Some(f(text.as_str())),
                _ => None,
            }
        }
        _ => None,
    }
}

/// 检查实参个数。
///
/// `length == 0` 的方法不要求实参（与旧实现一致：它们忽略多余实参）；
/// `length > 0` 的方法要求实参个数**精确**匹配。
fn check_arity(spec: &NativeSpec, args: &[Value]) -> Result<(), RuntimeError> {
    if spec.length > 0 && args.len() != spec.length {
        return Err(RuntimeError::invalid_argument_count(
            spec.length,
            args.len(),
        ));
    }
    Ok(())
}

// ---------------------------------------------------------------------------
// 各方法的实现
// ---------------------------------------------------------------------------

fn call_len(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_LEN;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    if let Some(len) = string_text(&receiver, |text| text.chars().count() as i64) {
        return Ok(Value::Int(len));
    }
    match receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => Ok(Value::Int(arr.len() as i64)),
                Object::Map(map) => Ok(Value::Int(map.len() as i64)),
                Object::Table(table) => Ok(Value::Int(table.len() as i64)),
                _ => Err(wrong_receiver(type_name, "len")),
            }
        }
        _ => Err(wrong_receiver(type_name, "len")),
    }
}

fn call_clear(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_CLEAR;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    match receiver {
        Value::Object(gc) => {
            let mut obj = gc.borrow_mut();
            match &mut *obj {
                Object::Array(arr) => {
                    arr.clear();
                    Ok(Value::Null)
                }
                Object::Map(map) => {
                    map.clear();
                    Ok(Value::Null)
                }
                Object::Table(table) => {
                    table.clear();
                    Ok(Value::Null)
                }
                _ => Err(wrong_receiver(type_name, "clear")),
            }
        }
        _ => Err(wrong_receiver(type_name, "clear")),
    }
}

fn call_push(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_PUSH;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    match receiver {
        Value::Object(gc) => {
            let mut obj = gc.borrow_mut();
            match &mut *obj {
                Object::Array(arr) => {
                    arr.push(args[0].clone());
                    Ok(Value::Null)
                }
                Object::Table(table) => {
                    table.push_array(args[0].clone());
                    Ok(Value::Null)
                }
                _ => Err(wrong_receiver(type_name, "push")),
            }
        }
        _ => Err(wrong_receiver(type_name, "push")),
    }
}

fn call_pop(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_POP;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    match receiver {
        Value::Object(gc) => {
            let mut obj = gc.borrow_mut();
            match &mut *obj {
                Object::Array(arr) => Ok(arr.pop().unwrap_or(Value::Null)),
                Object::Table(table) => Ok(table.pop_array()),
                _ => Err(wrong_receiver(type_name, "pop")),
            }
        }
        _ => Err(wrong_receiver(type_name, "pop")),
    }
}

fn call_remove(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_REMOVE;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    match receiver {
        Value::Object(gc) => {
            let mut obj = gc.borrow_mut();
            match &mut *obj {
                Object::Array(arr) => {
                    let idx = args[0].as_int().ok_or_else(|| {
                        RuntimeError::invalid_argument::<i64>(
                            0,
                            format!("cannot remove with {:?}", args[0]),
                        )
                    })?;
                    if idx >= 0 && (idx as usize) < arr.len() {
                        Ok(arr.remove(idx as usize).unwrap_or(Value::Null))
                    } else {
                        Err(RuntimeError::IndexOutOfBounds {
                            index: idx,
                            length: arr.len() as i64,
                        })
                    }
                }
                Object::Map(map) => {
                    let key = args[0]
                        .as_string()
                        .ok_or_else(|| RuntimeError::invalid_argument::<String>(0, &args[0]))?;
                    Ok(map.remove(key.as_ref()).unwrap_or(Value::Null))
                }
                Object::Table(table) => table.remove(&args[0]),
                _ => Err(wrong_receiver(type_name, "remove")),
            }
        }
        _ => Err(wrong_receiver(type_name, "remove")),
    }
}

fn call_get(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_GET;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    match receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Map(map) => {
                    let key = args[0]
                        .as_string()
                        .ok_or_else(|| RuntimeError::invalid_argument::<String>(0, &args[0]))?;
                    Ok(map.get(key.as_ref()).unwrap_or(Value::Null))
                }
                Object::Table(table) => table.get(&args[0]),
                _ => Err(wrong_receiver(type_name, "get")),
            }
        }
        _ => Err(wrong_receiver(type_name, "get")),
    }
}

fn call_set(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_SET;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    match receiver {
        Value::Object(gc) => {
            let mut obj = gc.borrow_mut();
            match &mut *obj {
                Object::Map(map) => {
                    let key = args[0]
                        .as_string()
                        .ok_or_else(|| RuntimeError::invalid_argument::<String>(0, &args[0]))?;
                    map.set(key.to_string(), args[1].clone());
                    Ok(Value::Null)
                }
                Object::Table(table) => {
                    table.set(&args[0], args[1].clone())?;
                    Ok(Value::Null)
                }
                _ => Err(wrong_receiver(type_name, "set")),
            }
        }
        _ => Err(wrong_receiver(type_name, "set")),
    }
}

fn call_has(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_HAS;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    match receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Map(map) => {
                    let key = args[0]
                        .as_string()
                        .ok_or_else(|| RuntimeError::invalid_argument::<String>(0, &args[0]))?;
                    Ok(Value::Bool(map.contains_key(key.as_ref())))
                }
                Object::Table(table) => table.contains(&args[0]).map(Value::Bool),
                _ => Err(wrong_receiver(type_name, "has")),
            }
        }
        _ => Err(wrong_receiver(type_name, "has")),
    }
}

fn call_to_uppercase(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_TO_UPPERCASE;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    string_text(&receiver, |text| {
        Value::String(Arc::from(text.to_uppercase()))
    })
    .ok_or_else(|| wrong_receiver(type_name, "to_uppercase"))
}

fn call_to_lowercase(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_TO_LOWERCASE;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    string_text(&receiver, |text| {
        Value::String(Arc::from(text.to_lowercase()))
    })
    .ok_or_else(|| wrong_receiver(type_name, "to_lowercase"))
}

fn call_starts_with(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_STARTS_WITH;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let prefix = args[0]
        .as_string()
        .ok_or_else(|| RuntimeError::invalid_argument::<String>(0, &args[0]))?;
    string_text(&receiver, |text| {
        Value::Bool(text.starts_with(prefix.as_ref()))
    })
    .ok_or_else(|| wrong_receiver(type_name, "starts_with"))
}

fn call_ends_with(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_ENDS_WITH;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let suffix = args[0]
        .as_string()
        .ok_or_else(|| RuntimeError::invalid_argument::<String>(0, &args[0]))?;
    string_text(&receiver, |text| {
        Value::Bool(text.ends_with(suffix.as_ref()))
    })
    .ok_or_else(|| wrong_receiver(type_name, "ends_with"))
}

fn call_contains(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_CONTAINS;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let substr = args[0]
        .as_string()
        .ok_or_else(|| RuntimeError::invalid_argument::<String>(0, &args[0]))?;
    string_text(&receiver, |text| {
        Value::Bool(text.contains(substr.as_ref()))
    })
    .ok_or_else(|| wrong_receiver(type_name, "contains"))
}

fn call_replace(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_REPLACE;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let old = args[0]
        .as_string()
        .ok_or_else(|| RuntimeError::invalid_argument::<String>(0, &args[0]))?;
    let new = args[1]
        .as_string()
        .ok_or_else(|| RuntimeError::invalid_argument::<String>(1, &args[1]))?;
    string_text(&receiver, |text| {
        Value::String(Arc::from(text.replace(old.as_ref(), new.as_ref())))
    })
    .ok_or_else(|| wrong_receiver(type_name, "replace"))
}

fn call_split(
    vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_SPLIT;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let delim = args[0]
        .as_string()
        .ok_or_else(|| RuntimeError::invalid_argument::<String>(0, &args[0]))?;
    string_text(&receiver, |text| {
        let parts = text
            .split(delim.as_ref())
            .map(|part| Value::from(part.to_string()))
            .collect();
        vm.new_array(parts)
    })
    .ok_or_else(|| wrong_receiver(type_name, "split"))
}

fn call_trim(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_TRIM;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    string_text(&receiver, |text| Value::String(Arc::from(text.trim())))
        .ok_or_else(|| wrong_receiver(type_name, "trim"))
}

fn call_trim_start(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_TRIM_START;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    string_text(&receiver, |text| {
        Value::String(Arc::from(text.trim_start()))
    })
    .ok_or_else(|| wrong_receiver(type_name, "trim_start"))
}

fn call_trim_end(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_TRIM_END;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    string_text(&receiver, |text| Value::String(Arc::from(text.trim_end())))
        .ok_or_else(|| wrong_receiver(type_name, "trim_end"))
}

fn call_chars(
    vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_CHARS;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    string_text(&receiver, |text| {
        let chars = text.chars().map(Value::Char).collect();
        vm.new_array(chars)
    })
    .ok_or_else(|| wrong_receiver(type_name, "chars"))
}

// ---------------------------------------------------------------------------
// 静态 spec
// ---------------------------------------------------------------------------

static SPEC_LEN: NativeSpec = NativeSpec::function("len", call_len as NativeCall, 0);
static SPEC_CLEAR: NativeSpec = NativeSpec::function("clear", call_clear as NativeCall, 0);
static SPEC_PUSH: NativeSpec = NativeSpec::function("push", call_push as NativeCall, 1);
static SPEC_POP: NativeSpec = NativeSpec::function("pop", call_pop as NativeCall, 0);
static SPEC_REMOVE: NativeSpec = NativeSpec::function("remove", call_remove as NativeCall, 1);
static SPEC_GET: NativeSpec = NativeSpec::function("get", call_get as NativeCall, 1);
static SPEC_SET: NativeSpec = NativeSpec::function("set", call_set as NativeCall, 2);
static SPEC_HAS: NativeSpec = NativeSpec::function("has", call_has as NativeCall, 1);
static SPEC_TO_UPPERCASE: NativeSpec =
    NativeSpec::function("to_uppercase", call_to_uppercase as NativeCall, 0);
static SPEC_TO_LOWERCASE: NativeSpec =
    NativeSpec::function("to_lowercase", call_to_lowercase as NativeCall, 0);
static SPEC_STARTS_WITH: NativeSpec =
    NativeSpec::function("starts_with", call_starts_with as NativeCall, 1);
static SPEC_ENDS_WITH: NativeSpec =
    NativeSpec::function("ends_with", call_ends_with as NativeCall, 1);
static SPEC_CONTAINS: NativeSpec = NativeSpec::function("contains", call_contains as NativeCall, 1);
static SPEC_REPLACE: NativeSpec = NativeSpec::function("replace", call_replace as NativeCall, 2);
static SPEC_SPLIT: NativeSpec = NativeSpec::function("split", call_split as NativeCall, 1);
static SPEC_TRIM: NativeSpec = NativeSpec::function("trim", call_trim as NativeCall, 0);
static SPEC_TRIM_START: NativeSpec =
    NativeSpec::function("trim_start", call_trim_start as NativeCall, 0);
static SPEC_TRIM_END: NativeSpec = NativeSpec::function("trim_end", call_trim_end as NativeCall, 0);
static SPEC_CHARS: NativeSpec = NativeSpec::function("chars", call_chars as NativeCall, 0);
