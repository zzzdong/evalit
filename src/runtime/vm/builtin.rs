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
//!
//! 新增方法参考 Rust 标准库与现代脚本语言：字符串的 `char_at`/`repeat`/`slice`,
//! 数组的 `map`/`filter`/`reduce`/`sort`, 数字的 `to_fixed`/`is_integer` 等。

use std::cmp::Ordering;
use std::sync::Arc;

use crate::{
    RuntimeError,
    bytecode::Module,
    runtime::{VM, Value, object::Object},
};

use super::native::{NativeCall, NativeSpec};
use super::root::Root;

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
    // ---- 新增：字符串方法 ----
    CharAt,
    CharCodeAt,
    PadStart,
    PadEnd,
    Slice,
    Substring,
    IndexOf,
    LastIndexOf,
    Includes,
    ReplaceAll,
    ToString,
    // ---- 新增：数组方法 ----
    Join,
    Concat,
    Find,
    FindIndex,
    Filter,
    Map,
    ForEach,
    Reverse,
    Sort,
    Shift,
    Unshift,
    Splice,
    Fill,
    Every,
    Some,
    Reduce,
    Entries,
    Keys,
    Values,
    // ---- 新增：数字方法 ----
    ToFixed,
    ToExponential,
    ToPrecision,
    IsInteger,
    IsFinite,
    IsNan,
    IsSafeInteger,
    Sign,
    // ---- 新增：映射/表方法 ----
    Merge,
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
    // ---- 新增：字符串方法 ----
    BuiltinMethodEntry {
        method: BuiltinMethod::CharAt,
        name: "char_at",
        spec: &SPEC_CHAR_AT,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::CharCodeAt,
        name: "char_code_at",
        spec: &SPEC_CHAR_CODE_AT,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::PadStart,
        name: "pad_start",
        spec: &SPEC_PAD_START,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::PadEnd,
        name: "pad_end",
        spec: &SPEC_PAD_END,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Slice,
        name: "slice",
        spec: &SPEC_SLICE,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Substring,
        name: "substring",
        spec: &SPEC_SUBSTRING,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::IndexOf,
        name: "index_of",
        spec: &SPEC_INDEX_OF,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::LastIndexOf,
        name: "last_index_of",
        spec: &SPEC_LAST_INDEX_OF,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Includes,
        name: "includes",
        spec: &SPEC_INCLUDES,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::ReplaceAll,
        name: "replace_all",
        spec: &SPEC_REPLACE_ALL,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::ToString,
        name: "to_string",
        spec: &SPEC_TO_STRING_METHOD,
    },
    // ---- 新增：数组方法 ----
    BuiltinMethodEntry {
        method: BuiltinMethod::Join,
        name: "join",
        spec: &SPEC_JOIN,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Concat,
        name: "concat",
        spec: &SPEC_CONCAT,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Find,
        name: "find",
        spec: &SPEC_FIND,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::FindIndex,
        name: "find_index",
        spec: &SPEC_FIND_INDEX,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Filter,
        name: "filter",
        spec: &SPEC_FILTER,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Map,
        name: "map",
        spec: &SPEC_MAP,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::ForEach,
        name: "for_each",
        spec: &SPEC_FOR_EACH,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Reverse,
        name: "reverse",
        spec: &SPEC_REVERSE,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Sort,
        name: "sort",
        spec: &SPEC_SORT,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Shift,
        name: "shift",
        spec: &SPEC_SHIFT,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Unshift,
        name: "unshift",
        spec: &SPEC_UNSHIFT,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Splice,
        name: "splice",
        spec: &SPEC_SPLICE,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Fill,
        name: "fill",
        spec: &SPEC_FILL,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Every,
        name: "every",
        spec: &SPEC_EVERY,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Some,
        name: "some",
        spec: &SPEC_SOME,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Reduce,
        name: "reduce",
        spec: &SPEC_REDUCE,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Entries,
        name: "entries",
        spec: &SPEC_ENTRIES,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Keys,
        name: "keys",
        spec: &SPEC_KEYS,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Values,
        name: "values",
        spec: &SPEC_VALUES,
    },
    // ---- 新增：数字方法 ----
    BuiltinMethodEntry {
        method: BuiltinMethod::ToFixed,
        name: "to_fixed",
        spec: &SPEC_TO_FIXED,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::ToExponential,
        name: "to_exponential",
        spec: &SPEC_TO_EXPONENTIAL,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::ToPrecision,
        name: "to_precision",
        spec: &SPEC_TO_PRECISION,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::IsInteger,
        name: "is_integer",
        spec: &SPEC_IS_INTEGER,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::IsFinite,
        name: "is_finite",
        spec: &SPEC_IS_FINITE,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::IsNan,
        name: "is_nan",
        spec: &SPEC_IS_NAN,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::IsSafeInteger,
        name: "is_safe_integer",
        spec: &SPEC_IS_SAFE_INTEGER,
    },
    BuiltinMethodEntry {
        method: BuiltinMethod::Sign,
        name: "sign",
        spec: &SPEC_SIGN,
    },
    // ---- 新增：映射/表方法 ----
    BuiltinMethodEntry {
        method: BuiltinMethod::Merge,
        name: "merge",
        spec: &SPEC_MERGE,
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

// ===========================================================================
// 新增方法实现（参考 Rust 标准库）
// ===========================================================================

// ---- 字符串方法 ----

fn call_char_at(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_CHAR_AT;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let idx = args[0]
        .as_int()
        .ok_or_else(|| RuntimeError::invalid_argument::<i64>(0, &args[0]))?;
    string_text(&receiver, |text| {
        let chars: Vec<char> = text.chars().collect();
        if idx >= 0 && (idx as usize) < chars.len() {
            Value::Char(chars[idx as usize])
        } else {
            Value::Null
        }
    })
    .ok_or_else(|| wrong_receiver(type_name, "char_at"))
}

fn call_char_code_at(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_CHAR_CODE_AT;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let idx = args[0]
        .as_int()
        .ok_or_else(|| RuntimeError::invalid_argument::<i64>(0, &args[0]))?;
    string_text(&receiver, |text| {
        let chars: Vec<char> = text.chars().collect();
        if idx >= 0 && (idx as usize) < chars.len() {
            Value::Int(chars[idx as usize] as i64)
        } else {
            Value::Null
        }
    })
    .ok_or_else(|| wrong_receiver(type_name, "char_code_at"))
}

fn call_pad_start(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_PAD_START;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let target_len = args[0]
        .as_int()
        .ok_or_else(|| RuntimeError::invalid_argument::<i64>(0, &args[0]))?;
    let pad = args
        .get(1)
        .and_then(|v| v.as_string())
        .map(|s| s.as_ref().to_string())
        .unwrap_or_else(|| " ".to_string());
    string_text(&receiver, |text| pad_text(text, target_len, &pad, true))
        .ok_or_else(|| wrong_receiver(type_name, "pad_start"))?
        .map(|text| Value::String(Arc::from(text)))
}

fn call_pad_end(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_PAD_END;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let target_len = args[0]
        .as_int()
        .ok_or_else(|| RuntimeError::invalid_argument::<i64>(0, &args[0]))?;
    let pad = args
        .get(1)
        .and_then(|v| v.as_string())
        .map(|s| s.as_ref().to_string())
        .unwrap_or_else(|| " ".to_string());
    string_text(&receiver, |text| pad_text(text, target_len, &pad, false))
        .ok_or_else(|| wrong_receiver(type_name, "pad_end"))?
        .map(|text| Value::String(Arc::from(text)))
}

const MAX_PAD_TARGET_CHARS: usize = 1_000_000;

/// 按字符数补齐字符串；负长度、空填充串与超长目标返回错误而不是 panic/OOM。
fn pad_text(text: &str, target_len: i64, pad: &str, start: bool) -> Result<String, RuntimeError> {
    let target_len = usize::try_from(target_len).map_err(|_| {
        RuntimeError::invalid_operation(
            crate::bytecode::OperateKind::Call,
            "pad target length must be non-negative",
        )
    })?;
    if target_len > MAX_PAD_TARGET_CHARS {
        return Err(RuntimeError::RangeError(format!(
            "pad target length {target_len} exceeds limit {MAX_PAD_TARGET_CHARS}"
        )));
    }
    if pad.is_empty() {
        return Err(RuntimeError::invalid_operation(
            crate::bytecode::OperateKind::Call,
            "pad string must not be empty",
        ));
    }

    let current_len = text.chars().count();
    if current_len >= target_len {
        return Ok(text.to_string());
    }
    let need = target_len - current_len;
    let mut padding = String::new();
    for ch in pad.chars().cycle().take(need) {
        padding.push(ch);
    }
    if start {
        Ok(format!("{padding}{text}"))
    } else {
        Ok(format!("{text}{padding}"))
    }
}

fn call_slice(
    vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_SLICE;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let begin = args[0]
        .as_int()
        .ok_or_else(|| RuntimeError::invalid_argument::<i64>(0, &args[0]))?;
    let end = args.get(1).and_then(|v| v.as_int());

    // 字符串 slice
    if let Some(text) = string_text(&receiver, |t| t.to_string()) {
        let chars: Vec<char> = text.chars().collect();
        let len = chars.len() as i64;
        let start = if begin < 0 {
            (len + begin).max(0)
        } else {
            begin.min(len)
        } as usize;
        let end_idx = match end {
            Some(e) => {
                let e = if e < 0 { (len + e).max(0) } else { e.min(len) };
                e as usize
            }
            None => chars.len(),
        };
        if start >= end_idx {
            return Ok(Value::String(Arc::from("")));
        }
        let sliced: String = chars[start..end_idx].iter().collect();
        return Ok(Value::String(Arc::from(sliced)));
    }

    // 数组 slice
    match receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => {
                    let len = arr.len() as i64;
                    let start = if begin < 0 {
                        (len + begin).max(0)
                    } else {
                        begin.min(len)
                    } as usize;
                    let end_idx = match end {
                        Some(e) => {
                            let e = if e < 0 { (len + e).max(0) } else { e.min(len) };
                            e as usize
                        }
                        None => len as usize,
                    };
                    let mut items = Vec::new();
                    if start < end_idx {
                        for i in start..end_idx {
                            items.push(arr.as_slice().get(i).cloned().unwrap_or(Value::Null));
                        }
                    }
                    Ok(vm.new_array(items))
                }
                _ => Err(wrong_receiver(type_name, "Array or String")),
            }
        }
        _ => Err(wrong_receiver(type_name, "Array or String")),
    }
}

fn call_substring(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_SUBSTRING;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let begin = args[0]
        .as_int()
        .ok_or_else(|| RuntimeError::invalid_argument::<i64>(0, &args[0]))?;
    let end = args.get(1).and_then(|v| v.as_int());

    string_text(&receiver, |text| {
        let chars: Vec<char> = text.chars().collect();
        let len = chars.len() as i64;
        let mut start = if begin < 0 { 0 } else { begin.min(len) };
        let mut end_idx = match end {
            Some(e) => {
                if e < 0 {
                    0
                } else {
                    e.min(len)
                }
            }
            None => len,
        };
        if start > end_idx {
            std::mem::swap(&mut start, &mut end_idx);
        }
        let sliced: String = chars[start as usize..end_idx as usize].iter().collect();
        Value::String(Arc::from(sliced))
    })
    .ok_or_else(|| wrong_receiver(type_name, "substring"))
}

fn call_index_of(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_INDEX_OF;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let search = args[0]
        .as_string()
        .ok_or_else(|| RuntimeError::invalid_argument::<String>(0, &args[0]))?;
    let from = args.get(1).and_then(|v| v.as_int()).unwrap_or(0);

    // 字符串 index_of
    if let Some(text) = string_text(&receiver, |t| t.to_string()) {
        let chars: Vec<char> = text.chars().collect();
        let search_chars: Vec<char> = search.as_ref().chars().collect();
        let from_idx = from.max(0) as usize;
        if from_idx >= chars.len() {
            return Ok(Value::Int(-1));
        }
        for i in from_idx..chars.len() {
            if i + search_chars.len() <= chars.len()
                && chars[i..i + search_chars.len()] == search_chars[..]
            {
                return Ok(Value::Int(i as i64));
            }
        }
        return Ok(Value::Int(-1));
    }

    // 数组 index_of（按字符串元素匹配）
    match receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => {
                    let from_idx = from.max(0) as usize;
                    if from_idx >= arr.len() {
                        return Ok(Value::Int(-1));
                    }
                    for i in from_idx..arr.len() {
                        if arr.as_slice()[i] == Value::String(Arc::from(search.as_ref())) {
                            return Ok(Value::Int(i as i64));
                        }
                    }
                    Ok(Value::Int(-1))
                }
                _ => Err(wrong_receiver(type_name, "Array or String")),
            }
        }
        _ => Err(wrong_receiver(type_name, "Array or String")),
    }
}

fn call_last_index_of(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_LAST_INDEX_OF;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let search = args[0]
        .as_string()
        .ok_or_else(|| RuntimeError::invalid_argument::<String>(0, &args[0]))?;
    let from = args.get(1).and_then(|v| v.as_int()).unwrap_or(-1);

    // 字符串 last_index_of
    if let Some(text) = string_text(&receiver, |t| t.to_string()) {
        let chars: Vec<char> = text.chars().collect();
        let search_chars: Vec<char> = search.as_ref().chars().collect();
        let len = chars.len();
        if len == 0 {
            return Ok(Value::Int(-1));
        }
        let mut from_idx = if from < 0 { len as i64 + from } else { from };
        from_idx = from_idx.min(len as i64 - 1).max(0);
        for i in (0..=from_idx as usize).rev() {
            if i + search_chars.len() <= len && chars[i..i + search_chars.len()] == search_chars[..]
            {
                return Ok(Value::Int(i as i64));
            }
        }
        return Ok(Value::Int(-1));
    }

    // 数组 last_index_of
    match receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => {
                    let len = arr.len();
                    if len == 0 {
                        return Ok(Value::Int(-1));
                    }
                    let mut from_idx = if from < 0 { len as i64 + from } else { from };
                    from_idx = from_idx.min(len as i64 - 1).max(0);
                    for i in (0..=from_idx as usize).rev() {
                        if arr.as_slice()[i] == Value::String(Arc::from(search.as_ref())) {
                            return Ok(Value::Int(i as i64));
                        }
                    }
                    Ok(Value::Int(-1))
                }
                _ => Err(wrong_receiver(type_name, "Array or String")),
            }
        }
        _ => Err(wrong_receiver(type_name, "Array or String")),
    }
}

fn call_includes(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_INCLUDES;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let search = args[0]
        .as_string()
        .ok_or_else(|| RuntimeError::invalid_argument::<String>(0, &args[0]))?;

    // 字符串 includes
    if let Some(text) = string_text(&receiver, |t| t.to_string()) {
        return Ok(Value::Bool(text.contains(search.as_ref())));
    }

    // 数组 includes（按字符串元素匹配）
    match receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => {
                    for elem in arr.as_slice() {
                        if elem == &Value::String(Arc::from(search.as_ref())) {
                            return Ok(Value::Bool(true));
                        }
                    }
                    Ok(Value::Bool(false))
                }
                _ => Err(wrong_receiver(type_name, "Array or String")),
            }
        }
        _ => Err(wrong_receiver(type_name, "Array or String")),
    }
}

fn call_replace_all(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_REPLACE_ALL;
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
    .ok_or_else(|| wrong_receiver(type_name, "replace_all"))
}

fn call_to_string_method(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_TO_STRING_METHOD;
    check_arity(spec, args)?;
    match &receiver {
        Value::String(_) => Ok(receiver.clone()),
        Value::Char(c) => Ok(Value::String(Arc::from(c.to_string()))),
        Value::Null => Ok(Value::String(Arc::from("null"))),
        Value::Bool(b) => Ok(Value::String(Arc::from(b.to_string()))),
        Value::Int(i) => Ok(Value::String(Arc::from(i.to_string()))),
        Value::Float(f) => Ok(Value::String(Arc::from(f.to_string()))),
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::String(text) => Ok(Value::String(Arc::from(text.as_str()))),
                Object::Function(_) | Object::NativeFunction(_) => {
                    Ok(Value::String(Arc::from("<function>")))
                }
                other => Ok(Value::String(Arc::from(format!("{other}")))),
            }
        }
        Value::HostAwaitable(_) => Ok(Value::String(Arc::from("<awaitable>"))),
    }
}

// ---- 数组方法 ----

fn call_join(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_JOIN;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let sep = args
        .first()
        .and_then(|v| v.as_string())
        .map(|s| s.as_ref().to_string())
        .unwrap_or_else(|| ",".to_string());

    match receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => {
                    let parts: Vec<String> = arr
                        .as_slice()
                        .iter()
                        .map(|v| match v {
                            Value::String(s) => s.as_ref().to_string(),
                            Value::Null => "null".to_string(),
                            Value::Bool(b) => b.to_string(),
                            Value::Int(i) => i.to_string(),
                            Value::Float(f) => f.to_string(),
                            Value::Char(c) => c.to_string(),
                            Value::Object(_) => format!("{v}"),
                            Value::HostAwaitable(_) => "<awaitable>".to_string(),
                        })
                        .collect();
                    Ok(Value::String(Arc::from(parts.join(sep.as_str()))))
                }
                _ => Err(wrong_receiver(type_name, "Array")),
            }
        }
        _ => Err(wrong_receiver(type_name, "Array")),
    }
}

fn call_concat(
    vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_CONCAT;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);

    // 将 receiver 钉为 GC 根
    let _receiver_root = vm.root(&receiver);

    let mut items: Vec<Value> = match &receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => arr.as_slice().to_vec(),
                _ => return Err(wrong_receiver(type_name, "Array")),
            }
        }
        _ => return Err(wrong_receiver(type_name, "Array")),
    };

    for arg in args {
        match arg {
            Value::Object(gc) => {
                let obj = gc.borrow();
                match &*obj {
                    Object::Array(arr) => items.extend_from_slice(arr.as_slice()),
                    _ => items.push(arg.clone()),
                }
            }
            _ => items.push(arg.clone()),
        }
    }

    // 先创建空数组并压栈作为 GC 根，避免在填充过程中被回收
    let result = vm.new_array(Vec::new());
    vm.state.push(result.clone())?;
    let result_obj = result.as_object().unwrap();
    let mut borrowed = result_obj.borrow_mut();
    if let Object::Array(arr) = &mut *borrowed {
        for v in items {
            arr.push(v);
        }
    }
    drop(borrowed);
    let _ = vm.state.pop();
    Ok(result)
}

/// 把数组回调期间需要保活的快照元素与回调对象钉成 GC 根。
///
/// `vm.call_value` 可能触发 GC；回调里可以清空接收者，因此快照元素不能只靠
/// “接收者还活着”来保活——`for x in a { a.clear(); }` 与高阶方法同理会 UAF。
fn root_callback_operands(vm: &VM, predicate: &Value, elements: &[Value]) -> Vec<Root> {
    let mut roots = Vec::new();
    if let Some(root) = vm.root_named("callback-predicate", predicate) {
        roots.push(root);
    }
    for element in elements {
        if let Some(root) = vm.root_named("callback-element", element) {
            roots.push(root);
        }
    }
    roots
}

fn call_find(
    vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_FIND;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let predicate = args
        .first()
        .cloned()
        .ok_or_else(|| RuntimeError::invalid_argument_count(1, 0))?;

    let elements = match &receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => arr.as_slice().to_vec(),
                _ => return Err(wrong_receiver(type_name, "Array")),
            }
        }
        _ => return Err(wrong_receiver(type_name, "Array")),
    };

    // 将 receiver 钉为 GC 根，避免 vm.call_value 触发 GC 时回收
    let _receiver_root = vm.root(&receiver);
    let _callback_roots = root_callback_operands(vm, &predicate, &elements);
    for (i, elem) in elements.iter().enumerate() {
        let result = vm.call_callback(predicate.clone(), &[elem.clone(), Value::Int(i as i64)])?;
        if result.is_truthy() {
            return Ok(elem.clone());
        }
    }
    Ok(Value::Null)
}

fn call_find_index(
    vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_FIND_INDEX;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let predicate = args
        .first()
        .cloned()
        .ok_or_else(|| RuntimeError::invalid_argument_count(1, 0))?;

    let elements = match &receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => arr.as_slice().to_vec(),
                _ => return Err(wrong_receiver(type_name, "Array")),
            }
        }
        _ => return Err(wrong_receiver(type_name, "Array")),
    };

    // 将 receiver 钉为 GC 根
    let _receiver_root = vm.root(&receiver);
    let _callback_roots = root_callback_operands(vm, &predicate, &elements);
    for (i, elem) in elements.iter().enumerate() {
        let result = vm.call_callback(predicate.clone(), &[elem.clone(), Value::Int(i as i64)])?;
        if result.is_truthy() {
            return Ok(Value::Int(i as i64));
        }
    }
    Ok(Value::Int(-1))
}

fn call_filter(
    vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_FILTER;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let predicate = args
        .first()
        .cloned()
        .ok_or_else(|| RuntimeError::invalid_argument_count(1, 0))?;

    let elements = match &receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => arr.as_slice().to_vec(),
                _ => return Err(wrong_receiver(type_name, "Array")),
            }
        }
        _ => return Err(wrong_receiver(type_name, "Array")),
    };

    // 将 receiver 和结果数组钉为 GC 根，避免 vm.call_value 触发 GC 时回收
    let _receiver_root = vm.root(&receiver);
    let _callback_roots = root_callback_operands(vm, &predicate, &elements);
    let result = vm.new_array(Vec::new());
    let _result_root = vm.root(&result);

    // 先确定哪些元素保留（在可变借用之外调用 vm.call_value，避免与 GC 追踪冲突）
    let mut keep_indices = Vec::new();
    for (i, elem) in elements.iter().enumerate() {
        let r = vm.call_callback(predicate.clone(), &[elem.clone(), Value::Int(i as i64)])?;
        if r.is_truthy() {
            keep_indices.push(i);
        }
    }

    // 填充结果数组（此时不再调用 vm.call_value，可安全独占借用）
    let result_obj = result.as_object().unwrap();
    let mut borrowed = result_obj.borrow_mut();
    if let Object::Array(arr) = &mut *borrowed {
        for &i in &keep_indices {
            arr.push(elements[i].clone());
        }
    }
    drop(borrowed);
    Ok(result)
}

fn call_map(
    vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_MAP;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let predicate = args
        .first()
        .cloned()
        .ok_or_else(|| RuntimeError::invalid_argument_count(1, 0))?;

    let elements = match &receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => arr.as_slice().to_vec(),
                _ => return Err(wrong_receiver(type_name, "Array")),
            }
        }
        _ => return Err(wrong_receiver(type_name, "Array")),
    };

    // 将 receiver 和结果数组钉为 GC 根
    let _receiver_root = vm.root(&receiver);
    let _callback_roots = root_callback_operands(vm, &predicate, &elements);
    let result = vm.new_array(Vec::new());
    let _result_root = vm.root(&result);

    // 先计算映射结果，每个中间结果都通过 vm.root() 钉住，并在 roots 列表中
    // 保留直到数组填充完成，避免在 vm.call_value 触发 GC 时被回收。
    let mut mapped = Vec::new();
    let mut roots: Vec<Root> = Vec::new();
    for (i, elem) in elements.iter().enumerate() {
        let r = vm.call_callback(predicate.clone(), &[elem.clone(), Value::Int(i as i64)])?;
        if let Some(r_root) = vm.root(&r) {
            roots.push(r_root);
        }
        mapped.push(r);
    }

    // 填充结果数组（此时不再调用 vm.call_value，可安全独占借用）
    let result_obj = result.as_object().unwrap();
    let mut borrowed = result_obj.borrow_mut();
    if let Object::Array(arr) = &mut *borrowed {
        for v in mapped {
            arr.push(v);
        }
    }
    drop(borrowed);
    Ok(result)
}

fn call_for_each(
    vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_FOR_EACH;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let predicate = args
        .first()
        .cloned()
        .ok_or_else(|| RuntimeError::invalid_argument_count(1, 0))?;

    let elements = match &receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => arr.as_slice().to_vec(),
                _ => return Err(wrong_receiver(type_name, "Array")),
            }
        }
        _ => return Err(wrong_receiver(type_name, "Array")),
    };

    // 将 receiver 钉为 GC 根
    let _receiver_root = vm.root(&receiver);
    let _callback_roots = root_callback_operands(vm, &predicate, &elements);
    for (i, elem) in elements.iter().enumerate() {
        vm.call_callback(predicate.clone(), &[elem.clone(), Value::Int(i as i64)])?;
    }
    Ok(Value::Null)
}

fn call_reverse(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_REVERSE;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);

    match receiver {
        Value::Object(gc) => {
            let mut obj = gc.borrow_mut();
            match &mut *obj {
                Object::Array(arr) => {
                    arr.reverse();
                    Ok(Value::Null)
                }
                _ => Err(wrong_receiver(type_name, "Array")),
            }
        }
        _ => Err(wrong_receiver(type_name, "Array")),
    }
}

fn call_sort(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_SORT;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);

    match receiver {
        Value::Object(gc) => {
            let mut obj = gc.borrow_mut();
            match &mut *obj {
                Object::Array(arr) => {
                    arr.sort_by(value_cmp);
                    Ok(Value::Null)
                }
                _ => Err(wrong_receiver(type_name, "Array")),
            }
        }
        _ => Err(wrong_receiver(type_name, "Array")),
    }
}

/// 简单的值比较，用于 sort。
fn value_cmp(a: &Value, b: &Value) -> Ordering {
    match (a, b) {
        (Value::Int(x), Value::Int(y)) => x.cmp(y),
        (Value::Int(x), Value::Float(y)) => (*x as f64).partial_cmp(y).unwrap_or(Ordering::Less),
        (Value::Float(x), Value::Int(y)) => {
            x.partial_cmp(&(*y as f64)).unwrap_or(Ordering::Greater)
        }
        (Value::Float(x), Value::Float(y)) => x.partial_cmp(y).unwrap_or(Ordering::Equal),
        (Value::String(x), Value::String(y)) => x.as_ref().cmp(y.as_ref()),
        (Value::Bool(x), Value::Bool(y)) => x.cmp(y),
        (Value::Null, Value::Null) => Ordering::Equal,
        _ => Ordering::Equal,
    }
}

fn call_shift(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_SHIFT;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);

    match receiver {
        Value::Object(gc) => {
            let mut obj = gc.borrow_mut();
            match &mut *obj {
                Object::Array(arr) => Ok(arr.remove(0).unwrap_or(Value::Null)),
                _ => Err(wrong_receiver(type_name, "Array")),
            }
        }
        _ => Err(wrong_receiver(type_name, "Array")),
    }
}

fn call_unshift(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_UNSHIFT;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);

    match receiver {
        Value::Object(gc) => {
            let mut obj = gc.borrow_mut();
            match &mut *obj {
                Object::Array(arr) => {
                    for arg in args.iter().rev() {
                        arr.insert(0, arg.clone());
                    }
                    Ok(Value::Int(arr.len() as i64))
                }
                _ => Err(wrong_receiver(type_name, "Array")),
            }
        }
        _ => Err(wrong_receiver(type_name, "Array")),
    }
}

fn call_splice(
    vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    // start 是必需的，delete_count 和 items 是可选的
    if args.is_empty() {
        return Err(RuntimeError::invalid_argument_count(1, 0));
    }
    let type_name = receiver_type(&receiver);

    match receiver {
        Value::Object(gc) => {
            let removed = {
                let mut obj = gc.borrow_mut();
                match &mut *obj {
                    Object::Array(arr) => {
                        let start = args[0]
                            .as_int()
                            .ok_or_else(|| RuntimeError::invalid_argument::<i64>(0, &args[0]))?;
                        let len = arr.len() as i64;
                        let start_idx = if start < 0 {
                            (len + start).max(0)
                        } else {
                            start.min(len)
                        } as usize;

                        let delete_count = args
                            .get(1)
                            .and_then(|v| v.as_int())
                            .unwrap_or(len - start_idx as i64);
                        let mut delete_count = if delete_count < 0 {
                            0
                        } else {
                            delete_count as usize
                        };
                        if start_idx + delete_count > arr.len() {
                            delete_count = arr.len() - start_idx;
                        }

                        // 移除并收集被删除的元素
                        let mut removed = Vec::new();
                        for _ in 0..delete_count {
                            if start_idx < arr.len() {
                                removed.push(arr.remove(start_idx).unwrap_or(Value::Null));
                            }
                        }

                        // 插入新元素
                        for (i, arg) in args.iter().enumerate().skip(2) {
                            arr.insert(start_idx + i - 2, arg.clone());
                        }

                        removed
                    }
                    _ => return Err(wrong_receiver(type_name, "Array")),
                }
            };
            Ok(vm.new_array(removed))
        }
        _ => Err(wrong_receiver(type_name, "Array")),
    }
}

fn call_fill(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_FILL;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let value = args[0].clone();
    let start = args.get(1).and_then(|v| v.as_int()).unwrap_or(0);
    let end = args.get(2).and_then(|v| v.as_int());

    match receiver {
        Value::Object(gc) => {
            let mut obj = gc.borrow_mut();
            match &mut *obj {
                Object::Array(arr) => {
                    let len = arr.len() as i64;
                    let start_idx = if start < 0 {
                        (len + start).max(0)
                    } else {
                        start.min(len)
                    } as usize;
                    let end_idx = match end {
                        Some(e) => {
                            let e = if e < 0 { (len + e).max(0) } else { e.min(len) };
                            e as usize
                        }
                        None => len as usize,
                    };
                    let slice = arr.as_mut_slice();
                    for i in start_idx..end_idx {
                        if i < slice.len() {
                            slice[i] = value.clone();
                        }
                    }
                    Ok(Value::Null)
                }
                _ => Err(wrong_receiver(type_name, "Array")),
            }
        }
        _ => Err(wrong_receiver(type_name, "Array")),
    }
}

fn call_every(
    vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_EVERY;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let predicate = args
        .first()
        .cloned()
        .ok_or_else(|| RuntimeError::invalid_argument_count(1, 0))?;

    let elements = match &receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => arr.as_slice().to_vec(),
                _ => return Err(wrong_receiver(type_name, "Array")),
            }
        }
        _ => return Err(wrong_receiver(type_name, "Array")),
    };

    if elements.is_empty() {
        return Ok(Value::Bool(true));
    }

    // 将 receiver 钉为 GC 根
    let _receiver_root = vm.root(&receiver);
    let _callback_roots = root_callback_operands(vm, &predicate, &elements);
    for (i, elem) in elements.iter().enumerate() {
        let result = vm.call_callback(predicate.clone(), &[elem.clone(), Value::Int(i as i64)])?;
        if !result.is_truthy() {
            return Ok(Value::Bool(false));
        }
    }
    Ok(Value::Bool(true))
}

fn call_some(
    vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_SOME;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let predicate = args
        .first()
        .cloned()
        .ok_or_else(|| RuntimeError::invalid_argument_count(1, 0))?;

    let elements = match &receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => arr.as_slice().to_vec(),
                _ => return Err(wrong_receiver(type_name, "Array")),
            }
        }
        _ => return Err(wrong_receiver(type_name, "Array")),
    };

    // 将 receiver 钉为 GC 根
    let _receiver_root = vm.root(&receiver);
    let _callback_roots = root_callback_operands(vm, &predicate, &elements);
    for (i, elem) in elements.iter().enumerate() {
        let result = vm.call_callback(predicate.clone(), &[elem.clone(), Value::Int(i as i64)])?;
        if result.is_truthy() {
            return Ok(Value::Bool(true));
        }
    }
    Ok(Value::Bool(false))
}

fn call_reduce(
    vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    if args.is_empty() {
        return Err(RuntimeError::invalid_argument_count(1, 0));
    }
    let type_name = receiver_type(&receiver);
    let predicate = args[0].clone();
    let initial = args.get(1).cloned();

    let elements = match &receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => arr.as_slice().to_vec(),
                _ => return Err(wrong_receiver(type_name, "Array")),
            }
        }
        _ => return Err(wrong_receiver(type_name, "Array")),
    };

    let mut acc = initial.clone().unwrap_or(Value::Null);
    let mut start_idx = 0;
    if initial.is_none() && !elements.is_empty() {
        acc = elements[0].clone();
        start_idx = 1;
    }

    // 将 receiver 钉为 GC 根；累加器也可能来自回调返回的对象，
    // 在下一次回调触发 GC 前必须一直钉住。
    let _receiver_root = vm.root(&receiver);
    let _callback_roots = root_callback_operands(vm, &predicate, &elements);
    let mut roots: Vec<Root> = Vec::new();
    if let Some(root) = vm.root(&acc) {
        roots.push(root);
    }
    for (i, elem) in elements.iter().enumerate().skip(start_idx) {
        acc = vm.call_callback(
            predicate.clone(),
            &[acc, elem.clone(), Value::Int(i as i64)],
        )?;
        if let Some(root) = vm.root(&acc) {
            roots.push(root);
        }
    }
    Ok(acc)
}

fn call_entries(
    vm: &mut VM,
    receiver: Value,
    _args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_ENTRIES;
    check_arity(spec, _args)?;
    match receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => {
                    let entries: Vec<Value> = arr
                        .as_slice()
                        .iter()
                        .enumerate()
                        .map(|(i, v)| vm.new_array(vec![Value::Int(i as i64), v.clone()]))
                        .collect();
                    Ok(vm.new_array(entries))
                }
                Object::Map(map) => {
                    let entries: Vec<Value> = map
                        .entries()
                        .map(|(k, v)| {
                            vm.new_array(vec![Value::String(Arc::from(k.as_str())), v.clone()])
                        })
                        .collect();
                    Ok(vm.new_array(entries))
                }
                Object::Table(table) => {
                    let entries: Vec<Value> = table
                        .value_entries()
                        .into_iter()
                        .map(|(k, v)| vm.new_array(vec![k, v]))
                        .collect();
                    Ok(vm.new_array(entries))
                }
                _ => Err(RuntimeError::MissingMethod {
                    object: receiver_type(&receiver).to_string(),
                    method: "entries".to_string(),
                }),
            }
        }
        _ => Err(RuntimeError::MissingMethod {
            object: receiver_type(&receiver).to_string(),
            method: "entries".to_string(),
        }),
    }
}

fn call_keys(
    vm: &mut VM,
    receiver: Value,
    _args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_KEYS;
    check_arity(spec, _args)?;
    match receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => {
                    let keys: Vec<Value> = (0..arr.len()).map(|i| Value::Int(i as i64)).collect();
                    Ok(vm.new_array(keys))
                }
                Object::Map(map) => {
                    let keys: Vec<Value> = map
                        .entries()
                        .map(|(k, _)| Value::String(Arc::from(k.as_str())))
                        .collect();
                    Ok(vm.new_array(keys))
                }
                Object::Table(table) => {
                    let keys = table.keys();
                    Ok(vm.new_array(keys))
                }
                _ => Err(RuntimeError::MissingMethod {
                    object: receiver_type(&receiver).to_string(),
                    method: "keys".to_string(),
                }),
            }
        }
        _ => Err(RuntimeError::MissingMethod {
            object: receiver_type(&receiver).to_string(),
            method: "keys".to_string(),
        }),
    }
}

fn call_values(
    vm: &mut VM,
    receiver: Value,
    _args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_VALUES;
    check_arity(spec, _args)?;
    match receiver {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Array(arr) => {
                    let values: Vec<Value> = arr.as_slice().to_vec();
                    Ok(vm.new_array(values))
                }
                Object::Map(map) => {
                    let values: Vec<Value> = map.entries().map(|(_, v)| v).collect();
                    Ok(vm.new_array(values))
                }
                Object::Table(table) => {
                    let entries = table.value_entries();
                    let values: Vec<Value> = entries.into_iter().map(|(_, v)| v).collect();
                    Ok(vm.new_array(values))
                }
                _ => Err(RuntimeError::MissingMethod {
                    object: receiver_type(&receiver).to_string(),
                    method: "values".to_string(),
                }),
            }
        }
        _ => Err(RuntimeError::MissingMethod {
            object: receiver_type(&receiver).to_string(),
            method: "values".to_string(),
        }),
    }
}

// ---- 数字方法 ----

fn call_to_fixed(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_TO_FIXED;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let fraction_digits = args[0]
        .as_int()
        .ok_or_else(|| RuntimeError::invalid_argument::<i64>(0, &args[0]))?;
    let fraction_digits = format_digits(fraction_digits)?;

    match receiver {
        Value::Int(i) => {
            let zeros = "0".repeat(fraction_digits);
            Ok(Value::String(Arc::from(format!("{i}.{zeros}"))))
        }
        Value::Float(f) => Ok(Value::String(Arc::from(format!(
            "{f:.fraction_digits$}",
            fraction_digits = fraction_digits
        )))),
        _ => Err(wrong_receiver(type_name, "Number")),
    }
}

fn call_to_exponential(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_TO_EXPONENTIAL;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let fraction_digits = args.first().and_then(|v| v.as_int()).unwrap_or(0);
    let fraction_digits = format_digits(fraction_digits)?;

    match receiver {
        Value::Int(i) => Ok(Value::String(Arc::from(format!(
            "{i:.fraction_digits$}e0",
            fraction_digits = fraction_digits
        )))),
        Value::Float(f) => Ok(Value::String(Arc::from(format!(
            "{f:.fraction_digits$}e",
            fraction_digits = fraction_digits
        )))),
        _ => Err(wrong_receiver(type_name, "Number")),
    }
}

fn call_to_precision(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_TO_PRECISION;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);
    let precision = args[0]
        .as_int()
        .ok_or_else(|| RuntimeError::invalid_argument::<i64>(0, &args[0]))?;
    let precision = format_digits(precision)?;

    match receiver {
        Value::Int(i) => Ok(Value::String(Arc::from(format!(
            "{i:.precision$}",
            precision = precision
        )))),
        Value::Float(f) => Ok(Value::String(Arc::from(format!(
            "{f:.precision$}",
            precision = precision
        )))),
        _ => Err(wrong_receiver(type_name, "Number")),
    }
}

fn format_digits(digits: i64) -> Result<usize, RuntimeError> {
    if !(0..=100).contains(&digits) {
        return Err(RuntimeError::invalid_operation(
            crate::bytecode::OperateKind::Call,
            format!("format precision must be within 0..=100, got {digits}"),
        ));
    }
    Ok(digits as usize)
}

fn call_is_integer(
    _vm: &mut VM,
    receiver: Value,
    _args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    Ok(Value::Bool(matches!(receiver, Value::Int(_))))
}

fn call_is_finite(
    _vm: &mut VM,
    receiver: Value,
    _args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    match receiver {
        Value::Int(_) => Ok(Value::Bool(true)),
        Value::Float(f) => Ok(Value::Bool(f.is_finite())),
        _ => Ok(Value::Bool(false)),
    }
}

fn call_is_nan(
    _vm: &mut VM,
    receiver: Value,
    _args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    match receiver {
        Value::Int(_) => Ok(Value::Bool(false)),
        Value::Float(f) => Ok(Value::Bool(f.is_nan())),
        _ => Ok(Value::Bool(false)),
    }
}

fn call_is_safe_integer(
    _vm: &mut VM,
    receiver: Value,
    _args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    match receiver {
        Value::Int(_) => Ok(Value::Bool(true)),
        Value::Float(f) => Ok(Value::Bool(
            f.is_finite() && f.fract() == 0.0 && f >= i64::MIN as f64 && f <= i64::MAX as f64,
        )),
        _ => Ok(Value::Bool(false)),
    }
}

fn call_sign(
    _vm: &mut VM,
    receiver: Value,
    _args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    match receiver {
        Value::Int(i) => Ok(Value::Int(i.signum())),
        Value::Float(f) => Ok(Value::Int(f.signum() as i64)),
        _ => Ok(Value::Int(0)),
    }
}

// ---- 映射/表方法 ----

fn call_merge(
    _vm: &mut VM,
    receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let spec = &SPEC_MERGE;
    check_arity(spec, args)?;
    let type_name = receiver_type(&receiver);

    match receiver {
        Value::Object(gc) => {
            let receiver_is_map = matches!(&*gc.borrow(), Object::Map(_));
            let receiver_is_table = matches!(&*gc.borrow(), Object::Table(_));
            if !receiver_is_map && !receiver_is_table {
                return Err(wrong_receiver(type_name, "Map or Table"));
            }

            // 先对参数做快照并结束所有共享借用，再修改接收者；这样
            // `m.merge(m)` 不会在 borrow_mut 期间再次 borrow。
            let other = args[0].as_object().ok_or_else(|| {
                wrong_receiver(type_name, if receiver_is_map { "Map" } else { "Table" })
            })?;
            let other_obj = other.borrow();
            if receiver_is_map {
                let entries: Vec<(String, Value)> = match &*other_obj {
                    Object::Map(map) => map.entries().collect(),
                    Object::Table(table) => table
                        .value_entries()
                        .into_iter()
                        .map(|(key, value)| {
                            let key = key.as_string().ok_or_else(|| {
                                RuntimeError::invalid_argument::<String>(
                                    0,
                                    format!("table key must be a string, got {}", key.type_name()),
                                )
                            })?;
                            Ok((key.as_ref().to_string(), value))
                        })
                        .collect::<Result<_, RuntimeError>>()?,
                    _ => return Err(wrong_receiver(type_name, "Map")),
                };
                drop(other_obj);
                let mut obj = gc.borrow_mut();
                if let Object::Map(map) = &mut *obj {
                    for (key, value) in entries {
                        map.set(key, value);
                    }
                }
            } else {
                let entries: Vec<(Value, Value)> = match &*other_obj {
                    Object::Table(table) => table.value_entries(),
                    Object::Map(map) => map
                        .entries()
                        .map(|(key, value)| (Value::String(Arc::from(key)), value))
                        .collect(),
                    _ => return Err(wrong_receiver(type_name, "Table")),
                };
                drop(other_obj);
                let mut obj = gc.borrow_mut();
                if let Object::Table(table) = &mut *obj {
                    for (key, value) in entries {
                        table.set(&key, value)?;
                    }
                }
            }
            Ok(Value::Null)
        }
        _ => Err(wrong_receiver(type_name, "Map or Table")),
    }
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

// ---- 新增方法的 spec ----

static SPEC_CHAR_AT: NativeSpec = NativeSpec::function("char_at", call_char_at as NativeCall, 1);
static SPEC_CHAR_CODE_AT: NativeSpec =
    NativeSpec::function("char_code_at", call_char_code_at as NativeCall, 1);
static SPEC_PAD_START: NativeSpec =
    NativeSpec::function("pad_start", call_pad_start as NativeCall, 0);
static SPEC_PAD_END: NativeSpec = NativeSpec::function("pad_end", call_pad_end as NativeCall, 0);
static SPEC_SLICE: NativeSpec = NativeSpec::function("slice", call_slice as NativeCall, 0);
static SPEC_SUBSTRING: NativeSpec =
    NativeSpec::function("substring", call_substring as NativeCall, 0);
static SPEC_INDEX_OF: NativeSpec = NativeSpec::function("index_of", call_index_of as NativeCall, 0);
static SPEC_LAST_INDEX_OF: NativeSpec =
    NativeSpec::function("last_index_of", call_last_index_of as NativeCall, 0);
static SPEC_INCLUDES: NativeSpec = NativeSpec::function("includes", call_includes as NativeCall, 1);
static SPEC_REPLACE_ALL: NativeSpec =
    NativeSpec::function("replace_all", call_replace_all as NativeCall, 2);
static SPEC_TO_STRING_METHOD: NativeSpec =
    NativeSpec::function("to_string", call_to_string_method as NativeCall, 0);

static SPEC_JOIN: NativeSpec = NativeSpec::function("join", call_join as NativeCall, 0);
static SPEC_CONCAT: NativeSpec = NativeSpec::function("concat", call_concat as NativeCall, 0);
static SPEC_FIND: NativeSpec = NativeSpec::function("find", call_find as NativeCall, 1);
static SPEC_FIND_INDEX: NativeSpec =
    NativeSpec::function("find_index", call_find_index as NativeCall, 1);
static SPEC_FILTER: NativeSpec = NativeSpec::function("filter", call_filter as NativeCall, 1);
static SPEC_MAP: NativeSpec = NativeSpec::function("map", call_map as NativeCall, 1);
static SPEC_FOR_EACH: NativeSpec = NativeSpec::function("for_each", call_for_each as NativeCall, 1);
static SPEC_REVERSE: NativeSpec = NativeSpec::function("reverse", call_reverse as NativeCall, 0);
static SPEC_SORT: NativeSpec = NativeSpec::function("sort", call_sort as NativeCall, 0);
static SPEC_SHIFT: NativeSpec = NativeSpec::function("shift", call_shift as NativeCall, 0);
static SPEC_UNSHIFT: NativeSpec = NativeSpec::function("unshift", call_unshift as NativeCall, 0);
static SPEC_SPLICE: NativeSpec = NativeSpec::function("splice", call_splice as NativeCall, 0);
static SPEC_FILL: NativeSpec = NativeSpec::function("fill", call_fill as NativeCall, 0);
static SPEC_EVERY: NativeSpec = NativeSpec::function("every", call_every as NativeCall, 1);
static SPEC_SOME: NativeSpec = NativeSpec::function("some", call_some as NativeCall, 1);
static SPEC_REDUCE: NativeSpec = NativeSpec::function("reduce", call_reduce as NativeCall, 1);
static SPEC_ENTRIES: NativeSpec = NativeSpec::function("entries", call_entries as NativeCall, 0);
static SPEC_KEYS: NativeSpec = NativeSpec::function("keys", call_keys as NativeCall, 0);
static SPEC_VALUES: NativeSpec = NativeSpec::function("values", call_values as NativeCall, 0);

static SPEC_TO_FIXED: NativeSpec = NativeSpec::function("to_fixed", call_to_fixed as NativeCall, 1);
static SPEC_TO_EXPONENTIAL: NativeSpec =
    NativeSpec::function("to_exponential", call_to_exponential as NativeCall, 0);
static SPEC_TO_PRECISION: NativeSpec =
    NativeSpec::function("to_precision", call_to_precision as NativeCall, 1);
static SPEC_IS_INTEGER: NativeSpec =
    NativeSpec::function("is_integer", call_is_integer as NativeCall, 0);
static SPEC_IS_FINITE: NativeSpec =
    NativeSpec::function("is_finite", call_is_finite as NativeCall, 0);
static SPEC_IS_NAN: NativeSpec = NativeSpec::function("is_nan", call_is_nan as NativeCall, 0);
static SPEC_IS_SAFE_INTEGER: NativeSpec =
    NativeSpec::function("is_safe_integer", call_is_safe_integer as NativeCall, 0);
static SPEC_SIGN: NativeSpec = NativeSpec::function("sign", call_sign as NativeCall, 0);

static SPEC_MERGE: NativeSpec = NativeSpec::function("merge", call_merge as NativeCall, 1);
