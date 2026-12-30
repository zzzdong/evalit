//! 脚本层 JSON 支持：JSON 文本 ↔ 脚本值。
//!
//! 标准库全局函数 `json_parse` / `json_stringify` 走这里的实现。转换只依赖
//! `serde_json`，不依赖 `serde` feature（后者是 Rust 数据结构的桥接层）。
//! 解析出的数组 / 对象在 VM 堆上分配，调用期间没有脚本回调，因此不需要额外钉根。

use std::collections::{BTreeMap, BTreeSet};

use crate::runtime::gc::Gc;
use crate::runtime::{Object, RuntimeError, Value, vm::VM};

const MAX_JSON_DEPTH: usize = 128;

/// JSON 文本 → 脚本值。
pub(crate) fn parse(text: &str, vm: &mut VM) -> Result<Value, RuntimeError> {
    let json: serde_json::Value = serde_json::from_str(text)
        .map_err(|err| RuntimeError::internal(format!("invalid JSON: {err}")))?;
    json_to_value(&json, vm)
}

/// 脚本值 → JSON 文本。
pub(crate) fn stringify(value: &Value) -> Result<String, RuntimeError> {
    let json = to_json(value)?;
    serde_json::to_string(&json)
        .map_err(|err| RuntimeError::internal(format!("cannot serialize value to JSON: {err}")))
}

/// `serde_json::Value` → 脚本值（数组 / 对象在 VM 堆上分配）。
///
/// 与 `value_to_json` 对称，递归深度上限 `MAX_JSON_DEPTH`；超限返回 `RangeError`，
/// 防止宿主传入超深 JSON 树打爆栈。
pub fn json_to_value(json: &serde_json::Value, vm: &mut VM) -> Result<Value, RuntimeError> {
    json_to_value_at(json, vm, 0)
}

fn json_to_value_at(
    json: &serde_json::Value,
    vm: &mut VM,
    depth: usize,
) -> Result<Value, RuntimeError> {
    if depth > MAX_JSON_DEPTH {
        return Err(RuntimeError::RangeError(format!(
            "JSON nesting depth exceeds {MAX_JSON_DEPTH}"
        )));
    }
    match json {
        serde_json::Value::Null => Ok(Value::Null),
        serde_json::Value::Bool(b) => Ok(Value::Bool(*b)),
        serde_json::Value::Number(n) => {
            if let Some(i) = n.as_i64() {
                Ok(Value::Int(i))
            } else if let Some(u) = n.as_u64() {
                if let Ok(i) = i64::try_from(u) {
                    Ok(Value::Int(i))
                } else {
                    Err(RuntimeError::internal(format!(
                        "JSON integer {u} does not fit in i64"
                    )))
                }
            } else if let Some(f) = n.as_f64() {
                Ok(Value::Float(f))
            } else {
                Err(RuntimeError::internal("unsupported JSON number"))
            }
        }
        serde_json::Value::String(s) => Ok(Value::from(s.as_str())),
        serde_json::Value::Array(items) => {
            let mut values = Vec::with_capacity(items.len());
            for item in items {
                values.push(json_to_value_at(item, vm, depth + 1)?);
            }
            Ok(vm.new_array(values))
        }
        serde_json::Value::Object(fields) => {
            let mut entries = BTreeMap::new();
            for (key, item) in fields {
                entries.insert(key.clone(), json_to_value_at(item, vm, depth + 1)?);
            }
            Ok(vm.new_object(entries))
        }
    }
}

/// 脚本值 → `serde_json::Value`。
///
/// 与 `serde_bridge` 的 `Serialize` 实现保持同样的对象白名单：数组、map、
/// table、普通对象、struct、字符串包装；函数 / awaitable 等无法映射到 JSON。
pub fn value_to_json(value: &Value) -> Result<serde_json::Value, RuntimeError> {
    to_json(value)
}

/// 脚本值 → `serde_json::Value`（内部别名）。
pub(crate) fn to_json(value: &Value) -> Result<serde_json::Value, RuntimeError> {
    to_json_inner(value, &mut BTreeSet::new(), 0)
}

fn to_json_inner(
    value: &Value,
    visited: &mut BTreeSet<Gc<Object>>,
    depth: usize,
) -> Result<serde_json::Value, RuntimeError> {
    if depth > MAX_JSON_DEPTH {
        return Err(RuntimeError::RangeError(format!(
            "JSON nesting depth exceeds {MAX_JSON_DEPTH}"
        )));
    }
    match value {
        Value::Null => Ok(serde_json::Value::Null),
        Value::Bool(b) => Ok(serde_json::Value::Bool(*b)),
        Value::Int(i) => Ok(serde_json::Value::Number((*i).into())),
        Value::Float(f) => Ok(serde_json::Number::from_f64(*f)
            .map(serde_json::Value::Number)
            .unwrap_or(serde_json::Value::Null)),
        Value::Char(c) => Ok(serde_json::Value::String(c.to_string())),
        Value::String(s) => Ok(serde_json::Value::String(s.as_ref().to_string())),
        Value::HostAwaitable(_) => Err(RuntimeError::internal(
            "an awaitable cannot be serialized to JSON",
        )),
        Value::Object(gc) => {
            if !visited.insert(*gc) {
                return Err(RuntimeError::invalid_operation(
                    crate::bytecode::OperateKind::Call,
                    "circular reference in JSON value",
                ));
            }
            let obj = gc.borrow();
            let result = match &*obj {
                Object::Array(arr) => {
                    let mut items = Vec::with_capacity(arr.len());
                    for item in arr.iter() {
                        items.push(to_json_inner(item, visited, depth + 1)?);
                    }
                    Ok(serde_json::Value::Array(items))
                }
                Object::Tuple(tuple) => {
                    let mut items = Vec::with_capacity(tuple.len());
                    for item in tuple.elements() {
                        items.push(to_json_inner(item, visited, depth + 1)?);
                    }
                    Ok(serde_json::Value::Array(items))
                }
                Object::Map(map) => {
                    let mut fields = serde_json::Map::new();
                    for (key, item) in map.entries() {
                        fields.insert(key, to_json_inner(&item, visited, depth + 1)?);
                    }
                    Ok(serde_json::Value::Object(fields))
                }
                Object::Table(table) => {
                    let mut fields = serde_json::Map::new();
                    for (key, item) in table.string_entries() {
                        fields.insert(key, to_json_inner(&item, visited, depth + 1)?);
                    }
                    Ok(serde_json::Value::Object(fields))
                }
                Object::Ordinary(ordinary) => {
                    let mut fields = serde_json::Map::new();
                    for (key, item) in ordinary.properties() {
                        fields.insert(key, to_json_inner(&item, visited, depth + 1)?);
                    }
                    Ok(serde_json::Value::Object(fields))
                }
                Object::Struct(st) => {
                    let mut fields = serde_json::Map::new();
                    for (key, item) in st.entries() {
                        fields.insert(key, to_json_inner(&item, visited, depth + 1)?);
                    }
                    Ok(serde_json::Value::Object(fields))
                }
                Object::String(s) => Ok(serde_json::Value::String(s.as_str().to_string())),
                other => Err(RuntimeError::internal(format!(
                    "a {} object cannot be serialized to JSON",
                    other.type_name()
                ))),
            };
            visited.remove(gc);
            result
        }
    }
}
