//! serde 桥接：让 Rust 的数据 struct 能双向转换成脚本值。
//!
//! 开启 `serde` feature 后：
//!
//! - `Value` 实现 `Serialize` / `Deserialize`；
//! - [`to_value`] 把任意 `T: Serialize` 转成脚本值（需要 VM：数组 / map 要
//!   在堆上分配）；
//! - [`from_value`] 把脚本值转回任意 `T: DeserializeOwned`。
//!
//! 脚本侧看到的是「字段映射」：`user.id` / `user.name` 都能读写，
//! 字段名按 serde 的规则（`rename` / `rename_all` / `skip`）确定。
//!
//! ```ignore
//! #[derive(Serialize, Deserialize)]
//! struct User { id: u64, name: String }
//!
//! let value = evalit::to_value(&user, &mut vm)?;
//! env.insert("user", value);
//! // ... 脚本执行 ...
//! let user: User = evalit::from_value(&value)?;
//! ```

use std::collections::BTreeMap;

use serde::ser::{SerializeMap, SerializeSeq};
use serde::{Deserialize, Serialize, Serializer};

use crate::RuntimeError;
use crate::runtime::Value;
use crate::runtime::vm::VM;

/// serde 错误 → 运行时错误。
fn serde_error(err: serde_json::Error) -> RuntimeError {
    RuntimeError::internal(format!("serde error: {err}"))
}

/// 任意 `T: Serialize` → 脚本值。
pub fn to_value<T: Serialize>(value: &T, vm: &mut VM) -> Result<Value, RuntimeError> {
    let json = serde_json::to_value(value).map_err(serde_error)?;
    json_to_value(&json, vm)
}

/// 脚本值 → 任意 `T: DeserializeOwned`。
pub fn from_value<T: serde::de::DeserializeOwned>(value: &Value) -> Result<T, RuntimeError> {
    let json = value_to_json(value)?;
    serde_json::from_value(json).map_err(serde_error)
}

/// `serde_json::Value` → 脚本值（数组 / map 在堆上分配）。
pub fn json_to_value(json: &serde_json::Value, vm: &mut VM) -> Result<Value, RuntimeError> {
    match json {
        serde_json::Value::Null => Ok(Value::Null),
        serde_json::Value::Bool(b) => Ok(Value::Bool(*b)),
        serde_json::Value::Number(n) => {
            if let Some(i) = n.as_i64() {
                Ok(Value::Int(i))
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
                values.push(json_to_value(item, vm)?);
            }
            Ok(vm.new_array(values))
        }
        serde_json::Value::Object(fields) => {
            let mut entries = BTreeMap::new();
            for (key, item) in fields {
                entries.insert(key.clone(), json_to_value(item, vm)?);
            }
            Ok(vm.new_object(entries))
        }
    }
}

/// 脚本值 → `serde_json::Value`（用于反序列化回 Rust 类型，或直接返回给宿主）。
pub fn value_to_json(value: &Value) -> Result<serde_json::Value, RuntimeError> {
    match value {
        Value::Null => Ok(serde_json::Value::Null),
        Value::Bool(b) => Ok(serde_json::Value::Bool(*b)),
        Value::Int(i) => Ok(serde_json::Value::from(*i)),
        Value::Float(f) => Ok(serde_json::Value::from(*f)),
        Value::Char(c) => Ok(serde_json::Value::from(c.to_string())),
        Value::String(s) => Ok(serde_json::Value::from(s.as_ref())),
        Value::Promise(id) => Err(RuntimeError::internal(format!(
            "a promise ({id}) cannot be converted to a serde value"
        ))),
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                crate::runtime::Object::Array(arr) => {
                    let mut items = Vec::new();
                    for item in arr.iter() {
                        items.push(value_to_json(item)?);
                    }
                    Ok(serde_json::Value::Array(items))
                }
                crate::runtime::Object::Map(map) => {
                    let mut object = serde_json::Map::new();
                    for (key, item) in map.entries() {
                        object.insert(key, value_to_json(&item)?);
                    }
                    Ok(serde_json::Value::Object(object))
                }
                crate::runtime::Object::Ordinary(ordinary) => {
                    let mut object = serde_json::Map::new();
                    for (key, item) in ordinary.properties() {
                        object.insert(key, value_to_json(&item)?);
                    }
                    Ok(serde_json::Value::Object(object))
                }
                other => Err(RuntimeError::internal(format!(
                    "a {} object cannot be converted to a serde value",
                    other.type_name()
                ))),
            }
        }
    }
}

// ---------------------------------------------------------------------------
// Value 的 Serialize
// ---------------------------------------------------------------------------
//
// 只实现 `Serialize`、不实现 `Deserialize`：`Deserialize` 需要凭空造出数组 /
// map，而它们是**堆对象**——`Deserialize` 手上没有 VM，造不出来。
//
// 反序列化走另一条路：脚本值 → `serde_json::Value` → `T`（见 `from_value`），
// 中间的 `serde_json::Value` 是纯 Rust 数据，不需要堆。

impl Serialize for Value {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        match self {
            Value::Null => serializer.serialize_unit(),
            Value::Bool(b) => serializer.serialize_bool(*b),
            Value::Int(i) => serializer.serialize_i64(*i),
            Value::Float(f) => serializer.serialize_f64(*f),
            Value::Char(c) => serializer.serialize_str(c.encode_utf8(&mut [0u8; 4])),
            Value::String(s) => serializer.serialize_str(s.as_ref()),
            Value::Promise(id) => Err(serde::ser::Error::custom(format!(
                "a promise ({id}) cannot be serialized"
            ))),
            Value::Object(gc) => {
                let obj = gc.borrow();
                match &*obj {
                    crate::runtime::Object::Array(arr) => {
                        let mut seq = serializer.serialize_seq(Some(arr.len()))?;
                        for item in arr.iter() {
                            seq.serialize_element(item)?;
                        }
                        seq.end()
                    }
                    crate::runtime::Object::Map(map) => {
                        let mut map_ser = serializer.serialize_map(Some(map.len()))?;
                        for (key, item) in map.entries() {
                            map_ser.serialize_entry(&key, &item)?;
                        }
                        map_ser.end()
                    }
                    crate::runtime::Object::Ordinary(ordinary) => {
                        let props = ordinary.properties();
                        let mut map_ser = serializer.serialize_map(Some(props.len()))?;
                        for (key, item) in props {
                            map_ser.serialize_entry(&key, &item)?;
                        }
                        map_ser.end()
                    }
                    other => Err(serde::ser::Error::custom(format!(
                        "a {} object cannot be serialized",
                        other.type_name()
                    ))),
                }
            }
        }
    }
}
