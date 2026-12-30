//! serde 桥接：Rust 数据与脚本值之间**直通**转换。
//!
//! 开启 `serde` feature 后：
//!
//! - [`to_value`] 把任意 `T: Serialize` 转成脚本值（数组 / map 在 VM 堆上分配）；
//! - [`from_value`] 把脚本值直接反序列化成任意 `T: DeserializeOwned`；
//! - `Value` 实现 `Serialize`，可交给 `serde_json` 等序列化器。
//!
//! 两个方向都**不经过 `serde_json::Value` 中转**：少了整棵树的一次构造与遍历，
//! 字符串也不必反复复制。`json_to_value` / `value_to_json` 只用于确实是 JSON
//! 边界的场景（例如 HTTP 网关）。
//!
//! 脚本侧看到的是「字段映射」：`user.id` / `user.name` 都能读写，字段名按
//! serde 的规则（`rename` / `rename_all` / `skip`）确定。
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
//!
//! # 数据 vs 行为
//!
//! 这里转换出的是脚本堆上的**副本**：脚本改字段改的是这个对象，宿主用
//! [`from_value`] 从同一个 `Value` 读回即可看到改动。若需要脚本与宿主共享
//! 同一份 Rust 数据（含方法调用），用 [`crate::HostObject`]。

use std::cell::RefCell;
use std::collections::{BTreeMap, BTreeSet};
use std::fmt;

use serde::Serialize;
use serde::de::value::{StrDeserializer, StringDeserializer};
use serde::de::{
    self, DeserializeOwned, Deserializer, EnumAccess, IntoDeserializer, MapAccess, SeqAccess,
    VariantAccess, Visitor,
};
use serde::ser::{self, Impossible, SerializeMap, SerializeSeq, Serializer};

use crate::RuntimeError;
use crate::runtime::Object;
use crate::runtime::OwnedValue;
use crate::runtime::Value;
use crate::runtime::gc::{Gc, Trace};
use crate::runtime::vm::VM;

impl ser::Error for RuntimeError {
    fn custom<T: fmt::Display>(msg: T) -> Self {
        RuntimeError::internal(format!("serde serialize error: {msg}"))
    }
}

impl de::Error for RuntimeError {
    fn custom<T: fmt::Display>(msg: T) -> Self {
        RuntimeError::internal(format!("serde deserialize error: {msg}"))
    }
}

/// 任意 `T: Serialize` → 脚本值。数组 / map 由 `vm` 的堆分配。
pub fn to_value<T: Serialize + ?Sized>(value: &T, vm: &mut VM) -> Result<Value, RuntimeError> {
    value.serialize(ValueSerializer { vm })
}

/// serde 反序列化允许的最大嵌套深度（与 `Serialize` 侧保持一致）。
const MAX_DESERIALIZE_DEPTH: usize = 128;

/// 在反序列化前检查值图的环与最大深度。
///
/// `ValueDeserializer` 会递归遍历数组/map/struct；脚本可以构造自引用容器
/// （`let a = []; a.push(a)`），无保护时会直接耗尽宿主栈。这里先做一次
/// 有界遍历：`active` 只记录当前递归路径（共享 DAG 合法），超深或成环返回
/// `RangeError`，由 `from_value` 转成 serde 错误。
fn validate_value_graph(
    value: &Value,
    active: &mut BTreeSet<Gc<Object>>,
    depth: usize,
) -> Result<(), RuntimeError> {
    let Value::Object(gc) = value else {
        return Ok(());
    };
    if depth >= MAX_DESERIALIZE_DEPTH {
        return Err(RuntimeError::RangeError(format!(
            "deserialize nesting depth exceeds {MAX_DESERIALIZE_DEPTH}"
        )));
    }
    if !active.insert(*gc) {
        return Err(RuntimeError::RangeError(
            "circular reference in value deserialization".to_string(),
        ));
    }
    let mut children = Vec::new();
    {
        let obj = gc.borrow();
        obj.trace(&mut children);
    }
    for child in children {
        validate_value_graph(&Value::Object(child), active, depth + 1)?;
    }
    active.remove(gc);
    Ok(())
}

/// 脚本值 → 任意 `T: DeserializeOwned`。
pub fn from_value<T: DeserializeOwned>(value: &Value) -> Result<T, RuntimeError> {
    validate_value_graph(value, &mut BTreeSet::new(), 0)?;
    T::deserialize(ValueDeserializer { value })
}

// ---------------------------------------------------------------------------
// Rust → Value：直接 Serializer
// ---------------------------------------------------------------------------

struct ValueSerializer<'a> {
    vm: &'a mut VM,
}

impl<'a> Serializer for ValueSerializer<'a> {
    type Ok = Value;
    type Error = RuntimeError;
    type SerializeSeq = SeqBuilder<'a>;
    type SerializeTuple = SeqBuilder<'a>;
    type SerializeTupleStruct = SeqBuilder<'a>;
    type SerializeTupleVariant = SeqBuilder<'a>;
    type SerializeMap = MapBuilder<'a>;
    type SerializeStruct = MapBuilder<'a>;
    type SerializeStructVariant = MapBuilder<'a>;

    fn serialize_bool(self, v: bool) -> Result<Value, RuntimeError> {
        Ok(Value::Bool(v))
    }

    fn serialize_i8(self, v: i8) -> Result<Value, RuntimeError> {
        Ok(Value::Int(v as i64))
    }

    fn serialize_i16(self, v: i16) -> Result<Value, RuntimeError> {
        Ok(Value::Int(v as i64))
    }

    fn serialize_i32(self, v: i32) -> Result<Value, RuntimeError> {
        Ok(Value::Int(v as i64))
    }

    fn serialize_i64(self, v: i64) -> Result<Value, RuntimeError> {
        Ok(Value::Int(v))
    }

    fn serialize_i128(self, v: i128) -> Result<Value, RuntimeError> {
        i64::try_from(v)
            .map(Value::Int)
            .map_err(|_| RuntimeError::internal(format!("i128 value {v} does not fit in i64")))
    }

    fn serialize_u8(self, v: u8) -> Result<Value, RuntimeError> {
        Ok(Value::Int(v as i64))
    }

    fn serialize_u16(self, v: u16) -> Result<Value, RuntimeError> {
        Ok(Value::Int(v as i64))
    }

    fn serialize_u32(self, v: u32) -> Result<Value, RuntimeError> {
        Ok(Value::Int(v as i64))
    }

    fn serialize_u64(self, v: u64) -> Result<Value, RuntimeError> {
        i64::try_from(v)
            .map(Value::Int)
            .map_err(|_| RuntimeError::internal(format!("u64 value {v} does not fit in i64")))
    }

    fn serialize_u128(self, v: u128) -> Result<Value, RuntimeError> {
        i64::try_from(v)
            .map(Value::Int)
            .map_err(|_| RuntimeError::internal(format!("u128 value {v} does not fit in i64")))
    }

    fn serialize_f32(self, v: f32) -> Result<Value, RuntimeError> {
        Ok(Value::Float(v as f64))
    }

    fn serialize_f64(self, v: f64) -> Result<Value, RuntimeError> {
        Ok(Value::Float(v))
    }

    fn serialize_char(self, v: char) -> Result<Value, RuntimeError> {
        Ok(Value::Char(v))
    }

    fn serialize_str(self, v: &str) -> Result<Value, RuntimeError> {
        Ok(Value::from(v))
    }

    fn serialize_bytes(self, v: &[u8]) -> Result<Value, RuntimeError> {
        Ok(self
            .vm
            .new_array(v.iter().map(|b| Value::Int(*b as i64)).collect()))
    }

    fn serialize_none(self) -> Result<Value, RuntimeError> {
        Ok(Value::Null)
    }

    fn serialize_some<T: Serialize + ?Sized>(self, value: &T) -> Result<Value, RuntimeError> {
        value.serialize(self)
    }

    fn serialize_unit(self) -> Result<Value, RuntimeError> {
        Ok(Value::Null)
    }

    fn serialize_unit_struct(self, _name: &'static str) -> Result<Value, RuntimeError> {
        Ok(Value::Null)
    }

    fn serialize_unit_variant(
        self,
        _name: &'static str,
        _variant_index: u32,
        variant: &'static str,
    ) -> Result<Value, RuntimeError> {
        Ok(Value::from(variant))
    }

    fn serialize_newtype_struct<T: Serialize + ?Sized>(
        self,
        _name: &'static str,
        value: &T,
    ) -> Result<Value, RuntimeError> {
        value.serialize(self)
    }

    fn serialize_newtype_variant<T: Serialize + ?Sized>(
        self,
        _name: &'static str,
        _variant_index: u32,
        variant: &'static str,
        value: &T,
    ) -> Result<Value, RuntimeError> {
        let vm = self.vm;
        let value = value.serialize(ValueSerializer { vm: &mut *vm })?;
        Ok(single_field(variant, value, vm))
    }

    fn serialize_seq(self, len: Option<usize>) -> Result<SeqBuilder<'a>, RuntimeError> {
        Ok(SeqBuilder::new(self.vm, len.unwrap_or(0), None))
    }

    fn serialize_tuple(self, len: usize) -> Result<SeqBuilder<'a>, RuntimeError> {
        Ok(SeqBuilder::new(self.vm, len, None))
    }

    fn serialize_tuple_struct(
        self,
        _name: &'static str,
        len: usize,
    ) -> Result<SeqBuilder<'a>, RuntimeError> {
        Ok(SeqBuilder::new(self.vm, len, None))
    }

    fn serialize_tuple_variant(
        self,
        _name: &'static str,
        _variant_index: u32,
        variant: &'static str,
        len: usize,
    ) -> Result<SeqBuilder<'a>, RuntimeError> {
        Ok(SeqBuilder::new(self.vm, len, Some(variant)))
    }

    fn serialize_map(self, len: Option<usize>) -> Result<MapBuilder<'a>, RuntimeError> {
        Ok(MapBuilder::new(self.vm, len.unwrap_or(0), None))
    }

    fn serialize_struct(
        self,
        _name: &'static str,
        len: usize,
    ) -> Result<MapBuilder<'a>, RuntimeError> {
        Ok(MapBuilder::new(self.vm, len, None))
    }

    fn serialize_struct_variant(
        self,
        _name: &'static str,
        _variant_index: u32,
        variant: &'static str,
        len: usize,
    ) -> Result<MapBuilder<'a>, RuntimeError> {
        Ok(MapBuilder::new(self.vm, len, Some(variant)))
    }
}

/// 把值包成 `{"Variant": value}`（serde 的 externally tagged 表示）。
fn single_field(name: &str, value: Value, vm: &mut VM) -> Value {
    let mut fields = BTreeMap::new();
    fields.insert(name.to_string(), value);
    vm.new_object(fields)
}

struct SeqBuilder<'a> {
    vm: &'a mut VM,
    items: Vec<Value>,
    variant: Option<&'static str>,
}

impl<'a> SeqBuilder<'a> {
    fn new(vm: &'a mut VM, len: usize, variant: Option<&'static str>) -> Self {
        SeqBuilder {
            vm,
            items: Vec::with_capacity(len),
            variant,
        }
    }

    fn push<T: Serialize + ?Sized>(&mut self, value: &T) -> Result<(), RuntimeError> {
        let item = value.serialize(ValueSerializer { vm: &mut *self.vm })?;
        self.items.push(item);
        Ok(())
    }

    fn finish(self) -> Result<Value, RuntimeError> {
        let SeqBuilder { vm, items, variant } = self;
        let value = vm.new_array(items);
        Ok(match variant {
            Some(name) => single_field(name, value, vm),
            None => value,
        })
    }
}

impl ser::SerializeSeq for SeqBuilder<'_> {
    type Ok = Value;
    type Error = RuntimeError;

    fn serialize_element<T: Serialize + ?Sized>(&mut self, value: &T) -> Result<(), RuntimeError> {
        self.push(value)
    }

    fn end(self) -> Result<Value, RuntimeError> {
        self.finish()
    }
}

impl ser::SerializeTuple for SeqBuilder<'_> {
    type Ok = Value;
    type Error = RuntimeError;

    fn serialize_element<T: Serialize + ?Sized>(&mut self, value: &T) -> Result<(), RuntimeError> {
        self.push(value)
    }

    fn end(self) -> Result<Value, RuntimeError> {
        self.finish()
    }
}

impl ser::SerializeTupleStruct for SeqBuilder<'_> {
    type Ok = Value;
    type Error = RuntimeError;

    fn serialize_field<T: Serialize + ?Sized>(&mut self, value: &T) -> Result<(), RuntimeError> {
        self.push(value)
    }

    fn end(self) -> Result<Value, RuntimeError> {
        self.finish()
    }
}

impl ser::SerializeTupleVariant for SeqBuilder<'_> {
    type Ok = Value;
    type Error = RuntimeError;

    fn serialize_field<T: Serialize + ?Sized>(&mut self, value: &T) -> Result<(), RuntimeError> {
        self.push(value)
    }

    fn end(self) -> Result<Value, RuntimeError> {
        self.finish()
    }
}

struct MapBuilder<'a> {
    vm: &'a mut VM,
    entries: BTreeMap<String, Value>,
    pending_key: Option<String>,
    variant: Option<&'static str>,
}

impl<'a> MapBuilder<'a> {
    fn new(vm: &'a mut VM, _len: usize, variant: Option<&'static str>) -> Self {
        MapBuilder {
            vm,
            entries: BTreeMap::new(),
            pending_key: None,
            variant,
        }
    }

    fn insert<K: Serialize + ?Sized, V: Serialize + ?Sized>(
        &mut self,
        key: &K,
        value: &V,
    ) -> Result<(), RuntimeError> {
        let key = key.serialize(KeySerializer)?;
        let value = value.serialize(ValueSerializer { vm: &mut *self.vm })?;
        self.entries.insert(key, value);
        Ok(())
    }

    fn finish(self) -> Result<Value, RuntimeError> {
        let MapBuilder {
            vm,
            entries,
            variant,
            ..
        } = self;
        let value = vm.new_object(entries);
        Ok(match variant {
            Some(name) => single_field(name, value, vm),
            None => value,
        })
    }
}

impl ser::SerializeMap for MapBuilder<'_> {
    type Ok = Value;
    type Error = RuntimeError;

    fn serialize_key<K: Serialize + ?Sized>(&mut self, key: &K) -> Result<(), RuntimeError> {
        self.pending_key = Some(key.serialize(KeySerializer)?);
        Ok(())
    }

    fn serialize_value<V: Serialize + ?Sized>(&mut self, value: &V) -> Result<(), RuntimeError> {
        let key = self
            .pending_key
            .take()
            .ok_or_else(|| RuntimeError::internal("map value without a key"))?;
        let value = value.serialize(ValueSerializer { vm: &mut *self.vm })?;
        self.entries.insert(key, value);
        Ok(())
    }

    fn serialize_entry<K: Serialize + ?Sized, V: Serialize + ?Sized>(
        &mut self,
        key: &K,
        value: &V,
    ) -> Result<(), RuntimeError> {
        self.insert(key, value)
    }

    fn end(self) -> Result<Value, RuntimeError> {
        self.finish()
    }
}

impl ser::SerializeStruct for MapBuilder<'_> {
    type Ok = Value;
    type Error = RuntimeError;

    fn serialize_field<T: Serialize + ?Sized>(
        &mut self,
        key: &'static str,
        value: &T,
    ) -> Result<(), RuntimeError> {
        self.insert(key, value)
    }

    fn skip_field(&mut self, _key: &'static str) -> Result<(), RuntimeError> {
        Ok(())
    }

    fn end(self) -> Result<Value, RuntimeError> {
        self.finish()
    }
}

impl ser::SerializeStructVariant for MapBuilder<'_> {
    type Ok = Value;
    type Error = RuntimeError;

    fn serialize_field<T: Serialize + ?Sized>(
        &mut self,
        key: &'static str,
        value: &T,
    ) -> Result<(), RuntimeError> {
        self.insert(key, value)
    }

    fn skip_field(&mut self, _key: &'static str) -> Result<(), RuntimeError> {
        Ok(())
    }

    fn end(self) -> Result<Value, RuntimeError> {
        self.finish()
    }
}

/// 映射的 key 必须是字符串（serde 允许任意 key，脚本对象只接受字符串名）。
struct KeySerializer;

type NoKey = Impossible<String, RuntimeError>;

impl ser::Serializer for KeySerializer {
    type Ok = String;
    type Error = RuntimeError;
    type SerializeSeq = NoKey;
    type SerializeTuple = NoKey;
    type SerializeTupleStruct = NoKey;
    type SerializeTupleVariant = NoKey;
    type SerializeMap = NoKey;
    type SerializeStruct = NoKey;
    type SerializeStructVariant = NoKey;

    fn serialize_bool(self, v: bool) -> Result<String, RuntimeError> {
        Ok(v.to_string())
    }

    fn serialize_i8(self, v: i8) -> Result<String, RuntimeError> {
        Ok(v.to_string())
    }
    fn serialize_i16(self, v: i16) -> Result<String, RuntimeError> {
        Ok(v.to_string())
    }
    fn serialize_i32(self, v: i32) -> Result<String, RuntimeError> {
        Ok(v.to_string())
    }
    fn serialize_i64(self, v: i64) -> Result<String, RuntimeError> {
        Ok(v.to_string())
    }
    fn serialize_i128(self, v: i128) -> Result<String, RuntimeError> {
        Ok(v.to_string())
    }
    fn serialize_u8(self, v: u8) -> Result<String, RuntimeError> {
        Ok(v.to_string())
    }
    fn serialize_u16(self, v: u16) -> Result<String, RuntimeError> {
        Ok(v.to_string())
    }
    fn serialize_u32(self, v: u32) -> Result<String, RuntimeError> {
        Ok(v.to_string())
    }
    fn serialize_u64(self, v: u64) -> Result<String, RuntimeError> {
        Ok(v.to_string())
    }
    fn serialize_u128(self, v: u128) -> Result<String, RuntimeError> {
        Ok(v.to_string())
    }
    fn serialize_f32(self, v: f32) -> Result<String, RuntimeError> {
        Ok(v.to_string())
    }
    fn serialize_f64(self, v: f64) -> Result<String, RuntimeError> {
        Ok(v.to_string())
    }
    fn serialize_char(self, v: char) -> Result<String, RuntimeError> {
        Ok(v.to_string())
    }
    fn serialize_str(self, v: &str) -> Result<String, RuntimeError> {
        Ok(v.to_owned())
    }

    fn serialize_bytes(self, _v: &[u8]) -> Result<String, RuntimeError> {
        Err(ser::Error::custom("map key must be a string"))
    }
    fn serialize_none(self) -> Result<String, RuntimeError> {
        Err(ser::Error::custom("map key must be a string"))
    }
    fn serialize_some<T: Serialize + ?Sized>(self, value: &T) -> Result<String, RuntimeError> {
        value.serialize(self)
    }
    fn serialize_unit(self) -> Result<String, RuntimeError> {
        Err(ser::Error::custom("map key must be a string"))
    }
    fn serialize_unit_struct(self, _name: &'static str) -> Result<String, RuntimeError> {
        Err(ser::Error::custom("map key must be a string"))
    }
    fn serialize_unit_variant(
        self,
        _name: &'static str,
        _variant_index: u32,
        variant: &'static str,
    ) -> Result<String, RuntimeError> {
        Ok(variant.to_owned())
    }
    fn serialize_newtype_struct<T: Serialize + ?Sized>(
        self,
        _name: &'static str,
        value: &T,
    ) -> Result<String, RuntimeError> {
        value.serialize(self)
    }
    fn serialize_newtype_variant<T: Serialize + ?Sized>(
        self,
        _name: &'static str,
        _variant_index: u32,
        variant: &'static str,
        value: &T,
    ) -> Result<String, RuntimeError> {
        let inner = value.serialize(self)?;
        Ok(format!("{variant}{inner}"))
    }
    fn serialize_seq(self, _len: Option<usize>) -> Result<NoKey, RuntimeError> {
        Err(ser::Error::custom("map key must be a string"))
    }
    fn serialize_tuple(self, _len: usize) -> Result<NoKey, RuntimeError> {
        Err(ser::Error::custom("map key must be a string"))
    }
    fn serialize_tuple_struct(
        self,
        _name: &'static str,
        _len: usize,
    ) -> Result<NoKey, RuntimeError> {
        Err(ser::Error::custom("map key must be a string"))
    }
    fn serialize_tuple_variant(
        self,
        _name: &'static str,
        _variant_index: u32,
        _variant: &'static str,
        _len: usize,
    ) -> Result<NoKey, RuntimeError> {
        Err(ser::Error::custom("map key must be a string"))
    }
    fn serialize_map(self, _len: Option<usize>) -> Result<NoKey, RuntimeError> {
        Err(ser::Error::custom("map key must be a string"))
    }
    fn serialize_struct(self, _name: &'static str, _len: usize) -> Result<NoKey, RuntimeError> {
        Err(ser::Error::custom("map key must be a string"))
    }
    fn serialize_struct_variant(
        self,
        _name: &'static str,
        _variant_index: u32,
        _variant: &'static str,
        _len: usize,
    ) -> Result<NoKey, RuntimeError> {
        Err(ser::Error::custom("map key must be a string"))
    }
}

// ---------------------------------------------------------------------------
// Value → Rust：直接 Deserializer
// ---------------------------------------------------------------------------

/// 借用 `Value` 的反序列化器。
///
/// 刻意用 `visit_str` 而不是 `visit_borrowed_str`：值可能来自短生命周期的
/// 局部容器（如枚举 variant 的 payload），因此不能把借用绑到 serde 的 `'de`。
/// `from_value` 只接受 `DeserializeOwned`，不需要借用的 `&str`。
struct ValueDeserializer<'v> {
    value: &'v Value,
}

fn fields_of(obj: &Object) -> Result<Vec<(String, Value)>, RuntimeError> {
    match obj {
        Object::Map(map) => Ok(map.entries().collect()),
        Object::Table(table) => Ok(table.string_entries()),
        Object::Ordinary(ordinary) => Ok(ordinary.properties()),
        Object::Struct(st) => Ok(st.entries()),
        other => Err(RuntimeError::internal(format!(
            "a {} object cannot be deserialized as a struct or map",
            other.type_name()
        ))),
    }
}

fn items_of(obj: &Object) -> Result<Vec<Value>, RuntimeError> {
    match obj {
        Object::Array(array) => Ok(array.iter().cloned().collect()),
        Object::Tuple(tuple) => Ok(tuple.elements().to_vec()),
        other => Err(RuntimeError::internal(format!(
            "a {} object cannot be deserialized as a sequence",
            other.type_name()
        ))),
    }
}

fn forward<'de, 'v, V: Visitor<'de>>(
    value: &'v Value,
    visitor: V,
) -> Result<V::Value, RuntimeError> {
    ValueDeserializer { value }.deserialize_any(visitor)
}

impl<'de, 'v> Deserializer<'de> for ValueDeserializer<'v> {
    type Error = RuntimeError;

    fn deserialize_any<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        match self.value {
            Value::Null => visitor.visit_unit(),
            Value::Bool(v) => visitor.visit_bool(*v),
            Value::Int(v) => visitor.visit_i64(*v),
            Value::Float(v) => visitor.visit_f64(*v),
            Value::Char(v) => visitor.visit_char(*v),
            Value::String(v) => visitor.visit_str(v.as_ref()),
            Value::HostAwaitable(_) => Err(RuntimeError::internal(
                "an awaitable cannot be deserialized",
            )),
            Value::Object(gc) => {
                let obj = gc.borrow();
                match &*obj {
                    Object::Array(_) | Object::Tuple(_) => {
                        visitor.visit_seq(SeqValues::new(items_of(&obj)?))
                    }
                    Object::String(s) => visitor.visit_str(s.as_str()),
                    Object::Map(_) | Object::Table(_) | Object::Ordinary(_) | Object::Struct(_) => {
                        visitor.visit_map(MapValues::new(fields_of(&obj)?))
                    }
                    other => Err(RuntimeError::internal(format!(
                        "a {} object cannot be deserialized",
                        other.type_name()
                    ))),
                }
            }
        }
    }

    fn deserialize_option<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        if matches!(self.value, Value::Null) {
            visitor.visit_none()
        } else {
            visitor.visit_some(self)
        }
    }

    fn deserialize_i128<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        match self.value {
            Value::Int(v) => visitor.visit_i128(*v as i128),
            _ => forward(self.value, visitor),
        }
    }

    fn deserialize_u128<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        match self.value {
            Value::Int(v) if *v >= 0 => visitor.visit_u128(*v as u128),
            _ => forward(self.value, visitor),
        }
    }

    fn deserialize_enum<V: Visitor<'de>>(
        self,
        _name: &'static str,
        _variants: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, RuntimeError> {
        match self.value {
            Value::String(name) => visitor.visit_enum(EnumAccessImpl {
                name: name.to_string(),
                payload: Value::Null,
            }),
            Value::Object(gc) => {
                let mut fields = fields_of(&gc.borrow())?.into_iter();
                let (name, payload) = fields
                    .next()
                    .ok_or_else(|| RuntimeError::internal("empty enum object"))?;
                if fields.next().is_some() {
                    return Err(RuntimeError::internal(
                        "an enum object must have exactly one variant",
                    ));
                }
                visitor.visit_enum(EnumAccessImpl { name, payload })
            }
            _ => Err(RuntimeError::internal(
                "an enum must be a string or an object",
            )),
        }
    }

    // 其余类型都由 deserialize_any 的数值/字符串/序列/映射分支处理。
    fn deserialize_bool<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_i8<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_i16<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_i32<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_i64<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_u8<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_u16<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_u32<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_u64<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_f32<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_f64<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_char<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_str<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_string<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_bytes<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_byte_buf<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_unit<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_unit_struct<V: Visitor<'de>>(
        self,
        _name: &'static str,
        visitor: V,
    ) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_newtype_struct<V: Visitor<'de>>(
        self,
        _name: &'static str,
        visitor: V,
    ) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_seq<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_tuple<V: Visitor<'de>>(
        self,
        _len: usize,
        visitor: V,
    ) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_tuple_struct<V: Visitor<'de>>(
        self,
        _name: &'static str,
        _len: usize,
        visitor: V,
    ) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_map<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_struct<V: Visitor<'de>>(
        self,
        _name: &'static str,
        _fields: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_identifier<V: Visitor<'de>>(self, visitor: V) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
    fn deserialize_ignored_any<V: Visitor<'de>>(
        self,
        visitor: V,
    ) -> Result<V::Value, RuntimeError> {
        forward(self.value, visitor)
    }
}

/// 序列访问器：持有已取出的值，避免自引用 `Gc` 借用。
struct SeqValues {
    items: Vec<Value>,
    index: usize,
}

impl SeqValues {
    fn new(items: Vec<Value>) -> Self {
        SeqValues { items, index: 0 }
    }
}

impl<'de> SeqAccess<'de> for SeqValues {
    type Error = RuntimeError;

    fn next_element_seed<T: de::DeserializeSeed<'de>>(
        &mut self,
        seed: T,
    ) -> Result<Option<T::Value>, RuntimeError> {
        let Some(value) = self.items.get(self.index) else {
            return Ok(None);
        };
        self.index += 1;
        seed.deserialize(ValueDeserializer { value }).map(Some)
    }

    fn size_hint(&self) -> Option<usize> {
        Some(self.items.len().saturating_sub(self.index))
    }
}

/// 映射访问器：字段顺序稳定（BTreeMap）。
struct MapValues {
    entries: Vec<(String, Value)>,
    index: usize,
}

impl MapValues {
    fn new(entries: Vec<(String, Value)>) -> Self {
        MapValues { entries, index: 0 }
    }
}

impl<'de> MapAccess<'de> for MapValues {
    type Error = RuntimeError;

    fn next_key_seed<K: de::DeserializeSeed<'de>>(
        &mut self,
        seed: K,
    ) -> Result<Option<K::Value>, RuntimeError> {
        let Some((key, _)) = self.entries.get(self.index) else {
            return Ok(None);
        };
        let key: StrDeserializer<'_, RuntimeError> = key.as_str().into_deserializer();
        seed.deserialize(key).map(Some)
    }

    fn next_value_seed<V: de::DeserializeSeed<'de>>(
        &mut self,
        seed: V,
    ) -> Result<V::Value, RuntimeError> {
        let value = &self.entries[self.index].1;
        self.index += 1;
        seed.deserialize(ValueDeserializer { value })
    }

    fn size_hint(&self) -> Option<usize> {
        Some(self.entries.len().saturating_sub(self.index))
    }
}

struct EnumAccessImpl {
    name: String,
    payload: Value,
}

impl<'de> EnumAccess<'de> for EnumAccessImpl {
    type Error = RuntimeError;
    type Variant = VariantAccessImpl;

    fn variant_seed<V: de::DeserializeSeed<'de>>(
        self,
        seed: V,
    ) -> Result<(V::Value, Self::Variant), RuntimeError> {
        let name: StringDeserializer<RuntimeError> = self.name.into_deserializer();
        let variant = seed.deserialize(name)?;
        Ok((
            variant,
            VariantAccessImpl {
                payload: self.payload,
            },
        ))
    }
}

struct VariantAccessImpl {
    payload: Value,
}

impl<'de> VariantAccess<'de> for VariantAccessImpl {
    type Error = RuntimeError;

    fn unit_variant(self) -> Result<(), RuntimeError> {
        if matches!(self.payload, Value::Null) {
            Ok(())
        } else {
            Err(de::Error::custom("expected a unit variant"))
        }
    }

    fn newtype_variant_seed<T: de::DeserializeSeed<'de>>(
        self,
        seed: T,
    ) -> Result<T::Value, RuntimeError> {
        seed.deserialize(ValueDeserializer {
            value: &self.payload,
        })
    }

    fn tuple_variant<V: Visitor<'de>>(
        self,
        _len: usize,
        visitor: V,
    ) -> Result<V::Value, RuntimeError> {
        match &self.payload {
            Value::Object(gc) => visitor.visit_seq(SeqValues::new(items_of(&gc.borrow())?)),
            _ => Err(de::Error::custom("expected a tuple or struct variant")),
        }
    }

    fn struct_variant<V: Visitor<'de>>(
        self,
        _fields: &'static [&'static str],
        visitor: V,
    ) -> Result<V::Value, RuntimeError> {
        match &self.payload {
            Value::Object(gc) => visitor.visit_map(MapValues::new(fields_of(&gc.borrow())?)),
            _ => Err(de::Error::custom("expected a struct variant")),
        }
    }
}

// ---------------------------------------------------------------------------
// Value 的 Serialize
// ---------------------------------------------------------------------------
//
// 只实现 `Serialize`、不实现 `Deserialize`：`Deserialize` 需要凭空造出数组 /
// map，而它们是**堆对象**——`Deserialize` 手上没有 VM，造不出来。
// 反序列化走 `from_value`（见上）：脚本值 → Rust 值，不需要 JSON 中转。

impl Serialize for Value {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        const MAX_SERIALIZE_DEPTH: usize = 128;
        struct State {
            depth: usize,
            visiting: BTreeSet<Gc<Object>>,
        }
        thread_local! {
            static STATE: RefCell<State> = const {
                RefCell::new(State {
                    depth: 0,
                    visiting: BTreeSet::new(),
                })
            };
        }
        struct Guard {
            gc: Gc<Object>,
        }
        impl Drop for Guard {
            fn drop(&mut self) {
                STATE.with(|state| {
                    let mut state = state.borrow_mut();
                    state.visiting.remove(&self.gc);
                    state.depth = state.depth.saturating_sub(1);
                });
            }
        }
        fn enter(gc: Gc<Object>) -> Result<Guard, String> {
            STATE.with(|state| {
                let mut state = state.borrow_mut();
                if state.depth >= MAX_SERIALIZE_DEPTH {
                    return Err(format!(
                        "serialize nesting depth exceeds {MAX_SERIALIZE_DEPTH}"
                    ));
                }
                if !state.visiting.insert(gc) {
                    return Err("circular reference in value serialization".to_string());
                }
                state.depth += 1;
                Ok(Guard { gc })
            })
        }

        match self {
            Value::Null => serializer.serialize_unit(),
            Value::Bool(b) => serializer.serialize_bool(*b),
            Value::Int(i) => serializer.serialize_i64(*i),
            Value::Float(f) => serializer.serialize_f64(*f),
            Value::Char(c) => serializer.serialize_char(*c),
            Value::String(s) => serializer.serialize_str(s.as_ref()),
            Value::HostAwaitable(_) => Err(ser::Error::custom("an awaitable cannot be serialized")),
            Value::Object(gc) => {
                let _guard = enter(*gc).map_err(ser::Error::custom)?;
                let obj = gc.borrow();
                match &*obj {
                    Object::Array(arr) => {
                        let mut seq = serializer.serialize_seq(Some(arr.len()))?;
                        for item in arr.iter() {
                            seq.serialize_element(item)?;
                        }
                        seq.end()
                    }
                    Object::Tuple(tuple) => {
                        let mut seq = serializer.serialize_seq(Some(tuple.len()))?;
                        for item in tuple.elements() {
                            seq.serialize_element(item)?;
                        }
                        seq.end()
                    }
                    Object::Map(map) => {
                        let mut map_ser = serializer.serialize_map(Some(map.len()))?;
                        for (key, item) in map.entries() {
                            map_ser.serialize_entry(&key, &item)?;
                        }
                        map_ser.end()
                    }
                    Object::Table(table) => {
                        let fields = table.string_entries();
                        let mut map_ser = serializer.serialize_map(Some(fields.len()))?;
                        for (key, item) in fields {
                            map_ser.serialize_entry(&key, &item)?;
                        }
                        map_ser.end()
                    }
                    Object::Ordinary(ordinary) => {
                        let props = ordinary.properties();
                        let mut map_ser = serializer.serialize_map(Some(props.len()))?;
                        for (key, item) in props {
                            map_ser.serialize_entry(&key, &item)?;
                        }
                        map_ser.end()
                    }
                    Object::String(s) => serializer.serialize_str(s.as_str()),
                    Object::Struct(st) => {
                        let fields = st.entries();
                        let mut map_ser = serializer.serialize_map(Some(fields.len()))?;
                        for (key, item) in fields {
                            map_ser.serialize_entry(&key, &item)?;
                        }
                        map_ser.end()
                    }
                    other => Err(ser::Error::custom(format!(
                        "a {} object cannot be serialized",
                        other.type_name()
                    ))),
                }
            }
        }
    }
}

// ---------------------------------------------------------------------------
// OwnedValue 的 serde 序列化（跨 VM 边界的 JSON / 宿主侧读取）
// ---------------------------------------------------------------------------

impl Serialize for OwnedValue {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        use serde::ser::{SerializeMap, SerializeSeq};
        match self {
            OwnedValue::Null => serializer.serialize_unit(),
            OwnedValue::Bool(b) => serializer.serialize_bool(*b),
            OwnedValue::Int(i) => serializer.serialize_i64(*i),
            OwnedValue::Float(f) => serializer.serialize_f64(*f),
            OwnedValue::Char(c) => serializer.serialize_char(*c),
            OwnedValue::String(s) => serializer.serialize_str(s.as_ref()),
            OwnedValue::Array(items) | OwnedValue::Tuple(items) => {
                let mut seq = serializer.serialize_seq(Some(items.len()))?;
                for item in items {
                    seq.serialize_element(item)?;
                }
                seq.end()
            }
            OwnedValue::Map(entries) | OwnedValue::Object(entries) => {
                let mut map = serializer.serialize_map(Some(entries.len()))?;
                for (key, value) in entries {
                    map.serialize_entry(key, value)?;
                }
                map.end()
            }
            OwnedValue::Table(entries) => {
                let string_entries = entries
                    .iter()
                    .filter_map(|(key, value)| match key {
                        OwnedValue::String(key) => Some((key.as_ref(), value)),
                        _ => None,
                    })
                    .collect::<Vec<_>>();
                let mut map = serializer.serialize_map(Some(string_entries.len()))?;
                for (key, value) in string_entries {
                    map.serialize_entry(key, value)?;
                }
                map.end()
            }
            OwnedValue::Struct { fields, .. } => {
                let mut map = serializer.serialize_map(Some(fields.len()))?;
                for (key, value) in fields {
                    map.serialize_entry(key, value)?;
                }
                map.end()
            }
            OwnedValue::Enum { .. } => {
                Err(ser::Error::custom("an enum value cannot be serialized"))
            }
            OwnedValue::HostObject(host) => Err(ser::Error::custom(format!(
                "a host object ({}) cannot be serialized",
                host.type_name()
            ))),
        }
    }
}

impl OwnedValue {
    /// owned 值 → `serde_json::Value`（JSON 边界）。
    pub fn to_json(&self) -> Result<serde_json::Value, RuntimeError> {
        serde_json::to_value(self)
            .map_err(|err| RuntimeError::internal(format!("json error: {err}")))
    }
}
