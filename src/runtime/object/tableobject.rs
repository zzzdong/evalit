use std::collections::BTreeMap;
use std::sync::Arc;

use crate::runtime::Object;
use crate::runtime::gc::{Gc, Trace};
use crate::{RuntimeError, Value, bytecode::OperateKind};

/// 表键的确定性表示。
///
/// 为保持现有仓库的确定性遍历语义，键用有序容器存放。布尔/整数/浮点/
/// 字符/字符串按键值排序，对象键按 `Gc` 句柄排序（同一次运行内稳定）。
#[derive(Debug, Clone)]
pub enum TableKey {
    Bool(bool),
    Int(i64),
    Float(u64),
    Char(char),
    String(Arc<str>),
    Object(Gc<Object>),
}

impl TableKey {
    pub fn from_value(value: &Value, kind: OperateKind) -> Result<Self, RuntimeError> {
        match value {
            Value::Bool(value) => Ok(TableKey::Bool(*value)),
            Value::Int(value) => Ok(TableKey::Int(*value)),
            Value::Float(value) => {
                if value.is_nan() {
                    return Err(RuntimeError::invalid_operation(
                        kind,
                        "NaN cannot be used as a table key",
                    ));
                }
                // `i64::MAX as f64` 等于 2^63（不可精确表示），用排他上界避免
                // 把 2^63 饱和成 i64::MAX 与整数键混淆。
                const I64_MIN_F64: f64 = -9_223_372_036_854_775_808.0;
                const I64_MAX_EXCLUSIVE_F64: f64 = 9_223_372_036_854_775_808.0;
                if value.is_finite()
                    && value.fract() == 0.0
                    && *value >= I64_MIN_F64
                    && *value < I64_MAX_EXCLUSIVE_F64
                {
                    Ok(TableKey::Int(*value as i64))
                } else {
                    Ok(TableKey::Float(value.to_bits()))
                }
            }
            Value::Char(value) => Ok(TableKey::Char(*value)),
            Value::String(value) => Ok(TableKey::String(Arc::clone(value))),
            Value::Object(gc) => Ok(TableKey::Object(*gc)),
            Value::Null => Err(RuntimeError::invalid_operation(
                kind,
                "null cannot be used as a table key",
            )),
            Value::HostAwaitable(_) => Err(RuntimeError::invalid_operation(
                kind,
                "awaitable cannot be used as a table key",
            )),
        }
    }

    pub fn to_value(&self) -> Value {
        match self {
            TableKey::Bool(value) => Value::Bool(*value),
            TableKey::Int(value) => Value::Int(*value),
            TableKey::Float(bits) => Value::Float(f64::from_bits(*bits)),
            TableKey::Char(value) => Value::Char(*value),
            TableKey::String(value) => Value::String(Arc::clone(value)),
            TableKey::Object(gc) => Value::Object(*gc),
        }
    }
}

impl PartialEq for TableKey {
    fn eq(&self, other: &Self) -> bool {
        self.cmp(other) == std::cmp::Ordering::Equal
    }
}

impl Eq for TableKey {}

impl PartialOrd for TableKey {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for TableKey {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        fn rank(key: &TableKey) -> u8 {
            match key {
                TableKey::Bool(_) => 0,
                TableKey::Int(_) => 1,
                TableKey::Float(_) => 2,
                TableKey::Char(_) => 3,
                TableKey::String(_) => 4,
                TableKey::Object(_) => 5,
            }
        }
        match (self, other) {
            (TableKey::Bool(a), TableKey::Bool(b)) => a.cmp(b),
            (TableKey::Int(a), TableKey::Int(b)) => a.cmp(b),
            (TableKey::Float(a), TableKey::Float(b)) => a.cmp(b),
            (TableKey::Char(a), TableKey::Char(b)) => a.cmp(b),
            (TableKey::String(a), TableKey::String(b)) => a.cmp(b),
            (TableKey::Object(a), TableKey::Object(b)) => a.cmp(b),
            _ => rank(self).cmp(&rank(other)),
        }
    }
}

impl Trace for TableKey {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        if let TableKey::Object(gc) = self {
            gc.trace(worklist);
        }
    }
}

/// 动态表：统一承载数组式整数键与字符串/任意键值。
#[derive(Debug, Clone, Default)]
pub struct TableObject {
    entries: BTreeMap<TableKey, Value>,
}

impl TableObject {
    pub(crate) fn payload_bytes(&self) -> usize {
        let inline = |value: &Value| match value {
            Value::String(text) => text.len(),
            _ => 0,
        };
        let key_bytes = |key: &TableKey| match key {
            TableKey::String(text) => text.len(),
            _ => 0,
        };
        std::mem::size_of::<Self>()
            + self.entries.len() * (std::mem::size_of::<(TableKey, Value)>() + 32)
            + self
                .entries
                .iter()
                .map(|(key, value)| key_bytes(key) + inline(value))
                .sum::<usize>()
    }

    pub fn new() -> Self {
        Self::default()
    }

    pub fn len(&self) -> usize {
        self.entries.len()
    }

    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    pub fn get(&self, key: &Value) -> Result<Value, RuntimeError> {
        let key = TableKey::from_value(key, OperateKind::IndexGet)?;
        Ok(self.entries.get(&key).cloned().unwrap_or(Value::Null))
    }

    /// 读取字符串键（属性访问/宿主桥接）。
    pub fn get_string(&self, key: &str) -> Value {
        self.entries
            .get(&TableKey::String(Arc::from(key)))
            .cloned()
            .unwrap_or(Value::Null)
    }

    /// 写入任意键；写入 `null` 等价于删除键（与 Lua 的 nil 语义一致）。
    pub fn set(&mut self, key: &Value, value: Value) -> Result<(), RuntimeError> {
        let key = TableKey::from_value(key, OperateKind::IndexSet)?;
        if matches!(value, Value::Null) {
            self.entries.remove(&key);
        } else {
            self.entries.insert(key, value);
        }
        Ok(())
    }

    pub fn set_string(&mut self, key: &str, value: Value) -> Result<(), RuntimeError> {
        self.set(&Value::from(key), value)
    }

    pub fn remove(&mut self, key: &Value) -> Result<Value, RuntimeError> {
        let key = TableKey::from_value(key, OperateKind::IndexSet)?;
        Ok(self.entries.remove(&key).unwrap_or(Value::Null))
    }

    pub fn contains(&self, key: &Value) -> Result<bool, RuntimeError> {
        let key = TableKey::from_value(key, OperateKind::IndexGet)?;
        Ok(self.entries.contains_key(&key))
    }

    pub fn clear(&mut self) {
        self.entries.clear();
    }

    /// 从 1 开始连续整数键的个数（数组式表长度）。
    pub fn array_len(&self) -> i64 {
        let mut len = 0i64;
        while self.entries.contains_key(&TableKey::Int(len + 1)) {
            len += 1;
        }
        len
    }

    pub fn push_array(&mut self, value: Value) {
        let index = self.array_len() + 1;
        self.entries.insert(TableKey::Int(index), value);
    }

    pub fn pop_array(&mut self) -> Value {
        let len = self.array_len();
        if len == 0 {
            Value::Null
        } else {
            self.entries
                .remove(&TableKey::Int(len))
                .unwrap_or(Value::Null)
        }
    }

    pub fn entries(&self) -> impl Iterator<Item = (&TableKey, &Value)> {
        self.entries.iter()
    }

    pub fn keys(&self) -> Vec<Value> {
        self.entries.keys().map(TableKey::to_value).collect()
    }

    /// 键值对快照（供 `pairs` / 宿主遍历使用）。
    pub fn value_entries(&self) -> Vec<(Value, Value)> {
        self.entries
            .iter()
            .map(|(key, value)| (key.to_value(), value.clone()))
            .collect()
    }

    /// 按字符串键导出，供 serde 与宿主 `as_map` 读取。
    pub fn string_entries(&self) -> Vec<(String, Value)> {
        self.entries
            .iter()
            .filter_map(|(key, value)| match key {
                TableKey::String(key) => Some((key.to_string(), value.clone())),
                _ => None,
            })
            .collect()
    }
}

impl Trace for TableObject {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        for (key, value) in &self.entries {
            key.trace(worklist);
            if let Value::Object(gc) = value {
                gc.trace(worklist);
            }
        }
    }
}
