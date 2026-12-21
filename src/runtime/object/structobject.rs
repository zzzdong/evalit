use std::collections::BTreeMap;
use std::sync::Arc;

use crate::Value;
use crate::runtime::Object;
use crate::runtime::gc::Trace;

#[derive(Debug, Clone)]
pub struct StructObject {
    /// 结构体类型名。模式匹配用它做运行期类型标签检查。
    type_name: Arc<str>,
    fields: BTreeMap<String, Value>,
}

impl StructObject {
    pub fn new() -> Self {
        Self::with_type(Arc::from(""))
    }

    pub fn with_type(type_name: Arc<str>) -> Self {
        Self {
            type_name,
            fields: BTreeMap::new(),
        }
    }

    pub(crate) fn payload_bytes(&self) -> usize {
        let inline = |value: &Value| match value {
            Value::String(text) => text.len(),
            _ => 0,
        };
        std::mem::size_of::<Self>()
            + self.fields.len() * (std::mem::size_of::<(String, Value)>() + 32)
            + self
                .fields
                .iter()
                .map(|(key, value)| key.len() + inline(value))
                .sum::<usize>()
    }

    pub fn type_name(&self) -> &str {
        &self.type_name
    }

    pub fn type_name_arc(&self) -> Arc<str> {
        Arc::clone(&self.type_name)
    }

    pub fn make_field(&mut self, name: String, value: Value) {
        self.fields.insert(name, value);
    }

    pub fn get_field(&self, name: &str) -> Option<Value> {
        self.fields.get(name).cloned()
    }

    /// 全部字段（按字段名排序），供 serde 桥接与宿主读回使用。
    pub fn entries(&self) -> impl Iterator<Item = (String, Value)> + '_ {
        self.fields
            .iter()
            .map(|(key, value)| (key.clone(), value.clone()))
    }
}

impl Default for StructObject {
    fn default() -> Self {
        Self::new()
    }
}

impl Trace for StructObject {
    fn trace(&self, worklist: &mut Vec<crate::runtime::gc::Gc<Object>>) {
        for value in self.fields.values() {
            if let Value::Object(gc) = value {
                gc.trace(worklist);
            }
        }
    }
}
