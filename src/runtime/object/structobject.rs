use std::collections::BTreeMap;

use crate::Value;
use crate::runtime::Object;
use crate::runtime::gc::Trace;

#[derive(Debug, Clone)]
pub struct StructObject {
    fields: BTreeMap<String, Value>,
}

impl StructObject {
    pub fn new() -> Self {
        Self {
            fields: BTreeMap::new(),
        }
    }

    pub fn make_field(&mut self, name: String, value: Value) {
        self.fields.insert(name, value);
    }

    pub fn get_field(&self, name: &str) -> Option<Value> {
        self.fields.get(name).cloned()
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
