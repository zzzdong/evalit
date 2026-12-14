use std::collections::HashMap;

use crate::runtime::Object;
use crate::runtime::gc::Trace;
use crate::{RuntimeError, Value};

#[derive(Debug, Clone)]
pub struct StructObject {
    fields: HashMap<String, Value>,
}

impl StructObject {
    pub fn new() -> Self {
        Self {
            fields: HashMap::new(),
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
