use std::collections::HashMap;

use crate::{RuntimeError, Value};

/// MapObject - 运行时映射对象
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