use crate::{RuntimeError, Value};

use super::OperateKind;

/// TupleObject - 运行时元组对象
#[derive(Debug)]
pub struct TupleObject {
    elements: Vec<Value>,
}

impl TupleObject {
    pub fn new(elements: Vec<Value>) -> Self {
        Self { elements }
    }

    pub fn len(&self) -> usize {
        self.elements.len()
    }

    pub fn get(&self, index: usize) -> Option<Value> {
        self.elements.get(index).cloned()
    }
}
