use crate::{RuntimeError, Value};

use super::Range;

/// StringObject - 用于方法调用的包装类型（Value::String 为主存储）
#[derive(Debug)]
pub struct StringObject {
    value: String,
}

impl StringObject {
    pub fn new(value: String) -> Self {
        Self { value }
    }

    pub fn as_str(&self) -> &str {
        &self.value
    }
}