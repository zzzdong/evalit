use std::sync::Arc;

use crate::Value;
use crate::runtime::Object;
use crate::runtime::gc::{Gc, Trace};

/// Rust 风格枚举值的运行时表示。
///
/// 变体身份由完整标签 `Enum::Variant` 表示；载荷统一按声明顺序位置存放，
/// 具名变体在编译期已经映射成位置索引。模式匹配只做标签比较与按索引取字段。
#[derive(Debug, Clone)]
pub struct EnumObject {
    tag: Arc<str>,
    fields: Vec<Value>,
}

impl EnumObject {
    pub fn new(tag: Arc<str>, fields: Vec<Value>) -> Self {
        Self { tag, fields }
    }

    pub(crate) fn payload_bytes(&self) -> usize {
        let inline = |value: &Value| match value {
            Value::String(text) => text.len(),
            _ => 0,
        };
        std::mem::size_of::<Self>()
            + self.tag.len()
            + self.fields.capacity() * std::mem::size_of::<Value>()
            + self.fields.iter().map(inline).sum::<usize>()
    }

    pub fn tag(&self) -> &str {
        &self.tag
    }

    pub fn tag_arc(&self) -> Arc<str> {
        Arc::clone(&self.tag)
    }

    pub fn fields(&self) -> &[Value] {
        &self.fields
    }

    pub fn get_field(&self, index: usize) -> Option<Value> {
        self.fields.get(index).cloned()
    }
}

impl Trace for EnumObject {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        for value in &self.fields {
            if let Value::Object(gc) = value {
                gc.trace(worklist);
            }
        }
    }
}
