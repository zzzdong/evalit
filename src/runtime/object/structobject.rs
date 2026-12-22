use std::collections::BTreeMap;
use std::sync::Arc;

use crate::RuntimeError;
use crate::Value;
use crate::bytecode::{OperateKind, StructLayout};
use crate::runtime::Object;
use crate::runtime::gc::Trace;

/// 结构体字段存储：脚本封闭 struct 用固定槽位；宿主/serde 动态 struct 用名字 map。
#[derive(Debug, Clone)]
enum StructFields {
    Slots(Box<[Value]>),
    Map(BTreeMap<String, Value>),
}

/// 结构体对象。
///
/// - **脚本声明的 struct**：编译期固定布局（`layout` 为 `Some`），字段按 layout 槽位
///   连续存放；`FieldGet/FieldSet` 走 `get_slot/set_slot`，运行期禁止增删字段。
/// - **宿主/serde 构造的 struct**：没有脚本布局（`layout` 为 `None`），保留名字 map
///   的动态读写语义（`OwnedValue::Struct` / `VM::new_struct`）。
#[derive(Debug, Clone)]
pub struct StructObject {
    /// 结构体类型名。模式匹配/typeof/错误信息用它做运行期类型标签。
    type_name: Arc<str>,
    /// 脚本封闭 struct 的固定布局；`None` 表示动态/开放 struct。
    layout: Option<Arc<StructLayout>>,
    fields: StructFields,
}

impl StructObject {
    pub fn new() -> Self {
        Self::with_type(Arc::from(""))
    }

    /// 动态/开放 struct（宿主/serde 路径）。
    pub fn with_type(type_name: Arc<str>) -> Self {
        Self {
            type_name,
            layout: None,
            fields: StructFields::Map(BTreeMap::new()),
        }
    }

    /// 脚本封闭 struct：按固定布局分配字段槽，初值均为 `null`。
    pub fn with_layout(layout: Arc<StructLayout>) -> Self {
        let type_name = Arc::clone(&layout.name);
        let fields = vec![Value::Null; layout.fields.len()].into_boxed_slice();
        Self {
            type_name,
            layout: Some(layout),
            fields: StructFields::Slots(fields),
        }
    }

    pub(crate) fn payload_bytes(&self) -> usize {
        let inline = |value: &Value| match value {
            Value::String(text) => text.len(),
            _ => 0,
        };
        let base = std::mem::size_of::<Self>() + self.type_name.len();
        match &self.fields {
            StructFields::Slots(values) => {
                base + values.len() * std::mem::size_of::<Value>()
                    + values.iter().map(inline).sum::<usize>()
            }
            StructFields::Map(fields) => {
                base + fields.len() * (std::mem::size_of::<(String, Value)>() + 32)
                    + fields
                        .iter()
                        .map(|(key, value)| key.len() + inline(value))
                        .sum::<usize>()
            }
        }
    }

    pub fn type_name(&self) -> &str {
        &self.type_name
    }

    pub fn type_name_arc(&self) -> Arc<str> {
        Arc::clone(&self.type_name)
    }

    pub fn layout(&self) -> Option<&Arc<StructLayout>> {
        self.layout.as_ref()
    }

    pub fn is_closed(&self) -> bool {
        self.layout.is_some()
    }

    /// 按字段名读取（`PropGet` 动态路径 / 模式匹配回退 / serde）。
    pub fn get_field(&self, name: &str) -> Option<Value> {
        match (&self.fields, &self.layout) {
            (StructFields::Slots(slots), Some(layout)) => {
                let slot = layout.slot(name)?;
                slots.get(slot).cloned()
            }
            (StructFields::Map(fields), _) => fields.get(name).cloned(),
            // layout 与字段存储不匹配属于内部不变量破坏。
            (StructFields::Slots(_), None) => None,
        }
    }

    /// 按字段名写入：
    /// - 封闭脚本 struct：只允许写已声明字段（未知字段报 `MissingPropertySetter`）；
    /// - 开放动态 struct：插入/覆盖任意字段。
    pub fn set_field(&mut self, name: &str, value: Value) -> Result<(), RuntimeError> {
        match (&mut self.fields, &self.layout) {
            (StructFields::Slots(slots), Some(layout)) => {
                let Some(slot) = layout.slot(name) else {
                    return Err(RuntimeError::MissingPropertySetter {
                        object: self.type_name.to_string(),
                        property: name.to_string(),
                    });
                };
                if slot >= slots.len() {
                    return Err(RuntimeError::internal(format!(
                        "struct `{}` field `{name}` slot {slot} out of range",
                        self.type_name
                    )));
                }
                slots[slot] = value;
                Ok(())
            }
            (StructFields::Map(fields), _) => {
                fields.insert(name.to_string(), value);
                Ok(())
            }
            (StructFields::Slots(_), None) => Err(RuntimeError::internal(
                "closed struct is missing its layout",
            )),
        }
    }

    /// 封闭脚本 struct 的字段槽读取；layout id 不匹配时返回运行期错误。
    pub fn get_slot(&self, layout_id: u32, slot: usize) -> Result<Value, RuntimeError> {
        let Some(layout) = &self.layout else {
            return Err(RuntimeError::invalid_operation(
                OperateKind::PropertyGet,
                format!(
                    "field slot access requires a closed script struct, got dynamic `{}`",
                    self.type_name
                ),
            ));
        };
        if layout.id != layout_id {
            return Err(RuntimeError::invalid_operation(
                OperateKind::PropertyGet,
                format!(
                    "struct layout mismatch: expected layout {layout_id}, got layout {} (`{}`)",
                    layout.id, layout.name
                ),
            ));
        }
        let StructFields::Slots(slots) = &self.fields else {
            return Err(RuntimeError::internal(
                "closed struct is missing its slot storage",
            ));
        };
        slots.get(slot).cloned().ok_or_else(|| {
            RuntimeError::invalid_operation(
                OperateKind::PropertyGet,
                format!(
                    "field slot {slot} is out of range for struct `{}`",
                    layout.name
                ),
            )
        })
    }

    /// 封闭脚本 struct 的字段槽写入；layout id 不匹配/槽越界返回运行期错误。
    pub fn set_slot(
        &mut self,
        layout_id: u32,
        slot: usize,
        value: Value,
    ) -> Result<(), RuntimeError> {
        let Some(layout) = &self.layout else {
            return Err(RuntimeError::invalid_operation(
                OperateKind::PropertySet,
                format!(
                    "field slot write requires a closed script struct, got dynamic `{}`",
                    self.type_name
                ),
            ));
        };
        if layout.id != layout_id {
            return Err(RuntimeError::invalid_operation(
                OperateKind::PropertySet,
                format!(
                    "struct layout mismatch: expected layout {layout_id}, got layout {} (`{}`)",
                    layout.id, layout.name
                ),
            ));
        }
        let StructFields::Slots(slots) = &mut self.fields else {
            return Err(RuntimeError::internal(
                "closed struct is missing its slot storage",
            ));
        };
        let Some(cell) = slots.get_mut(slot) else {
            return Err(RuntimeError::invalid_operation(
                OperateKind::PropertySet,
                format!(
                    "field slot {slot} is out of range for struct `{}`",
                    layout.name
                ),
            ));
        };
        *cell = value;
        Ok(())
    }

    /// 开放动态 struct 的构造期字段插入（`VM::new_struct` / 旧内部调用）。
    pub fn make_field(&mut self, name: String, value: Value) {
        if let StructFields::Map(fields) = &mut self.fields {
            fields.insert(name, value);
        } else if let Err(err) = self.set_field(&name, value) {
            debug_assert!(false, "make_field on closed struct failed: {err}");
        }
    }

    /// 全部字段（封闭 struct 按布局顺序，开放 struct 按字段名排序）；
    /// 供 serde 桥接、宿主读回与快照使用。
    pub fn entries(&self) -> Vec<(String, Value)> {
        match (&self.fields, &self.layout) {
            (StructFields::Slots(slots), Some(layout)) => layout
                .fields
                .iter()
                .zip(slots.iter())
                .map(|(name, value)| (name.to_string(), value.clone()))
                .collect(),
            (StructFields::Map(fields), _) => fields
                .iter()
                .map(|(key, value)| (key.clone(), value.clone()))
                .collect(),
            (StructFields::Slots(_), None) => Vec::new(),
        }
    }
}

impl Default for StructObject {
    fn default() -> Self {
        Self::new()
    }
}

impl Trace for StructObject {
    fn trace(&self, worklist: &mut Vec<crate::runtime::gc::Gc<Object>>) {
        match &self.fields {
            StructFields::Slots(values) => {
                for value in values {
                    if let Value::Object(gc) = value {
                        gc.trace(worklist);
                    }
                }
            }
            StructFields::Map(fields) => {
                for value in fields.values() {
                    if let Value::Object(gc) = value {
                        gc.trace(worklist);
                    }
                }
            }
        }
    }
}
