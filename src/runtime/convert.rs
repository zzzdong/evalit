//! Rust ↔ 脚本的值转换。
//!
//! # 两个方向
//!
//! - [`ToValue`]：Rust 值 → 脚本值。**需要 VM**：数组、map、宿主对象都要
//!   在堆上分配，而堆属于 VM。
//! - [`FromValue`]：脚本值 → Rust 值。函数本身不接收 VM，但读取容器
//!   （数组 / map / struct）会解引用 `Gc`，因此**必须在所属 VM 仍存活时调用**；
//!   跨 VM 边界请先快照成 [`crate::OwnedValue`]。
//!
//! `Value` 与 `OwnedValue` 之间有意**不提供** `ToValue` / `FromValue`：前者会
//! 让一个 VM 的 `Gc` 句柄被复制进另一个 VM，或让 `eval::<Value>` 在 VM 析构后
//! 返回悬垂句柄；需要宿主持有的结果一律走 `OwnedValue`。
//!
//! # 为什么 `ToValue` 要 VM
//!
//! 环境（[`crate::runtime::Environment`]）在 VM 之前就存在——编译期需要先知道
//! 有哪些宿主变量名。但堆在 VM 构造时才诞生。因此「需要堆的值」不能提前算好，
//! 只能延迟到 VM 就绪之后再物化（见 `Environment::insert_host`）。
//!
//! # serde 桥接
//!
//! 开启 `serde` feature 后，`Value` 本身实现 `Serialize` / `Deserialize`，
//! 于是**任意** Rust 数据结构都能双向转换：
//!
//! ```ignore
//! #[derive(Serialize, Deserialize)]
//! struct User { id: u64, name: String }
//!
//! // Rust → 脚本（字段映射）
//! let value = evalit::to_value(&user, &mut vm)?;
//!
//! // 脚本 → Rust
//! let user: User = evalit::from_value(&value)?;
//! ```

use std::collections::{BTreeMap, HashMap};

use crate::RuntimeError;
use crate::runtime::Value;
use crate::runtime::vm::VM;

/// Rust 值 → 脚本值。
///
/// 需要堆分配的类型（数组、map）通过 `vm` 分配；标量类型直接返回值。
pub trait ToValue {
    /// 把 Rust 值转换成脚本值。
    fn to_value(&self, vm: &mut VM) -> Result<Value, RuntimeError>;
}

/// 脚本值 → Rust 值。
pub trait FromValue: Sized {
    /// 类型不匹配时返回错误。
    fn from_value(value: &Value) -> Result<Self, RuntimeError>;
}

// ---------------------------------------------------------------------------
// 标量
// ---------------------------------------------------------------------------

macro_rules! impl_scalar {
    ($t:ty, $variant:ident, $as:ident) => {
        impl ToValue for $t {
            fn to_value(&self, _vm: &mut VM) -> Result<Value, RuntimeError> {
                Ok(Value::$variant(*self))
            }
        }

        impl FromValue for $t {
            fn from_value(value: &Value) -> Result<Self, RuntimeError> {
                value
                    .$as()
                    .ok_or_else(|| RuntimeError::invalid_type::<$t>(value.clone()))
            }
        }
    };
}

impl_scalar!(i64, Int, as_int);
impl_scalar!(f64, Float, as_float);
impl_scalar!(bool, Bool, as_bool);
impl_scalar!(char, Char, as_char);

impl ToValue for i32 {
    fn to_value(&self, _vm: &mut VM) -> Result<Value, RuntimeError> {
        Ok(Value::Int(*self as i64))
    }
}

impl FromValue for i32 {
    fn from_value(value: &Value) -> Result<Self, RuntimeError> {
        value
            .as_int()
            .and_then(|v| i32::try_from(v).ok())
            .ok_or_else(|| RuntimeError::invalid_type::<i32>(value.clone()))
    }
}

impl ToValue for String {
    fn to_value(&self, _vm: &mut VM) -> Result<Value, RuntimeError> {
        Ok(Value::from(self.as_str()))
    }
}

impl FromValue for String {
    fn from_value(value: &Value) -> Result<Self, RuntimeError> {
        value
            .as_string()
            .map(|s| s.to_string())
            .ok_or_else(|| RuntimeError::invalid_type::<String>(value.clone()))
    }
}

impl ToValue for &str {
    fn to_value(&self, _vm: &mut VM) -> Result<Value, RuntimeError> {
        Ok(Value::from(*self))
    }
}

impl FromValue for crate::runtime::Null {
    fn from_value(value: &Value) -> Result<Self, RuntimeError> {
        match value {
            Value::Null => Ok(crate::runtime::Null),
            _ => Err(RuntimeError::invalid_type::<crate::runtime::Null>(
                value.clone(),
            )),
        }
    }
}

impl<T: ToValue + ?Sized> ToValue for &T {
    fn to_value(&self, vm: &mut VM) -> Result<Value, RuntimeError> {
        (**self).to_value(vm)
    }
}

impl<T: ToValue + ?Sized> ToValue for Box<T> {
    fn to_value(&self, vm: &mut VM) -> Result<Value, RuntimeError> {
        (**self).to_value(vm)
    }
}

impl<T: ToValue + ?Sized> ToValue for std::rc::Rc<T> {
    fn to_value(&self, vm: &mut VM) -> Result<Value, RuntimeError> {
        (**self).to_value(vm)
    }
}

impl<T: ToValue + ?Sized> ToValue for std::sync::Arc<T> {
    fn to_value(&self, vm: &mut VM) -> Result<Value, RuntimeError> {
        (**self).to_value(vm)
    }
}

impl<T: ToValue> ToValue for Option<T> {
    fn to_value(&self, vm: &mut VM) -> Result<Value, RuntimeError> {
        match self {
            Some(value) => value.to_value(vm),
            None => Ok(Value::Null),
        }
    }
}

impl<T: FromValue> FromValue for Option<T> {
    fn from_value(value: &Value) -> Result<Self, RuntimeError> {
        if matches!(value, Value::Null) {
            Ok(None)
        } else {
            T::from_value(value).map(Some)
        }
    }
}

// ---------------------------------------------------------------------------
// 容器
// ---------------------------------------------------------------------------

impl<T: ToValue> ToValue for Vec<T> {
    fn to_value(&self, vm: &mut VM) -> Result<Value, RuntimeError> {
        let mut items = Vec::with_capacity(self.len());
        for item in self {
            items.push(item.to_value(vm)?);
        }
        Ok(vm.new_array(items))
    }
}

impl<T: FromValue + 'static> FromValue for Vec<T> {
    fn from_value(value: &Value) -> Result<Self, RuntimeError> {
        let items = value
            .as_array()
            .ok_or_else(|| RuntimeError::invalid_type::<Vec<T>>(value.clone()))?;
        items.iter().map(T::from_value).collect()
    }
}

impl<T: ToValue + 'static> ToValue for HashMap<String, T> {
    fn to_value(&self, vm: &mut VM) -> Result<Value, RuntimeError> {
        let mut entries = BTreeMap::new();
        for (key, value) in self {
            entries.insert(key.clone(), value.to_value(vm)?);
        }
        Ok(vm.new_map(entries))
    }
}

impl<T: FromValue + 'static> FromValue for HashMap<String, T> {
    fn from_value(value: &Value) -> Result<Self, RuntimeError> {
        Ok(BTreeMap::<String, T>::from_value(value)?
            .into_iter()
            .collect())
    }
}

impl<T: ToValue + 'static> ToValue for BTreeMap<String, T> {
    fn to_value(&self, vm: &mut VM) -> Result<Value, RuntimeError> {
        let mut entries = BTreeMap::new();
        for (key, value) in self {
            entries.insert(key.clone(), value.to_value(vm)?);
        }
        Ok(vm.new_map(entries))
    }
}

impl<T: FromValue + 'static> FromValue for BTreeMap<String, T> {
    fn from_value(value: &Value) -> Result<Self, RuntimeError> {
        let entries = value
            .as_map()
            .ok_or_else(|| RuntimeError::invalid_type::<BTreeMap<String, T>>(value.clone()))?;
        entries
            .iter()
            .map(|(key, item)| T::from_value(item).map(|item| (key.clone(), item)))
            .collect()
    }
}

// ---------------------------------------------------------------------------
// 元组
// ---------------------------------------------------------------------------

macro_rules! impl_tuple {
    ($($name:ident),+) => {
        #[allow(non_snake_case)]
        impl<$($name: ToValue),+> ToValue for ($($name,)+) {
            fn to_value(&self, vm: &mut VM) -> Result<Value, RuntimeError> {
                let ($($name,)+) = self;
                let mut items = Vec::new();
                $(items.push($name.to_value(vm)?);)+
                Ok(vm.new_array(items))
            }
        }

        #[allow(non_snake_case)]
        impl<$($name: FromValue + 'static),+> FromValue for ($($name,)+) {
            fn from_value(value: &Value) -> Result<Self, RuntimeError> {
                let items = value
                    .as_array()
                    .ok_or_else(|| RuntimeError::invalid_type::<Self>(value.clone()))?;
                let mut iter = items.iter();
                Ok(($(
                    $name::from_value(
                        iter.next()
                            .ok_or_else(|| RuntimeError::invalid_argument_count(0, items.len()))?,
                    )?,
                )+))
            }
        }
    };
}

impl_tuple!(A);
impl_tuple!(A, B);
impl_tuple!(A, B, C);
impl_tuple!(A, B, C, D);
