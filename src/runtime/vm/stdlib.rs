//! 默认全局内建函数。
//!
//! 这些函数在 `Environment::new()` 时以静态 `NativeSpec` 注册，脚本无需宿主
//! 额外注入即可使用；它们只做纯计算或通过 `VM` 访问堆/调用脚本函数。

use std::sync::Arc;

use crate::{
    Environment, RuntimeError, Value,
    bytecode::Module,
    runtime::{
        Object, VM,
        vm::native::{NativeCall, NativeSpec},
    },
};

/// 注册全部默认全局函数。
pub fn install_builtins(env: &mut Environment) {
    env.define_builtin_function("type", &SPEC_TYPE);
    env.define_builtin_function("tostring", &SPEC_TOSTRING);
    env.define_builtin_function("tonumber", &SPEC_TONUMBER);
    env.define_builtin_function("len", &SPEC_LEN);
    env.define_builtin_function("assert", &SPEC_ASSERT);
    env.define_builtin_function("error", &SPEC_ERROR);
    env.define_builtin_function("pcall", &SPEC_PCALL);
    env.define_builtin_function("pairs", &SPEC_PAIRS);
    env.define_builtin_function("spawn", &SPEC_SPAWN);
}

static SPEC_TYPE: NativeSpec = NativeSpec::function("type", call_type as NativeCall, 1);
static SPEC_TOSTRING: NativeSpec = NativeSpec::function("tostring", call_tostring as NativeCall, 1);
static SPEC_TONUMBER: NativeSpec = NativeSpec::function("tonumber", call_tonumber as NativeCall, 0);
static SPEC_LEN: NativeSpec = NativeSpec::function("len", call_len as NativeCall, 1);
static SPEC_ASSERT: NativeSpec = NativeSpec::function("assert", call_assert as NativeCall, 0);
static SPEC_ERROR: NativeSpec = NativeSpec::function("error", call_error as NativeCall, 0);
static SPEC_PCALL: NativeSpec = NativeSpec::function("pcall", call_pcall as NativeCall, 0);
static SPEC_PAIRS: NativeSpec = NativeSpec::function("pairs", call_pairs as NativeCall, 1);
static SPEC_SPAWN: NativeSpec = NativeSpec::function("spawn", call_spawn as NativeCall, 0);

fn expect_exact(args: &[Value], expected: usize) -> Result<(), RuntimeError> {
    if args.len() != expected {
        return Err(RuntimeError::invalid_argument_count(expected, args.len()));
    }
    Ok(())
}

fn call_type(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    Ok(Value::String(Arc::from(value_type_name(&args[0]))))
}

fn call_tostring(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    let text = match &args[0] {
        Value::String(text) => Arc::clone(text),
        Value::Char(c) => Arc::from(c.to_string()),
        Value::Null => Arc::from("null"),
        Value::Bool(b) => Arc::from(b.to_string()),
        Value::Int(i) => Arc::from(i.to_string()),
        Value::Float(f) => Arc::from(f.to_string()),
        Value::Promise(id) => Arc::from(id.to_string()),
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::String(text) => Arc::from(text.as_str()),
                Object::Function(_) | Object::NativeFunction(_) => Arc::from("<function>"),
                other => Arc::from(format!("{other}")),
            }
        }
    };
    Ok(Value::String(text))
}

fn call_tonumber(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    if args.is_empty() || args.len() > 2 {
        return Err(RuntimeError::invalid_argument_count(1, args.len()));
    }
    if matches!(args[0], Value::Int(_) | Value::Float(_)) {
        return Ok(args[0].clone());
    }
    let Some(text) = args[0].as_string() else {
        return Ok(Value::Null);
    };
    let text = text.trim();

    if let Some(base) = args.get(1) {
        let base = base
            .as_int()
            .ok_or_else(|| RuntimeError::invalid_argument::<i64>(1, base))?;
        if !(2..=36).contains(&base) {
            return Ok(Value::Null);
        }
        return Ok(i64::from_str_radix(text, base as u32)
            .map(Value::Int)
            .unwrap_or(Value::Null));
    }

    if let Ok(value) = text.parse::<i64>() {
        return Ok(Value::Int(value));
    }
    if let Some(hex) = text.strip_prefix("0x").or_else(|| text.strip_prefix("0X"))
        && let Ok(value) = i64::from_str_radix(hex, 16)
    {
        return Ok(Value::Int(value));
    }
    if let Ok(value) = text.parse::<f64>() {
        return Ok(Value::Float(value));
    }
    Ok(Value::Null)
}

fn call_len(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    Ok(Value::Int(args[0].len()?))
}

fn call_assert(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let Some(condition) = args.first() else {
        return Err(RuntimeError::invalid_argument_count(1, 0));
    };
    if condition.is_truthy() {
        Ok(condition.clone())
    } else {
        let message = args
            .get(1)
            .cloned()
            .unwrap_or_else(|| Value::String(Arc::from("assertion failed")));
        Err(RuntimeError::Thrown(message))
    }
}

fn call_error(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let value = args
        .first()
        .cloned()
        .unwrap_or_else(|| Value::String(Arc::from("error")));
    Err(RuntimeError::Thrown(value))
}

fn call_pcall(
    vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let Some(callable) = args.first().cloned() else {
        return Err(RuntimeError::invalid_argument_count(1, 0));
    };
    let outcome = vm.call_value(callable, &args[1..]);
    let result = match outcome {
        Ok(value) => vec![Value::Bool(true), value],
        Err(err) => vec![Value::Bool(false), error_value(err)],
    };
    Ok(vm.new_array(result))
}

fn call_spawn(
    vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let Some(callable) = args.first().cloned() else {
        return Err(RuntimeError::invalid_argument_count(1, 0));
    };
    vm.spawn_script_call(callable, &args[1..])
}

fn call_pairs(
    vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    let pairs: Vec<(Value, Value)> = match &args[0] {
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::Table(table) => table.value_entries(),
                Object::Map(map) => map
                    .entries()
                    .map(|(key, value)| (Value::String(Arc::from(key)), value))
                    .collect(),
                Object::Array(array) => array
                    .iter()
                    .enumerate()
                    .map(|(index, value)| (Value::Int(index as i64), value.clone()))
                    .collect(),
                other => {
                    return Err(RuntimeError::invalid_operation(
                        crate::bytecode::OperateKind::MakeIterator,
                        format!("cannot iterate over {}", other.type_name()),
                    ));
                }
            }
        }
        other => {
            return Err(RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::MakeIterator,
                format!("cannot iterate over {}", value_type_name(other)),
            ));
        }
    };

    let mut rows = Vec::with_capacity(pairs.len());
    for (key, value) in pairs {
        rows.push(vm.new_array(vec![key, value]));
    }
    Ok(vm.new_array(rows))
}

pub fn error_value(err: RuntimeError) -> Value {
    match err {
        RuntimeError::Thrown(value) => value,
        other => Value::String(Arc::from(other.to_string())),
    }
}

pub fn value_type_name(value: &Value) -> &'static str {
    match value {
        Value::Null => "null",
        Value::Bool(_) => "bool",
        Value::Int(_) => "int",
        Value::Float(_) => "float",
        Value::Char(_) => "char",
        Value::String(_) => "string",
        Value::Promise(_) => "promise",
        Value::Object(gc) => match &*gc.borrow() {
            Object::Array(_) => "array",
            Object::Map(_) => "map",
            Object::Table(_) => "table",
            Object::Function(_) | Object::NativeFunction(_) => "function",
            Object::Host(host) => host.type_name(),
            Object::Range(_) => "range",
            Object::Struct(_) => "struct",
            Object::Enum(_) => "enum",
            Object::Tuple(_) => "tuple",
            Object::Ordinary(_) => "object",
            Object::String(_) => "string",
            Object::Boolean(_) => "bool",
            Object::Integer(_) => "int",
            Object::Float(_) => "float",
            Object::Enumerator(_) => "enumerator",
        },
    }
}
