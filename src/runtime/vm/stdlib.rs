//! 默认全局内建函数。
//!
//! 这些函数在 `Environment::new()` 时以静态 `NativeSpec` 注册，脚本无需宿主
//! 额外注入即可使用；它们只做纯计算或通过 `VM` 访问堆/调用脚本函数。
//!
//! 命名与行为参考 Rust 标准库：`print`/`println`、`max`/`min`、`abs`、`clamp`、
//! `floor`/`ceil`/`round`、`sqrt`、`is_*`/`to_*` 等。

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
    env.define_builtin_function("print", &SPEC_PRINT);
    env.define_builtin_function("println", &SPEC_PRINTLN);
    env.define_builtin_function("format", &SPEC_FORMAT);
    env.define_builtin_function("max", &SPEC_MAX);
    env.define_builtin_function("min", &SPEC_MIN);
    env.define_builtin_function("abs", &SPEC_ABS);
    env.define_builtin_function("clamp", &SPEC_CLAMP);
    env.define_builtin_function("floor", &SPEC_FLOOR);
    env.define_builtin_function("ceil", &SPEC_CEIL);
    env.define_builtin_function("round", &SPEC_ROUND);
    env.define_builtin_function("sqrt", &SPEC_SQRT);
    env.define_builtin_function("type_of", &SPEC_TYPE_OF);
    env.define_builtin_function("is_null", &SPEC_IS_NULL);
    env.define_builtin_function("is_bool", &SPEC_IS_BOOL);
    env.define_builtin_function("is_int", &SPEC_IS_INT);
    env.define_builtin_function("is_float", &SPEC_IS_FLOAT);
    env.define_builtin_function("is_string", &SPEC_IS_STRING);
    env.define_builtin_function("is_object", &SPEC_IS_OBJECT);
    env.define_builtin_function("is_function", &SPEC_IS_FUNCTION);
    env.define_builtin_function("to_int", &SPEC_TO_INT);
    env.define_builtin_function("to_float", &SPEC_TO_FLOAT);
    env.define_builtin_function("to_bool", &SPEC_TO_BOOL);
    env.define_builtin_function("to_string", &SPEC_TO_STRING);
    env.define_builtin_function("repr", &SPEC_REPR);
    env.define_builtin_function("panic", &SPEC_PANIC);
    env.define_builtin_function("json_parse", &SPEC_JSON_PARSE);
    env.define_builtin_function("json_stringify", &SPEC_JSON_STRINGIFY);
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
static SPEC_PRINT: NativeSpec = NativeSpec::function("print", call_print as NativeCall, 0);
static SPEC_PRINTLN: NativeSpec = NativeSpec::function("println", call_println as NativeCall, 0);
static SPEC_FORMAT: NativeSpec = NativeSpec::function("format", call_format as NativeCall, 1);
static SPEC_MAX: NativeSpec = NativeSpec::function("max", call_max as NativeCall, 2);
static SPEC_MIN: NativeSpec = NativeSpec::function("min", call_min as NativeCall, 2);
static SPEC_ABS: NativeSpec = NativeSpec::function("abs", call_abs as NativeCall, 1);
static SPEC_CLAMP: NativeSpec = NativeSpec::function("clamp", call_clamp as NativeCall, 3);
static SPEC_FLOOR: NativeSpec = NativeSpec::function("floor", call_floor as NativeCall, 1);
static SPEC_CEIL: NativeSpec = NativeSpec::function("ceil", call_ceil as NativeCall, 1);
static SPEC_ROUND: NativeSpec = NativeSpec::function("round", call_round as NativeCall, 1);
static SPEC_SQRT: NativeSpec = NativeSpec::function("sqrt", call_sqrt as NativeCall, 1);
static SPEC_TYPE_OF: NativeSpec = NativeSpec::function("type_of", call_type_of as NativeCall, 1);
static SPEC_IS_NULL: NativeSpec = NativeSpec::function("is_null", call_is_null as NativeCall, 1);
static SPEC_IS_BOOL: NativeSpec = NativeSpec::function("is_bool", call_is_bool as NativeCall, 1);
static SPEC_IS_INT: NativeSpec = NativeSpec::function("is_int", call_is_int as NativeCall, 1);
static SPEC_IS_FLOAT: NativeSpec = NativeSpec::function("is_float", call_is_float as NativeCall, 1);
static SPEC_IS_STRING: NativeSpec = NativeSpec::function("is_string", call_is_string as NativeCall, 1);
static SPEC_IS_OBJECT: NativeSpec = NativeSpec::function("is_object", call_is_object as NativeCall, 1);
static SPEC_IS_FUNCTION: NativeSpec = NativeSpec::function("is_function", call_is_function as NativeCall, 1);
static SPEC_TO_INT: NativeSpec = NativeSpec::function("to_int", call_to_int as NativeCall, 1);
static SPEC_TO_FLOAT: NativeSpec = NativeSpec::function("to_float", call_to_float as NativeCall, 1);
static SPEC_TO_BOOL: NativeSpec = NativeSpec::function("to_bool", call_to_bool as NativeCall, 1);
static SPEC_TO_STRING: NativeSpec = NativeSpec::function("to_string", call_to_string as NativeCall, 1);
static SPEC_REPR: NativeSpec = NativeSpec::function("repr", call_repr as NativeCall, 1);
static SPEC_PANIC: NativeSpec = NativeSpec::function("panic", call_panic as NativeCall, 1);
static SPEC_JSON_PARSE: NativeSpec =
    NativeSpec::function("json_parse", call_json_parse as NativeCall, 1);
static SPEC_JSON_STRINGIFY: NativeSpec =
    NativeSpec::function("json_stringify", call_json_stringify as NativeCall, 1);

pub(crate) fn expect_exact(args: &[Value], expected: usize) -> Result<(), RuntimeError> {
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
        Err(RuntimeError::Thrown(message.to_owned_value()?))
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
    Err(RuntimeError::Thrown(value.to_owned_value()?))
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
        Err(err) => vec![Value::Bool(false), error_value(vm, err)?],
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

// ---------------------------------------------------------------------------
// 新增全局函数（参考 Rust 标准库）
// ---------------------------------------------------------------------------

/// 将值格式化为“控制台输出”形式：字符串不加引号，其它按 Display 显示。
fn write_value_text(value: &Value) -> String {
    match value {
        Value::String(s) => s.as_ref().to_string(),
        Value::Char(c) => c.to_string(),
        Value::Null => "null".to_string(),
        Value::Bool(b) => b.to_string(),
        Value::Int(i) => i.to_string(),
        Value::Float(f) => f.to_string(),
        Value::Object(gc) => format!("{}", gc.borrow()),
        Value::Promise(id) => format!("<{id}>"),
    }
}

/// 把值按 Debug 形式格式化（等价于 Rust 的 `{:?}`）。
fn repr_value(value: &Value) -> String {
    format!("{value:?}")
}

fn call_print(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    for (i, arg) in args.iter().enumerate() {
        if i > 0 {
            print!(" ");
        }
        print!("{}", write_value_text(arg));
    }
    Ok(Value::Null)
}

fn call_println(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    for (i, arg) in args.iter().enumerate() {
        if i > 0 {
            print!(" ");
        }
        print!("{}", write_value_text(arg));
    }
    println!();
    Ok(Value::Null)
}

/// 字符串格式化：把模板里的 `{}` 依次替换为实参。
fn call_format(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let Some(template) = args.first().and_then(|v| v.as_string()) else {
        return Err(RuntimeError::invalid_argument::<String>(
            0,
            args.first().unwrap_or(&Value::Null),
        ));
    };
    let mut result = String::new();
    let mut rest = template.as_ref();
    let mut arg_idx = 1;
    while let Some(pos) = rest.find("{}") {
        result.push_str(&rest[..pos]);
        if arg_idx < args.len() {
            result.push_str(&write_value_text(&args[arg_idx]));
        } else {
            result.push_str("{}");
        }
        rest = &rest[pos + 2..];
        arg_idx += 1;
    }
    result.push_str(rest);
    Ok(Value::String(Arc::from(result)))
}

fn call_max(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 2)?;
    cmp_values(&args[0], &args[1], std::cmp::Ordering::Greater)
}

fn call_min(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 2)?;
    cmp_values(&args[0], &args[1], std::cmp::Ordering::Less)
}

/// 按比较器返回两个值中的较大或较小者。
fn cmp_values(a: &Value, b: &Value, want: std::cmp::Ordering) -> Result<Value, RuntimeError> {
    let ord = numeric_compare(a, b)?;
    if ord == want {
        Ok(a.clone())
    } else {
        Ok(b.clone())
    }
}

/// 数值比较：Int/Float 之间可比较，其它类型报错。
fn numeric_compare(a: &Value, b: &Value) -> Result<std::cmp::Ordering, RuntimeError> {
    match (a, b) {
        (Value::Int(x), Value::Int(y)) => Ok(x.cmp(y)),
        (Value::Int(x), Value::Float(y)) => Ok((*x as f64).partial_cmp(y).ok_or_else(|| {
            RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::Compare,
                "cannot compare NaN",
            )
        })?),
        (Value::Float(x), Value::Int(y)) => Ok(x.partial_cmp(&(*y as f64)).ok_or_else(|| {
            RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::Compare,
                "cannot compare NaN",
            )
        })?),
        (Value::Float(x), Value::Float(y)) => Ok(x
            .partial_cmp(y)
            .ok_or_else(|| RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::Compare,
                "cannot compare NaN",
            ))?),
        _ => Err(RuntimeError::invalid_operation(
            crate::bytecode::OperateKind::Compare,
            format!("cannot compare {} and {}", a.type_name(), b.type_name()),
        )),
    }
}

fn call_abs(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    match &args[0] {
        Value::Int(i) => i
            .checked_abs()
            .map(Value::Int)
            .ok_or(RuntimeError::Overflow),
        Value::Float(f) => Ok(Value::Float(f.abs())),
        _ => Err(RuntimeError::invalid_argument::<i64>(0, &args[0])),
    }
}

fn call_clamp(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 3)?;
    let value = &args[0];
    let min = &args[1];
    let max = &args[2];
    let lo = numeric_compare(value, min)?;
    if lo == std::cmp::Ordering::Less {
        return Ok(min.clone());
    }
    let hi = numeric_compare(value, max)?;
    if hi == std::cmp::Ordering::Greater {
        return Ok(max.clone());
    }
    Ok(value.clone())
}

fn call_floor(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    match &args[0] {
        Value::Int(_) => Ok(args[0].clone()),
        Value::Float(f) => Ok(Value::Int(f.floor() as i64)),
        _ => Err(RuntimeError::invalid_argument::<f64>(0, &args[0])),
    }
}

fn call_ceil(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    match &args[0] {
        Value::Int(_) => Ok(args[0].clone()),
        Value::Float(f) => Ok(Value::Int(f.ceil() as i64)),
        _ => Err(RuntimeError::invalid_argument::<f64>(0, &args[0])),
    }
}

fn call_round(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    match &args[0] {
        Value::Int(_) => Ok(args[0].clone()),
        Value::Float(f) => Ok(Value::Int(f.round() as i64)),
        _ => Err(RuntimeError::invalid_argument::<f64>(0, &args[0])),
    }
}

fn call_sqrt(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    match &args[0] {
        Value::Int(i) => {
            if *i < 0 {
                return Err(RuntimeError::invalid_operation(
                    crate::bytecode::OperateKind::Divide,
                    "sqrt of negative number",
                ));
            }
            Ok(Value::Float((*i as f64).sqrt()))
        }
        Value::Float(f) => {
            if f.is_sign_negative() {
                return Err(RuntimeError::invalid_operation(
                    crate::bytecode::OperateKind::Divide,
                    "sqrt of negative number",
                ));
            }
            Ok(Value::Float(f.sqrt()))
        }
        _ => Err(RuntimeError::invalid_argument::<f64>(0, &args[0])),
    }
}

fn call_type_of(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    Ok(Value::String(Arc::from(value_type_name(&args[0]))))
}

fn call_is_null(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    Ok(Value::Bool(matches!(args[0], Value::Null)))
}

fn call_is_bool(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    Ok(Value::Bool(matches!(args[0], Value::Bool(_))))
}

fn call_is_int(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    Ok(Value::Bool(matches!(args[0], Value::Int(_))))
}

fn call_is_float(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    Ok(Value::Bool(matches!(args[0], Value::Float(_))))
}

fn call_is_string(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    Ok(Value::Bool(matches!(args[0], Value::String(_))))
}

fn call_is_object(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    Ok(Value::Bool(matches!(args[0], Value::Object(_))))
}

fn call_is_function(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    Ok(Value::Bool(matches!(
        args[0],
        Value::Object(gc) if matches!(&*gc.borrow(), Object::Function(_) | Object::NativeFunction(_))
    )))
}

fn call_to_int(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    match args[0] {
        Value::Int(i) => Ok(Value::Int(i)),
        Value::Float(f) => Ok(Value::Int(f as i64)),
        Value::String(_) => tonumber_helper(&args[0]),
        _ => Err(RuntimeError::invalid_argument::<i64>(0, &args[0])),
    }
}

fn call_to_float(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    match args[0] {
        Value::Int(i) => Ok(Value::Float(i as f64)),
        Value::Float(_) => Ok(args[0].clone()),
        Value::String(_) => {
            let text = args[0].as_string().unwrap();
            match text.trim().parse::<f64>() {
                Ok(f) => Ok(Value::Float(f)),
                Err(_) => Ok(Value::Null),
            }
        }
        _ => Err(RuntimeError::invalid_argument::<f64>(0, &args[0])),
    }
}

fn call_to_bool(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    Ok(Value::Bool(args[0].is_truthy()))
}

fn call_to_string(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    match &args[0] {
        Value::String(_) => Ok(args[0].clone()),
        Value::Char(c) => Ok(Value::String(Arc::from(c.to_string()))),
        Value::Null => Ok(Value::String(Arc::from("null"))),
        Value::Bool(b) => Ok(Value::String(Arc::from(b.to_string()))),
        Value::Int(i) => Ok(Value::String(Arc::from(i.to_string()))),
        Value::Float(f) => Ok(Value::String(Arc::from(f.to_string()))),
        Value::Object(gc) => {
            let obj = gc.borrow();
            match &*obj {
                Object::String(text) => Ok(Value::String(Arc::from(text.as_str()))),
                Object::Function(_) | Object::NativeFunction(_) => {
                    Ok(Value::String(Arc::from("<function>")))
                }
                other => Ok(Value::String(Arc::from(format!("{other}")))),
            }
        }
        Value::Promise(id) => Ok(Value::String(Arc::from(id.to_string()))),
    }
}

fn call_repr(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    Ok(Value::String(Arc::from(repr_value(&args[0]))))
}

fn call_panic(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    let message = args
        .first()
        .cloned()
        .unwrap_or_else(|| Value::String(Arc::from("panicked")));
    Err(RuntimeError::Thrown(message.to_owned_value()?))
}

/// `to_int` 的字符串解析辅助：复用 `tonumber` 的逻辑。
fn tonumber_helper(value: &Value) -> Result<Value, RuntimeError> {
    let text = value.as_string().unwrap();
    let text = text.trim();
    if let Ok(value) = text.parse::<i64>() {
        return Ok(Value::Int(value));
    }
    if let Some(hex) = text.strip_prefix("0x").or_else(|| text.strip_prefix("0X"))
        && let Ok(value) = i64::from_str_radix(hex, 16)
    {
        return Ok(Value::Int(value));
    }
    if let Ok(value) = text.parse::<f64>() {
        return Ok(Value::Int(value as i64));
    }
    Ok(Value::Null)
}

fn call_json_parse(
    vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    let text = args[0]
        .as_string()
        .ok_or_else(|| RuntimeError::invalid_argument::<String>(0, &args[0]))?;
    crate::runtime::json::parse(text.as_ref(), vm)
}

fn call_json_stringify(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    expect_exact(args, 1)?;
    let text = crate::runtime::json::stringify(&args[0])?;
    Ok(Value::from(text.as_str()))
}

/// 把运行时错误转成 `pcall` 的第二个返回值。
///
/// `Thrown` 携带的是 owned 值，需要在 VM 堆上物化回脚本值；其他错误按
/// `Display` 文本转成字符串。
pub fn error_value(vm: &mut VM, err: RuntimeError) -> Result<Value, RuntimeError> {
    match err {
        RuntimeError::Thrown(value) => value.to_value(vm),
        other => Ok(Value::String(Arc::from(other.to_string()))),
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
