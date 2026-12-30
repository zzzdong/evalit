//! 宿主嵌入：把 Rust 值与 native 函数注入脚本，并复用编译产物。
//!
//! 关注「宿主 ↔ 脚本」边界上的数据往返，而不是语言特性本身。
use std::sync::Arc;

use evalit::{Environment, Interpreter, Module, OwnedValue, RuntimeError, VM, Value, compile};

use crate::support::init_logger;

fn run_vm(program: Arc<Module>, env: Environment) -> Result<OwnedValue, RuntimeError> {
    let mut vm = VM::new(program, env);
    Ok(vm.run_blocking()?.unwrap_or(OwnedValue::Null))
}

#[test]
fn test_basic_embedding() {
    init_logger();

    let env = Environment::new();

    let script = r#"
    // 定义一个简单的函数
    fn add(a, b) {
        return a + b;
    }
    
    // 执行一些计算
    let result1 = add(2, 3);
    let result2 = add(result1, 5);
    
    // 返回最终结果
    return result2;
    "#;

    let program = compile(script, &env).unwrap();

    let retval = run_vm(program, env).unwrap();

    assert_eq!(retval, 10i64);
}

#[test]
fn test_rust_interop() {
    init_logger();

    let mut env = Environment::new();

    // 将Rust字符串值注册到环境中
    env.insert("greeting", "Hello, World!".to_string());

    let script = r#"
    // 使用注册的值
    if greeting != "Hello, World!" {
        return false;
    }
    return true;
    "#;

    let program = compile(script, &env).unwrap();
    let retval = run_vm(program, env).unwrap();

    assert_eq!(retval, true);
}

#[test]
fn test_multiple_vm_instances() {
    init_logger();

    let env = Environment::new();

    let script = r#"
    fn add(a, b) {
        return a + b;
    }
    
    return add(1, 1);
    "#;

    let program = compile(script, &env).unwrap();

    let retval1 = run_vm(program.clone(), env.clone()).unwrap();

    let retval2 = run_vm(program, env).unwrap();

    assert_eq!(retval1, 2i64);
    assert_eq!(retval2, 2i64);
}

#[test]
fn test_shared_compiled_program() {
    init_logger();

    let env = Environment::new();

    // 创建一个可共享的程序
    let script = r#"
    fn add(a, b) {
        return a + b;
    }
    
    // 测试基础调用
    return add(2, 3);
    "#;

    // 编译一次
    let program = compile(script, &env).unwrap();

    // 在多个 VM 实例中复用编译后的程序（顺序执行，因为 Gc 不是 Send）
    for _ in 0..5 {
        let program = program.clone();
        let env = Environment::new();
        let retval = run_vm(program, env).unwrap();
        assert_eq!(retval, 5i64);
    }
}

#[test]
fn test_rust_object_interop() {
    init_logger();

    // 测试基本的环境变量交互
    let mut env = Environment::new();
    env.insert("myValue", 42i64);

    let script = r#"
        if myValue != 42 {
            return false;
        }
        return true;
    "#;

    let program = compile(script, &env).unwrap();
    let retval = run_vm(program, env.clone()).unwrap();

    assert_eq!(retval, true);

    // 检查环境变量仍然可读
    assert!(
        env.get("myValue").is_some(),
        "host value must survive the VM run"
    );
}

mod async_embed {
    use evalit::{Environment, VM, compile};

    use crate::support::init_logger;

    #[tokio::test]
    async fn test_rust_async_interop() {
        init_logger();

        let mut env = Environment::new();
        env.insert("x", 42i64);

        let script = "return x * 2;";
        let program = compile(script, &env).unwrap();
        let mut vm = VM::new(program, env);
        let retval = vm.run_async().await.unwrap().unwrap();

        assert_eq!(retval, 84i64);
    }

    #[tokio::test]
    async fn test_rust_async_interop2() {
        init_logger();

        let mut env = Environment::new();
        env.insert("base", 100i64);

        let script = "return base + 1;";
        let program = compile(script, &env).unwrap();
        let mut vm = VM::new(program, env);
        let retval = vm.run_async().await.unwrap().unwrap();

        assert_eq!(retval, 101i64);
    }
}

#[test]
fn host_can_call_script_function_returned_by_script() {
    init_logger();

    let env = Environment::new();
    let program = compile("let base = 10; return |x| { return x + base; };", &env).unwrap();
    let mut vm = VM::new(program, env);
    let func = vm.run().unwrap().expect("script returns a closure");

    let result = vm.call_value(func.clone(), &[Value::from(5i64)]).unwrap();
    assert_eq!(result, Value::from(15i64));

    // 同一个函数可以重复调用，且闭包状态保持有效。
    let result = vm.call_value(func, &[Value::from(7i64)]).unwrap();
    assert_eq!(result, Value::from(17i64));
}

#[test]
fn pcall_catches_host_function_errors() {
    init_logger();

    let env = Environment::new().with_function("boom", |_x: i64| -> Result<i64, RuntimeError> {
        Err(RuntimeError::RangeError("host failure".into()))
    });
    let script = r#"
    let outcome = pcall(boom, 1);
    return !outcome[0] && outcome[1] == "Range error: host failure";
    "#;
    let program = compile(script, &env).unwrap();
    let report = run_vm(program, env).unwrap();
    assert_eq!(report, true);
}

#[test]
fn script_writes_environment_variable_from_closure() {
    init_logger();

    let mut env = Environment::new();
    env.insert("counter", 0i64);
    let script = r#"
    let bump = || { counter += 1; };
    bump();
    bump();
    counter = counter + 10;
    return counter;
    "#;
    let program = compile(script, &env).unwrap();
    let result = run_vm(program, env).unwrap();
    assert_eq!(result, 12i64);
}

fn native_add_call(
    _vm: &mut VM,
    _receiver: Value,
    args: &[Value],
    _module: &Module,
) -> Result<Value, RuntimeError> {
    if args.len() != 2 {
        return Err(RuntimeError::invalid_argument_count(2, args.len()));
    }
    let lhs = args[0]
        .as_int()
        .ok_or_else(|| RuntimeError::invalid_argument::<i64>(0, &args[0]))?;
    let rhs = args[1]
        .as_int()
        .ok_or_else(|| RuntimeError::invalid_argument::<i64>(1, &args[1]))?;
    Ok(Value::Int(lhs + rhs))
}

/// `register_native!` 宏与 `NativeSpec` 必须能从下游 crate 通过公开路径使用。
#[test]
fn register_native_macro_is_usable_from_downstream() {
    init_logger();
    let mut env = Environment::new();
    let spec = evalit::register_native!(native_add, native_add_call, 2);
    env.define_builtin_function("native_add", spec);
    let result = Interpreter::eval("return native_add(20, 22);", env).unwrap();
    assert_eq!(result, Some(OwnedValue::Int(42)));
}

/// 同一 `Script` 可以重复执行，无需 clone 或重新编译（每次各自物化环境与 VM）。
#[test]
fn script_can_be_run_repeatedly_without_clone() {
    init_logger();
    let mut env = Environment::new();
    env.insert("counter", 0i64);
    let script = evalit::Script::compile("counter += 1; return counter;", env).expect("compile");
    assert_eq!(
        script.run_blocking().expect("first run"),
        Some(OwnedValue::Int(1))
    );
    assert_eq!(
        script.run_blocking().expect("second run"),
        Some(OwnedValue::Int(1))
    );
}
