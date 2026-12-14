//! 宿主嵌入：把 Rust 值与 native 函数注入脚本，并复用编译产物。
//!
//! 关注「宿主 ↔ 脚本」边界上的数据往返，而不是语言特性本身。
use std::sync::Arc;

use evalit::{Environment, Module, RuntimeError, VM, Value, compile};

use crate::support::init_logger;

fn run_vm(program: Arc<Module>, env: Environment) -> Result<Value, RuntimeError> {
    let mut vm = VM::new(program, env);
    #[cfg(not(feature = "async"))]
    let ret = vm.run().unwrap();

    #[cfg(feature = "async")]
    let ret = futures::executor::block_on(async {
        let ret = vm.run().await;
        ret.unwrap()
    });

    Ok(ret.unwrap_or(Value::Null))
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

    assert_eq!(retval, Value::from(10i64));
}

#[test]
fn test_rust_interop() {
    init_logger();

    let mut env = Environment::new();

    // 将Rust字符串值注册到环境中
    env.insert("greeting", Value::from("Hello, World!".to_string()));

    let script = r#"
    // 使用注册的值
    if greeting != "Hello, World!" {
        return false;
    }
    return true;
    "#;

    let program = compile(script, &env).unwrap();
    let retval = run_vm(program, env).unwrap();

    assert_eq!(retval, Value::from(true));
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

    assert_eq!(retval1, Value::from(2i64));
    assert_eq!(retval2, Value::from(2i64));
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
        assert_eq!(retval, Value::from(5i64));
    }
}

#[test]
fn test_rust_object_interop() {
    init_logger();

    // 测试基本的环境变量交互
    let mut env = Environment::new();
    env.insert("myValue", Value::from(42i64));

    let script = r#"
        if myValue != 42 {
            return false;
        }
        return true;
    "#;

    let program = compile(script, &env).unwrap();
    let retval = run_vm(program, env.clone()).unwrap();

    assert_eq!(retval, Value::from(true));

    // 检查环境变量仍然可读
    assert!(
        env.get("myValue").is_some(),
        "host value must survive the VM run"
    );
}

#[cfg(feature = "async")]
mod async_embed {
    use evalit::{Environment, VM, Value, compile};

    use crate::support::init_logger;

    #[tokio::test]
    async fn test_rust_async_interop() {
        init_logger();

        let mut env = Environment::new();
        env.insert("x", Value::from(42i64));

        let script = "return x * 2;";
        let program = compile(script, &env).unwrap();
        let mut vm = VM::new(program, env);
        let retval = vm.run().await.unwrap().unwrap();

        assert_eq!(retval, Value::from(84i64));
    }

    #[tokio::test]
    async fn test_rust_async_interop2() {
        init_logger();

        let mut env = Environment::new();
        env.insert("base", Value::from(100i64));

        let script = "return base + 1;";
        let program = compile(script, &env).unwrap();
        let mut vm = VM::new(program, env);
        let retval = vm.run().await.unwrap().unwrap();

        assert_eq!(retval, Value::from(101i64));
    }
}
