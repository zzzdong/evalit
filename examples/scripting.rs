//! 宿主嵌入示例：把 Rust 值注入脚本，并取回结果。
//!
//! 脚本可以 `await` 宿主提供的异步函数；这里用 `tokio` 驱动异步入口。

#[tokio::main]
async fn main() {
    let env = evalit::Environment::new();
    let script = r#"
        let x = 42;
        return x * 2;
    "#;

    let module = evalit::compile(script, &env).unwrap();
    let mut vm = evalit::VM::new(module, env);
    let result = vm.run_async().await.unwrap().unwrap();

    println!("Result: {:?}", result);
    assert_eq!(result, evalit::Value::from(84i64));
}
