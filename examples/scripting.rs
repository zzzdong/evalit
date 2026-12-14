#[cfg(feature = "async")]
#[tokio::main]
async fn main() {
    let env = evalit::Environment::new();
    let script = r#"
        let x = 42;
        return x * 2;
    "#;

    let module = evalit::compile(script, &env).unwrap();
    let mut vm = evalit::VM::new(module, env);
    let result = vm.run().await.unwrap().unwrap();

    println!("Result: {:?}", result);
    assert_eq!(result, evalit::Value::from(84i64));
}

#[cfg(not(feature = "async"))]
fn main() {
    println!("This example requires the 'async' feature");
}
