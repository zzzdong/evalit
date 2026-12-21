use evalit::{Environment, HostContext, HostObject, OwnedValue, Script};

/// 复现网关处理器的完整流程（tokio 工作线程上）。
///
/// 用 `multi_thread` flavor：它的工作线程栈只有 2MB（`#[tokio::test]` 默认是
/// current-thread，跑在测试线程上，栈大得多）。
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn gateway_handler_flow() {
    let mut env = Environment::new();

    let json = serde_json::json!({"name": "Alice", "age": 30});
    let value = json.clone();
    env.insert_host("user", move |vm| evalit::json_to_value(&value, vm));

    env.insert_host_object(
        "greeter",
        HostObject::new("Greeter", 1i64).method(
            "greet",
            |_g: &mut i64, args: &[OwnedValue]| {
                let who = args
                    .first()
                    .and_then(|v| v.as_string())
                    .map(|s| s.to_string())
                    .unwrap_or_else(|| "world".to_string());
                Ok(format!("Hello, {who}!").into())
            },
        ),
    );

    env.define_async_host("sleep_ms", |cx: &mut HostContext, ms: i64| {
        let (awaitable, resolver) = cx.create_awaitable();
        tokio::spawn(async move {
            tokio::time::sleep(std::time::Duration::from_millis(ms.max(0) as u64)).await;
            resolver.resolve("slept");
        });
        Ok(awaitable)
    });

    let script = Script::compile("return user.name;", env).expect("compile");
    let value = script.run().await.expect("run");
    println!("value = {value:?}");

    let json = value
        .as_ref()
        .map(evalit::OwnedValue::to_json)
        .transpose()
        .expect("json");
    println!("json = {json:?}");
}
