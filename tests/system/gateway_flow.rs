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
        HostObject::new("Greeter", 1i64).method("greet", |_g: &mut i64, args: &[OwnedValue]| {
            let who = args
                .first()
                .and_then(|v| v.as_string())
                .map(|s| s.to_string())
                .unwrap_or_else(|| "world".to_string());
            Ok(format!("Hello, {who}!").into())
        }),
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

// ---------------------------------------------------------------------------
// 端到端验证：inbound HTTP headers/token → 脚本 → host async HTTP client →
// 外部 HTTP 服务 → 脚本处理 → JSON 响应。
// ---------------------------------------------------------------------------

use std::{collections::BTreeMap, convert::Infallible, net::SocketAddr};

use evalit::{RuntimeError, Session};
use http_body_util::{BodyExt, Full};
use hyper::body::Bytes;
use hyper::service::service_fn;
use hyper::{Request, Response, StatusCode};
use hyper_util::client::legacy::Client;
use hyper_util::client::legacy::connect::HttpConnector;
use hyper_util::rt::{TokioExecutor, TokioIo};
use tokio::net::TcpListener;

type HttpClient = Client<HttpConnector, Full<Bytes>>;

#[derive(serde::Deserialize)]
struct GatewayRequest {
    script: String,
    #[serde(default)]
    vars: serde_json::Value,
}

#[derive(serde::Serialize)]
struct GatewayResponse {
    ok: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    result: Option<serde_json::Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    error: Option<String>,
}

/// 模拟外部 HTTP 服务：`/profile` 校验 `Authorization: Bearer test-token`，
/// 成功时回显 `x-trace-id`；其它情况返回 401 JSON。
async fn spawn_upstream() -> SocketAddr {
    let listener = TcpListener::bind("127.0.0.1:0")
        .await
        .expect("bind upstream");
    let addr = listener.local_addr().expect("upstream addr");
    tokio::spawn(async move {
        loop {
            let Ok((stream, _peer)) = listener.accept().await else {
                break;
            };
            let io = TokioIo::new(stream);
            tokio::spawn(async move {
                let service = service_fn(|req: Request<hyper::body::Incoming>| async move {
                    let path = req.uri().path().to_string();
                    let auth = req
                        .headers()
                        .get("authorization")
                        .and_then(|value| value.to_str().ok())
                        .unwrap_or("")
                        .to_string();
                    let trace = req
                        .headers()
                        .get("x-trace-id")
                        .and_then(|value| value.to_str().ok())
                        .unwrap_or("")
                        .to_string();
                    let (status, body) = if path == "/profile" && auth == "Bearer test-token" {
                        (
                            StatusCode::OK,
                            serde_json::json!({
                                "user": "alice",
                                "trace": trace,
                                "roles": ["admin", "user"],
                            })
                            .to_string(),
                        )
                    } else {
                        (
                            StatusCode::UNAUTHORIZED,
                            serde_json::json!({"error": "unauthorized", "trace": trace})
                                .to_string(),
                        )
                    };
                    Ok::<_, Infallible>(
                        Response::builder()
                            .status(status)
                            .header("content-type", "application/json")
                            .body(Full::new(Bytes::from(body)))
                            .expect("upstream response"),
                    )
                });
                let _ = hyper::server::conn::http1::Builder::new()
                    .serve_connection(io, service)
                    .await;
            });
        }
    });
    addr
}

/// 取 inbound 请求头为脚本可见的 `OwnedValue::Map`（小写名字）。
fn request_headers(request: &Request<hyper::body::Incoming>) -> OwnedValue {
    let mut headers = BTreeMap::new();
    for (name, value) in request.headers() {
        if let Ok(text) = value.to_str() {
            headers.insert(
                name.as_str().to_ascii_lowercase(),
                OwnedValue::String(text.into()),
            );
        }
    }
    OwnedValue::Map(headers)
}

/// 网关处理：请求头注入脚本环境，脚本 await host 异步 HTTP 调用。
async fn gateway_handle(
    request: Request<hyper::body::Incoming>,
    upstream: SocketAddr,
    client: HttpClient,
) -> Response<Full<Bytes>> {
    let headers = request_headers(&request);
    let body = match request.into_body().collect().await {
        Ok(collected) => collected.to_bytes(),
        Err(err) => {
            return json_response(
                StatusCode::BAD_REQUEST,
                &GatewayResponse {
                    ok: false,
                    result: None,
                    error: Some(format!("cannot read body: {err}")),
                },
            );
        }
    };
    let payload: GatewayRequest = match serde_json::from_slice(&body) {
        Ok(payload) => payload,
        Err(err) => {
            return json_response(
                StatusCode::BAD_REQUEST,
                &GatewayResponse {
                    ok: false,
                    result: None,
                    error: Some(format!("invalid request: {err}")),
                },
            );
        }
    };

    let mut env = Environment::new();
    if let Some(vars) = payload.vars.as_object() {
        for (name, value) in vars {
            env.insert_serde(name.clone(), value.clone());
        }
    }
    // 每个请求独立注入：headers 是动态键值，脚本用 `headers["authorization"]` 读取。
    env.insert("headers", headers);
    env.insert(
        "upstream_url",
        OwnedValue::String(format!("http://{upstream}/profile").into()),
    );

    // 宿主异步 HTTP 客户端：只有 host 拥有网络能力；脚本拿到的是 opaque awaitable。
    // 传输/读体错误通过 Resolver::reject 抛回脚本（脚本无 try/catch，由网关兜底）。
    env.define_async_host(
        "http_get",
        move |cx: &mut HostContext, url: String, auth: String, trace: String| {
            let (awaitable, resolver) = cx.create_awaitable();
            let client = client.clone();
            tokio::spawn(async move {
                let request = Request::builder()
                    .method("GET")
                    .uri(&url)
                    .header("authorization", auth)
                    .header("x-trace-id", trace)
                    .body(Full::new(Bytes::new()));
                let outcome = match request {
                    Ok(request) => match client.request(request).await {
                        Ok(response) => {
                            let status = i64::from(response.status().as_u16());
                            match response.into_body().collect().await {
                                Ok(body) => {
                                    let text =
                                        String::from_utf8_lossy(&body.to_bytes()).into_owned();
                                    let mut map = BTreeMap::new();
                                    map.insert("status".to_string(), OwnedValue::Int(status));
                                    map.insert("body".to_string(), OwnedValue::String(text.into()));
                                    // 普通属性对象：脚本可直接 `resp.status` / `resp.body`。
                                    Ok(OwnedValue::Object(map))
                                }
                                Err(err) => Err(RuntimeError::Thrown(OwnedValue::String(
                                    format!("read upstream body: {err}").into(),
                                ))),
                            }
                        }
                        Err(err) => Err(RuntimeError::Thrown(OwnedValue::String(
                            format!("upstream request failed: {err}").into(),
                        ))),
                    },
                    Err(err) => Err(RuntimeError::Thrown(OwnedValue::String(
                        format!("invalid upstream request: {err}").into(),
                    ))),
                };
                match outcome {
                    Ok(value) => resolver.resolve(value),
                    Err(err) => resolver.reject(err),
                }
            });
            Ok(awaitable)
        },
    );

    let script = match Script::compile(&payload.script, env) {
        Ok(script) => script.with_timeout(std::time::Duration::from_secs(2)),
        Err(err) => {
            return json_response(
                StatusCode::BAD_REQUEST,
                &GatewayResponse {
                    ok: false,
                    result: None,
                    error: Some(format!("{err}")),
                },
            );
        }
    };
    match script.run_serde::<serde_json::Value>().await {
        Ok(value) => json_response(
            StatusCode::OK,
            &GatewayResponse {
                ok: true,
                result: Some(value.unwrap_or(serde_json::Value::Null)),
                error: None,
            },
        ),
        Err(err) => json_response(
            StatusCode::BAD_REQUEST,
            &GatewayResponse {
                ok: false,
                result: None,
                error: Some(format!("{err}")),
            },
        ),
    }
}

fn json_response<T: serde::Serialize>(status: StatusCode, body: &T) -> Response<Full<Bytes>> {
    let json = serde_json::to_vec(body).unwrap_or_else(|_| b"{}".to_vec());
    Response::builder()
        .status(status)
        .header("content-type", "application/json")
        .body(Full::new(Bytes::from(json)))
        .expect("gateway response")
}

async fn spawn_gateway(upstream: SocketAddr) -> SocketAddr {
    let listener = TcpListener::bind("127.0.0.1:0")
        .await
        .expect("bind gateway");
    let addr = listener.local_addr().expect("gateway addr");
    let client = Client::builder(TokioExecutor::new()).build_http::<Full<Bytes>>();
    tokio::spawn(async move {
        loop {
            let Ok((stream, _peer)) = listener.accept().await else {
                break;
            };
            let io = TokioIo::new(stream);
            let client = client.clone();
            tokio::spawn(async move {
                let service = service_fn(move |req: Request<hyper::body::Incoming>| {
                    let client = client.clone();
                    async move {
                        let response = gateway_handle(req, upstream, client).await;
                        Ok::<_, Infallible>(response)
                    }
                });
                let _ = hyper::server::conn::http1::Builder::new()
                    .serve_connection(io, service)
                    .await;
            });
        }
    });
    addr
}

async fn post_eval(
    client: &HttpClient,
    gateway: SocketAddr,
    script: &str,
    auth: Option<&str>,
    trace: &str,
) -> (StatusCode, serde_json::Value) {
    let body = serde_json::json!({"script": script}).to_string();
    let mut builder = Request::builder()
        .method("POST")
        .uri(format!("http://{gateway}/eval"))
        .header("content-type", "application/json")
        .header("x-trace-id", trace);
    if let Some(auth) = auth {
        builder = builder.header("authorization", auth);
    }
    let response = client
        .request(builder.body(Full::new(Bytes::from(body))).expect("request"))
        .await
        .expect("gateway request");
    let status = response.status();
    let bytes = response
        .into_body()
        .collect()
        .await
        .expect("gateway body")
        .to_bytes();
    let json = serde_json::from_slice(&bytes).unwrap_or_else(|err| {
        panic!(
            "gateway returned non-JSON ({err}): {}",
            String::from_utf8_lossy(&bytes)
        )
    });
    (status, json)
}

/// 网关场景端到端：inbound headers/token → 脚本 → 外部 HTTP（带 Authorization）→ JSON。
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn gateway_script_uses_inbound_token_for_external_http_call() {
    let upstream = spawn_upstream().await;
    let gateway = spawn_gateway(upstream).await;
    let client = Client::builder(TokioExecutor::new()).build_http::<Full<Bytes>>();

    // 脚本从 inbound headers 读 token/trace，await host 异步 HTTP 调用，再处理外部 JSON。
    let script = r#"
    let auth = headers["authorization"];
    if auth == null {
        return { ok = false, status = 401, error = "missing authorization" };
    }
    let trace = headers["x-trace-id"];
    let resp = http_get(upstream_url, auth, trace).await;
    let data = json_parse(resp.body);
    if resp.status != 200 {
        return { ok = false, status = resp.status, error = data.error, trace = data.trace };
    }
    return {
        ok = true,
        status = resp.status,
        user = data.user,
        trace = data.trace,
        roles = data.roles,
        token = auth,
    };
    "#;

    // 1) 有效 token：外部服务校验 Authorization，回显 trace，脚本返回结果。
    let (status, body) = post_eval(
        &client,
        gateway,
        script,
        Some("Bearer test-token"),
        "trace-123",
    )
    .await;
    assert_eq!(status, StatusCode::OK, "gateway response: {body}");
    assert_eq!(body["ok"], true);
    let result = &body["result"];
    assert_eq!(result["ok"], true, "result: {result}");
    assert_eq!(result["status"], 200);
    assert_eq!(result["user"], "alice");
    assert_eq!(result["trace"], "trace-123");
    assert_eq!(result["token"], "Bearer test-token");
    assert_eq!(result["roles"], serde_json::json!(["admin", "user"]));

    // 2) 错误 token：外部服务 401，脚本分支处理成业务结果（不是运行期错误）。
    let (status, body) =
        post_eval(&client, gateway, script, Some("Bearer wrong"), "trace-401").await;
    assert_eq!(status, StatusCode::OK, "gateway response: {body}");
    let result = &body["result"];
    assert_eq!(result["ok"], false);
    assert_eq!(result["status"], 401);
    assert_eq!(result["error"], "unauthorized");
    assert_eq!(result["trace"], "trace-401");

    // 3) 缺失 authorization：脚本自己检测 null 并返回 401 业务结果。
    let (status, body) = post_eval(&client, gateway, script, None, "trace-none").await;
    assert_eq!(status, StatusCode::OK, "gateway response: {body}");
    let result = &body["result"];
    assert_eq!(result["ok"], false);
    assert_eq!(result["status"], 401);
    assert_eq!(result["error"], "missing authorization");

    // 4) host 异步调用 reject（连接失败）：错误带位置/栈传回网关，由网关兜底成 400。
    let failing = r#"
    let resp = http_get("http://127.0.0.1:1/unreachable", "Bearer test-token", "trace-err").await;
    return resp;
    "#;
    let (status, body) = post_eval(
        &client,
        gateway,
        failing,
        Some("Bearer test-token"),
        "trace-err",
    )
    .await;
    assert_eq!(status, StatusCode::BAD_REQUEST, "gateway response: {body}");
    assert_eq!(body["ok"], false);
    let error = body["error"].as_str().unwrap_or_default();
    assert!(
        error.contains("upstream request failed"),
        "transport error should reach gateway: {error}"
    );

    // 5) 现状限制：pcall 是同步内建回调，回调里 await 未就绪的 host HTTP 会报
    //    CannotSuspend（由 pcall 捕获成 [false, message]），不能用来 catch 异步 I/O 错误。
    let pcall_script = r#"
    let r = pcall(|| {
        let resp = http_get(upstream_url, "Bearer test-token", "trace-pcall").await;
        return resp;
    });
    return { ok = r[0], message = r[1] };
    "#;
    let (status, body) = post_eval(
        &client,
        gateway,
        pcall_script,
        Some("Bearer test-token"),
        "trace-pcall",
    )
    .await;
    assert_eq!(status, StatusCode::OK, "gateway response: {body}");
    assert_eq!(body["result"]["ok"], false, "body: {body}");
    let message = body["result"]["message"].as_str().unwrap_or_default();
    assert!(
        message.contains("native callback"),
        "pcall inside async callback should report CannotSuspend: {message}"
    );

    // 6) 同一份已编译 Module 可跨请求复用：模板 env 只声明变量名，请求时用
    //    Session::set_global 更新已存在的 `headers`；也可 clone 模板 env + 新 VM。
    let template_env =
        Environment::new().with_variable("headers", OwnedValue::Map(BTreeMap::new()));
    let module = evalit::compile("return headers;", &template_env).expect("compile template");
    let mut session = Session::new(module, template_env.clone()).expect("session");
    let mut request_headers = BTreeMap::new();
    request_headers.insert(
        "authorization".to_string(),
        OwnedValue::String("Bearer test-token".into()),
    );
    session
        .set_global("headers", OwnedValue::Map(request_headers))
        .expect("update per-request headers");
    let value = session.run_blocking().expect("run").expect("headers value");
    match value {
        OwnedValue::Map(map) => assert_eq!(
            map.get("authorization")
                .and_then(|v| v.as_string())
                .map(|s| s.as_ref()),
            Some("Bearer test-token")
        ),
        other => panic!("expected headers map, got {other:?}"),
    }
}
