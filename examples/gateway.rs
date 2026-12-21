//! HTTP 网关示例：用 tokio + hyper 跑 evalit 脚本。
//!
//! 这个例子演示三种典型用法：
//!
//! 1. **CPU 密集脚本** → `spawn_blocking`：脚本跑在阻塞线程池里，
//!    **不占用 tokio 的工作线程**。
//! 2. **需要 await 宿主 I/O 的脚本** → 直接 `await`：VM 的 future 是 `Send`
//!    的，可以交给 `tokio::spawn`；脚本 `await` 一个宿主异步函数时，
//!    引擎会挂起并把工作线程让出来。
//! 3. **宿主数据 ↔ 脚本** → serde 桥接：Rust 的 struct 变成脚本里的字段映射，
//!    脚本的修改宿主读得回来。
//!
//! 运行：
//!
//! ```text
//! cargo run --example gateway --features serde
//! ```
//!
//! 然后：
//!
//! ```text
//! curl -X POST localhost:3000/eval \
//!   -H 'content-type: application/json' \
//!   -d '{"script":"return 1 + 2;"}'
//! ```
//!
//! 需要 `serde` feature（数据桥接用到）。

use std::convert::Infallible;
use std::net::SocketAddr;

use evalit::{Environment, HostObject, OwnedValue, Script};
use http_body_util::{BodyExt, Full};
use hyper::body::Bytes;
use hyper::service::service_fn;
use hyper::{Request, Response, StatusCode};
use hyper_util::rt::TokioIo;
use tokio::net::TcpListener;

/// 请求体。
#[derive(serde::Deserialize)]
struct EvalRequest {
    /// 要执行的脚本。
    script: String,
    /// 宿主注入的变量（JSON 对象）。
    #[serde(default)]
    vars: serde_json::Value,
}

/// 响应体。
#[derive(serde::Serialize)]
struct EvalResponse {
    ok: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    result: Option<serde_json::Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    error: Option<String>,
}

/// 宿主对象：带一个方法，脚本里可以直接调用。
#[derive(Debug, Clone)]
struct Greeter {
    prefix: String,
}

#[tokio::main]
async fn main() -> Result<(), Box<dyn std::error::Error + Send + Sync>> {
    let addr: SocketAddr = ([127, 0, 0, 1], 3000).into();

    let listener = TcpListener::bind(addr).await?;
    println!("listening on http://{addr}");

    loop {
        let (stream, peer) = listener.accept().await?;
        let io = TokioIo::new(stream);

        tokio::spawn(async move {
            let service = service_fn(move |req: Request<hyper::body::Incoming>| {
                let peer = peer;
                async move {
                    let response = handle(req, peer).await;
                    Ok::<_, Infallible>(response)
                }
            });

            if let Err(err) = hyper::server::conn::http1::Builder::new()
                .serve_connection(io, service)
                .await
            {
                eprintln!("connection error from {peer}: {err}");
            }
        });
    }
}

/// 处理一个请求。
async fn handle(
    request: Request<hyper::body::Incoming>,
    _peer: SocketAddr,
) -> Response<Full<Bytes>> {
    if request.method() != hyper::Method::POST {
        return json_response(
            StatusCode::METHOD_NOT_ALLOWED,
            &EvalResponse {
                ok: false,
                result: None,
                error: Some("only POST is supported".into()),
            },
        );
    }

    let body = match request.into_body().collect().await {
        Ok(collected) => collected.to_bytes(),
        Err(err) => {
            return json_response(
                StatusCode::BAD_REQUEST,
                &EvalResponse {
                    ok: false,
                    result: None,
                    error: Some(format!("cannot read body: {err}")),
                },
            );
        }
    };

    let payload: EvalRequest = match serde_json::from_slice(&body) {
        Ok(payload) => payload,
        Err(err) => {
            return json_response(
                StatusCode::BAD_REQUEST,
                &EvalResponse {
                    ok: false,
                    result: None,
                    error: Some(format!("invalid request: {err}")),
                },
            );
        }
    };

    match run_script(payload).await {
        Ok(value) => json_response(
            StatusCode::OK,
            &EvalResponse {
                ok: true,
                result: Some(value),
                error: None,
            },
        ),
        Err(err) => json_response(
            StatusCode::BAD_REQUEST,
            &EvalResponse {
                ok: false,
                result: None,
                error: Some(err),
            },
        ),
    }
}

/// 执行脚本。
///
/// 这里用的是**第二种**用法（直接在 tokio 上 await）：VM 的 future 是 `Send`
/// 的，脚本 `await` 宿主异步函数时会让出工作线程。
///
/// CPU 密集的脚本建议改成第一种：
///
/// ```ignore
/// let value = tokio::task::spawn_blocking(move || script.run_blocking()).await??;
/// ```
async fn run_script(payload: EvalRequest) -> Result<serde_json::Value, String> {
    let mut env = Environment::new();

    // 宿主数据 → 脚本（serde 桥接，直通 VM 堆，无 JSON 中转）。
    // `insert_serde` 会延迟到 VM 就绪后物化，因此这里不需要先拿到 VM。
    if let Some(vars) = payload.vars.as_object() {
        for (name, value) in vars {
            env.insert_serde(name.clone(), value.clone());
        }
    }

    // 宿主对象：脚本里可以直接 `greeter.greet("Bob")`。
    env.insert_host_object(
        "greeter",
        HostObject::new(
            "Greeter",
            Greeter {
                prefix: "Hello".into(),
            },
        )
        .method("greet", |greeter: &mut Greeter, args: &[OwnedValue]| {
            let who = args
                .first()
                .and_then(|v| v.as_string())
                .map(|s| s.to_string())
                .unwrap_or_else(|| "world".to_string());
            Ok(format!("{}, {who}!", greeter.prefix).into())
        }),
    );

    // 宿主异步函数：host 自己调度真实工作，完成后通过 Resolver 唤醒 VM。
    env.define_async_host("sleep_ms", |cx: &mut evalit::HostContext, ms: i64| {
        let (awaitable, resolver) = cx.create_awaitable();
        tokio::spawn(async move {
            tokio::time::sleep(std::time::Duration::from_millis(ms.max(0) as u64)).await;
            resolver.resolve("slept");
        });
        Ok(awaitable)
    });

    let script = Script::compile(&payload.script, env).map_err(|e| format!("{e:?}"))?;

    // 超时护栏：脚本不能把请求拖死。
    let script = script.with_timeout(std::time::Duration::from_secs(5));

    // 脚本值 → JSON（serde 直接反序列化，无 JSON 中转）。
    let json = script
        .run_serde::<serde_json::Value>()
        .await
        .map_err(|e| format!("{e:?}"))?
        .unwrap_or(serde_json::Value::Null);

    Ok(json)
}

/// 把响应写成 JSON。
fn json_response<T: serde::Serialize>(status: StatusCode, body: &T) -> Response<Full<Bytes>> {
    let json = serde_json::to_vec(body).unwrap_or_else(|_| b"{}".to_vec());
    Response::builder()
        .status(status)
        .header("content-type", "application/json")
        .body(Full::new(Bytes::from(json)))
        .expect("response should build")
}
