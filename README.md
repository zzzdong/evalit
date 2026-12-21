evalit
======

A toy interpreter.

# example

```rust
use evalit::{Environment, Script};

fn main() {
    let env = Environment::new();

    let script = r#"
    fn fib(n) {
        if n <= 0 { return 0; }
        if n <= 2 { return 1; }
        return fib(n - 1) + fib(n - 2);
    }

    let sum = 0;
    for i in 0..=10 {
        sum += fib(i);
    }
    return sum;
    "#;

    // 推荐用法：先编译，后执行（同一脚本可重复执行，可挂护栏）
    let script = Script::compile(script, env)?;
    let ret = script.run_blocking()?;
    println!("ret: {ret:?}");
    // ret: Some(Int(143))
}
```

# Rust host 集成

集成分两层：**数据**用 serde 桥接（字段映射），**行为**用宿主对象（方法与共享数据）。

`serde` feature 默认开启（可用 `--no-default-features` 关闭）。任意 `Serialize` /
`DeserializeOwned` 的数据 struct 都能双向转换，且转换**直通脚本堆**，
不经过 `serde_json::Value` 中转：

```rust
use evalit::{Environment, Script};
use serde::{Deserialize, Serialize};

#[derive(Serialize, Deserialize)]
struct User { id: u64, name: String }

let env = Environment::new().with_serde("user", User { id: 1, name: "Ada".into() });
let script = Script::compile("user.name = \"Bob\"; return user;", env)?;
let user: User = script.run_blocking_serde()?.expect("script returns a value");
assert_eq!(user.name, "Bob");
```

- `Environment::insert_serde` / `with_serde`：宿主无需先拿到 VM，数组 / map 会延迟物化。
- `Script::run_serde` / `run_blocking_serde`：把脚本结果直接反序列化成 Rust 类型。
- `to_value` / `from_value`：已经有 VM 或 `Value` 时的底层转换入口。
- `HostObject`：字段读写直接落到宿主数据上，`obj.method()` 调用宿主方法，适合共享状态。
- `json_to_value` / `value_to_json`：仅用于确实是 JSON 边界的场景（见 `examples/gateway.rs`）。

需要异步执行时用 `Script::run()`（返回的 future 是 `Send`），CPU 密集脚本用
`Script::run_blocking()` 配合 `tokio::task::spawn_blocking`。宿主异步函数通过
`Environment::define_async_host` 注册：host 自己调度真实工作，完成后用 `Resolver` 唤醒脚本
（`HostContext::create_awaitable()`）；引擎没有脚本 `spawn` / Promise / 任务表。

# JSON 标准库

脚本内直接使用 `json_parse` / `json_stringify`，无需开启任何 feature：

```text
let data = json_parse("{\"name\": \"Ada\", \"tags\": [1, 2]}");
return data.name;            // "Ada"
return json_stringify(data); // "{\"name\":\"Ada\",\"tags\":[1,2]}"
```

JSON 对象解析为脚本对象（字段用点号访问），数组解析为脚本数组；
函数、awaitable 等值无法序列化为 JSON，会返回运行时错误。

# syntax

## primitive type

### null

### boolean

`true`, `false`

### integer

$-2^{63}$ ~ $2^{63}$

### float

float number, f64.

### string

string quote by `"`


## variable

variable name is a string, start with `_` or letter, and can contain letter, number, `_`.

```rust
let a;
let a = 1;
```

## expression

```rust
1 + 2 * 3;
```

### operator


| operator | description |
| -------- | ----------- |
| `+` | add |
| `-` | subtract |
| `*` | multiply |
| `/` | divide |
| `%` | remainder |
| `==` | equal |
| `!=` | not equal |
| `<` | less than |
| `<=` | less than or equal |
| `>` | greater than |
| `>=` | greater than or equal |
| `&&` | and |
| `\|\|` | or |
| `!` | not |
| `=` | assign |
| `+=` | add assign |
| `-=` | subtract assign |
| `*=` | multiply assign |
| `/=` | divide assign |
| `%=` | remainder assign |
| `[]` | index |
| `.` | member |
| `()` | call |
| `..` | range |


## control flow

### loop statement

`loop` to repeat.

```rust
loop {}
```

### while statement

`while` to conditional repeat.

```rust
while condition {}
```

### for statement

`for` to iterate.

```rust
for i in 0..=10 {}
```

### if statement

`if` to choose branch.

```rust
if condition {} else {}
```

### break statement

`break` to exist loop.

### continue statement

`continue` to finish one iterate.

### return statement

`return` to return value.

## fn item

### user defined function

```rust
fn fib(n) {
    if n <= 0 {
        return 0;
    }
    if n <= 2 {
        return 1;
    }

    return fib(n-1) + fib(n-2);
}
```

<!-- doc-numbers -->
**100.00%**（passed / 执行 535；跳过 0；2026-12-21 基线，护栏由测试内显式 `Limits` 配置）
<!-- /doc-numbers -->

<!-- doc-numbers -->
**100.00%**（passed / 执行 535；跳过 0；2026-12-21 基线，护栏由测试内显式 `Limits` 配置）
<!-- /doc-numbers -->
