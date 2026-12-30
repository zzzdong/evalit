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

完整语法与语义参考见 [docs/LANGUAGE.md](docs/LANGUAGE.md)；架构契约见 [AGENTS.md](AGENTS.md)。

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

### 语义约定（P1-G）

- **赋值**：`=` 支持变量、属性（`obj.x = v`）与索引（`arr[i] = v`）；复合赋值
  `+=` / `-=` / `*=` / `/=` / `%=` 同样支持变量、属性与索引，目标对象/索引表达式
  **只求值一次**（先求值目标，再读旧值并求右值，计算后写回；表达式结果为写入的新值）。
- **切片**：`s[start..end]`、`s[start..=end]`、`s[start..]`、`s[..]`。字符串返回子串；
  数组返回**独立的新数组**（修改切片不影响原数组）。越界返回 `IndexOutOfBounds`，
  `start > end` 返回 `InvalidOperation(MakeSlice)`。
- **数值**：整数为 `i64`，`+ - * / %`、一元 `-` 与 `abs` 全部 checked；溢出、除零、
  取余零及 `i64::MIN / -1` 返回 `RuntimeError::Overflow`。浮点为 `f64`，遵循 IEEE 754
  （除零得到 `inf`/`NaN`，`NaN` 参与大小比较时报错）。
- **类型**：`let x: T = ...`、函数参数/返回值与同类型二元运算严格检查；`int` 与 `float`
  不隐式互转（`1 + 2.0` 编译期拒绝），`Char` 与 `int` 不隐式互转；`Char` 支持
  `== != < <= > >=`（按 Unicode 标量值排序）。`null` 是独立类型：`let x = null` 推断动态
  `Any`，`let x: any = null` 合法，`let x: int = null` 拒绝；`null` 可用于 `any` 字段或
  结构体/枚举引用字段（可空 let/返回/实参/字段）。
- **Any 收紧**：来自宿主值、动态容器元素、索引结果、闭包参数、方法返回值的 `Any` 仍可在
  运行期动态检查，但不再做 `int ↔ float` 或 `string + int/float` 隐式转换（静态已拒绝的
  `1 + 2.0`、`"n: " + 42` 通过 `Any` 走运行期同样报 `InvalidOperation`；跨类型 `==`
  返回 false）。`total = total + arr[i]` 这类“动态值写入具体类型变量”的赋值仍是保留的
  `Any` 逃生口，但运行期算术/比较严格按值类型检查；具体 struct 字段不接受任意 `Any`
  （`null` 除外）。索引元素、方法返回值为动态 `Any`；方法名在编译期校验，接收者类型错误
  在运行期报 `MissingMethod`/`InvalidOperation`。
- **struct（封闭字段）**：脚本声明的 `struct` 使用封闭字段模型与编译期固定布局：字段按
  名称排序为槽位，静态已知接收者的 `p.x` / `p.x = v` 编译为 `FieldGet/FieldSet` 槽位访问
  （`Any` 接收者如 `arr[i].x` 仍按名字查表）；未知字段静态报错，动态 `Any` 写入未知字段报
  `MissingPropertySetter`、读取未知字段报 `MissingProperty`（已声明字段始终存在，未提供初值
  为 `null`）。宿主/serde 传入的 `Object::Struct` 若无对应脚本布局则保持动态字段语义。
- **类型检查范围**：闭包体与参数、索引/索引赋值子表达式、方法接收者与实参、`for`
  迭代器与循环变量作用域（不泄漏到循环之后）都参与检查。
- **闭包捕获**：按值捕获（创建闭包时快照）。创建后外层标量重新赋值不会影响闭包；
  堆对象/容器按引用共享同一对象（可经容器修改看到彼此改动）。需要跨回调累积时使用
  容器或通过返回值传递。
- **`await`**：只接受 host 提供的 `HostAwaitable`；脚本没有自己的 Promise/任务调度。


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

## 开发与验证

- **工具链**：edition 2024；代码使用 let-chains，需要支持该语法的 Rust 工具链（≥1.88）。
  `Cargo.toml` 不再固定 `rust-version`，CI 的 `msrv` 作业当前用 stable 验证 build/lib/smoke。
- **测试**：`cargo test --all-targets --no-fail-fast` 全量回归；组件划分、护栏与扩展验证
  （Miri / ASan / cargo-fuzz）见 [docs/TESTING.md](docs/TESTING.md)。
- **基准**：`cargo bench --bench vm_benchmark` 按 `compile` / `startup` / `steady` / `gc` /
  `host` 分组；`cargo bench --bench vm_benchmark -- --test` 只做断言冒烟。
- **架构与不变量**：见 [AGENTS.md](AGENTS.md)；异步模型见 [docs/ASYNC-DESIGN.md](docs/ASYNC-DESIGN.md)，
  GC 契约见 [docs/GC-DESIGN.md](docs/GC-DESIGN.md)。

<!-- doc-numbers -->
**100.00%**（passed / 执行 600；跳过 0；2026-12-30 基线，护栏由测试内显式 `Limits` 配置）
<!-- /doc-numbers -->
