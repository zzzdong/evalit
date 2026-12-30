# evalit

可嵌入的字节码脚本引擎（纯 Rust，edition 2024，MIT）。编译一次、重复执行，带精确 GC、三档资源护栏与宿主 Rust 集成。

## 快速开始

```rust
use evalit::{Environment, Script};

fn main() {
    let script = Script::compile(
        "let s = 0; for i in 0..=100 { s += i; } return s;",
        Environment::new(),
    ).unwrap();
    let ret = script.run_blocking().unwrap();
    assert_eq!(ret, Some(evalit::OwnedValue::Int(5050)));
}
```

执行不可信脚本时，务必显式挂上护栏与能力白名单：

```rust
use evalit::{Environment, Script};
use std::time::Duration;

let env = Environment::with_builtins(["len", "assert"])?;
let script = Script::compile(source, env)?
    .with_step_limit(100_000)
    .with_timeout(Duration::from_millis(50))
    .with_memory_limit(4 * 1024 * 1024);
```

## 文档导航

- [快速开始与示例](generated/readme.md) — 主示例、Rust 宿主集成、JSON 标准库、语法概览
- [语言参考：语法与语义](generated/language.md) — 词法、类型、运算符优先级、语句、struct/enum、模式匹配与运行期语义
- [架构与不变量](generated/agents.md) — 编译流水线、寄存器 ABI、GC 契约、异步模型、验证器、错误边界
- [专题文档](generated/docs-index.md) — 异步模型、GC 设计、测试体系、开放项
- [Rust API 文档](api.md) — rustdoc 与 docs.rs 链接
- [发布说明](generated/changelog.md) — 版本变更与已知边界

## 主要特性

- 静态类型 + `Any` 动态边界：`int`/`float`/`char`/`string`/`bool`/`null`/数组/表、`struct`（封闭字段固定布局）、`enum` 与 `match` 穷尽性检查
- 单一 MIR 编译主线 + SSA + 32 寄存器字节码 + 两级验证器
- 分块非移动精确 GC（安全点回收、`gc_stats`、GC stress）
- 显式 `Limits`（step / timeout / memory）与编译期输入上限
- `Script`（编译一次、重复执行、`Send`）、`Session`、`OwnedValue`、serde 桥接、`HostObject`、宿主异步 `HostAwaitable`/`Resolver`
- 必需依赖仅 5 个：`log` / `pest` / `pest_derive` / `petgraph` / `serde_json`

源码与问题反馈：[GitHub 仓库](https://github.com/zzzdong/evalit) · [crates.io](https://crates.io/crates/evalit)
