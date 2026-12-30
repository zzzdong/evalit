# Rust API 文档

- [站内 rustdoc](rustdoc/evalit/index.html)（由 `cargo doc --no-deps` 随本站一起构建）
- [docs.rs/evalit](https://docs.rs/evalit)（已发布版本）

常用入口：

| API | 用途 |
|---|---|
| `Script::compile` / `Script::from_module` | 编译源码或复用已验证的 `Arc<Module>` |
| `Script::run_blocking` / `Script::run` | 同步执行 / `Send` 异步执行，均为 `&self` 可重复调用 |
| `Script::run_blocking_as` / `run_blocking_serde` | 结果转换为 Rust 类型 |
| `Environment::new` / `empty` / `with_builtins` | 默认全局函数 / 最小权限 / 白名单 |
| `Environment::with_function` / `with_async_host` / `insert_serde` / `insert_host_object` | 宿主函数、异步函数、数据桥接、宿主对象 |
| `Session` | 宿主驱动会话：`poll` / `call_function` / `get_global` / `set_global` |
| `Limits` / `VM::with_limits` | 步数、超时、内存与 GC 阈值护栏 |
| `OwnedValue` | 脱离 VM 的 owned 快照，跨 VM / 跨线程边界使用 |
| `HostAwaitable` / `Resolver` / `HostContext` | 宿主异步函数与脚本 `await` 的桥接 |

所有生产代码路径都应使用 `Script` 或 `Session`，并显式配置 `Limits`；`eval` / `Interpreter::eval` 仅适合一次性求值。
