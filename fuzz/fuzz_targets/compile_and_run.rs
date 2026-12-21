#![no_main]
//! 覆盖驱动 fuzz 目标：随机字节 → 源码 → 编译；能编译的脚本用步数预算运行，
//! 断言编译/验证/VM 永不 panic（错误必须表现为 `Compile`/`Runtime` 错误）。
//!
//! 运行（需 nightly + `cargo install cargo-fuzz`）：
//! `cargo +nightly fuzz run compile_and_run`
//!
//! 不依赖 cargo-fuzz 的确定性 fuzz-lite 回归在 `tests/correctness/robustness.rs`。
use evalit::{Environment, Script};
use libfuzzer_sys::fuzz_target;

fuzz_target!(|data: &[u8]| {
    let Ok(source) = std::str::from_utf8(data) else {
        return;
    };
    // 与编译期静态上限一致：超大源码直接被拒绝，不在 fuzz 里放大成本。
    if source.len() > 16 * 1024 {
        return;
    }
    if let Ok(script) = Script::compile(source, Environment::new()) {
        // 随机脚本可能含死循环；步数/超时预算保证一定返回。
        let _ = script.with_step_limit(5_000).run_blocking();
    }
});
