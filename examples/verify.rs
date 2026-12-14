//! `evalit verify` —— 字节码验证命令行工具。
//!
//! 用法：
//!
//! ```text
//! cargo run --example verify -- <脚本文件> [--dump]
//! ```
//!
//! 编译产物在交给 VM 之前会先过一遍字节码验证器
//! （见 `src/compiler/verifier.rs`）：栈模拟、寄存器活跃、跳转目标、
//! phi 参数、函数边界五类检查。验证不通过时退出码非零。
//!
//! `--dump` 会额外打印字节码，方便人工检查。

use std::process::ExitCode;

use evalit::{Environment, compile};

fn main() -> ExitCode {
    let mut path: Option<String> = None;
    let mut dump = false;

    for arg in std::env::args().skip(1) {
        match arg.as_str() {
            "--dump" => dump = true,
            "-h" | "--help" => {
                println!("用法: evalit verify <脚本文件> [--dump]");
                println!("  编译脚本并对生成的字节码做静态验证。");
                println!("  --dump  额外打印字节码。");
                return ExitCode::SUCCESS;
            }
            other if other.starts_with('-') => {
                eprintln!("未知选项: {other}");
                eprintln!("用法: evalit verify <脚本文件> [--dump]");
                return ExitCode::FAILURE;
            }
            other => {
                if path.is_some() {
                    eprintln!("只能指定一个脚本文件");
                    return ExitCode::FAILURE;
                }
                path = Some(other.to_string());
            }
        }
    }

    let Some(path) = path else {
        eprintln!("用法: evalit verify <脚本文件> [--dump]");
        return ExitCode::FAILURE;
    };

    let script = match std::fs::read_to_string(&path) {
        Ok(script) => script,
        Err(err) => {
            eprintln!("读取 `{path}` 失败: {err}");
            return ExitCode::FAILURE;
        }
    };

    // `compile` 的最后一步就是字节码验证：验证不通过会在这里报错。
    match compile(&script, &Environment::new()) {
        Ok(module) => {
            println!("验证通过: {path}");
            if dump {
                println!("{module}");
            }
            ExitCode::SUCCESS
        }
        Err(err) => {
            eprintln!("验证失败: {path}");
            eprintln!("{err:?}");
            ExitCode::FAILURE
        }
    }
}
