//! # 特性测试（Feature）
//!
//! 目标：**单个语言特性的语义是否正确**。
//!
//! 特点：
//! - 按语言特性分模块，便于「改了什么就只跑什么」；
//! - 断言比冒烟更深：覆盖边界值、类型规则、错误语义；
//! - 不涉及字节码结构、不变量或跨模块协同（那些属于 `correctness` / `system`）。
//!
//! 运行：
//!
//! ```text
//! cargo test --test feature
//! ```
//!
//! 只跑其中一个特性模块：
//!
//! ```text
//! cargo test --test feature control_flow
//! ```
#[path = "../support/mod.rs"]
mod support;

mod basic_types;
mod consistency;
mod control_flow;
mod embedded;
mod functions;
mod match_and_enums;
mod native;
mod operators;
mod structs;
mod type_system;

mod async_support;
