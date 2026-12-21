//! # 系统测试（System）
//!
//! 目标：**多个模块协同工作时，整条链路是否通**。
//!
//! 覆盖的链路是：源码 → 编译器 → `Module` → `VM` → 宿主环境 → 结果回传。
//! 单个特性的语义不在这里重复验证（那是 `feature` 组件的事）。
//!
//! 特点：
//! - 直接操作 `compile` / `Module` / `VM` / `Environment` 等公开出口，
//!   而不是只走 `Interpreter::eval` 这条便利路径；
//! - 同一个 `Module` 被多个 `VM` / `Environment` 复用的场景必须覆盖；
//! - 编译期错误与运行时错误必须能被宿主清楚地区分。
//!
//! 运行：
//!
//! ```text
//! cargo test --test system
//! ```
#[path = "../support/mod.rs"]
mod support;

#[cfg(feature = "serde")]
mod call_frames;
mod embedding;
mod error_boundary;
mod gateway_flow;
mod gc_observability;
mod gc_roots;
mod host_driven;
mod host_interop;
mod owned_value;
mod pipeline;
mod sandbox;
mod serde_interop;
mod stack_usage;
mod stdlib;
