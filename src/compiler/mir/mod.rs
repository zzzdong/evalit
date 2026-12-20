//! MIR（中层中间表示）：编译器**唯一**的后端无关 IR。
//!
//! 管线：
//! ```text
//! parser → AST → semantic/typing → ASTLower(MirBuilder) → MirModule
//!   → mir::ssa → verify_mir → optimize_mir
//!        ├→ mir::codegen → bytecode::Module → VM
//!        └→ mir::aot (Cranelift 预留) → native
//! ```
//!
//! 没有旧 HIR/SSA IR、没有 MIR→legacy 桥接、没有二次 codegen IR：
//! `mir::cfg` 只是对 MIR 的纯 CFG 分析/块布局工具。

pub mod aot;
pub mod builder;
pub mod cfg;
pub mod codegen;
pub mod ids;
pub mod inst;
pub mod module;
pub mod pass;
pub mod ssa;
pub mod verify;

#[allow(unused_imports)]
pub use ids::*;
#[allow(unused_imports)]
pub use inst::*;
pub use pass::*;
pub use verify::*;
