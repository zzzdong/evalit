//! MIR（中层中间表示）：编译器中端的后端无关 IR。
//!
//! 管线：
//! ```text
//! ASTLower → HIR/SSA (IrUnit) → MIR (MirModule) → MIR 优化管线
//!                                      ├→ bytecode 后端（MirCodegen 直接消费 MIR）
//!                                      ├→ bytecode 后端（legacy 桥接，过渡期）
//!                                      └→ Cranelift AOT 后端（实验）
//! ```
//!
//! 本模块提供 MIR 数据模型、Display、verifier、HIR/SSA → MIR lowering、
//! MIR pass pipeline 与 bytecode 后端（`codegen` 直接消费 MIR）。
//! **`compile_inner` 已接入本模块作为新编译主线**：
//! `ASTLower → SSA → lower_ir_unit → verify_mir → optimize_mir → MirCodegen → bytecode::Module`。
//! `legacy` 仅保留 MIR → legacy Instruction 转换辅助（供临时 CFG/liveness 与调试信息使用）。

pub mod codegen;
pub mod ids;
pub mod inst;
pub mod legacy;
pub mod lower;
pub mod module;
pub mod pass;
pub mod verify;

#[allow(unused_imports)]
pub use ids::*;
#[allow(unused_imports)]
pub use inst::*;
pub use lower::*;
pub use pass::*;
pub use verify::*;
