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
//! 本模块提供 MIR 数据模型、Display、verifier、HIR/SSA → MIR lowering 与
//! bytecode 后端（`codegen` 直接消费 MIR，`legacy` 为过渡期桥接）。
//! 默认**不**接入 `compile_inner`，现有字节码路径不受影响。
//! 过渡期可通过测试内部入口调用 lowering，做双路径差分验证。

pub mod ids;
pub mod inst;
pub mod module;
pub mod lower;
pub mod legacy;
pub mod pass;
pub mod codegen;
pub mod verify;

pub use ids::*;
pub use inst::*;
pub use lower::*;
pub use pass::*;
pub use verify::*;
