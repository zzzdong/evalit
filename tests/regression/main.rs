//! # 回归测试（Regression）
//!
//! 目标：**守住已经踩过的坑**，防止架构层面的改动把旧问题带回来。
//!
//! 这些用例直接贴着实现细节写（寄存器分配、栈槽布局、调用约定、字节码快照），
//! 因此它们与 `feature` / `correctness` 的区别是：一旦失败，说明**架构契约**
//! 被破坏了，而不是某个语言特性用错了。
//!
//! 子模块：
//! - `abi`：调用约定与返回寄存器；
//! - `regalloc`：寄存器分配器的活跃区间与溢出行为；
//! - `stack`：单栈 + 显式帧的栈槽布局；
//! - `struct_layout`：脚本 struct 固定布局 / 字段槽访问 / 封闭字段；
//! - `bytecode_golden`：字节码快照，防止编译产物发生非预期变化。
//!
//! 运行：
//!
//! ```text
//! cargo test --test regression
//! ```
//!
//! 重新生成字节码快照：
//!
//! ```text
//! EVALIT_UPDATE_GOLDEN=1 cargo test --test regression bytecode_golden
//! ```
#[path = "../support/mod.rs"]
mod support;

mod abi;
mod bytecode_golden;
mod regalloc;
mod send;
mod stack;
mod struct_layout;
