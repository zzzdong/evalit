//! # 正确性测试（Correctness）
//!
//! 目标：**实现本身是否满足不变量**，而不是某个特性是否可用。
//!
//! 关注点：
//! 1. `invariants`：编译产物的结构不变量（跳转目标、函数入口、终止指令、
//!    常量池去重、已移除寄存器的残留引用）；
//! 2. `determinism`：同一份源码重复编译必须逐字节一致（SSA 的 `HashSet`
//!    迭代顺序会让 golden 假失败，这条用例是那道护栏的前置检查）；
//! 3. `reference`：脚本结果与独立的宿主参考实现对照；
//! 4. `semantics`：错误分层，以及历史上出现过缺陷的语义点的回归钉子；
//! 5. `robustness`：确定性 fuzz-lite（随机/变异脚本不得 panic）。
//!
//! 运行：
//!
//! ```text
//! cargo test --test correctness
//! ```
#[path = "../support/mod.rs"]
mod support;

mod determinism;
mod invariants;
mod reference;
mod robustness;
mod semantics;
mod verifier;
