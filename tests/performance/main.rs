//! # 性能与资源护栏测试（Performance）
//!
//! 目标：**解释器在负载下仍然正确，并且不会失控地消耗资源**。
//!
//! 组件分两部分：
//! - `workloads`：常规负载下的**结果精确性**。这些用例始终运行，规模刻意
//!   控制在「debug 构建也能秒级跑完」的量级。断言的是精确数值，不是耗时，
//!   因此不会有 CI 抖动问题。
//! - `guardrails`：VM 自带的步数 / 超时 / 内存护栏，以及可选的耗时预算。
//!   耗时预算受机器速度影响，标记为 `#[ignore]`，需要时显式运行。
//!
//! 运行：
//!
//! ```text
//! cargo test --test performance                    # 负载正确性 + 资源护栏
//! cargo test --test performance -- --ignored       # 额外跑耗时预算
//! ```
//!
//! 真正的性能剖析用 criterion 基准：
//!
//! ```text
//! cargo bench --bench vm_benchmark
//! ```
#[path = "../support/mod.rs"]
mod support;

mod guardrails;
mod workloads;
