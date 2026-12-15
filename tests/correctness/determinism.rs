//! 编译确定性。
//!
//! SSA 阶段刻意使用有序容器并排序 phi 放置点，但一旦有人把 `HashSet`
//! 换回来，迭代顺序就会让同一份源码跨进程生成不同字节码——golden 快照会
//! 假失败。这类问题只有在「重复编译结果一致」这条不变量被钉住时才可靠。
use evalit::Environment;

use crate::support::{compile_script, run_module};

use super::invariants::STRUCTURE_CASES;

/// 多函数 + 结构体字面量：覆盖此前由 HashMap 迭代顺序决定的两个顺序源。
const MULTI_FUNCTION_STRUCT_CASE: &str = r#"
struct Point {
    x: int,
    y: int,
    z: int,
}
fn alpha(a: int) -> int { return a + 1; }
fn beta(a: int) -> int { return a + 2; }
let p = Point {
    y: beta(2),
    x: alpha(1),
};
return p.x + p.y;
"#;

/// 同一份源码重复编译，必须得到逐字节一致的模块。
#[test]
fn repeated_compilation_is_byte_for_byte_identical() {
    for script in STRUCTURE_CASES
        .iter()
        .copied()
        .chain([MULTI_FUNCTION_STRUCT_CASE])
    {
        let baseline = format!("{}", compile_script(script));
        for _ in 0..20 {
            assert_eq!(
                format!("{}", compile_script(script)),
                baseline,
                "non-deterministic compilation for: {script}"
            );
        }
    }
}

/// 同一个模块在多个全新 VM 上运行，结果必须一致。
#[test]
fn same_module_produces_the_same_result_on_fresh_vms() {
    for script in [
        "return 1 + 2;",
        "fn f(x) { return x * 3; } return f(14);",
        "let s = 0; for i in 0..=5 { s += i; } return s;",
    ] {
        let module = compile_script(script);
        let expected = run_module(module.clone(), Environment::new());
        for _ in 0..3 {
            assert_eq!(run_module(module.clone(), Environment::new()), expected);
        }
    }
}
