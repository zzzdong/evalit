//! 编译产物的结构不变量。
//!
//! 这些用例直接检查 `Module` 的指令流与符号表，不经过执行，
//! 因此能在「运行结果碰巧正确、但产物本身已经畸形」时报警。
use std::collections::HashSet;

use evalit::Environment;

use crate::support::compile_script;

/// 覆盖多种控制流形态的编译输入。
pub const STRUCTURE_CASES: &[&str] = &[
    "return 1 + 2;",
    r#"
    fn add(a, b) { return a + b; }
    let x = add(1, 2);
    if x > 2 { return x; } else { return 0; }
    "#,
    r#"
    let sum = 0;
    for i in 0..=8 {
        if i % 2 == 0 { sum += i; } else { sum -= i; };
    };
    return sum;
    "#,
    r#"
    fn fact(n) {
        if n <= 1 { return 1; }
        return n * fact(n - 1);
    }
    return fact(6);
    "#,
    r#"
    let arr = [1, 2, 3];
    let m = {"a": 4};
    m.insert("b", 5);
    return arr.len() + m["a"] + m["b"];
    "#,
];

/// 函数入口必须落在指令流范围内。
#[test]
fn function_entries_are_inside_the_instruction_stream() {
    for script in STRUCTURE_CASES {
        let module = compile_script(script);
        for &entry in module.symtab.values() {
            assert!(
                entry < module.instructions.len(),
                "function entry {entry} out of bounds for {script}"
            );
        }
    }
}

/// 跳转目标必须落在指令流范围内。
#[test]
fn branch_targets_stay_inside_the_instruction_stream() {
    for script in STRUCTURE_CASES {
        let module = compile_script(script);
        let len = module.instructions.len() as isize;
        for (pc, inst) in module.instructions.iter().enumerate() {
            let opcode = inst.opcode.to_string();
            let offsets: Vec<usize> = match opcode.as_str() {
                "br" => vec![0],
                "br_if" => vec![1, 2],
                _ => vec![],
            };
            for index in offsets {
                let raw = inst.operands[index].to_string();
                if let Ok(offset) = raw.parse::<isize>() {
                    let target = pc as isize + offset;
                    assert!(
                        (0..len).contains(&target),
                        "branch at pc {pc} jumps to {target} (len {len}) in: {script}"
                    );
                }
            }
        }
    }
}

/// 指令流必须以终止指令收尾。
#[test]
fn instruction_stream_ends_with_a_terminator() {
    for script in STRUCTURE_CASES {
        let module = compile_script(script);
        let last = module.instructions.last().unwrap().to_string();
        assert!(
            last.starts_with("halt") || last.starts_with("ret"),
            "unexpected final instruction `{last}` for {script}"
        );
    }
}

/// 已移除的专用返回寄存器 `Rv` 不得残留在指令里。
#[test]
fn bytecode_has_no_stale_dedicated_return_register() {
    for script in STRUCTURE_CASES {
        let module = compile_script(script);
        for (pc, inst) in module.instructions.iter().enumerate() {
            let text = inst.to_string();
            assert!(
                !text.contains("rv"),
                "pc {pc} still references the removed Rv register: {text}"
            );
        }
    }
}

/// 常量池不允许重复项，字符串字面量应当进入常量池并被去重。
#[test]
fn constant_pool_contains_no_duplicates() {
    for script in STRUCTURE_CASES {
        let module = compile_script(script);
        let mut seen = HashSet::new();
        for constant in &module.constants {
            assert!(
                seen.insert(format!("{constant}")),
                "duplicate constant in pool for {script}"
            );
        }
    }

    let module =
        compile_script(r#"let a = "dup"; let b = "dup"; let c = "other"; return a + b + c;"#);
    assert!(
        !module.constants.is_empty(),
        "string literals must enter the pool"
    );
    assert_eq!(module.constants.len(), 2);

    // 未被任何指令引用的字符串常量会在 MIR 常量池压缩阶段被回收，
    // 不再无意义地进入字节码常量池。
    let module = compile_script(r#"let a = "dup"; let dead = "unused"; return a;"#);
    assert_eq!(module.constants.len(), 1);
    assert!(
        module
            .constants
            .iter()
            .any(|c| c.to_string().contains("dup"))
    );
}

/// grammar 里存在、但运行时未支持的构造，不得生成非法字节码。
#[test]
fn grammar_constructs_without_runtime_support_do_not_generate_illegal_bytecode() {
    for script in [
        "if true { 1 } else { 2 }",        // block 里的裸表达式
        "struct S {}",                     // 空字段列表
        "if true { struct S { a: int } }", // 块内 item
        "let a: null; return a;",          // type_null
    ] {
        assert!(
            evalit::Interpreter::eval(script, Environment::new()).is_ok(),
            "should evaluate without panicking: {script}"
        );
    }
}
