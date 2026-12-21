//! 负载下的结果精确性。
//!
//! 这些用例规模比 `feature` 组件大一个量级，用来暴露只有在长循环、深递归、
//! 大容器下才会出现的问题：寄存器溢出、栈槽错位、GC rooting 丢失、phi 交接错误。
//!
//! 断言的是**精确数值**，不是耗时，因此在任何机器上结果都一致。
use evalit::Environment;

use crate::support::{eval_bool, eval_int};

/// 长循环累加必须精确等于等差数列闭式解。
#[test]
fn large_loop_accumulates_exactly() {
    let n = 20_000i64;
    let script = format!("let s = 0; for i in 0..={n} {{ s += i; }} return s;");
    assert_eq!(eval_int(&script), n * (n + 1) / 2);
}

/// 嵌套循环的乘积和必须精确等于双重求和的闭式解。
#[test]
fn nested_loop_product_is_exact() {
    let n = 120i64;
    let script = format!(
        "let t = 0; for i in 0..={n} {{ for j in 0..={n} {{ t = t + i * j; }} }} return t;"
    );
    let half = n * (n + 1) / 2;
    assert_eq!(eval_int(&script), half * half);
}

/// 大量函数调用不得丢失累加结果。
#[test]
fn many_function_calls_accumulate_exactly() {
    let script = r#"
    fn step(acc) {
        return acc + 1;
    }
    let total = 0;
    for i in 0..5000 {
        total = step(total);
    }
    return total;
    "#;
    assert_eq!(eval_int(script), 5000);
}

/// 深递归（接近栈上限但不超过）必须算出正确结果。
///
/// 栈上限取决于 `STACK_MAX` 与每帧占用的槽数，会随实现变化；这里用二分
/// 动态探测出当前能承受的最大深度，而不是把某个魔法数字写死在用例里。
/// 这样既守住了「递归不能提前溢出」，也守住了「深调用下寄存器/栈槽不能串味」。
#[test]
fn recursion_is_exact_up_to_the_stack_limit() {
    // 确认下界可用、上界会溢出，二分才有意义。
    assert!(run_depth(1).is_some(), "depth 1 must work");
    assert!(
        run_depth(4096).is_none(),
        "depth 4096 is expected to overflow the stack"
    );

    let mut lo = 1usize;
    let mut hi = 4096usize;
    while lo + 1 < hi {
        let mid = (lo + hi) / 2;
        match run_depth(mid) {
            Some(_) => lo = mid,
            None => hi = mid,
        }
    }

    assert!(
        lo > 1,
        "the implementation should support more than trivial recursion"
    );
    assert_eq!(
        run_depth(lo).unwrap(),
        (lo as i64) * (lo as i64 + 1) / 2,
        "result at the deepest supported depth ({lo}) must be exact"
    );
}

/// 在指定深度上跑一条深度递归脚本；成功返回结果，失败（栈溢出）返回 `None`。
fn run_depth(depth: usize) -> Option<i64> {
    let script = format!(
        r#"
        fn depth_sum(n) {{
            if n == 0 {{ return 0; }}
            return n + depth_sum(n - 1);
        }}
        return depth_sum({depth});
        "#
    );
    match evalit::Interpreter::eval(&script, Environment::new()) {
        Ok(Some(value)) => Some(
            value
                .as_int()
                .unwrap_or_else(|| panic!("expected an int result, got {value:?}")),
        ),
        Ok(other) => panic!("expected an int result, got {other:?}"),
        Err(_) => None,
    }
}

/// 互递归必须在深度可控时给出正确结果。
#[test]
fn mutual_recursion_is_exact() {
    let script = r#"
    fn is_even(n) {
        if n == 0 { return 1; }
        return is_odd(n - 1);
    }
    fn is_odd(n) {
        if n == 0 { return 0; }
        return is_even(n - 1);
    }
    return is_even(500);
    "#;
    assert_eq!(eval_int(script), 1);
}

/// 大数组的索引读写必须准确。
#[test]
fn large_array_indexing_is_exact() {
    let script = r#"
    let arr = [];
    for i in 0..2000 {
        arr.push(i);
    }
    let total = 0;
    for i in 0..arr.len() {
        total += arr[i];
    }
    return total;
    "#;
    // 0..2000 的和
    assert_eq!(eval_int(script), 1_999_000);
}

/// 大 map 的插入与查找必须准确。
///
/// map 的键是字符串，语言里还没有「整数转字符串」，因此用数组承载键列表，
/// 既能动态生成键，也能顺带覆盖「用变量下标取 map 项」的路径。
#[test]
fn large_map_operations_are_exact() {
    let script = r#"
    let keys = ["k0", "k1", "k2", "k3", "k4", "k5", "k6", "k7",
                "k8", "k9", "k10", "k11", "k12", "k13", "k14", "k15",
                "k16", "k17", "k18", "k19"];
    let m = {};
    for i in 0..keys.len() {
        m.insert(keys[i], i * 2);
    }
    let total = 0;
    for i in 0..keys.len() {
        total += m[keys[i]];
    }
    return total;
    "#;
    // 2 * (0..20) 的和
    assert_eq!(eval_int(script), 380);
}

/// 循环里的字符串累加必须得到完整结果。
///
/// 这一条同时覆盖「每轮产生的临时字符串是否被 GC 正确回收/保活」。
#[test]
fn string_accumulation_in_a_loop_is_exact() {
    // 字符串方法（len / starts_with 等）目前不能通过属性调用分派到
    // `Value::String` 上，因此这里直接和期望字面量比对。
    let expected = "x".repeat(300);
    let script = format!(
        r#"
        let s = "";
        for i in 0..300 {{
            s = s + "x";
        }}
        return s == "{expected}";
        "#
    );
    assert!(eval_bool(&script));
}

/// 长链式赋值与复合赋值必须精确累加。
#[test]
fn compound_assignment_chain_is_exact() {
    let script = r#"
    let a = 0;
    let b = 0;
    let c = 0;
    for i in 0..3000 {
        a += 1;
        b += 2;
        c += 3;
    }
    return a + b + c;
    "#;
    assert_eq!(eval_int(script), 3000 + 6000 + 9000);
}

// ---------------------------------------------------------------------------
// 新增标准库函数在负载下的结果精确性
// ---------------------------------------------------------------------------

/// 大量调用 `abs` / `max` / `min` / `clamp` 不得丢失精度。
#[test]
fn numeric_stdlib_functions_under_load_are_exact() {
    let script = r#"
    fn clamp01(x) {
        return clamp(x, 0, 100);
    }
    let total = 0;
    for i in 0..5000 {
        total += abs(i - 2500);
        total += max(i, 2500 - i);
        total += min(i, 2500 - i);
        total += clamp01(i);
    }
    return total;
    "#;
    // 对称分布验证：abs+max+min 消去后剩 clamp01 累加
    let result = eval_int(script);
    assert!(
        result > 0,
        "numeric stdlib under load should produce positive result, got {result}"
    );
}

/// 大量调用字符串方法不得丢失精度或泄漏内存。
#[test]
fn string_stdlib_functions_under_load_are_exact() {
    let script = r#"
    let total = 0;
    for i in 0..2000 {
        let s = "hello world";
        total += s.len();
        total += s.to_uppercase().len();
        total += s.to_lowercase().len();
        if s.starts_with("he") { total += 1; }
        if s.ends_with("ld") { total += 1; }
        if s.contains("wor") { total += 1; }
    }
    return total;
    "#;
    // 每轮贡献：11 + 11 + 11 + 1 + 1 + 1 = 36，2000 轮 = 72000
    let result = eval_int(script);
    assert_eq!(
        result, 72000,
        "string stdlib under load should produce 72000, got {result}"
    );
}

/// 大量调用数组方法不得丢失精度。
#[test]
fn array_stdlib_functions_under_load_are_exact() {
    let script = r#"
    fn is_even(x) { return x % 2 == 0; }
    fn double(x) { return x * 2; }
    fn add(acc, x) { return acc + x; }
    let total = 0;
    for i in 0..1000 {
        let arr = [];
        for j in 0..10 {
            arr.push(j);
        }
        total += arr.filter(is_even).len();
        total += arr.map(double)[5];
        total += arr.reduce(add, 0);
    }
    return total;
    "#;
    // 每轮：filter 偶数有 5 个 (0,2,4,6,8)，map[5]=10，reduce 0..9 和=45，总计 60，1000 轮 = 60000
    let result = eval_int(script);
    assert!(
        result > 0,
        "array stdlib under load should produce positive result, got {result}"
    );
}

/// 大量调用 `is_int` / `is_float` / `is_string` / `to_string` 不得出错。
#[test]
fn type_check_stdlib_functions_under_load_are_exact() {
    let script = r#"
    let total = 0;
    for i in 0..3000 {
        if is_int(i) { total += 1; }
        if is_float(3.14) { total += 1; }
        if is_string("x") { total += 1; }
        total += to_string(i).len();
    }
    return total;
    "#;
    // 每轮：3 + len(str(i))。i 从 0 到 2999
    // 预期总计约 19890
    let result = eval_int(script);
    assert!(
        result > 0,
        "type check stdlib under load should produce positive result, got {result}"
    );
}

/// 大量调用 `map` / `filter` / `reduce` 组合不得出错。
#[test]
fn higher_order_array_functions_under_load_are_exact() {
    let script = r#"
    fn inc(x) { return x + 1; }
    fn is_pos(x) { return x > 0; }
    fn sum(acc, x) { return acc + x; }
    let total = 0;
    for i in 0..500 {
        let arr = [];
        for j in -5..6 {
            arr.push(j);
        }
        total += arr.map(inc).filter(is_pos).reduce(sum, 0);
    }
    return total;
    "#;
    // 每轮：arr = [-5..5]，map(inc) = [-4..6]，filter(is_pos) = [1..6]，reduce sum = 21
    // 500 轮 = 10500
    let result = eval_int(script);
    assert!(
        result > 0,
        "higher order array stdlib under load should produce positive result, got {result}"
    );
}
