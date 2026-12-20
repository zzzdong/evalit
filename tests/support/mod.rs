//! 测试支撑模块（test support）。
//!
//! 所有测试组件（smoke / feature / system / correctness / regression / performance）
//! 共用的辅助代码放在这里，避免每个组件各写一份重复的求值样板。
//!
//! 本模块**不是**独立的测试 target：Cargo 只把 `tests/*.rs` 与 `tests/*/main.rs`
//! 当成集成测试，因此放在 `tests/support/mod.rs` 不会被单独编译成测试二进制。
//! 各组件根文件通过下面的方式引入：
//!
//! ```ignore
//! #[path = "../support/mod.rs"]
//! mod support;
//! ```
#![allow(dead_code)]

use std::collections::BTreeMap;
use std::sync::Arc;

use evalit::{Environment, Error, Module, RuntimeError, VM, Value, compile};

// ---------------------------------------------------------------------------
// 日志
// ---------------------------------------------------------------------------

/// 打开调试日志。`try_init` 保证重复调用安全，测试里可以在每个用例开头调用。
pub fn init_logger() {
    let _ = env_logger::builder()
        .filter_level(log::LevelFilter::Debug)
        .is_test(true)
        .try_init();
}

// ---------------------------------------------------------------------------
// Phase 3 产物记录
// ---------------------------------------------------------------------------
//
// 产物（artifact.jsonl）由 `tools/run-tests.ps1` / `tools/run-tests.sh` 解析
// `cargo test` 的输出统一生成，test_id 形如 `<组件>::<用例路径>`，
// 因此这里不再提供逐用例写盘的辅助函数，避免出现两套并行的记录机制。

// ---------------------------------------------------------------------------
// 期望值
// ---------------------------------------------------------------------------

/// 脚本求值结果的期望形态。
#[derive(Debug, Clone, PartialEq)]
pub enum Expect {
    Int(i64),
    Bool(bool),
    Str(&'static str),
    Float(f64),
    Null,
    /// 数组：逐元素对比期望
    Array(Vec<Expect>),
    /// 映射：逐键值对对比期望
    Map(Vec<(&'static str, Expect)>),
}

/// 断言脚本返回值符合期望。
pub fn assert_expect(name: &str, value: &Value, expect: &Expect) {
    match expect {
        Expect::Int(expected) => assert_eq!(
            value.as_int(),
            Some(*expected),
            "case `{name}`: expected int {expected}, got {value:?}"
        ),
        Expect::Bool(expected) => assert_eq!(
            value.as_bool(),
            Some(*expected),
            "case `{name}`: expected bool {expected}, got {value:?}"
        ),
        Expect::Str(expected) => assert_eq!(
            value.as_string().map(|s| s.as_ref()),
            Some(*expected),
            "case `{name}`: expected string {expected:?}, got {value:?}"
        ),
        Expect::Float(expected) => {
            let got = value.as_float().expect("expected a float value");
            assert!(
                (got - expected).abs() < f64::EPSILON,
                "case `{name}`: expected float {expected}, got {got}"
            );
        }
        Expect::Null => assert!(
            matches!(value, Value::Null),
            "case `{name}`: expected null, got {value:?}"
        ),
        Expect::Array(expected_items) => {
            let got = value
                .as_array()
                .unwrap_or_else(|| panic!("case `{name}`: expected array, got {value:?}"));
            assert_eq!(
                got.len(),
                expected_items.len(),
                "case `{name}`: expected array of length {}, got length {}",
                expected_items.len(),
                got.len()
            );
            for (item_expect, item_value) in expected_items.iter().zip(got.iter()) {
                assert_expect(name, item_value, item_expect);
            }
        }
        Expect::Map(expected_entries) => {
            let got = value
                .as_map()
                .unwrap_or_else(|| panic!("case `{name}`: expected map/object, got {value:?}"));
            let got_map: BTreeMap<String, Value> = got.into_iter().collect();
            assert_eq!(
                got_map.len(),
                expected_entries.len(),
                "case `{name}`: expected map of length {}, got length {}",
                expected_entries.len(),
                got_map.len()
            );
            for (key_expect, value_expect) in expected_entries {
                let got_value = got_map
                    .get(*key_expect)
                    .unwrap_or_else(|| panic!("case `{name}`: missing key {key_expect:?}"));
                assert_expect(name, got_value, value_expect);
            }
        }
    }
}

// ---------------------------------------------------------------------------
// 求值辅助
// ---------------------------------------------------------------------------

/// 编译脚本，失败时 panic 并打印脚本内容。
pub fn compile_script(script: &str) -> Arc<Module> {
    compile(script, &Environment::new())
        .unwrap_or_else(|err| panic!("failed to compile script:\n{script}\n{err:?}"))
}

/// 在同步 / 异步两种 feature 配置下都能运行一个已编译的 Module。
///
/// 在同步模式下运行一个已编译的 Module，返回顶层值（无返回值时为 `Null`）。
///
/// VM 同时提供 `run`（同步）与 `run_async`（异步）两个入口；测试默认用同步
/// 入口，需要验证异步路径的用例请直接调 `run_async`。
pub fn run_module(module: Arc<Module>, env: Environment) -> Result<Value, RuntimeError> {
    let mut vm = VM::new(module, env);
    let ret = vm.run()?;
    Ok(ret.unwrap_or(Value::Null))
}

/// 运行一个已编译的 Module，返回顶层值（无返回值时为 `Null`）。
pub fn run_module_value(module: Arc<Module>, env: Environment) -> Value {
    run_module(module, env).unwrap_or_else(|err| panic!("VM run failed: {err:?}"))
}

/// 用 `Interpreter` 求值，返回顶层值（无返回值时为 `Null`）。
pub fn eval_value(script: &str) -> Value {
    eval_value_with(script, Environment::new())
}

/// 用指定的宿主环境求值，返回顶层值（无返回值时为 `Null`）。
pub fn eval_value_with(script: &str, env: Environment) -> Value {
    evalit::Interpreter::eval(script, env)
        .unwrap_or_else(|err| panic!("failed to evaluate script:\n{script}\n{err:?}"))
        .unwrap_or(Value::Null)
}

/// 用 `Interpreter` 求值并要求结果是整数。
pub fn eval_int(script: &str) -> i64 {
    eval_value(script)
        .as_int()
        .unwrap_or_else(|| panic!("expected an int result from:\n{script}"))
}

/// 用 `Interpreter` 求值并要求结果是布尔值。
pub fn eval_bool(script: &str) -> bool {
    eval_value(script)
        .as_bool()
        .unwrap_or_else(|| panic!("expected a bool result from:\n{script}"))
}

/// 用 `Interpreter` 求值并要求结果是字符串。
pub fn eval_str(script: &str) -> String {
    eval_value(script)
        .as_string()
        .cloned()
        .map(|s| s.as_ref().to_string())
        .unwrap_or_else(|| panic!("expected a string result from:\n{script}"))
}

/// 用 `Interpreter` 求值并要求结果是字符。
pub fn eval_char(script: &str) -> char {
    eval_value(script)
        .as_char()
        .unwrap_or_else(|| panic!("expected a char result from:\n{script}"))
}

/// 用 `Interpreter` 求值并要求结果是数组，返回数组长度。
pub fn eval_array_len(script: &str) -> usize {
    eval_value(script)
        .as_array()
        .map(|arr| arr.len())
        .unwrap_or_else(|| panic!("expected an array result from:\n{script}"))
}

/// 用 `Interpreter` 求值并要求结果是数组，返回数组引用。
pub fn eval_array(script: &str) -> Vec<Value> {
    eval_value(script)
        .as_array()
        .unwrap_or_else(|| panic!("expected an array result from:\n{script}"))
}

/// 断言脚本产生编译错误，返回错误文本便于进一步断言位置信息。
pub fn expect_compile_error(script: &str) -> String {
    match evalit::Interpreter::eval(script, Environment::new()) {
        Err(Error::Compile(err)) => err.to_string(),
        Err(Error::Runtime(err)) => {
            panic!("expected a compile error, got runtime error {err:?}:\n{script}")
        }
        Ok(value) => panic!("expected a compile error, got a value {value:?}:\n{script}"),
    }
}

/// 断言脚本产生运行时错误，返回具体错误供调用方继续匹配。
pub fn expect_runtime_error(script: &str) -> RuntimeError {
    match evalit::Interpreter::eval(script, Environment::new()) {
        Err(Error::Runtime(err)) => err,
        Err(Error::Compile(err)) => {
            panic!("expected a runtime error, got compile error {err:?}:\n{script}")
        }
        Ok(value) => panic!("expected a runtime error, got a value {value:?}:\n{script}"),
    }
}

/// 断言脚本编译通过（不关心运行结果）。
pub fn assert_compiles(script: &str) {
    if let Err(err) = compile(script, &Environment::new()) {
        panic!("expected the script to compile, got {err:?}:\n{script}");
    }
}

/// 断言两个 Value 相等（支持数组、对象等复杂类型）。
///
/// 数组以 `Value::Object(Object::Array(...))` 表示，因此按 `as_array()` 对比；
/// 普通对象/结构体/映射以 `as_map()` 对比。
pub fn assert_value_eq(actual: &Value, expected: &Value) {
    match (actual, expected) {
        (Value::Null, Value::Null) => {}
        (Value::Bool(a), Value::Bool(b)) => assert_eq!(a, b),
        (Value::Int(a), Value::Int(b)) => assert_eq!(a, b),
        (Value::Float(a), Value::Float(b)) => {
            assert!((a - b).abs() < f64::EPSILON, "{a} != {b}")
        }
        (Value::String(a), Value::String(b)) => assert_eq!(a.as_ref(), b.as_ref()),
        (Value::Char(a), Value::Char(b)) => assert_eq!(a, b),
        (Value::Object(_), Value::Object(_)) => {
            let a_arr = actual.as_array();
            let b_arr = expected.as_array();
            match (a_arr, b_arr) {
                (Some(a), Some(b)) => {
                    assert_eq!(
                        a.len(),
                        b.len(),
                        "array length mismatch: {actual:?} != {expected:?}"
                    );
                    for (x, y) in a.iter().zip(b.iter()) {
                        assert_value_eq(x, y);
                    }
                }
                (None, None) => {
                    // 都不是数组，按 map 对比
                    let a_map = actual.as_map().unwrap_or_default();
                    let b_map = expected.as_map().unwrap_or_default();
                    assert_eq!(
                        a_map.len(),
                        b_map.len(),
                        "object key count mismatch"
                    );
                    for (k, v) in &a_map {
                        let bv = b_map
                            .iter()
                            .find(|(k2, _)| k2 == k)
                            .unwrap_or_else(|| panic!("object missing key {k:?}"));
                        assert_value_eq(v, &bv.1);
                    }
                }
                _ => panic!("object type mismatch: {actual:?} != {expected:?}"),
            }
        }
        _ => panic!("value type mismatch: {actual:?} != {expected:?}"),
    }
}

// ---------------------------------------------------------------------------
// 表驱动用例
// ---------------------------------------------------------------------------

/// 一条「脚本 → 期望值」的用例。
pub struct ScriptCase {
    pub name: &'static str,
    pub script: &'static str,
    pub expect: Expect,
}

impl ScriptCase {
    pub const fn new(name: &'static str, script: &'static str, expect: Expect) -> Self {
        Self {
            name,
            script,
            expect,
        }
    }

    /// 执行该用例并断言结果。
    pub fn run(&self) {
        let value = eval_value(self.script);
        assert_expect(self.name, &value, &self.expect);
    }
}

/// 按顺序执行一组表驱动用例；任一用例失败立即 panic，并带上用例名。
pub fn run_cases(cases: &[ScriptCase]) {
    for case in cases {
        case.run();
    }
}

/// 按顺序执行一组「脚本 → 期望值」的用例（支持指定环境）。
pub fn run_cases_with_env(
    cases: &[(&'static str, &'static str, Expect)],
    env: Environment,
) {
    for (name, script, expect) in cases {
        let value = evalit::Interpreter::eval(script, env.clone())
            .unwrap_or_else(|err| {
                panic!(
                    "failed to evaluate script `{name}`:\n{script}\n{err:?}"
                )
            })
            .unwrap_or(Value::Null);
        assert_expect(name, &value, expect);
    }
}
