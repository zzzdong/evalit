//! 内建方法（NativeSpec）特性测试。
//!
//! Phase 2 把内建方法从「按名字逐臂比较」改成「编译期解析成 id，
//! 运行期按 id 取静态 `NativeSpec`」。这里覆盖：
//!
//! - 每个内建方法在它的接收者类型上都工作；
//! - 方法名在**编译期**解析：未知方法名是编译错误，不是运行期错误；
//! - 接收者类型不对、参数个数不对时报的是明确的运行时错误。
use evalit::{Environment, Interpreter, OwnedValue, RuntimeError};

/// 求值并返回顶层值。
fn eval(script: &str) -> OwnedValue {
    Interpreter::eval(script, Environment::new())
        .unwrap_or_else(|err| panic!("failed to evaluate {script:?}: {err:?}"))
        .unwrap()
}

/// 求值并断言结果是整数。
fn eval_int(script: &str) -> i64 {
    eval(script)
        .as_int()
        .unwrap_or_else(|| panic!("expected an int result from {script:?}"))
}

/// 求值并断言结果是布尔值。
fn eval_bool(script: &str) -> bool {
    eval(script)
        .as_bool()
        .unwrap_or_else(|| panic!("expected a bool result from {script:?}"))
}

// ---------------------------------------------------------------------------
// 数组
// ---------------------------------------------------------------------------

#[test]
fn array_methods_work() {
    assert_eq!(eval_int("let a = [1, 2, 3]; return a.len();"), 3);
    assert_eq!(eval_int("let a = [1]; a.push(2); return a.len();"), 2);
    assert_eq!(eval_int("let a = [1, 2, 3]; a.clear(); return a.len();"), 0);
    assert_eq!(eval_int("let a = [1, 2, 3]; a.pop(); return a.len();"), 2);
    assert_eq!(
        eval_int("let a = [1, 2, 3]; a.remove(1); return a.len();"),
        2
    );
    assert_eq!(eval_int("let a = [1, 2, 3]; a.remove(1); return a[1];"), 3);
}

// ---------------------------------------------------------------------------
// map
// ---------------------------------------------------------------------------

#[test]
fn map_methods_work() {
    assert_eq!(
        eval_int("let m = {}; m.insert(\"a\", 1); return m.len();"),
        1
    );
    assert_eq!(
        eval_int("let m = {}; m.insert(\"a\", 1); return m[\"a\"];"),
        1
    );
    assert_eq!(
        eval_int("let m = {}; m.insert(\"a\", 1); m.remove(\"a\"); return m.len();"),
        0
    );
    assert_eq!(
        eval_int("let m = {\"a\": 1}; if m.has(\"a\") { return 1; } return 0;"),
        1
    );
    assert_eq!(
        eval_int("let m = {\"a\": 1}; m.clear(); return m.len();"),
        0
    );
    // `set` 与 `insert` 是别名。
    assert_eq!(eval_int("let m = {}; m.set(\"a\", 7); return m[\"a\"];"), 7);
}

// ---------------------------------------------------------------------------
// 字符串
// ---------------------------------------------------------------------------

#[test]
fn string_methods_work() {
    assert_eq!(eval_int("return \"abc\".len();"), 3);
    assert_eq!(
        eval("return \"abc\".to_uppercase();")
            .as_string()
            .unwrap()
            .as_ref(),
        "ABC"
    );
    assert_eq!(
        eval("return \"ABC\".to_lowercase();")
            .as_string()
            .unwrap()
            .as_ref(),
        "abc"
    );
    assert_eq!(
        eval_int("if \"abc\".starts_with(\"ab\") { return 1; } return 0;"),
        1
    );
    assert_eq!(
        eval_int("if \"abc\".ends_with(\"bc\") { return 1; } return 0;"),
        1
    );
    assert_eq!(
        eval_int("if \"abc\".contains(\"b\") { return 1; } return 0;"),
        1
    );
    assert_eq!(
        eval("return \"aXbXc\".replace(\"X\", \"-\");")
            .as_string()
            .unwrap()
            .as_ref(),
        "a-b-c"
    );
    assert_eq!(
        eval("return \"  x  \".trim();")
            .as_string()
            .unwrap()
            .as_ref(),
        "x"
    );
    assert_eq!(
        eval("return \"  x\".trim_start();")
            .as_string()
            .unwrap()
            .as_ref(),
        "x"
    );
    assert_eq!(
        eval("return \"x  \".trim_end();")
            .as_string()
            .unwrap()
            .as_ref(),
        "x"
    );
}

// ---------------------------------------------------------------------------
// 错误边界
// ---------------------------------------------------------------------------

/// 未知方法名在**编译期**就被拒绝。
///
/// 方法名在语义分析阶段解析成内建方法 id，解析不到就是编译错误；
/// 运行期只剩「按 id 取函数指针」，不再有名字匹配。
#[test]
fn unknown_method_is_a_compile_error() {
    let err = Interpreter::eval(
        "let a = [1]; return a.no_such_method();",
        Environment::new(),
    )
    .unwrap_err();
    let text = format!("{err:?}");
    assert!(
        text.contains("no_such_method"),
        "the error should name the unknown method: {text}"
    );
    assert!(
        matches!(err, evalit::Error::Compile(_)),
        "unknown methods must be rejected at compile time: {text}"
    );
}

/// 方法名对但接收者类型不对时，报的是明确的运行时错误。
#[test]
fn wrong_receiver_type_is_a_runtime_error() {
    let err = Interpreter::eval("let a = 1; return a.push(2);", Environment::new()).unwrap_err();
    assert!(
        matches!(
            &err,
            evalit::Error::Runtime(err) if matches!(err.inner(), RuntimeError::MissingMethod { .. })
        ),
        "unexpected error: {err:?}"
    );
}

/// 参数个数不对时，报的是参数个数错误。
#[test]
fn wrong_argument_count_is_a_runtime_error() {
    let err = Interpreter::eval("let a = [1]; return a.push();", Environment::new()).unwrap_err();
    assert!(
        matches!(
            &err,
            evalit::Error::Runtime(err) if matches!(err.inner(), RuntimeError::InvalidArgumentCount { .. })
        ),
        "unexpected error: {err:?}"
    );
}

// ---------------------------------------------------------------------------
// 全局内建函数（参考 Rust 标准库）
// ---------------------------------------------------------------------------

#[test]
fn global_print_and_println() {
    // print/println 返回 null，且不影响求值结果
    let v = eval("print(1, 2, 3); return 42;");
    assert_eq!(v, 42i64);
    let v = eval("println(\"hello\", \"world\"); return 0;");
    assert_eq!(v, 0i64);
}

#[test]
fn global_format() {
    let v = eval("return format(\"hello {}\", \"world\");");
    assert_eq!(v.as_string().unwrap().as_ref(), "hello world");
    let v = eval("return format(\"{}+{}={}\", 1, 2, 3);");
    assert_eq!(v.as_string().unwrap().as_ref(), "1+2=3");
    // 参数不足时保留 {}
    let v = eval("return format(\"a{}b{}c\", 1);");
    assert_eq!(v.as_string().unwrap().as_ref(), "a1b{}c");
}

#[test]
fn global_max_min() {
    assert_eq!(eval_int("return max(3, 7);"), 7);
    assert_eq!(eval_int("return max(10, 2);"), 10);
    assert_eq!(eval_int("return min(3, 7);"), 3);
    assert_eq!(eval_int("return min(10, 2);"), 2);
    // 浮点数
    let v = eval("return max(3.5, 7.2);");
    assert_eq!(v.as_float().unwrap(), 7.2);
}

#[test]
fn global_abs() {
    assert_eq!(eval_int("return abs(-5);"), 5);
    assert_eq!(eval_int("return abs(5);"), 5);
    let v = eval("return abs(-3.5);");
    assert_eq!(v.as_float().unwrap(), 3.5);
}

#[test]
fn global_clamp() {
    assert_eq!(eval_int("return clamp(5, 0, 10);"), 5);
    assert_eq!(eval_int("return clamp(-5, 0, 10);"), 0);
    assert_eq!(eval_int("return clamp(15, 0, 10);"), 10);
    // 浮点数
    let v = eval("return clamp(5.5, 0.0, 10.0);");
    assert_eq!(v.as_float().unwrap(), 5.5);
}

#[test]
fn global_floor_ceil_round() {
    assert_eq!(eval_int("return floor(3.7);"), 3);
    assert_eq!(eval_int("return floor(-3.7);"), -4);
    assert_eq!(eval_int("return ceil(3.2);"), 4);
    assert_eq!(eval_int("return ceil(-3.2);"), -3);
    assert_eq!(eval_int("return round(3.5);"), 4);
    assert_eq!(eval_int("return round(3.4);"), 3);
    assert_eq!(eval_int("return round(3);"), 3);
}

#[test]
fn global_sqrt() {
    let v = eval("return sqrt(16);");
    assert_eq!(v.as_float().unwrap(), 4.0);
    let v = eval("return sqrt(2);");
    assert!((v.as_float().unwrap() - std::f64::consts::SQRT_2).abs() < 1e-4);
    // 负数报错
    let err = Interpreter::eval("return sqrt(-1);", Environment::new()).unwrap_err();
    assert!(matches!(err, evalit::Error::Runtime(_)));
}

#[test]
fn global_type_of_and_is_() {
    assert_eq!(
        eval("return type_of(42);").as_string().unwrap().as_ref(),
        "int"
    );
    assert_eq!(
        eval("return type_of(3.14);").as_string().unwrap().as_ref(),
        "float"
    );
    assert_eq!(
        eval("return type_of(\"hi\");")
            .as_string()
            .unwrap()
            .as_ref(),
        "string"
    );
    assert_eq!(
        eval("return type_of(true);").as_string().unwrap().as_ref(),
        "bool"
    );
    assert_eq!(
        eval("return type_of(null);").as_string().unwrap().as_ref(),
        "null"
    );

    assert!(eval_bool("return is_null(null);"));
    assert!(!eval_bool("return is_null(0);"));
    assert!(eval_bool("return is_bool(true);"));
    assert!(!eval_bool("return is_bool(1);"));
    assert!(eval_bool("return is_int(42);"));
    assert!(!eval_bool("return is_int(3.14);"));
    assert!(eval_bool("return is_float(3.14);"));
    assert!(!eval_bool("return is_float(42);"));
    assert!(eval_bool("return is_string(\"hi\");"));
    assert!(!eval_bool("return is_string(42);"));
    assert!(eval_bool("return is_object([1]);"));
    assert!(!eval_bool("return is_object(42);"));
}

#[test]
fn global_to_() {
    assert_eq!(eval_int("return to_int(3.7);"), 3);
    assert_eq!(eval_int("return to_int(\"42\");"), 42);
    assert_eq!(eval_int("return to_int(\"0x2A\");"), 42);
    let v = eval("return to_float(42);");
    assert_eq!(v.as_float().unwrap(), 42.0);
    assert!(eval_bool("return to_bool(1);"));
    assert!(!eval_bool("return to_bool(0);"));
    assert!(eval_bool("return to_bool(\"x\");"));
    assert_eq!(
        eval("return to_string(42);").as_string().unwrap().as_ref(),
        "42"
    );
    assert_eq!(
        eval("return to_string(true);")
            .as_string()
            .unwrap()
            .as_ref(),
        "true"
    );
    assert_eq!(
        eval("return to_string(null);")
            .as_string()
            .unwrap()
            .as_ref(),
        "null"
    );
}

#[test]
fn global_repr_and_panic() {
    let v = eval("return repr(42);");
    assert_eq!(v.as_string().unwrap().as_ref(), "Int(42)");
    let v = eval("return repr(\"hi\");");
    assert_eq!(v.as_string().unwrap().as_ref(), "String(\"hi\")");
    // panic 抛出错误
    let err = Interpreter::eval("panic(\"boom\");", Environment::new()).unwrap_err();
    assert!(matches!(err, evalit::Error::Runtime(_)));
    let text = format!("{err:?}");
    assert!(text.contains("boom"));
}

// ---------------------------------------------------------------------------
// 新增字符串方法
// ---------------------------------------------------------------------------

#[test]
fn string_char_at_and_char_code_at() {
    assert_eq!(eval("return \"abc\".char_at(1);").as_char().unwrap(), 'b');
    // char_at 越界返回 null
    assert_eq!(eval("return \"abc\".char_at(5);"), OwnedValue::Null);
    assert_eq!(eval_int("return \"abc\".char_code_at(1);"), 'b' as i64);
    assert_eq!(eval("return \"abc\".char_code_at(5);"), OwnedValue::Null);
}

#[test]
fn string_pad_start_and_pad_end() {
    assert_eq!(
        eval("return \"5\".pad_start(2, \"0\");")
            .as_string()
            .unwrap()
            .as_ref(),
        "05"
    );
    assert_eq!(
        eval("return \"5\".pad_start(1, \"0\");")
            .as_string()
            .unwrap()
            .as_ref(),
        "5"
    );
    assert_eq!(
        eval("return \"5\".pad_end(2, \"0\");")
            .as_string()
            .unwrap()
            .as_ref(),
        "50"
    );
    assert_eq!(
        eval("return \"5\".pad_end(1, \"0\");")
            .as_string()
            .unwrap()
            .as_ref(),
        "5"
    );
    // 默认空格填充
    assert_eq!(
        eval("return \"5\".pad_start(3);")
            .as_string()
            .unwrap()
            .as_ref(),
        "  5"
    );
    assert_eq!(
        eval("return \"5\".pad_end(3);")
            .as_string()
            .unwrap()
            .as_ref(),
        "5  "
    );
}

#[test]
fn string_slice_and_substring() {
    assert_eq!(
        eval("return \"hello\".slice(1, 4);")
            .as_string()
            .unwrap()
            .as_ref(),
        "ell"
    );
    assert_eq!(
        eval("return \"hello\".slice(1);")
            .as_string()
            .unwrap()
            .as_ref(),
        "ello"
    );
    assert_eq!(
        eval("return \"hello\".slice(-3);")
            .as_string()
            .unwrap()
            .as_ref(),
        "llo"
    );
    assert_eq!(
        eval("return \"hello\".substring(1, 4);")
            .as_string()
            .unwrap()
            .as_ref(),
        "ell"
    );
    // substring 负数当作 0，且交换参数
    assert_eq!(
        eval("return \"hello\".substring(4, 1);")
            .as_string()
            .unwrap()
            .as_ref(),
        "ell"
    );
}

#[test]
fn string_index_of_and_last_index_of() {
    assert_eq!(eval_int("return \"hello\".index_of(\"l\");"), 2);
    assert_eq!(eval_int("return \"hello\".index_of(\"l\", 3);"), 3);
    assert_eq!(eval_int("return \"hello\".index_of(\"x\");"), -1);
    assert_eq!(eval_int("return \"hello\".last_index_of(\"l\");"), 3);
    assert_eq!(eval_int("return \"hello\".last_index_of(\"x\");"), -1);
    // 数组 index_of
    assert_eq!(eval_int("return [\"a\", \"b\", \"c\"].index_of(\"b\");"), 1);
    assert_eq!(
        eval_int("return [\"a\", \"b\", \"c\"].index_of(\"z\");"),
        -1
    );
    // 数组按值语义匹配任意元素（不强制先转字符串）。
    assert_eq!(eval_int("return [1, 2, 3].index_of(2);"), 1);
    assert_eq!(eval_int("return [1, 2, 3].last_index_of(2);"), 1);
    assert_eq!(eval_int("return [\"1\"].index_of(1);"), -1);
}

#[test]
fn string_includes_and_replace_all() {
    assert!(eval_bool("return \"hello\".includes(\"ell\");"));
    assert!(!eval_bool("return \"hello\".includes(\"xyz\");"));
    assert_eq!(
        eval("return \"aaa\".replace_all(\"a\", \"b\");")
            .as_string()
            .unwrap()
            .as_ref(),
        "bbb"
    );
    // 数组 includes
    assert!(eval_bool("return [\"a\", \"b\"].includes(\"b\");"));
    assert!(!eval_bool("return [\"a\", \"b\"].includes(\"z\");"));
    // 数组 includes 按值语义匹配，类型不同不相等。
    assert!(eval_bool("return [1, 2, 3].includes(2);"));
    assert!(!eval_bool("return [\"1\"].includes(1);"));
}

#[test]
fn string_to_string_method() {
    assert_eq!(
        eval("return 42.to_string();").as_string().unwrap().as_ref(),
        "42"
    );
    assert_eq!(
        eval("return true.to_string();")
            .as_string()
            .unwrap()
            .as_ref(),
        "true"
    );
    assert_eq!(
        eval("return \"hi\".to_string();")
            .as_string()
            .unwrap()
            .as_ref(),
        "hi"
    );
}

// ---------------------------------------------------------------------------
// 新增数组方法
// ---------------------------------------------------------------------------

#[test]
fn array_join_and_concat() {
    assert_eq!(
        eval("return [1, 2, 3].join();")
            .as_string()
            .unwrap()
            .as_ref(),
        "1,2,3"
    );
    assert_eq!(
        eval("return [1, 2, 3].join(\"-\");")
            .as_string()
            .unwrap()
            .as_ref(),
        "1-2-3"
    );
}

#[test]
fn array_find_and_find_index() {
    let script = r#"
        fn gt2(x) { return x > 2; }
        fn gt10(x) { return x > 10; }
        return [1, 2, 3, 4].find(gt2);
    "#;
    assert_eq!(eval_int(script), 3);
    let script = r#"
        fn gt10(x) { return x > 10; }
        return [1, 2, 3].find(gt10);
    "#;
    assert_eq!(eval(script), OwnedValue::Null);
    let script = r#"
        fn gt2(x) { return x > 2; }
        return [1, 2, 3, 4].find_index(gt2);
    "#;
    assert_eq!(eval_int(script), 2);
    let script = r#"
        fn gt10(x) { return x > 10; }
        return [1, 2, 3].find_index(gt10);
    "#;
    assert_eq!(eval_int(script), -1);
}

#[test]
fn array_filter_and_map() {
    // 数组是 VM 堆上的 GC 对象，不能跨 VM 析构边界返回后再解引用；
    // 在脚本内完成长度与类型检查，只让标量值跨边界。
    let script = r#"
        fn even(x) { return x % 2 == 0; }
        return type_of([1, 2, 3, 4].filter(even));
    "#;
    assert_eq!(eval(script).as_string().unwrap().as_ref(), "array");
    let script = r#"
        fn even(x) { return x % 2 == 0; }
        return [1, 2, 3, 4].filter(even).len();
    "#;
    assert_eq!(eval_int(script), 2);
    let script = r#"
        fn double(x) { return x * 2; }
        return [1, 2, 3].map(double).len();
    "#;
    assert_eq!(eval_int(script), 3);
    let script = r#"
        fn double(x) { return x * 2; }
        return [1, 2, 3].map(double)[1];
    "#;
    assert_eq!(eval_int(script), 4);
}

#[test]
fn array_splice_and_fill() {
    // fill 测试：fill 修改原数组并返回 null
    let script = r#"
        let a = [1, 2, 3];
        a.fill(0);
        return a[0];
    "#;
    assert_eq!(eval_int(script), 0);

    let script = r#"
        let a = [1, 2, 3, 4, 5];
        a.fill(0, 1, 3);
        return a[1];
    "#;
    assert_eq!(eval_int(script), 0);
    let script = r#"
        let a = [1, 2, 3, 4, 5];
        a.fill(0, 1, 3);
        return a[3];
    "#;
    assert_eq!(eval_int(script), 4);
}

#[test]
fn array_every_and_some() {
    let script = r#"
        fn even(x) { return x % 2 == 0; }
        return [2, 4, 6].every(even);
    "#;
    assert!(eval_bool(script));
    let script = r#"
        fn even(x) { return x % 2 == 0; }
        return [1, 2, 3].every(even);
    "#;
    assert!(!eval_bool(script));
    let script = r#"
        fn even(x) { return x % 2 == 0; }
        return [1, 3, 5].some(even);
    "#;
    assert!(!eval_bool(script));
    let script = r#"
        fn even(x) { return x % 2 == 0; }
        return [1, 2, 3].some(even);
    "#;
    assert!(eval_bool(script));
    assert!(eval_bool("return [].every(|x| { return true; });"));
}

#[test]
fn array_reduce() {
    let script = r#"
        fn add(acc, x) { return acc + x; }
        return [1, 2, 3, 4].reduce(add, 0);
    "#;
    assert_eq!(eval_int(script), 10);
    // 无初始值时用第一个元素
    let script = r#"
        fn add(acc, x) { return acc + x; }
        return [1, 2, 3].reduce(add);
    "#;
    assert_eq!(eval_int(script), 6);
}

// ---------------------------------------------------------------------------
// 新增数字方法
// ---------------------------------------------------------------------------

#[test]
fn number_to_fixed_and_to_exponential() {
    let v = eval("return (3.14159).to_fixed(2);");
    assert_eq!(v.as_string().unwrap().as_ref(), "3.14");
    let v = eval("return (1234).to_exponential();");
    assert_eq!(v.as_string().unwrap().as_ref(), "1e3");
    let v = eval("return (1234.5).to_exponential(2);");
    assert_eq!(v.as_string().unwrap().as_ref(), "1.23e3");
}

#[test]
fn number_is_() {
    assert!(eval_bool("return (42).is_integer();"));
    assert!(!eval_bool("return (3.14).is_integer();"));
    assert!(eval_bool("return (1.0).is_finite();"));
    assert!(eval_bool("return (42).is_safe_integer();"));
    assert_eq!(eval_int("return (5).sign();"), 1);
    assert_eq!(eval_int("return (-5).sign();"), -1);
    assert_eq!(eval_int("return (0).sign();"), 0);
}

// ---------------------------------------------------------------------------
// 新增映射/表方法
// ---------------------------------------------------------------------------

#[test]
fn map_merge() {
    let v = eval("let m1 = {\"a\": 1}; let m2 = {\"b\": 2}; m1.merge(m2); return m1[\"b\"];");
    assert_eq!(v, 2i64);
    // 合并后原键保留
    let v = eval("let m1 = {\"a\": 1}; let m2 = {\"a\": 100}; m1.merge(m2); return m1[\"a\"];");
    assert_eq!(v, 100i64);
}

// ---------------------------------------------------------------------------
// 全局函数错误边界
// ---------------------------------------------------------------------------

#[test]
fn global_wrong_argument_count() {
    // max/min 需要 2 个参数
    let err = Interpreter::eval("return max(1);", Environment::new()).unwrap_err();
    assert!(matches!(err, evalit::Error::Runtime(_)));
    // abs 需要 1 个参数
    let err = Interpreter::eval("return abs();", Environment::new()).unwrap_err();
    assert!(matches!(err, evalit::Error::Runtime(_)));
    // clamp 需要 3 个参数
    let err = Interpreter::eval("return clamp(1, 2);", Environment::new()).unwrap_err();
    assert!(matches!(err, evalit::Error::Runtime(_)));
}

#[test]
fn global_invalid_argument_type() {
    // abs 的参数必须是数字
    let err = Interpreter::eval("return abs(\"hello\");", Environment::new()).unwrap_err();
    assert!(matches!(err, evalit::Error::Runtime(_)));
    // sqrt 的参数必须是数字
    let err = Interpreter::eval("return sqrt(\"hello\");", Environment::new()).unwrap_err();
    assert!(matches!(err, evalit::Error::Runtime(_)));
}

// ---------------------------------------------------------------------------
// JSON
// ---------------------------------------------------------------------------

#[test]
fn global_json() {
    assert_eq!(eval(r#"return json_parse("true");"#), true);
    assert_eq!(eval(r#"return json_parse("12");"#), 12i64);
    assert_eq!(eval_int(r#"return json_parse("{\"a\": 7}").a;"#), 7);
    assert_eq!(
        eval(r#"return json_stringify({"a": 1, "b": [2, 3]});"#)
            .as_string()
            .unwrap()
            .as_ref(),
        "{\"a\":1,\"b\":[2,3]}"
    );
}

#[test]
fn global_json_errors() {
    let err = Interpreter::eval(r#"return json_parse("{");"#, Environment::new()).unwrap_err();
    assert!(matches!(err, evalit::Error::Runtime(_)));
    let err = Interpreter::eval("return json_parse(42);", Environment::new()).unwrap_err();
    assert!(matches!(err, evalit::Error::Runtime(_)));
    let err = Interpreter::eval("return json_stringify(len);", Environment::new()).unwrap_err();
    assert!(matches!(err, evalit::Error::Runtime(_)));
    let err = Interpreter::eval(
        "let o = {a = 1}; o[\"self\"] = o; return json_stringify(o);",
        Environment::new(),
    )
    .unwrap_err();
    assert!(matches!(err, evalit::Error::Runtime(_)));
    let err = Interpreter::eval(
        "let a = [1]; let i = 0; while i < 300 { a = [a]; i += 1; } return json_stringify(a);",
        Environment::new(),
    )
    .unwrap_err();
    assert!(matches!(err, evalit::Error::Runtime(_)));
}

#[test]
fn native_method_bad_inputs_return_errors_instead_of_panicking() {
    // 自合并会同时借用接收者，必须正常完成而不是 RefCell panic。
    assert!(
        Interpreter::eval(
            "let m = {}; m.merge(m); return m.len();",
            Environment::new()
        )
        .is_ok()
    );
    let value = Interpreter::eval("return [].last_index_of(\"a\");", Environment::new())
        .expect("empty array last_index_of should return a value");
    assert_eq!(value.unwrap(), -1i64);

    // 负 pad 长度 / 空 pad / 无参 format / abs(i64::MIN) /
    // 负 to_fixed 参数都必须返回 Err。
    let scripts = [
        "return \"\".pad_start(-1);",
        "return \"\".pad_start(10, \"\");",
        "return format();",
        "return abs(-9223372036854775807 - 1);",
        "return (1).to_fixed(-1);",
        // 可选实参方法缺必填实参：必须报参数个数错误，不能 Rust 索引 panic。
        "return \"abc\".slice();",
        "return \"abc\".substring();",
        "return \"abc\".pad_start();",
        "return \"abc\".pad_end();",
        "return \"abc\".index_of();",
        "return \"abc\".last_index_of();",
        "return [1].fill();",
        "return [1].splice();",
    ];
    for script in scripts {
        assert!(
            Interpreter::eval(script, Environment::new()).is_err(),
            "script should fail without panicking: {script}"
        );
    }

    assert_eq!(
        eval("return \"\".pad_start(1, \"é\");")
            .as_string()
            .unwrap()
            .as_ref(),
        "é"
    );
}
