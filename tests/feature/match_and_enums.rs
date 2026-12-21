//! ADT 与模式匹配特性：Rust 风格 `struct`/`enum`、`match` 表达式与 statement。
use evalit::{Environment, Interpreter};

use crate::support::{expect_compile_error, init_logger};

fn eval(script: &str) -> evalit::OwnedValue {
    Interpreter::eval(script, Environment::new())
        .unwrap_or_else(|err| panic!("script should evaluate:\n{script}\n{err:?}"))
        .unwrap_or(evalit::OwnedValue::Null)
}

#[test]
fn struct_shorthand_and_field_mutation() {
    init_logger();
    let script = r#"
    struct Point { x: int, y: int }
    let x = 1;
    let p = Point { x, y: 2 };
    p.y = p.x + p.y;
    let Point { x: a, y: b } = p;
    "#;
    // 语法上不要求支持 `let pattern`，这里只验证构造/访问/赋值与模式匹配。
    assert!(Interpreter::eval(script, Environment::new()).is_err());

    let script = r#"
    struct Point { x: int, y: int }
    let x = 1;
    let p = Point { x, y: 2 };
    p.y = p.x + p.y;
    let r = match p {
        Point { x, y } => x + y,
    };
    return r;
    "#;
    assert_eq!(eval(script), 4i64);
}

#[test]
fn match_literals_wildcard_binding_guard_and_blocks() {
    init_logger();
    let script = r#"
    fn classify(n) -> int {
        return match n {
            0 => 100,
            1 | 2 => 200,
            x if x < 0 => { let y = -x; y * 10 } ,
            _ => 0,
        };
    }
    let total = 0;
    for n in [0, 1, 2, -3, 7] {
        total += classify(n);
    }
    return total;
    "#;
    assert_eq!(eval(script), 530i64);
}

#[test]
fn match_statement_returns_value_and_runs_side_effects() {
    init_logger();
    let script = r#"
    let out = 0;
    match 2 {
        1 => { out = 10; },
        2 => { out = 20; 5 },
        _ => { out = 30; },
    };
    return out;
    "#;
    assert_eq!(eval(script), 20i64);

    let script = r#"
    let x = match 2 {
        1 => "one",
        _ => "other",
    };
    return x == "other";
    "#;
    assert_eq!(eval(script), true);
}

#[test]
fn enum_unit_tuple_and_struct_variants() {
    init_logger();
    let script = r#"
    enum Direction { North, South, East, West }
    enum Shape {
        Circle(int),
        Rect { width: int, height: int, },
        Pair(int, int),
    }

    fn area(s: Shape) -> int {
        return match s {
            Shape::Circle(r) => r * r * 3,
            Shape::Rect { width, height, } => width * height,
            Shape::Pair(a, b) => a + b,
        };
    }

    let d = Direction::North;
    let named = match d {
        Direction::North => 1,
        _ => 0,
    };
    return named + area(Shape::Circle(2)) + area(Shape::Rect { width: 2, height: 5 }) + area(Shape::Pair(3, 4));
    "#;
    assert_eq!(eval(script), 1 + 12 + 10 + 7);
}

#[test]
fn nested_enum_patterns_and_or_patterns() {
    init_logger();
    let script = r#"
    enum Tree {
        Leaf(int),
        Node(Tree, Tree),
    }
    fn sum(t: Tree) -> int {
        return match t {
            Tree::Leaf(n) => n,
            Tree::Node(a, b) => sum(a) + sum(b),
        };
    }
    let t = Tree::Node(Tree::Leaf(1), Tree::Node(Tree::Leaf(2), Tree::Leaf(3)));
    let tag = match t {
        Tree::Leaf(_) | Tree::Node(Tree::Leaf(1), _) => 10,
        Tree::Node(_, _) => 20,
    };
    return sum(t) * 100 + tag;
    "#;
    assert_eq!(eval(script), 610i64);
}

#[test]
fn match_exhaustiveness_and_type_errors() {
    init_logger();
    // 未标注类型的参数（Any）按模式反推 ADT 类型后仍做穷尽性检查。
    assert_eq!(
        eval(
            r#"
            enum Dir { N, S }
            fn code(d) {
                return match d { Dir::N => 1, Dir::S => 2 };
            }
            struct P { x: int, y: int }
            fn px(p) {
                return match p { P { x, y: _ } => x };
            }
            return code(Dir::S) * 10 + px(P { x: 3, y: 4 });
            "#,
        ),
        23i64
    );
    expect_compile_error("return match 1 { 1 => 2 };");
    expect_compile_error(
        r#"
        enum E { A, B }
        return match E::A { E::A => 1 };
        "#,
    );
    expect_compile_error(
        r#"
        struct P { x: int, y: int }
        let p = P { x: 1, y: 2 };
        return match p { P { x } => x };
        "#,
    )
    .contains("missing");

    // 带守卫的 wildcard 不算穷尽。
    expect_compile_error("return match 1 { x if x > 0 => 1 };");

    // 穷尽后多余的通配臂是允许的（与 Rust 一致，仅会不可达）。
    assert_eq!(
        eval(
            r#"
            enum E { A, B }
            return match E::A { E::A => 1, E::B => 2, _ => 3 };
            "#,
        ),
        1i64
    );
}

#[test]
fn invalid_struct_and_enum_uses_are_compile_errors() {
    init_logger();
    expect_compile_error(
        r#"
        struct P { x: int }
        return P { x: 1, y: 2 };
        "#,
    );
    expect_compile_error(
        r#"
        struct P { x: int }
        let p = P { x: 1 };
        return p.y;
        "#,
    );
    expect_compile_error(
        r#"
        enum E { A(int) }
        return E::Nope(1);
        "#,
    );
    expect_compile_error(
        r#"
        enum E { A(int) }
        return E::A;
        "#,
    );
    expect_compile_error(
        r#"
        enum E { A(int) }
        return match E::A("bad") { E::A(_) => 1 };
        "#,
    );
    expect_compile_error(
        r#"
        enum E { A, B }
        return match E::A { E::A(n) => n, E::B => 2 };
        "#,
    );
    expect_compile_error(
        r#"
        struct P { x: int }
        return match P { x: 1 } { P { x: "bad" } => x };
        "#,
    );
}

#[test]
fn enum_values_compare_structurally() {
    init_logger();
    let script = r#"
    enum E { A, B(int) }
    return E::A == E::A && E::B(1) == E::B(1) && E::B(1) != E::B(2) && E::A != E::B(1);
    "#;
    assert_eq!(eval(script), true);
}

#[test]
fn match_nested_constructors_or_bindings_and_early_returns() {
    init_logger();
    let script = r#"
    enum Opt { None, Some(bool) }
    enum E { A(int), B(int) }
    struct P { x: int, y: int, z: int }

    fn decode(o: Opt) -> int {
        return match o {
            Opt::Some(true) => 1,
            Opt::Some(false) => 2,
            Opt::None => 3,
        };
    }

    fn pick(n: int) -> int {
        match n {
            0 => return 10,
            _ => return 20,
        }
    }

    fn unwrap_or_both(e: E) -> int {
        return match e {
            E::A(x) | E::B(x) => x,
        };
    }

    let p = P { x: 7, y: 8, z: 9 };
    let partial = match p {
        P { x, .. } => x,
    };
    let bools = match true {
        true => 1,
        false => 2,
    };
    let negative = match -2 {
        -2 => 5,
        _ => 0,
    };
    return decode(Opt::Some(true)) * 100000
        + decode(Opt::Some(false)) * 10000
        + decode(Opt::None) * 1000
        + pick(0) * 100
        + pick(1) * 10
        + partial % 10
        + bools
        + negative
        + unwrap_or_both(E::B(40));
    "#;
    // 100000 + 20000 + 3000 + 1000 + 200 + 7 + 1 + 5 + 40 = 124253
    assert_eq!(eval(script), 124253i64);

    // 嵌套 bool 载荷缺一个分支不是穷尽的。
    expect_compile_error(
        r#"
        enum Opt { None, Some(bool) }
        fn f(o: Opt) -> int {
            return match o { Opt::Some(true) => 1, Opt::None => 2 };
        }
        return f(Opt::None);
        "#,
    );
    // 各 or 分支绑定不一致应拒绝。
    expect_compile_error(
        r#"
        enum E { A(int), B(int) }
        return match E::A(1) { E::A(x) | E::B(_) => x };
        "#,
    );
}

#[test]
fn empty_enum_can_be_matched_with_no_arms() {
    init_logger();
    let script = r#"
    enum Never {}
    fn abs(x: Never) {
        return match x {};
    }
    return 1;
    "#;
    assert_eq!(eval(script), 1i64);
}
