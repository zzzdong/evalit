//! 脚本 struct 固定布局回归：
//! - 静态已知字段访问必须降成 `FieldGet/FieldSet` 槽位访问；
//! - 字段顺序按布局（名称升序）确定，构造/读取/写入槽位一致；
//! - 封闭字段模型：动态 `Any` 接收者只能读写已声明字段；
//! - 布局守卫：把别的 struct 值通过 Any 赋给静态类型变量后，字段槽访问报错而不是读错槽。
use std::collections::BTreeMap;

use evalit::{Environment, Interpreter, Module, Opcode, Operand, OwnedValue, compile};

fn field_access(opcode: Opcode, module: &Module) -> Vec<isize> {
    module
        .instructions
        .iter()
        .filter(|inst| inst.opcode == opcode)
        .map(|inst| inst.operands[2].as_immd())
        .collect()
}

#[test]
fn static_struct_fields_lower_to_slot_access() {
    let script = r#"
    struct P { z: int, a: int }
    let p = P { z: 10, a: 20 };
    p.z = p.z + 1;
    return p.z * 100 + p.a;
    "#;
    let module = compile(script, &Environment::new()).expect("compiles");

    assert_eq!(module.struct_layouts.len(), 1);
    let layout = &module.struct_layouts[0];
    assert_eq!(layout.id, 0);
    assert_eq!(layout.name.as_ref(), "P");
    // 布局字段按名称升序：a=slot0, z=slot1。
    assert_eq!(
        layout.fields.iter().map(AsRef::as_ref).collect::<Vec<_>>(),
        vec!["a", "z"]
    );

    // MakeStruct 带 layout 0；两个字段都按槽位写入（MakeStructField 的 operands[1]）。
    assert!(
        module.instructions.iter().any(|inst| {
            inst.opcode == Opcode::MakeStruct && inst.operands[1] == Operand::Immd(0)
        })
    );
    let struct_field_slots: Vec<isize> = module
        .instructions
        .iter()
        .filter(|inst| inst.opcode == Opcode::MakeStructField)
        .map(|inst| inst.operands[1].as_immd())
        .collect();
    assert_eq!(struct_field_slots, vec![0, 1]);

    // p.z 读/写都走 slot 1；p.a 读走 slot 0。
    let gets = field_access(Opcode::FieldGet, &module);
    assert!(gets.contains(&1), "p.z field_get must use slot 1: {gets:?}");
    assert!(gets.contains(&0), "p.a field_get must use slot 0: {gets:?}");
    let sets = field_access(Opcode::FieldSet, &module);
    assert!(sets.contains(&1), "p.z field_set must use slot 1: {sets:?}");

    // 行为结果：p.z=11, p.a=20 → 1120。
    let value = Interpreter::eval(script, Environment::new())
        .expect("runs")
        .unwrap();
    assert_eq!(value, 1120i64);
}

#[test]
fn typed_function_parameters_use_field_slots() {
    let script = r#"
    struct P { x: int, y: int }
    fn bump(p: P) -> int {
        p.x = p.x + 1;
        return p.x * 10 + p.y;
    }
    let p = P { x: 1, y: 2 };
    return bump(p);
    "#;
    let module = compile(script, &Environment::new()).expect("compiles");
    assert!(
        module
            .instructions
            .iter()
            .any(|inst| inst.opcode == Opcode::FieldGet),
        "typed function parameter field reads should use FieldGet"
    );
    assert!(
        module
            .instructions
            .iter()
            .any(|inst| inst.opcode == Opcode::FieldSet),
        "typed function parameter field writes should use FieldSet"
    );
    let value = Interpreter::eval(script, Environment::new())
        .expect("runs")
        .unwrap();
    // p.x becomes 2 → 2 * 10 + 2 = 22。
    assert_eq!(value, 22i64);
}

#[test]
fn closed_struct_rejects_dynamic_field_add_and_unknown_read() {
    let ok = r#"
    struct P { a: int, z: int }
    let q: any = P { z: 1, a: 2 };
    q.a = 5;
    return q.z * 10 + q.a;
    "#;
    let value = Interpreter::eval(ok, Environment::new())
        .expect("existing fields can be written through Any")
        .unwrap();
    assert_eq!(value, 15i64);

    let add = r#"
    struct P { x: int }
    let q: any = P { x: 1 };
    q.extra = 2;
    return q;
    "#;
    let err = Interpreter::eval(add, Environment::new())
        .expect_err("closed struct must reject unknown dynamic field write");
    let text = format!("{err:?}");
    assert!(
        text.contains("extra") && text.contains("P"),
        "error should identify unknown field on P: {text}"
    );

    let read = r#"
    struct P { x: int }
    let q: any = P { x: 1 };
    return q.extra;
    "#;
    let err = Interpreter::eval(read, Environment::new())
        .expect_err("closed struct must reject unknown dynamic field read");
    let text = format!("{err:?}");
    assert!(
        text.contains("extra") && text.contains("P"),
        "error should identify missing property on P: {text}"
    );
}

#[test]
fn field_slot_access_checks_struct_layout() {
    // `p` 静态类型是 P，但通过 Any 赋值换成了 Q；FieldGet 必须检查 layout，
    // 不能按相同 slot 误读 Q.x。
    let script = r#"
    struct P { x: int }
    struct Q { x: int }
    let p = P { x: 1 };
    let q: any = Q { x: 2 };
    p = q;
    return p.x;
    "#;
    let env = Environment::new();
    let error = Interpreter::eval(script, env)
        .expect_err("layout mismatch must be rejected at field slot access");
    let text = format!("{error:?}");
    assert!(
        text.contains("layout mismatch"),
        "unexpected error for layout mismatch: {text}"
    );
}

#[test]
fn host_struct_matching_script_layout_uses_slots() {
    let mut env = Environment::new();
    env.insert(
        "host",
        OwnedValue::Struct {
            type_name: "P".to_string(),
            fields: BTreeMap::from([
                ("x".to_string(), OwnedValue::Int(3)),
                ("y".to_string(), OwnedValue::Int(4)),
            ]),
        },
    );
    let script = r#"
    struct P { x: int, y: int }
    let p = P { x: 1, y: 2 };
    p = host;
    return p.x * 10 + p.y;
    "#;
    let value = Interpreter::eval(script, env)
        .expect("host struct should run")
        .unwrap();
    // p 从 P 赋值换成宿主提供的同名 struct；new_struct 按 P 布局建槽，FieldGet 正常读 3/4。
    assert_eq!(value, 34i64);
}

#[test]
fn struct_pattern_matching_uses_layout_slots() {
    let script = r#"
    struct P { a: int, z: int }
    let q: any = P { z: 7, a: 5 };
    match q {
        P { z, a } => { return z * 10 + a; }
        _ => { return 0; }
    }
    "#;
    let module = compile(script, &Environment::new()).expect("compiles");
    // 脚本 struct 字段模式走 FieldGet（类型标签仍是 TypeTag 字符串匹配）。
    assert!(
        module
            .instructions
            .iter()
            .any(|inst| inst.opcode == Opcode::FieldGet),
        "struct pattern fields should use FieldGet slots"
    );
    let value = Interpreter::eval(script, Environment::new())
        .expect("runs")
        .unwrap();
    assert_eq!(value, 75i64);
}
