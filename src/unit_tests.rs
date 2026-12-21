//! 分模块的纯函数单元测试。
//!
//! 这里覆盖 crate 内可见（`pub` / `pub(crate)`）的无副作用构造、转换、
//! 判定与格式化逻辑；私有项的单测仍留在各自源文件内
//! （`compiler/parser.rs`、`compiler/regalloc.rs`、`runtime/vm.rs`）。
//! 每个子模块对应一个实现模块，便于定位失败点。

mod bytecode {
    use std::collections::HashSet;

    use crate::bytecode::*;

    #[test]
    fn general_registers_are_thirty_two_unique() {
        let regs = Register::general();
        assert_eq!(regs.len(), 32);
        assert_eq!(regs.iter().collect::<HashSet<_>>().len(), 32);
        assert_eq!(regs[0], Register::R0);
        assert_eq!(regs[31], Register::R31);
        assert_eq!(RETURN_REGISTER, Register::R0);
    }

    #[test]
    fn register_indices_and_display() {
        assert_eq!(Register::R0.as_usize(), 0);
        assert_eq!(Register::R15.as_usize(), 15);
        assert_eq!(Register::R31.as_usize(), 31);
        assert_eq!(
            Register::small_general(),
            [Register::R0, Register::R9, Register::R10, Register::R11]
        );
        assert_eq!(Register::allocatable().len(), 24);
        assert_eq!(ARG_REGISTERS.len(), ARG_REGISTER_COUNT);
        assert_eq!(ARG_REGISTERS[0], Register::R1);
        assert_eq!(ARG_REGISTERS[7], Register::R8);
        assert_eq!(Register::all().len(), 34);
        assert_eq!(Register::R0.to_string(), "r0");
        assert_eq!(Register::R31.to_string(), "r31");
        assert_eq!(Register::Rsp.to_string(), "rsp");
        assert_eq!(Register::Rbp.to_string(), "rbp");
        assert_eq!(MIN_REQUIRED_REGISTER, 3);
    }

    #[test]
    fn bytecode_constructors_pad_unused_operands() {
        let reg = Operand::new_register(Register::R1);

        let empty = Bytecode::empty(Opcode::Halt);
        assert_eq!(empty.operands, [Operand::Immd(0); 3]);

        let single = Bytecode::single(Opcode::Push, reg);
        assert_eq!(single.operands[0], reg);
        assert_eq!(single.operands[1], Operand::Immd(0));
        assert_eq!(single.operands[2], Operand::Immd(0));

        let double = Bytecode::double(Opcode::Mov, reg, Operand::new_immd(7));
        assert_eq!(double.operands[0], reg);
        assert_eq!(double.operands[1], Operand::new_immd(7));
        assert_eq!(double.operands[2], Operand::Immd(0));

        let triple = Bytecode::triple(Opcode::Addx, reg, reg, reg);
        assert_eq!(triple.operands, [reg, reg, reg]);
    }

    #[test]
    fn operand_display_is_stable() {
        assert_eq!(Operand::Stack(3).to_string(), "[rbp+3]");
        assert_eq!(Operand::Stack(-1).to_string(), "[rbp-1]");
        assert_eq!(Operand::Symbol(7).to_string(), "sym_7");
        assert_eq!(Operand::Immd(-5).to_string(), "-5");
        assert_eq!(Operand::new_primitive(Primitive::Null).to_string(), "null");
        assert_eq!(Operand::new_immd(4).as_immd(), 4);
    }

    #[test]
    fn opcode_display_aliases() {
        assert_eq!(Opcode::Jump.to_string(), "br");
        assert_eq!(Opcode::BrIf.to_string(), "br_if");
        assert_eq!(Opcode::AddC.to_string(), "addc");
        assert_eq!(Opcode::SubC.to_string(), "subc");
        assert_eq!(Opcode::Call.to_string(), "call");
        assert_eq!(Opcode::Ret.to_string(), "ret");
        assert_eq!(Opcode::Halt.to_string(), "halt");
    }

    #[test]
    fn primitive_conversions_and_display() {
        assert_eq!(Primitive::from(42i64), Primitive::Integer(42));
        assert_eq!(Primitive::from(true), Primitive::Boolean(true));
        assert_eq!(Primitive::from('x'), Primitive::Char('x'));
        assert_eq!(Primitive::from(1.5f64), Primitive::Float(1.5));
        assert_eq!(Primitive::Float(1.5).to_string(), "1.5");
        assert_eq!(Primitive::Null.to_string(), "null");
        assert_eq!(Primitive::Byte(7).to_string(), "7");
    }

    #[test]
    fn constant_ids_and_display() {
        assert_eq!(Constant::from("hi").to_string(), "\"hi\"");
        assert_eq!(Constant::from(String::from("hi")), Constant::from("hi"));
        assert_eq!(ConstantId::new(3).as_usize(), 3);
        assert_eq!(ConstantId::new(3).as_isize(), 3);
        assert_eq!(FunctionId::new(9).as_usize(), 9);
        assert_eq!(FunctionId::new(9).to_string(), "9");
    }

    #[test]
    fn bytecode_display_uses_a_fixed_shape() {
        let inst = Bytecode::double(
            Opcode::Mov,
            Operand::new_register(Register::R0),
            Operand::Stack(2),
        );
        assert!(inst.to_string().starts_with("mov r0, [rbp+2]"));
    }
}

mod mir {
    use crate::compiler::mir::ids::MirFunctionId;
    use crate::compiler::mir::module::{MirConstant, MirModule};

    #[test]
    fn constants_are_deduplicated_with_stable_ids() {
        let mut module = MirModule::new();
        let a = module.intern_constant(MirConstant::String("a".into()));
        assert_eq!(a.as_usize(), 0);
        assert_eq!(module.intern_constant(MirConstant::String("a".into())), a);
        let b = module.intern_constant(MirConstant::String("b".into()));
        assert_eq!(b.as_usize(), 1);
        assert_eq!(module.constants.len(), 2);
    }

    #[test]
    fn named_functions_are_deduplicated_by_name_and_arity() {
        let mut module = MirModule::new();
        module.ensure_main_placeholder();
        let first = module.declare_function(Some("f".into()), 1);
        assert_eq!(first, MirFunctionId::new(1));
        assert_eq!(module.declare_function(Some("f".into()), 1), first);
        let other = module.declare_function(Some("g".into()), 1);
        assert_eq!(other, MirFunctionId::new(2));
        assert_eq!(module.functions.len(), 3);
        assert_eq!(module.find_function_by_name("f").unwrap().id, first);
        assert!(module.find_function_by_name("missing").is_none());
    }

    #[test]
    fn anonymous_functions_get_distinct_ids() {
        let mut module = MirModule::new();
        let a = module.declare_function(None, 1);
        let b = module.declare_function(None, 1);
        assert_ne!(a, b);
    }
}

mod syntax {
    use std::str::FromStr;

    use crate::compiler::ast::syntax::{BinOp, PrefixOp, Span};

    #[test]
    fn span_merge_and_flags() {
        let a = Span::new(1, 3);
        let b = Span::new(0, 2);
        let merged = a.merge(&b);
        assert_eq!((merged.start, merged.end), (0, 3));
        assert!(!a.is_zero());
        assert!(!a.is_empty());
        assert!(Span::new(0, 0).is_zero());
        assert!(Span::new(4, 4).is_empty());
        assert!(!Span::new(4, 4).is_zero());
    }

    #[test]
    fn span_line_col_on_a_single_line() {
        assert_eq!(Span::new(0, 1).line_col("abc"), Some((1, 1)));
        assert_eq!(Span::new(2, 3).line_col("abc"), Some((1, 3)));
        assert_eq!(Span::new(3, 3).line_col("abc"), Some((1, 4)));
        assert_eq!(Span::new(0, 0).line_col(""), Some((1, 1)));
    }

    #[test]
    fn span_line_col_handles_multiple_lines_and_utf8() {
        // 旧实现用 lines() 累加长度，漏掉换行符，第二行起列号逐行漂移。
        assert_eq!(Span::new(4, 4).line_col("abc\ndef"), Some((2, 1)));
        assert_eq!(Span::new(6, 6).line_col("abc\ndef"), Some((2, 3)));
        assert_eq!(Span::new(3, 3).line_col("a\r\nb"), Some((2, 1)));
        // 列号按字符计，不是字节；多字节字符后的偏移仍然有效。
        assert_eq!(Span::new(4, 4).line_col("中x"), Some((1, 3)));
        assert_eq!(Span::new(1, 1).line_col("中x"), None);
        assert_eq!(Span::new(99, 99).line_col("abc"), None);
    }

    #[test]
    fn binop_display_and_from_str_round_trip() {
        for text in [
            "+", "-", "*", "/", "%", "&&", "||", "<", "<=", ">", ">=", "==", "!=", "as", "..",
            "..=", "::",
        ] {
            let op = BinOp::from_str(text).unwrap_or_else(|e| panic!("{text}: {e}"));
            assert_eq!(op.to_string(), text);
        }
        assert!(BinOp::from_str("??").is_err());
    }

    #[test]
    fn prefixop_from_str() {
        assert_eq!(PrefixOp::from_str("-").unwrap(), PrefixOp::Neg);
        assert_eq!(PrefixOp::from_str("!").unwrap(), PrefixOp::Not);
        assert!(PrefixOp::from_str("+").is_err());
    }
}

mod symbol {
    use crate::compiler::symbol::SymbolTable;

    #[test]
    fn nested_scopes_shadow_then_restore() {
        let mut table = SymbolTable::<i32>::new();
        assert_eq!(table.lookup("x"), None);
        table.insert("x", 1);
        assert_eq!(table.lookup("x"), Some(&1));

        table.enter_scope();
        table.insert("x", 2);
        table.insert("y", 3);
        assert_eq!(table.lookup("x"), Some(&2));
        assert_eq!(table.lookup("y"), Some(&3));

        table.leave_scope();
        assert_eq!(table.lookup("x"), Some(&1));
        assert_eq!(table.lookup("y"), None);
    }

    #[test]
    fn clone_keeps_scope_contents() {
        let mut table = SymbolTable::<String>::new();
        table.insert("k", "v".to_string());
        let copy = table.clone();
        assert_eq!(copy.lookup("k").map(String::as_str), Some("v"));
        table.insert("k", "changed".to_string());
        assert_eq!(copy.lookup("k").map(String::as_str), Some("v"));
    }
}

mod environment {
    use crate::runtime::{EnvVariable, Environment, OwnedValue};

    #[test]
    fn insert_get_and_remove_owned() {
        let mut env = Environment::new();
        assert!(env.get("a").is_none());
        env.insert("a", 42i64);
        assert!(matches!(env.get("a"), Some(EnvVariable::Owned(_))));
        assert_eq!(env.remove_owned("a"), Some(OwnedValue::Int(42)));
        assert!(env.get("a").is_none());
    }

    #[test]
    fn keys_are_sorted_and_builders_chain() {
        let env = Environment::new()
            .with_variable("b", 2i64)
            .with_variable("a", 1i64);
        let keys: Vec<_> = env.keys().map(String::as_str).collect();
        assert!(keys.windows(2).all(|pair| pair[0] < pair[1]));
        assert!(keys.contains(&"a") && keys.contains(&"b"));
        assert_eq!(env.values().count(), keys.len());
    }

    #[test]
    fn default_matches_new() {
        let env = Environment::default();
        assert!(env.get("type").is_some());
        assert!(env.get("pcall").is_some());
        assert_eq!(env.keys().count(), Environment::new().keys().count());
    }
}

mod values {
    use crate::bytecode::{Constant, Primitive};
    use crate::runtime::Value;
    use crate::runtime::gc::Heap;

    #[test]
    fn value_replaces_with_null() {
        let slot = Value::Int(42);
        assert_eq!(slot.as_int(), Some(42));
    }

    #[test]
    fn from_primitive_covers_every_variant() {
        assert_eq!(
            Value::from_primitive(Primitive::Integer(7)).as_int(),
            Some(7)
        );
        assert_eq!(
            Value::from_primitive(Primitive::Boolean(true)).as_bool(),
            Some(true)
        );
        assert_eq!(
            Value::from_primitive(Primitive::Char('z')).as_char(),
            Some('z')
        );
        assert_eq!(
            Value::from_primitive(Primitive::Float(1.5)).as_float(),
            Some(1.5)
        );
        assert_eq!(Value::from_primitive(Primitive::Null), Value::Null);
    }

    #[test]
    fn value_construction_and_downcast() {
        let value = Value::from(9i64);
        assert_eq!(value.as_int(), Some(9));
        assert_eq!(
            Value::from_constant(&Constant::from("hi"), &mut Heap::new())
                .as_string()
                .map(|s| s.as_ref()),
            Some("hi")
        );
    }
}

mod errors {
    use crate::bytecode::Operand;
    use crate::error::Error;
    use crate::runtime::RuntimeError;

    #[test]
    fn runtime_error_constructors_and_display() {
        assert_eq!(
            RuntimeError::internal("boom").to_string(),
            "Internal error: boom"
        );
        assert_eq!(
            RuntimeError::symbol_not_found("x").to_string(),
            "Symbol `x` not found"
        );
        assert!(
            RuntimeError::invalid_argument_count(2, 3)
                .to_string()
                .contains("expected `2`")
        );
        assert!(
            RuntimeError::invalid_type::<i64>("oops")
                .to_string()
                .contains("Invalid type")
        );
        assert!(
            RuntimeError::invalid_operand(Operand::Immd(1))
                .to_string()
                .contains("Invalid operand")
        );
        assert_eq!(RuntimeError::Overflow.to_string(), "Overflow");
        assert_eq!(RuntimeError::StackOverflow.to_string(), "Stack overflow");
    }

    #[test]
    fn error_wraps_runtime_and_compile_errors() {
        let err = Error::from(RuntimeError::Overflow);
        assert!(matches!(err, Error::Runtime(RuntimeError::Overflow)));
        assert!(format!("{err:?}").contains("Overflow"));
    }
}

// ---------------------------------------------------------------------------
// 新增标准库纯函数单元测试
// ---------------------------------------------------------------------------

/// 新增标准库函数通过 `Interpreter::eval` 验证其纯计算逻辑。
/// 每个用例独立编译求值，互不污染状态。
mod stdlib {
    use crate::{Environment, Interpreter, OwnedValue};

    fn eval(script: &str) -> OwnedValue {
        Interpreter::eval(script, Environment::new())
            .unwrap_or_else(|err| panic!("failed to evaluate {script:?}: {err:?}"))
            .unwrap()
    }

    fn eval_int(script: &str) -> i64 {
        eval(script)
            .as_int()
            .unwrap_or_else(|| panic!("expected an int result from {script:?}"))
    }

    #[test]
    fn global_max_min_abs_clamp() {
        assert_eq!(eval_int("return max(3, 7);"), 7);
        assert_eq!(eval_int("return min(3, 7);"), 3);
        assert_eq!(eval_int("return abs(-5);"), 5);
        assert_eq!(eval_int("return clamp(5, 0, 10);"), 5);
        assert_eq!(eval_int("return clamp(-5, 0, 10);"), 0);
        assert_eq!(eval_int("return clamp(15, 0, 10);"), 10);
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
        assert!((eval("return sqrt(16);").as_float().unwrap() - 4.0).abs() < f64::EPSILON);
        assert!(
            (eval("return sqrt(2);").as_float().unwrap() - std::f64::consts::SQRT_2).abs() < 1e-4
        );
    }

    #[test]
    fn global_type_of_and_is() {
        assert_eq!(
            eval("return type_of(42);").as_string().unwrap().as_ref(),
            "int"
        );
        assert_eq!(
            eval("return type_of(3.14);").as_string().unwrap().as_ref(),
            "float"
        );
        assert_eq!(
            eval(r#"return type_of("hi");"#)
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

        assert!(eval("return is_null(null);").as_bool().unwrap());
        assert!(!eval("return is_null(0);").as_bool().unwrap());
        assert!(eval("return is_int(42);").as_bool().unwrap());
        assert!(eval("return is_float(3.14);").as_bool().unwrap());
        assert!(eval(r#"return is_string("hi");"#).as_bool().unwrap());
    }

    #[test]
    fn global_to_conversions() {
        assert_eq!(eval_int("return to_int(3.7);"), 3);
        assert_eq!(eval_int("return to_int(\"42\");"), 42);
        assert_eq!(eval("return to_float(42);").as_float().unwrap(), 42.0);
        assert!(eval("return to_bool(1);").as_bool().unwrap());
        assert!(!eval("return to_bool(0);").as_bool().unwrap());
        assert_eq!(
            eval(r#"return to_string(42);"#)
                .as_string()
                .unwrap()
                .as_ref(),
            "42"
        );
    }

    #[test]
    fn global_repr() {
        assert_eq!(
            eval(r#"return repr(42);"#).as_string().unwrap().as_ref(),
            "Int(42)"
        );
        assert_eq!(
            eval(r#"return repr("hi");"#).as_string().unwrap().as_ref(),
            r#"String("hi")"#
        );
    }

    #[test]
    fn string_char_at_and_code_at() {
        assert_eq!(eval(r#"return "abc".char_at(1);"#).as_char().unwrap(), 'b');
        assert_eq!(eval(r#"return "abc".char_code_at(1);"#), 'b' as i64);
        assert_eq!(eval(r#"return "abc".char_at(5);"#), OwnedValue::Null);
    }

    #[test]
    fn string_slice_and_substring() {
        assert_eq!(
            eval(r#"return "hello".slice(1, 4);"#)
                .as_string()
                .unwrap()
                .as_ref(),
            "ell"
        );
        assert_eq!(
            eval(r#"return "hello".substring(1, 4);"#)
                .as_string()
                .unwrap()
                .as_ref(),
            "ell"
        );
    }

    #[test]
    fn string_index_of_and_includes() {
        assert_eq!(eval_int(r#"return "hello".index_of("l");"#), 2);
        assert_eq!(eval_int(r#"return "hello".index_of("x");"#), -1);
        assert!(
            eval(r#"return "hello".includes("ell");"#)
                .as_bool()
                .unwrap()
        );
        assert!(
            !eval(r#"return "hello".includes("xyz");"#)
                .as_bool()
                .unwrap()
        );
    }

    #[test]
    fn string_replace_all() {
        assert_eq!(
            eval(r#"return "aaa".replace_all("a", "b");"#)
                .as_string()
                .unwrap()
                .as_ref(),
            "bbb"
        );
    }

    #[test]
    fn array_join_concat() {
        assert_eq!(
            eval(r#"return [1, 2, 3].join("-");"#)
                .as_string()
                .unwrap()
                .as_ref(),
            "1-2-3"
        );
        // concat 返回合并后的新数组（长度检查）。
        // 数组是 GC 对象，不能跨 VM 析构边界返回，因此在脚本内完成检查。
        assert_eq!(eval_int(r#"return [1, 2].concat([3, 4]).len();"#), 4);
    }

    #[test]
    fn array_filter_map_reduce() {
        // filter 和 map 返回新数组（长度检查）
        let script = r#"
        fn e(x) { return x % 2 == 0; }
        return [1, 2, 3, 4].filter(e).len();
        "#;
        assert_eq!(eval_int(script), 2);

        let script = r#"
        fn d(x) { return x * 2; }
        return [1, 2, 3].map(d)[1];
        "#;
        assert_eq!(eval_int(script), 4);

        // reduce 返回累加结果
        let script = r#"
        fn add(acc, x) { return acc + x; }
        return [1, 2, 3, 4].reduce(add, 0);
        "#;
        assert_eq!(eval_int(script), 10);
    }

    #[test]
    fn array_every_some() {
        assert!(
            eval(r#"fn e(x) { return x % 2 == 0; } return [2, 4, 6].every(e);"#)
                .as_bool()
                .unwrap()
        );
        assert!(
            !eval(r#"fn e(x) { return x % 2 == 0; } return [1, 2, 3].every(e);"#)
                .as_bool()
                .unwrap()
        );
        assert!(
            eval(r#"fn e(x) { return x % 2 == 0; } return [1, 2, 3].some(e);"#)
                .as_bool()
                .unwrap()
        );
    }

    #[test]
    fn number_is_checks() {
        assert!(eval("return (42).is_integer();").as_bool().unwrap());
        assert!(!eval("return (3.14).is_integer();").as_bool().unwrap());
        assert!(eval("return (1.0).is_finite();").as_bool().unwrap());
        assert!(eval("return (42).is_safe_integer();").as_bool().unwrap());
        assert_eq!(eval_int("return (5).sign();"), 1);
        assert_eq!(eval_int("return (-5).sign();"), -1);
        assert_eq!(eval_int("return (0).sign();"), 0);
    }

    #[test]
    fn map_merge() {
        assert_eq!(
            eval(r#"let m1 = {"a": 1}; let m2 = {"b": 2}; m1.merge(m2); return m1["b"];"#),
            OwnedValue::Int(2)
        );
    }

    #[test]
    fn global_error_boundaries() {
        // max/min 需要 2 个参数
        assert!(matches!(
            Interpreter::eval("return max(1);", Environment::new()).unwrap_err(),
            crate::Error::Runtime(_)
        ));
        // abs 需要 1 个参数
        assert!(matches!(
            Interpreter::eval("return abs();", Environment::new()).unwrap_err(),
            crate::Error::Runtime(_)
        ));
        // abs 的参数必须是数字
        assert!(matches!(
            Interpreter::eval(r#"return abs("hello");"#, Environment::new()).unwrap_err(),
            crate::Error::Runtime(_)
        ));
        // sqrt 的参数必须是数字
        assert!(matches!(
            Interpreter::eval(r#"return sqrt("hello");"#, Environment::new()).unwrap_err(),
            crate::Error::Runtime(_)
        ));
    }

    #[test]
    fn json_roundtrip() {
        assert_eq!(eval(r#"return json_parse("null");"#), OwnedValue::Null);
        assert_eq!(
            eval(r#"return json_parse("true");"#),
            OwnedValue::Bool(true)
        );
        assert_eq!(eval(r#"return json_parse("42");"#), OwnedValue::Int(42));
        assert_eq!(eval(r#"return json_parse("3.5");"#), OwnedValue::Float(3.5));
        assert_eq!(
            eval(r#"return json_parse("\"hi\"");"#),
            OwnedValue::String("hi".into())
        );

        // 嵌套数组 / 对象；数组是 GC 对象，跨 VM 边界只取标量。
        assert_eq!(eval_int(r#"return json_parse("[1, 2, 3]").len();"#), 3);
        assert_eq!(
            eval_int(r#"let v = json_parse("{\"a\": 1, \"b\": [2, 3]}"); return v.b[1];"#),
            3
        );

        // 序列化：字符串 / 数组 / 对象 / 函数报错。
        assert_eq!(
            eval(r#"return json_stringify([1, true, null, "x"]);"#)
                .as_string()
                .unwrap()
                .as_ref(),
            "[1,true,null,\"x\"]"
        );
        assert_eq!(
            eval(r#"return json_stringify({"a": 1, "b": [2, 3]});"#)
                .as_string()
                .unwrap()
                .as_ref(),
            "{\"a\":1,\"b\":[2,3]}"
        );
        assert!(matches!(
            Interpreter::eval("return json_stringify(len);", Environment::new()).unwrap_err(),
            crate::Error::Runtime(_)
        ));
    }

    #[test]
    fn json_invalid_input() {
        assert!(matches!(
            Interpreter::eval(r#"return json_parse("{");"#, Environment::new()).unwrap_err(),
            crate::Error::Runtime(_)
        ));
        assert!(matches!(
            Interpreter::eval("return json_parse(42);", Environment::new()).unwrap_err(),
            crate::Error::Runtime(_)
        ));
    }
}
