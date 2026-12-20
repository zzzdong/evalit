use std::collections::{BTreeMap, BTreeSet};

use super::ast::syntax::*;
use super::typing::{TypeContext, VariantFieldTypes};
use crate::compiler::ir::{
    BlockId, FuncParam, FuncSignature, FunctionBuilder, InstBuilder, IrBuilder, IrFunction, IrUnit,
    Name, Value, instruction::MethodTarget,
};
use crate::compiler::symbol::SymbolTable;
use crate::compiler::typing::FunctionDef;
use crate::{
    Environment,
    bytecode::{FunctionId, Opcode, Primitive},
};

struct LoopContext {
    pub(crate) break_point: BlockId,
    pub(crate) continue_point: BlockId,
}

impl LoopContext {
    pub(crate) fn new(break_point: BlockId, continue_point: BlockId) -> Self {
        Self {
            break_point,
            continue_point,
        }
    }
}

pub struct ASTLower<'a> {
    builder: &'a mut dyn InstBuilder,
    env: &'a Environment,
    /// 当前函数/块内的局部变量。
    symbols: SymbolTable<Variable>,
    loop_contexts: Vec<LoopContext>,
    type_cx: &'a TypeContext,
    /// 捕获发现阶段使用的外层局部符号表；正常 lowering 为 None。
    outer_symbols: Option<SymbolTable<Variable>>,
    /// 捕获发现阶段按首次使用顺序记录的外层变量。
    discovered_captures: Vec<(String, Value)>,
    /// 捕获发现阶段不向 Module 声明/定义函数，避免留下未使用的临时函数。
    discover_only: bool,
}

impl<'a> ASTLower<'a> {
    pub fn new(
        builder: &'a mut dyn InstBuilder,
        symbols: SymbolTable<Variable>,
        env: &'a Environment,
        type_cx: &'a TypeContext,
    ) -> Self {
        Self {
            builder,
            env,
            symbols,
            loop_contexts: Vec::new(),
            type_cx,
            outer_symbols: None,
            discovered_captures: Vec::new(),
            discover_only: false,
        }
    }

    pub fn with_outer_symbols(mut self, symbols: SymbolTable<Variable>) -> Self {
        self.outer_symbols = Some(symbols);
        self.discover_only = true;
        self
    }

    pub fn take_discovered_captures(&mut self) -> Vec<(String, Value)> {
        std::mem::take(&mut self.discovered_captures)
    }

    pub fn lower_program(&mut self, prog: Program) -> IrUnit {
        let mut unit = IrUnit::new();

        let builder: &mut dyn InstBuilder = &mut IrBuilder::new(&mut unit);

        let entry = builder.create_block("__entry".into());
        builder.switch_to_block(entry);

        // declare functions
        for func in self.type_cx.functions() {
            self.declare_function(func);
        }

        let entry = self.create_block("main");
        self.builder.switch_to_block(entry);
        self.builder.set_entry(entry);

        // split program into statements and items
        for stmt in prog.stmts {
            match stmt.node {
                Statement::Item(ItemStatement::Function(func)) => {
                    self.lower_function_item(func);
                }
                Statement::Item(_) => {
                    // unimplemented!("unsupported item statement")
                }
                Statement::Empty => {}
                _ => {
                    self.lower_statement(stmt);
                }
            }
        }

        // FIXME: This is a hack to make block not empty.
        self.builder.make_halt();

        unit
    }

    fn lower_statement(&mut self, statement: StatementNode) {
        match statement.node {
            Statement::Expression(expression) => {
                self.lower_expression(expression);
            }
            Statement::Let(let_stmt) => {
                self.lower_let_stmt(let_stmt);
            }
            Statement::Item(stmt) => {
                self.lower_item_stmt(stmt);
            }
            Statement::Return(ReturnStatement { value }) => {
                let value = value.map(|expr| self.lower_expression(expr));
                self.builder.return_(value);
            }
            Statement::If(if_stmt) => {
                self.lower_if_stmt(if_stmt);
            }
            Statement::Loop(loop_stmt) => {
                self.lower_loop_stmt(loop_stmt);
            }
            Statement::While(while_stmt) => {
                self.lower_while_stmt(while_stmt);
            }
            Statement::Repeat(repeat_stmt) => {
                self.lower_repeat_stmt(repeat_stmt);
            }
            Statement::For(for_stmt) => {
                self.lower_for_stmt(for_stmt);
            }
            Statement::Break => {
                self.lower_break_stmt();
            }
            Statement::Continue => {
                self.lower_continue_stmt();
            }
            Statement::Block(block_stmt) => {
                self.lower_block(block_stmt);
            }
            Statement::Empty => {} // _ => unimplemented!("{:?}", statement),
        }
    }

    fn lower_let_stmt(&mut self, let_stmt: LetStatement) {
        let LetStatement { name, ty: _, value } = let_stmt;

        let dst = self.builder.alloc();

        let value = match value {
            Some(value) => self.lower_expression(value),
            // 未初始化变量（`let x;` / `let x: int;`）取 null；显式定义
            // 使 SSA/MIR 中所有使用都有支配定义。
            None => Value::Primitive(Primitive::Null),
        };
        self.builder.assign(dst, value);

        self.symbols.insert(&name, Variable::new(dst));
    }

    fn lower_item_stmt(&mut self, item: ItemStatement) {
        // struct/enum 声明不产生运行时代码，类型信息已由 TypeContext 收集；
        // 与 lower_program 顶层的处理保持一致，不要在这里 unimplemented!。
        if let ItemStatement::Function(fn_item) = item {
            self.lower_function_item(fn_item);
        }
    }

    fn lower_if_stmt(&mut self, if_stmt: IfStatement) {
        let IfStatement {
            condition,
            then_branch,
            else_branch,
        } = if_stmt;

        let merge_blk = self.create_block("if_merge");
        let then_blk = self.create_block("if_then");
        let else_blk = else_branch.as_ref().map(|_| self.create_block("if_else"));

        let cond = self.lower_expression(condition);
        self.builder
            .br_if(cond, then_blk, else_blk.unwrap_or(merge_blk));

        self.builder.switch_to_block(then_blk);
        self.lower_block(then_branch);
        self.builder.jump(merge_blk);

        if let Some(block) = else_branch {
            let else_blk = else_blk.unwrap();
            self.builder.switch_to_block(else_blk);
            self.lower_block(block);
            self.builder.jump(merge_blk);
        }

        self.builder.switch_to_block(merge_blk);
    }

    fn lower_pattern(&mut self, pat: Pattern, value: Value) {
        match pat {
            Pattern::Wildcard => {}
            Pattern::Identifier(ident) => {
                let dst = self.builder.alloc();
                self.builder.assign(dst, value);
                self.symbols.insert(ident.name(), Variable::new(dst));
            }

            Pattern::Tuple(pats) => {
                for (i, pat) in pats.iter().enumerate() {
                    let index = Value::Primitive(Primitive::Integer(i as i64));
                    let field = self.builder.index_get(value, index);
                    self.lower_pattern(pat.clone(), field);
                }
            }
            _ => {
                unimplemented!("Unsupport pattern");
            }
        }
    }

    fn lower_for_stmt(&mut self, for_stmt: ForStatement) {
        let ForStatement {
            pat,
            iterable,
            body,
        } = for_stmt;

        let loop_init = self.create_block("loop_init");
        let loop_header = self.create_block("loop_header");
        let loop_body = self.create_block("loop_body");
        let after_blk = self.create_block("loop_after");

        self.enter_loop_context(after_blk, loop_header);

        self.builder.jump(loop_init);

        // loop init, create iterator
        self.builder.switch_to_block(loop_init);
        let iterable = self.lower_expression(iterable);
        let iterable = self.builder.make_iterator(iterable);
        self.builder.jump(loop_header);

        // loop header, check if iterator has next
        self.builder.switch_to_block(loop_header);
        let (next, has_next) = self.builder.iterate_next(iterable);
        self.builder.br_if(has_next, loop_body, after_blk);

        // loop body, get next value
        self.builder.switch_to_block(loop_body);

        self.symbols.enter_scope();
        self.lower_pattern(pat, next);

        self.lower_block(body);

        self.symbols.leave_scope();

        self.builder.jump(loop_header);

        // done loop
        self.leave_loop_context();
        self.builder.switch_to_block(after_blk);
    }

    fn lower_loop_stmt(&mut self, loop_stmt: LoopStatement) {
        let LoopStatement { body } = loop_stmt;

        let loop_header = self.create_block("loop_header");
        let loop_body = self.create_block("loop_body");
        let after_blk = self.create_block("loop_after");

        self.enter_loop_context(after_blk, loop_header);

        self.builder.jump(loop_header);
        self.builder.seal_block(self.builder.current_block());

        self.builder.switch_to_block(loop_header);
        self.builder.jump(loop_body);
        self.builder.seal_block(loop_header);

        self.builder.switch_to_block(loop_body);
        self.lower_block(body);
        self.builder.jump(loop_header);
        self.builder.seal_block(loop_body);

        // done loop
        self.leave_loop_context();
        self.builder.switch_to_block(after_blk);
    }

    fn lower_while_stmt(&mut self, while_stmt: WhileStatement) {
        let WhileStatement { condition, body } = while_stmt;

        let cond_blk = self.create_block("while_condition");
        let body_blk = self.create_block("while_body");
        let after_blk = self.create_block(None);

        // continue 必须回到条件块重新求值；指到 body_blk 会让条件永远不再
        // 被检查，`while i < 3 { i += 1; continue; }` 直接死循环。
        self.enter_loop_context(after_blk, cond_blk);

        self.builder.jump(cond_blk);
        self.builder.switch_to_block(cond_blk);

        let cond = self.lower_expression(condition);
        self.builder.br_if(cond, body_blk, after_blk);

        self.builder.switch_to_block(body_blk);

        self.lower_block(body);

        self.builder.jump(cond_blk);

        // 与 for/loop 一致地弹出循环上下文，否则后续 break/continue 会拿到
        // 已结束的 while 的目标块。
        self.leave_loop_context();
        self.builder.switch_to_block(after_blk);
    }

    fn lower_repeat_stmt(&mut self, repeat_stmt: RepeatStatement) {
        let RepeatStatement { body, condition } = repeat_stmt;

        let body_blk = self.create_block("repeat_body");
        let cond_blk = self.create_block("repeat_condition");
        let after_blk = self.create_block("repeat_after");

        // continue 跳到条件判断；条件为真结束循环，为假回到循环体。
        self.enter_loop_context(after_blk, cond_blk);

        self.builder.jump(body_blk);
        self.builder.switch_to_block(body_blk);
        self.lower_block(body);
        self.builder.jump(cond_blk);

        self.builder.switch_to_block(cond_blk);
        let cond = self.lower_expression(condition);
        self.builder.br_if(cond, after_blk, body_blk);

        self.leave_loop_context();
        self.builder.switch_to_block(after_blk);
    }

    fn lower_break_stmt(&mut self) {
        self.builder.jump(self.loop_context().break_point);
        self.builder.seal_block(self.builder.current_block());
    }

    fn lower_continue_stmt(&mut self) {
        self.builder.jump(self.loop_context().continue_point);
        self.builder.seal_block(self.builder.current_block());
    }

    fn lower_block(&mut self, block: BlockStatement) {
        self.symbols.enter_scope();

        for statement in block.0 {
            self.lower_statement(statement);
        }

        self.symbols.leave_scope();
    }

    fn lower_match(&mut self, expr: MatchExpression) -> Value {
        let MatchExpression { scrutinee, arms } = expr;
        let scrutinee_value = self.lower_expression(*scrutinee);
        let scrutinee_var = self.builder.alloc();
        self.builder.assign(scrutinee_var, scrutinee_value);
        let result = self.builder.alloc();

        if arms.is_empty() {
            self.builder
                .assign(result, Value::Primitive(Primitive::Null));
            return result;
        }

        let merge = self.create_block("match_merge");
        let unmatched = self.create_block("match_unmatched");
        let arm_count = arms.len();

        for (index, arm) in arms.into_iter().enumerate() {
            let next_test = if index + 1 == arm_count {
                unmatched
            } else {
                self.create_block("match_next")
            };

            let binding_names = collect_pattern_bindings(&arm.pattern);
            self.symbols.enter_scope();
            let mut bindings = BTreeMap::new();
            for name in binding_names {
                let variable = self.builder.alloc();
                self.symbols.insert(&name, Variable::new(variable));
                bindings.insert(name, variable);
            }

            self.lower_pattern_tests(&arm.pattern, scrutinee_var, &bindings, next_test);

            let body_block = self.create_block("match_arm");
            if let Some(guard) = arm.guard {
                let condition = self.lower_expression(guard);
                self.builder.br_if(condition, body_block, next_test);
            } else {
                self.builder.jump(body_block);
            }

            self.builder.switch_to_block(body_block);
            let value = self.lower_match_arm_body(arm.body);
            self.builder.assign(result, value);
            self.builder.jump(merge);
            self.symbols.leave_scope();

            self.builder.switch_to_block(next_test);
        }

        self.builder.trap("non-exhaustive match");
        self.builder.switch_to_block(merge);
        result
    }

    fn lower_match_arm_body(&mut self, body: MatchArmBody) -> Value {
        match body {
            MatchArmBody::Expression(expression) => self.lower_expression(expression),
            MatchArmBody::Block(block) => {
                self.symbols.enter_scope();
                let mut result = None;
                let len = block.0.len();
                for (index, statement) in block.0.into_iter().enumerate() {
                    if index + 1 == len {
                        match statement.node {
                            Statement::Expression(expression) => {
                                result = Some(self.lower_expression(expression));
                            }
                            node => {
                                self.lower_statement(AstNode::new(node, statement.span));
                            }
                        }
                    } else {
                        self.lower_statement(statement);
                    }
                }
                self.symbols.leave_scope();
                result.unwrap_or(Value::Primitive(Primitive::Null))
            }
        }
    }

    fn lower_condition_or_fail(&mut self, condition: Value, fail: BlockId) {
        let next = self.create_block("match_test_next");
        self.builder.br_if(condition, next, fail);
        self.builder.switch_to_block(next);
    }

    fn lower_pattern_tests(
        &mut self,
        pattern: &Pattern,
        value: Value,
        bindings: &BTreeMap<String, Value>,
        fail: BlockId,
    ) {
        match pattern {
            Pattern::Wildcard => {}
            Pattern::Identifier(ident) => {
                if let Some(binding) = bindings.get(ident.name()) {
                    self.builder.assign(*binding, value);
                }
            }
            Pattern::Literal(literal) => {
                let literal_value = self.lower_literal(literal.clone());
                let condition = self.builder.binop(Opcode::Equal, value, literal_value);
                self.lower_condition_or_fail(condition, fail);
            }
            Pattern::Tuple(items) => {
                for (index, item) in items.iter().enumerate() {
                    let index = Value::Primitive(Primitive::Integer(index as i64));
                    let field = self.builder.index_get(value, index);
                    self.lower_pattern_tests(item, field, bindings, fail);
                }
            }
            Pattern::Struct(pattern) => {
                let expected = self.builder.load_constant(pattern.name.clone().into());
                let actual = self.builder.type_tag(value);
                let condition = self.builder.binop(Opcode::Equal, actual, expected);
                self.lower_condition_or_fail(condition, fail);
                for field in &pattern.fields {
                    let field_value = self.builder.get_property(value, &field.name);
                    self.lower_pattern_tests(&field.pattern, field_value, bindings, fail);
                }
            }
            Pattern::Enum(pattern) => {
                let (enum_name, variant_name, variant_fields) = {
                    let Some((_, enum_def, variant)) =
                        self.type_cx.resolve_variant_path(&pattern.path)
                    else {
                        unreachable!("enum variant path not found")
                    };
                    (
                        enum_def.name.clone(),
                        variant.name.clone(),
                        variant.fields.clone(),
                    )
                };
                let tag = format!("{enum_name}::{variant_name}");
                let expected = self.builder.load_constant(tag.into());
                let actual = self.builder.type_tag(value);
                let condition = self.builder.binop(Opcode::Equal, actual, expected);
                self.lower_condition_or_fail(condition, fail);

                match (&pattern.fields, &variant_fields) {
                    (PatternFields::Unit, VariantFieldTypes::Unit) => {}
                    (PatternFields::Tuple(items), VariantFieldTypes::Tuple(_)) => {
                        for (index, item) in items.iter().enumerate() {
                            let field = self.builder.enum_field(value, index);
                            self.lower_pattern_tests(item, field, bindings, fail);
                        }
                    }
                    (PatternFields::Struct { fields, .. }, VariantFieldTypes::Struct(types)) => {
                        for field in fields {
                            let Some(index) =
                                types.iter().position(|(name, _)| name == &field.name)
                            else {
                                unreachable!("enum field not found")
                            };
                            let field_value = self.builder.enum_field(value, index);
                            self.lower_pattern_tests(&field.pattern, field_value, bindings, fail);
                        }
                    }
                    _ => unreachable!("invalid enum pattern shape"),
                }
            }
            Pattern::Or(alternatives) => {
                let success = self.create_block("match_or_success");
                let count = alternatives.len();
                for (index, alternative) in alternatives.iter().enumerate() {
                    let next = if index + 1 == count {
                        fail
                    } else {
                        self.create_block("match_or_next")
                    };
                    self.lower_pattern_tests(alternative, value, bindings, next);
                    self.builder.jump(success);
                    if index + 1 < count {
                        self.builder.switch_to_block(next);
                    }
                }
                self.builder.switch_to_block(success);
            }
        }
    }

    fn lower_function_item(&mut self, fn_item: FunctionItem) -> Value {
        let FunctionItem {
            name, params, body, ..
        } = fn_item;

        let value = self.lower_function(Some(name.to_string()), params, body);
        self.symbols.insert(name, Variable::new(value));
        value
    }

    fn lower_function(
        &mut self,
        name: Option<String>,
        params: Vec<FunctionParam>,
        body: BlockStatement,
    ) -> Value {
        let func_sig = FuncSignature::new(
            name.clone(),
            params
                .iter()
                .map(|p| FuncParam::new(p.name.clone()))
                .collect(),
        );

        let mut outer = self.symbols.clone();
        if let Some(parent_outer) = &self.outer_symbols {
            for (nested_name, nested_value) in parent_outer.flatten() {
                if outer.lookup(&nested_name).is_none() {
                    outer.insert(nested_name, nested_value);
                }
            }
        }

        // 捕获发现阶段：只降低到临时 CFG，不向 Module 声明任何函数。
        if self.discover_only {
            let mut func = IrFunction::new(FunctionId::new(u32::MAX), func_sig);
            let mut func_builder = FunctionBuilder::new(self.builder.module_mut(), &mut func);
            let mut func_lower = ASTLower::new(
                &mut func_builder,
                SymbolTable::new(),
                self.env,
                self.type_cx,
            )
            .with_outer_symbols(outer);

            let entry = func_lower.create_block(name);
            func_lower.builder.set_entry(entry);
            func_lower.builder.switch_to_block(entry);
            for (idx, param) in params.iter().enumerate() {
                let arg = func_lower.builder.load_arg(idx);
                func_lower
                    .symbols
                    .insert(param.name.as_str(), Variable::new(arg));
            }
            func_lower.lower_block(body);
            func_lower.builder.return_(None);

            // 内层函数捕获当前函数的局部变量时，不需要当前函数再向上捕获；
            // 只有当名字来自当前函数的**更外层**符号表时，才需要逐层传播。
            let captures = func_lower.take_discovered_captures();
            for (capture_name, capture_value) in captures {
                let from_outer_scope = self
                    .outer_symbols
                    .as_ref()
                    .and_then(|outer| outer.lookup(&capture_name))
                    .is_some();
                if from_outer_scope
                    && !self
                        .discovered_captures
                        .iter()
                        .any(|(seen, _)| seen == &capture_name)
                {
                    self.discovered_captures
                        .push((capture_name.clone(), capture_value));
                    self.symbols.insert(capture_name, Variable(capture_value));
                }
            }
            return Value::Function(FunctionId::new(u32::MAX));
        }

        let curr = self.builder.current_block();

        // 第一趟：发现自由变量，顺序即捕获索引。
        let captures = {
            let mut func = IrFunction::new(FunctionId::new(u32::MAX), func_sig.clone());
            let mut func_builder = FunctionBuilder::new(self.builder.module_mut(), &mut func);
            let mut func_lower = ASTLower::new(
                &mut func_builder,
                SymbolTable::new(),
                self.env,
                self.type_cx,
            )
            .with_outer_symbols(outer);

            let entry = func_lower.create_block(name.clone());
            func_lower.builder.set_entry(entry);
            func_lower.builder.switch_to_block(entry);
            for (idx, param) in params.iter().enumerate() {
                let arg = func_lower.builder.load_arg(idx);
                func_lower
                    .symbols
                    .insert(param.name.as_str(), Variable::new(arg));
            }
            func_lower.lower_block(body.clone());
            func_lower.builder.return_(None);
            func_lower.take_discovered_captures()
        };

        // 第二趟：正式生成函数，入口处预加载所有捕获值。
        let func_id = self.builder.module_mut().declare_function(func_sig.clone());
        let mut func = IrFunction::new(func_id, func_sig);
        let mut func_builder = FunctionBuilder::new(self.builder.module_mut(), &mut func);
        let mut func_lower = ASTLower::new(
            &mut func_builder,
            SymbolTable::new(),
            self.env,
            self.type_cx,
        );

        let entry = func_lower.create_block(name);
        func_lower.builder.set_entry(entry);
        func_lower.builder.switch_to_block(entry);

        for (index, (capture_name, _)) in captures.iter().enumerate() {
            let capture = func_lower.builder.load_capture(index);
            func_lower
                .symbols
                .insert(capture_name.as_str(), Variable::new(capture));
        }

        for (idx, param) in params.iter().enumerate() {
            let arg = func_lower.builder.load_arg(idx);
            func_lower
                .symbols
                .insert(param.name.as_str(), Variable::new(arg));
        }

        func_lower.lower_block(body);
        func_lower.builder.return_(None);

        self.builder.module_mut().define_function(func_id, func);
        self.builder.switch_to_block(curr);

        if captures.is_empty() {
            Value::Function(func_id)
        } else {
            let values = captures.into_iter().map(|(_, value)| value).collect();
            self.builder.make_closure(func_id, values)
        }
    }

    fn lower_expression(&mut self, expr: ExpressionNode) -> Value {
        match expr.node {
            Expression::Literal(literal) => self.lower_literal(literal),
            Expression::Identifier(identifier) => self.lower_identifier(identifier),
            Expression::Prefix(expr) => self.lower_unary(expr),
            Expression::Binary(expr) => self.lower_binary(expr),
            Expression::Call(call) => self.lower_call(call),
            Expression::Assign(assign) => self.lower_assign(assign),
            Expression::Closure(closure) => self.lower_closure(closure),
            Expression::Array(array) => self.lower_array(array),
            Expression::Map(map) => self.lower_map(map),
            Expression::Table(table) => self.lower_table(table),
            Expression::Slice(slice) => self.lower_slice(slice),
            Expression::Await(expr) => self.lower_await(*expr),
            Expression::Environment(env) => self.lower_environment(env),
            Expression::IndexGet(expr) => self.lower_index_get(expr),
            Expression::IndexSet(expr) => self.lower_index_set(expr),
            Expression::PropertyGet(expr) => self.lower_get_property(expr),
            Expression::PropertySet(expr) => self.lower_set_property(expr),
            Expression::CallMethod(expr) => self.lower_call_method(expr),
            Expression::StructExpr(expr) => self.lower_struct_expr(expr),
            Expression::Match(expr) => self.lower_match(expr),
            Expression::Path(path) => self.lower_enum_unit_path(&path),
            _ => unimplemented!("{:?}", expr),
        }
    }

    fn lower_environment(&mut self, env: EnvironmentExpression) -> Value {
        let EnvironmentExpression(env) = env;

        self.builder.load_external_variable(env)
    }

    fn lower_index_get(&mut self, expr: IndexGetExpression) -> Value {
        let IndexGetExpression { object, index } = expr;

        let object = self.lower_expression(*object);
        let index = self.lower_expression(*index);
        self.builder.index_get(object, index)
    }

    fn lower_index_set(&mut self, expr: IndexSetExpression) -> Value {
        let IndexSetExpression {
            object,
            index,
            value,
        } = expr;

        // 求值顺序：object → index → value。
        let object = self.lower_expression(*object);
        let index = self.lower_expression(*index);
        let value = self.lower_expression(*value);
        self.builder.index_set(object, index, value);

        value
    }

    fn lower_get_property(&mut self, expr: PropertyGetExpression) -> Value {
        let PropertyGetExpression { object, property } = expr;

        let object = self.lower_expression(*object);

        self.builder.get_property(object, &property)
    }

    fn lower_set_property(&mut self, expr: PropertySetExpression) -> Value {
        let PropertySetExpression {
            object,
            property,
            value,
        } = expr;

        // 求值顺序：object → value。
        let object = self.lower_expression(*object);
        let value = self.lower_expression(*value);

        self.builder.set_property(object, &property, value);

        value
    }

    fn lower_struct_expr(&mut self, expr: StructExpression) -> Value {
        let StructExpression { path, fields } = expr;

        // 显式字段按源码顺序求值；顺序决定常量池下标与 MakeStructField 发射顺序。
        // 语义层已经拒绝重复字段，这里的位置表只是防御性保证产物仍然确定。
        let mut ordered: Vec<(String, Value)> = Vec::new();
        let mut positions: BTreeMap<String, usize> = BTreeMap::new();
        for StructExprField { name, value } in fields {
            let name = name.node().clone();
            let value = self.lower_expression(value);
            if let Some(&index) = positions.get(&name) {
                ordered[index].1 = value;
            } else {
                positions.insert(name.clone(), ordered.len());
                ordered.push((name, value));
            }
        }

        if let Some((_, struct_def)) = self.type_cx.resolve_struct_path(&path) {
            let struct_name = struct_def.name.clone();
            let decl_fields: Vec<String> = struct_def.fields.keys().cloned().collect();
            for field in decl_fields {
                if !positions.contains_key(&field) {
                    positions.insert(field.clone(), ordered.len());
                    ordered.push((field, Value::Primitive(Primitive::Null)));
                }
            }
            let fields = ordered
                .into_iter()
                .map(|(name, value)| (self.builder.make_constant(name.into()), value))
                .collect();
            return self.builder.make_struct(&struct_name, fields);
        }

        let (enum_name, variant_name, field_names): (String, String, Vec<String>) =
            match self.type_cx.resolve_variant_path(&path) {
                Some((_, enum_def, variant)) => match &variant.fields {
                    VariantFieldTypes::Struct(fields) => (
                        enum_def.name.clone(),
                        variant.name.clone(),
                        fields.iter().map(|(name, _)| name.clone()).collect(),
                    ),
                    _ => unreachable!("variant is not a struct variant"),
                },
                None => unreachable!("struct or enum variant not found"),
            };
        let values: Vec<Value> = field_names
            .into_iter()
            .map(|field| {
                positions
                    .get(&field)
                    .map(|&index| ordered[index].1)
                    .unwrap_or(Value::Primitive(Primitive::Null))
            })
            .collect();
        let tag = format!("{enum_name}::{variant_name}");
        self.builder.make_enum(&tag, values)
    }

    fn lower_enum_unit_path(&mut self, path: &PathExpression) -> Value {
        let (enum_name, variant_name) = {
            let Some((_, enum_def, variant)) = self.type_cx.resolve_variant_path(path) else {
                unreachable!("enum variant path not found")
            };
            match &variant.fields {
                VariantFieldTypes::Unit => (enum_def.name.clone(), variant.name.clone()),
                _ => unreachable!("variant path requires fields"),
            }
        };
        self.builder
            .make_enum(&format!("{enum_name}::{variant_name}"), Vec::new())
    }

    fn lower_call_method(&mut self, expr: CallMethodExpression) -> Value {
        let CallMethodExpression {
            object,
            method,
            args,
        } = expr;

        // 求值顺序：receiver → 实参从左到右。
        let object = self.lower_expression(*object);
        let args: Vec<Value> = args
            .into_iter()
            .map(|arg| self.lower_expression(arg))
            .collect();

        // 方法名在语义分析阶段已经校验过（未知方法名是编译错误）。
        //
        // - 内建方法：解析成 id，运行期**零名字分派**（按 id 取静态 spec）。
        // - 宿主方法：名字放进常量池，运行期按**接收者**的方法表分派
        //   （不同宿主类型可以有同名方法）。
        let target = match crate::runtime::vm::builtin::builtin_method(&method) {
            Some(method) => MethodTarget::Builtin(method),
            None => {
                // `make_constant` 返回的是 IR 的 `Value`（常量引用）。
                let const_value = self.builder.make_constant(method.into());
                let crate::compiler::ir::Value::Constant(const_id) = const_value else {
                    unreachable!("make_constant must produce a constant")
                };
                MethodTarget::Host(const_id)
            }
        };

        self.builder.call_method(object, target, args)
    }

    fn lower_call(&mut self, expr: CallExpression) -> Value {
        let CallExpression { func, args } = expr;

        if let Expression::Path(path) = &func.node {
            let (enum_name, variant_name) = {
                let Some((_, enum_def, variant)) = self.type_cx.resolve_variant_path(path) else {
                    unreachable!("enum variant path not found")
                };
                match &variant.fields {
                    VariantFieldTypes::Tuple(_) => (enum_def.name.clone(), variant.name.clone()),
                    _ => unreachable!("variant is not a tuple variant"),
                }
            };
            let arg_vals = self.lower_args(args);
            return self
                .builder
                .make_enum(&format!("{enum_name}::{variant_name}"), arg_vals);
        }

        if let Expression::Identifier(ident) = &func.node {
            let name = ident.name().to_string();
            if let Some(function) = self.builder.module().find_function(&name) {
                let func_id = function.id;
                let arg_vals = self.lower_args(args);
                return self.builder.call_function(func_id, arg_vals);
            }
            if let Some(var) = self.symbols.lookup(&name) {
                let callable = var.0;
                let arg_vals = self.lower_args(args);
                return self.builder.make_call(callable, arg_vals);
            }
            // 环境变量既可能是 native 函数也可能是普通值：统一发 CallNative，
            // 由 VM 在运行时报 InvalidOperand，而不是在编译期 panic。
            let callable = self.builder.load_external_variable(name);
            let arg_vals = self.lower_args(args);
            return self.builder.make_call_native(callable, arg_vals);
        }

        // 任意可调用表达式：闭包字面量、调用结果等；VM 按值检查是否可调用。
        let callable = self.lower_expression(*func);
        let arg_vals = self.lower_args(args);
        self.builder.make_call(callable, arg_vals)
    }

    fn lower_args(&mut self, args: Vec<ExpressionNode>) -> Vec<Value> {
        args.into_iter()
            .map(|arg| self.lower_expression(arg))
            .collect()
    }

    fn lower_assign(&mut self, expr: AssignExpression) -> Value {
        let AssignExpression { object, value } = expr;

        // 求值顺序：目标 → 右值（目标目前只支持标识符，仍统一顺序）。
        let object = self.lower_expression(*object);
        let value = self.lower_expression(*value);
        self.builder.assign(object, value);
        value
    }

    fn lower_closure(&mut self, expr: ClosureExpression) -> Value {
        let ClosureExpression { params, body } = expr;
        // 无捕获时返回 Value::Function；有捕获时返回 MakeClosure 写入的临时变量。
        self.lower_function(None, params, body)
    }

    fn lower_array(&mut self, expr: ArrayExpression) -> Value {
        let ArrayExpression(elements) = expr;
        let array = self.builder.make_array();

        for element in elements {
            let elem = self.lower_expression(element);
            self.builder.array_push(array, elem);
        }

        array
    }

    fn lower_map(&mut self, expr: MapExpression) -> Value {
        let MapExpression(elements) = expr;
        let table = self.builder.make_table();

        for (key, value) in elements {
            let key = self.lower_literal(key.node.as_literal().unwrap());
            let elem = self.lower_expression(value);
            self.builder.index_set(table, key, elem);
        }

        table
    }

    fn lower_table(&mut self, expr: TableExpression) -> Value {
        let table = self.builder.make_table();
        let mut positional = 1i64;

        for entry in expr.entries {
            match entry {
                TableEntry::Positional(value) => {
                    let value = self.lower_expression(value);
                    let key = Value::Primitive(Primitive::Integer(positional));
                    positional += 1;
                    self.builder.index_set(table, key, value);
                }
                TableEntry::KeyValue { key, value } => {
                    let key = self.lower_expression(key);
                    let value = self.lower_expression(value);
                    self.builder.index_set(table, key, value);
                }
            }
        }

        table
    }

    fn lower_await(&mut self, expr: ExpressionNode) -> Value {
        let promise = self.lower_expression(expr);

        self.builder.await_promise(promise)
    }

    fn lower_range(&mut self, expr: RangeExpression) -> Value {
        let RangeExpression { begin, end, op } = expr;

        let begin = begin.map(|expr| self.lower_expression(*expr));
        let end = end.map(|expr| self.lower_expression(*expr));

        let op = match op {
            BinOp::Range => Opcode::Range,
            BinOp::RangeInclusive => Opcode::RangeInclusive,
            _ => unreachable!("invalid range op"),
        };

        self.builder.make_range(op, begin, end)
    }

    fn lower_slice(&mut self, expr: SliceExpression) -> Value {
        let SliceExpression { object, range } = expr;

        // 求值顺序：object → range。
        let object = self.lower_expression(*object);
        let range = self.lower_range(range.node);

        self.builder.make_slice(object, range)
    }

    fn lower_literal(&mut self, literal: LiteralExpression) -> Value {
        match literal {
            LiteralExpression::Null => Primitive::Null.into(),
            LiteralExpression::Boolean(b) => Primitive::Boolean(b).into(),
            LiteralExpression::Integer(i) => Primitive::Integer(i).into(),
            LiteralExpression::Float(f) => Primitive::Float(f).into(),
            LiteralExpression::Char(c) => Primitive::Char(c).into(),
            LiteralExpression::String(s) => self.builder.load_constant(s.into()),
        }
    }

    fn lower_identifier(&mut self, identifier: IdentifierExpression) -> Value {
        match self.symbols.lookup(identifier.name()) {
            Some(Variable(addr)) => *addr,
            None => {
                // 捕获发现阶段：局部未命中时查外层局部符号表。
                // 这里返回的是外层 IR Value；发现阶段的函数体是临时 CFG，
                // 不会进入 Module，正式 lowering 时由 LoadCapture 提供同值。
                let captured = self
                    .outer_symbols
                    .as_ref()
                    .and_then(|outer| outer.lookup(identifier.name()))
                    .map(|Variable(value)| *value);
                if let Some(value) = captured {
                    let name = identifier.name().to_string();
                    if !self
                        .discovered_captures
                        .iter()
                        .any(|(seen, _)| seen == &name)
                    {
                        self.discovered_captures.push((name.clone(), value));
                        self.symbols.insert(name, Variable(value));
                    }
                    return value;
                }
                if let Some(_env) = self.env.get(identifier.name()) {
                    return self
                        .builder
                        .load_external_variable(identifier.name().to_string());
                }
                // 函数在 lower_program 开头统一声明（TypeContext 先收集了全部
                // 定义），因此 `let g = f; fn f() {}` 这类前向引用在这里能找到
                // FunctionId，不需要等 lower_function_item 填 symbols。
                if let Some(func) = self.builder.module().find_function(identifier.name()) {
                    return Value::Function(func.id);
                }
                panic!("Undefined identifier: {}", identifier.name())
            }
        }
    }

    fn lower_unary(&mut self, expr: PrefixExpression) -> Value {
        let PrefixExpression { op, rhs } = expr;

        let rhs = self.lower_expression(*rhs);

        match op {
            PrefixOp::Not => self.builder.unaryop(Opcode::Not, rhs),
            PrefixOp::Neg => self.builder.unaryop(Opcode::Neg, rhs),
            PrefixOp::Len => self.builder.unaryop(Opcode::Len, rhs),
        }
    }

    fn lower_binary(&mut self, expr: BinaryExpression) -> Value {
        let BinaryExpression { op, lhs, rhs } = expr;

        // `&&` / `||` 必须短路：右操作数放进独立的块，不能和左操作数一起
        // 无条件求值（否则 `false && a[9] == 1` 仍会越界）。
        if matches!(op, BinOp::LogicAnd | BinOp::LogicOr) {
            return self.lower_short_circuit(op, *lhs, *rhs);
        }

        let lhs = self.lower_expression(*lhs);
        let rhs = self.lower_expression(*rhs);

        match op {
            BinOp::Add => self.builder.binop(Opcode::Addx, lhs, rhs),
            BinOp::Sub => self.builder.binop(Opcode::Subx, lhs, rhs),
            BinOp::Mul => self.builder.binop(Opcode::Mulx, lhs, rhs),
            BinOp::Div => self.builder.binop(Opcode::Divx, lhs, rhs),
            BinOp::Rem => self.builder.binop(Opcode::Remx, lhs, rhs),

            BinOp::Equal => self.builder.binop(Opcode::Equal, lhs, rhs),
            BinOp::NotEqual => self.builder.binop(Opcode::NotEqual, lhs, rhs),
            BinOp::Greater => self.builder.binop(Opcode::Greater, lhs, rhs),
            BinOp::GreaterEqual => self.builder.binop(Opcode::GreaterEqual, lhs, rhs),
            BinOp::Less => self.builder.binop(Opcode::Less, lhs, rhs),
            BinOp::LessEqual => self.builder.binop(Opcode::LessEqual, lhs, rhs),

            BinOp::Range => self.builder.make_range(Opcode::Range, Some(lhs), Some(rhs)),
            BinOp::RangeInclusive => {
                self.builder
                    .make_range(Opcode::RangeInclusive, Some(lhs), Some(rhs))
            }

            _ => unimplemented!("{:?}", op),
        }
    }

    /// 短路逻辑的 CFG：
    ///
    /// ```text
    /// entry:      cond = lhs; br_if(cond, rhs_blk, short_blk)   // && ; || 反过来
    /// rhs_blk:    result = rhs;      jump(merge_blk)
    /// short_blk:  result = false/true; jump(merge_blk)
    /// merge_blk:  使用 result
    /// ```
    ///
    /// `result` 在两个前驱里各定义一次，SSA 阶段会在 merge_blk 自动插入
    /// 块参数 phi；codegen 只经固定栈槽交接，与 if/else 的跨块赋值同一套机制。
    fn lower_short_circuit(
        &mut self,
        op: BinOp,
        lhs: ExpressionNode,
        rhs: ExpressionNode,
    ) -> Value {
        let cond = self.lower_expression(lhs);
        let result = self.builder.alloc();

        let rhs_blk = self.create_block("logic_rhs");
        let short_blk = self.create_block("logic_short");
        let merge_blk = self.create_block("logic_merge");

        let is_or = op == BinOp::LogicOr;
        let (true_blk, false_blk) = if is_or {
            (short_blk, rhs_blk)
        } else {
            (rhs_blk, short_blk)
        };
        self.builder.br_if(cond, true_blk, false_blk);

        self.builder.switch_to_block(rhs_blk);
        let rhs = self.lower_expression(rhs);
        // 保留 Opcode::And/Or 的运行时类型检查：Any 值（如 null）参与逻辑
        // 运算必须被拒绝，不能直接把 rhs 当成结果。此时 cond 已经是 bool
        // （BrIf 检查过），所以结果就是 rhs 本身，但类型错误仍会报出来。
        let rhs_op = if is_or { Opcode::Or } else { Opcode::And };
        let value = self.builder.binop(rhs_op, cond, rhs);
        self.builder.assign(result, value);
        self.builder.jump(merge_blk);

        self.builder.switch_to_block(short_blk);
        self.builder
            .assign(result, Value::Primitive(Primitive::Boolean(is_or)));
        self.builder.jump(merge_blk);

        self.builder.switch_to_block(merge_blk);
        result
    }

    fn declare_function(&mut self, func: &FunctionDef) -> FunctionId {
        let FunctionDef { name, params, .. } = func;

        let func_sig = FuncSignature::new(
            name.clone(),
            params
                .iter()
                .map(|(name, _ty)| FuncParam::new(name.clone()))
                .collect(),
        );
        self.builder.module_mut().declare_function(func_sig.clone())
    }

    fn create_block(&mut self, label: impl Into<Name>) -> BlockId {
        self.builder.create_block(label.into())
    }

    fn loop_context(&self) -> &LoopContext {
        self.loop_contexts.last().expect("not in loop context")
    }

    fn enter_loop_context(&mut self, break_point: BlockId, continue_point: BlockId) {
        self.loop_contexts
            .push(LoopContext::new(break_point, continue_point));
    }

    fn leave_loop_context(&mut self) {
        self.loop_contexts.pop().expect("not in loop context");
    }
}

#[derive(Debug, Clone, Copy)]
pub struct Variable(Value);

impl Variable {
    pub fn new(addr: Value) -> Variable {
        Variable(addr)
    }
}

// #[derive(Debug, Clone)]
// pub struct SymbolNode {
//     parent: Option<SymbolTable>,
//     symbols: BTreeMap<String, Variable>,
// }

// #[derive(Debug, Clone)]
// pub struct SymbolTable(Rc<RefCell<SymbolNode>>);

// impl SymbolTable {
//     pub fn new() -> Self {
//         SymbolTable(Rc::new(RefCell::new(SymbolNode {
//             parent: None,
//             symbols: BTreeMap::new(),
//         })))
//     }

//     fn get(&self, name: &str) -> Option<Variable> {
//         if let Some(value) = self.0.borrow().symbols.get(name) {
//             return Some(*value);
//         }
//         if let Some(parent) = &self.0.borrow().parent {
//             return parent.get(name);
//         }
//         None
//     }

//     fn insert(&mut self, name: impl Into<String>, value: Variable) {
//         self.0.borrow_mut().symbols.insert(name.into(), value);
//     }

//     fn new_scope(&self) -> SymbolTable {
//         SymbolTable(Rc::new(RefCell::new(SymbolNode {
//             parent: Some(self.clone()),
//             symbols: BTreeMap::new(),
//         })))
//     }
// }

fn collect_pattern_bindings(pattern: &Pattern) -> BTreeSet<String> {
    let mut names = BTreeSet::new();
    collect_pattern_bindings_into(pattern, &mut names);
    names
}

fn collect_pattern_bindings_into(pattern: &Pattern, names: &mut BTreeSet<String>) {
    match pattern {
        Pattern::Wildcard | Pattern::Literal(_) => {}
        Pattern::Identifier(ident) => {
            names.insert(ident.name().to_string());
        }
        Pattern::Tuple(items) => {
            for item in items {
                collect_pattern_bindings_into(item, names);
            }
        }
        Pattern::Struct(pattern) => {
            for field in &pattern.fields {
                collect_pattern_bindings_into(&field.pattern, names);
            }
        }
        Pattern::Enum(pattern) => match &pattern.fields {
            PatternFields::Unit => {}
            PatternFields::Tuple(items) => {
                for item in items {
                    collect_pattern_bindings_into(item, names);
                }
            }
            PatternFields::Struct { fields, .. } => {
                for field in fields {
                    collect_pattern_bindings_into(&field.pattern, names);
                }
            }
        },
        Pattern::Or(alternatives) => {
            if let Some(first) = alternatives.first() {
                collect_pattern_bindings_into(first, names);
            }
        }
    }
}
