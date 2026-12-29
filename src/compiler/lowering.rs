use std::collections::{BTreeMap, BTreeSet};

use super::ast::syntax::*;
use super::typing::{PropertyAccessKey, ResolvedProperty, TypeContext, TypeDef, VariantFieldTypes};
use crate::Environment;
use crate::compiler::mir::builder::{InstBuilder, MirBuilder};
use crate::compiler::mir::ids::{MirBlockId as BlockId, MirFunctionId as FunctionId};
use crate::compiler::mir::inst::{
    MirBinaryOp, MirMethodTarget, MirOperand as Value, MirRangeOp, MirUnaryOp, SourceSpan,
};
use crate::compiler::mir::module::{MirConstant, MirFunction};
use crate::compiler::symbol::SymbolTable;
use crate::compiler::typing::FunctionDef;
use crate::runtime::vm::builtin::builtin_method;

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
    /// 类型检查产出的静态属性解析（已知 struct 接收者 → layout/slot）。
    property_resolutions: Option<&'a BTreeMap<PropertyAccessKey, ResolvedProperty>>,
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
            property_resolutions: None,
        }
    }

    /// 传递类型检查阶段的静态属性解析表（嵌套函数/闭包 lowering 共用）。
    pub fn with_property_resolutions(
        mut self,
        resolutions: &'a BTreeMap<PropertyAccessKey, ResolvedProperty>,
    ) -> Self {
        self.property_resolutions = Some(resolutions);
        self
    }

    fn with_property_resolutions_opt(
        mut self,
        resolutions: Option<&'a BTreeMap<PropertyAccessKey, ResolvedProperty>>,
    ) -> Self {
        self.property_resolutions = resolutions;
        self
    }

    pub fn with_outer_symbols(mut self, symbols: SymbolTable<Variable>) -> Self {
        self.outer_symbols = Some(symbols);
        self.discover_only = true;
        self
    }

    pub fn take_discovered_captures(&mut self) -> Vec<(String, Value)> {
        std::mem::take(&mut self.discovered_captures)
    }

    pub fn lower_program(&mut self, prog: Program) {
        // 先声明所有具名函数，保证前向引用能找到 MirFunctionId。
        for func in self.type_cx.functions() {
            self.declare_function(func);
        }

        let entry = self.create_block("main");
        self.builder.switch_to_block(entry);
        self.builder.set_entry(entry);

        // split program into statements and items
        for stmt in prog.stmts {
            let prev_span = self.builder.current_span();
            self.set_span(stmt.span);
            match stmt.node {
                Statement::Item(ItemStatement::Function(func)) => {
                    self.lower_function_item(func);
                }
                Statement::Item(_) => {
                    // unsupported item statement
                }
                Statement::Empty => {}
                _ => {
                    self.lower_statement(stmt);
                }
            }
            self.builder.set_span(prev_span);
        }

        // 保证主脚本块以终结符收尾。
        self.builder.make_halt();
    }

    fn set_span(&mut self, span: Span) {
        self.builder.set_span(Some(SourceSpan {
            start: span.start,
            end: span.end,
        }));
    }

    /// 进入节点时设置父区间，子节点递归返回后恢复到父区间；这样节点自身
    /// 发出的 MIR 指令都带自己的 span，而不会被最后一个子表达式的 span 覆盖。
    fn lower_statement(&mut self, statement: StatementNode) {
        let prev = self.builder.current_span();
        self.set_span(statement.span);
        self.lower_statement_inner(statement);
        self.builder.set_span(prev);
    }

    fn lower_statement_inner(&mut self, statement: StatementNode) {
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
            None => self.builder.constant_operand(MirConstant::Null),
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
                    let index = self.builder.constant_operand(MirConstant::Int(i as i64));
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
        let after_blk = self.create_block("while_after");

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
            let null_value = self.builder.constant_operand(MirConstant::Null);
            self.builder.assign(result, null_value);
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
                result.unwrap_or(self.builder.constant_operand(MirConstant::Null))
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
                let condition = self.builder.binop(MirBinaryOp::Equal, value, literal_value);
                self.lower_condition_or_fail(condition, fail);
            }
            Pattern::Tuple(items) => {
                for (index, item) in items.iter().enumerate() {
                    let index = self
                        .builder
                        .constant_operand(MirConstant::Int(index as i64));
                    let field = self.builder.index_get(value, index);
                    self.lower_pattern_tests(item, field, bindings, fail);
                }
            }
            Pattern::Struct(pattern) => {
                let expected = self.builder.load_constant_string(&pattern.name);
                let actual = self.builder.type_tag(value);
                let condition = self.builder.binop(MirBinaryOp::Equal, actual, expected);
                self.lower_condition_or_fail(condition, fail);
                // 脚本 struct 的字段模式直接按固定布局槽读取；动态/开放结构体回退 PropGet。
                let layout_fields: Vec<String> = match self.type_cx.get_type_def(&pattern.name) {
                    Some(TypeDef::Struct(def)) => def.fields.keys().cloned().collect(),
                    _ => Vec::new(),
                };
                let layout = if layout_fields.is_empty() {
                    None
                } else {
                    Some(self.builder.struct_layout(&pattern.name, &layout_fields))
                };
                for field in &pattern.fields {
                    let slot = layout_fields.iter().position(|name| name == &field.name);
                    let field_value = match (layout, slot) {
                        (Some(layout), Some(slot)) => self.builder.field_get(value, layout, slot),
                        _ => self.builder.get_property(value, &field.name),
                    };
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
                let expected = self.builder.load_constant_string(&tag);
                let actual = self.builder.type_tag(value);
                let condition = self.builder.binop(MirBinaryOp::Equal, actual, expected);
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
        let param_count = params.len();
        // 具名函数在捕获发现前就声明，使函数体内的自递归引用在第一趟
        // lowering 中也能解析到函数本身；匿名闭包仍在发现完成后声明。
        let declared_id = name.as_ref().map(|name| {
            self.builder
                .module_mut()
                .declare_function(Some(name.clone()), param_count)
        });

        let mut outer = self.symbols.clone();
        if let Some(parent_outer) = &self.outer_symbols {
            for (nested_name, nested_value) in parent_outer.flatten() {
                if outer.lookup(&nested_name).is_none() {
                    outer.insert(nested_name, nested_value);
                }
            }
        }

        // 捕获发现阶段：只降低到临时 MirFunction，不向 Module 声明任何函数。
        if self.discover_only {
            let mut func = MirFunction::new(FunctionId::new(u32::MAX), name.clone(), param_count);
            let mut func_builder = MirBuilder::new(self.builder.module_mut(), &mut func);
            let mut func_lower = ASTLower::new(
                &mut func_builder,
                SymbolTable::new(),
                self.env,
                self.type_cx,
            )
            .with_outer_symbols(outer)
            .with_property_resolutions_opt(self.property_resolutions);

            let entry = func_lower.create_block("fn");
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
            let mut func = MirFunction::new(FunctionId::new(u32::MAX), name.clone(), param_count);
            let mut func_builder = MirBuilder::new(self.builder.module_mut(), &mut func);
            let mut func_lower = ASTLower::new(
                &mut func_builder,
                SymbolTable::new(),
                self.env,
                self.type_cx,
            )
            .with_outer_symbols(outer)
            .with_property_resolutions_opt(self.property_resolutions);

            let entry = func_lower.create_block("fn");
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
        let func_id = declared_id.unwrap_or_else(|| {
            self.builder
                .module_mut()
                .declare_function(None, param_count)
        });
        let mut func = MirFunction::new(func_id, name.clone(), param_count);
        let mut func_builder = MirBuilder::new(self.builder.module_mut(), &mut func);
        let mut func_lower = ASTLower::new(
            &mut func_builder,
            SymbolTable::new(),
            self.env,
            self.type_cx,
        )
        .with_property_resolutions_opt(self.property_resolutions);

        let entry = func_lower.create_block("fn");
        func_lower.builder.set_entry(entry);
        func_lower.builder.switch_to_block(entry);

        // 带捕获的具名函数以闭包对象调用；函数体内的自引用必须拿到
        // 当前帧绑定的闭包，而不是重新分配一个无捕获的函数对象。
        if let Some(fn_name) = name.as_deref()
            && !captures.is_empty()
        {
            let self_closure = func_lower.builder.load_current_closure();
            func_lower
                .symbols
                .insert(fn_name, Variable::new(self_closure));
        }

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
            self.builder.module_mut().mark_closure_function(func_id);
            let values = captures.into_iter().map(|(_, value)| value).collect();
            self.builder.make_closure(func_id, values)
        }
    }

    /// 查询某属性访问是否被静态解析为脚本 struct 字段槽。
    fn resolved_property(&self, receiver: Span, property: &str) -> Option<ResolvedProperty> {
        self.property_resolutions.and_then(|table| {
            table
                .get(&(receiver.start, receiver.end, property.to_string()))
                .cloned()
        })
    }

    /// 取得（并按确定字段顺序注册）脚本 struct 的 layout id。
    fn struct_layout_id(&mut self, struct_name: &str) -> u32 {
        let fields: Vec<String> = match self.type_cx.get_type_def(struct_name) {
            Some(TypeDef::Struct(def)) => def.fields.keys().cloned().collect(),
            _ => Vec::new(),
        };
        self.builder.struct_layout(struct_name, &fields)
    }

    fn needs_field_access(&self, receiver: Span, property: &str) -> Option<ResolvedProperty> {
        self.resolved_property(receiver, property)
    }

    fn lower_expression(&mut self, expr: ExpressionNode) -> Value {
        let prev = self.builder.current_span();
        self.set_span(expr.span);
        let value = self.lower_expression_inner(expr);
        self.builder.set_span(prev);
        value
    }

    fn lower_expression_inner(&mut self, expr: ExpressionNode) -> Value {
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
        let receiver_span = object.span();

        let object = self.lower_expression(*object);
        if let Some(resolved) = self.needs_field_access(receiver_span, &property) {
            let layout = self.struct_layout_id(&resolved.struct_name);
            return self.builder.field_get(object, layout, resolved.slot);
        }

        self.builder.get_property(object, &property)
    }

    fn lower_set_property(&mut self, expr: PropertySetExpression) -> Value {
        let PropertySetExpression {
            object,
            property,
            value,
        } = expr;
        let receiver_span = object.span();

        // 求值顺序：object → value。
        let object = self.lower_expression(*object);
        let value = self.lower_expression(*value);

        if let Some(resolved) = self.needs_field_access(receiver_span, &property) {
            let layout = self.struct_layout_id(&resolved.struct_name);
            self.builder.field_set(object, layout, resolved.slot, value);
        } else {
            self.builder.set_property(object, &property, value);
        }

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
            let layout_fields: Vec<String> = struct_def.fields.keys().cloned().collect();
            let layout = self.builder.struct_layout(&struct_name, &layout_fields);
            // 字段值已按源码顺序求值；这里按固定布局的 slot 顺序收集，缺失字段填 null。
            let null = self.builder.constant_operand(MirConstant::Null);
            let mut values: Vec<Value> = layout_fields.iter().map(|_| null).collect();
            for (name, value) in ordered {
                if let Some(slot) = layout_fields.iter().position(|field| field == &name) {
                    values[slot] = value;
                }
            }
            let fields: Vec<(usize, Value)> = values.into_iter().enumerate().collect();
            return self.builder.make_struct(layout, fields);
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
                    .unwrap_or(self.builder.constant_operand(MirConstant::Null))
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
        let target = match builtin_method(&method) {
            Some(method) => MirMethodTarget::Builtin(method.as_usize() as u32),
            None => MirMethodTarget::Host(self.builder.name_constant(&method)),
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
            // 名字解析必须与语义/类型检查一致：局部绑定优先，局部闭包
            // 遮蔽同名顶层函数时不能错误地降成静态 Call。
            if let Some(var) = self.symbols.lookup(&name) {
                let callable = var.0;
                let arg_vals = self.lower_args(args);
                // 无捕获的具名函数仍可直接调用；带捕获函数/普通局部函数值
                // 走间接调用，由运行期帧绑定对应闭包。
                return match callable {
                    Value::Function(func) => self.builder.call_function(func, arg_vals),
                    other => self.builder.make_call(other, arg_vals),
                };
            }
            if let Some(function) = self.builder.module().find_function_by_name(&name) {
                let func_id = function.id;
                let requires_closure = self.builder.module().requires_closure(func_id);
                if !requires_closure {
                    // 外层同名符号若是该具名函数自身的函数项绑定，直接调用；
                    // 若外层符号是别的值（局部变量遮蔽函数名），先捕获再间接调用。
                    let shadowed = self
                        .outer_symbols
                        .as_ref()
                        .and_then(|outer| outer.lookup(&name))
                        .map(|Variable(value)| *value)
                        .is_some_and(|value| value != Value::Function(func_id));
                    if shadowed && let Some(captured) = self.resolve_outer_capture(&name) {
                        let arg_vals = self.lower_args(args);
                        return self.builder.make_call(captured, arg_vals);
                    }
                    let arg_vals = self.lower_args(args);
                    return self.builder.call_function(func_id, arg_vals);
                }
                // 带捕获的具名函数必须以闭包对象调用：捕获发现阶段从外层符号
                // 找到它的闭包值并记录捕获；正式 lowering 会在局部符号表命中。
                if let Some(captured) = self.resolve_outer_capture(&name) {
                    let arg_vals = self.lower_args(args);
                    return self.builder.make_call(captured, arg_vals);
                }
                let arg_vals = self.lower_args(args);
                return self.builder.call_function(func_id, arg_vals);
            }
            // 捕获发现阶段：被调者可能来自外层局部符号表（外层闭包/具名函数值）。
            // 必须先记录捕获再间接调用，不能落到环境变量路径。
            if let Some(captured) = self.resolve_outer_capture(&name) {
                let arg_vals = self.lower_args(args);
                return self.builder.make_call(captured, arg_vals);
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
        let AssignExpression { object, op, value } = expr;

        let Some(op) = op else {
            // 环境变量写入：编译期槽位在运行期有 StoreEnv，不能再像局部变量
            // 那样只 Move 到一个刚 LoadEnv 出来的 SSA 值（那样写回会静默丢失）。
            if let Expression::Identifier(ident) = &object.node
                && self.is_env_binding(ident.name())
            {
                let value = self.lower_expression(*value);
                self.builder
                    .store_external_variable(ident.name().to_string(), value);
                return value;
            }
            // 普通赋值：目标只能是标识符（semantic 已保证）。
            let object = self.lower_expression(*object);
            let value = self.lower_expression(*value);
            self.builder.assign(object, value);
            return value;
        };

        let mir_op = match op {
            BinOp::Add => MirBinaryOp::Add,
            BinOp::Sub => MirBinaryOp::Sub,
            BinOp::Mul => MirBinaryOp::Mul,
            BinOp::Div => MirBinaryOp::Div,
            BinOp::Rem => MirBinaryOp::Rem,
            other => unreachable!("compound assignment operator not supported: {other:?}"),
        };

        // 复合赋值：目标/索引只求值一次；先读旧值，再求右值，计算后写回。
        // 求值顺序与普通赋值/索引赋值一致：目标（对象 → 索引）→ 右值。
        let target = *object;
        match target.node.clone() {
            Expression::Identifier(ident) => {
                let old = self.lower_expression(target.clone());
                let rhs = self.lower_expression(*value);
                let result = self.builder.binop(mir_op, old, rhs);
                if self.is_env_binding(ident.name()) {
                    self.builder
                        .store_external_variable(ident.name().to_string(), result);
                } else {
                    let dst = self.lower_expression(target);
                    self.builder.assign(dst, result);
                }
                result
            }
            Expression::PropertyGet(prop) => {
                let receiver_span = prop.object.span();
                let resolved = self.needs_field_access(receiver_span, &prop.property);
                let layout = resolved
                    .as_ref()
                    .map(|resolved| self.struct_layout_id(&resolved.struct_name));
                let object = self.lower_expression(*prop.object);
                let old = match (resolved.as_ref(), layout) {
                    (Some(resolved), Some(layout)) => {
                        self.builder.field_get(object, layout, resolved.slot)
                    }
                    _ => self.builder.get_property(object, &prop.property),
                };
                let rhs = self.lower_expression(*value);
                let result = self.builder.binop(mir_op, old, rhs);
                match (resolved.as_ref(), layout) {
                    (Some(resolved), Some(layout)) => {
                        self.builder
                            .field_set(object, layout, resolved.slot, result);
                    }
                    _ => self.builder.set_property(object, &prop.property, result),
                }
                result
            }
            Expression::IndexGet(index) => {
                let object = self.lower_expression(*index.object);
                let index = self.lower_expression(*index.index);
                let old = self.builder.index_get(object, index);
                let rhs = self.lower_expression(*value);
                let result = self.builder.binop(mir_op, old, rhs);
                self.builder.index_set(object, index, result);
                result
            }
            _ => unreachable!("semantic analyzer rejects unsupported assignment targets"),
        }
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
                    let key = self.builder.constant_operand(MirConstant::Int(positional));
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
            BinOp::Range => MirRangeOp::Range,
            BinOp::RangeInclusive => MirRangeOp::RangeInclusive,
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
            LiteralExpression::Null => self.builder.constant_operand(MirConstant::Null),
            LiteralExpression::Boolean(b) => self.builder.constant_operand(MirConstant::Bool(b)),
            LiteralExpression::Integer(i) => self.builder.constant_operand(MirConstant::Int(i)),
            LiteralExpression::Float(f) => self
                .builder
                .constant_operand(MirConstant::Float(f.to_bits())),
            LiteralExpression::Char(c) => self.builder.constant_operand(MirConstant::Char(c)),
            LiteralExpression::String(s) => self.builder.load_constant_string(&s),
        }
    }

    /// 捕获发现阶段：名字在局部符号表未命中时，从外层符号表记录捕获并返回
    /// 对应值。正式 lowering 阶段外层符号已由 `LoadCapture` 预装载，不会走这里。
    fn resolve_outer_capture(&mut self, name: &str) -> Option<Value> {
        let value = self
            .outer_symbols
            .as_ref()
            .and_then(|outer| outer.lookup(name))
            .map(|Variable(value)| *value)?;
        if !self
            .discovered_captures
            .iter()
            .any(|(seen, _)| seen == name)
        {
            self.discovered_captures.push((name.to_string(), value));
            self.symbols.insert(name.to_string(), Variable(value));
        }
        Some(value)
    }

    /// 标识符是否解析为环境变量绑定（局部/外层捕获优先于环境，与
    /// `lower_identifier` 的名字解析顺序一致）。
    fn is_env_binding(&self, name: &str) -> bool {
        self.symbols.lookup(name).is_none()
            && !self
                .outer_symbols
                .as_ref()
                .is_some_and(|outer| outer.lookup(name).is_some())
            && self.env.get(name).is_some()
    }

    fn lower_identifier(&mut self, identifier: IdentifierExpression) -> Value {
        match self.symbols.lookup(identifier.name()) {
            Some(Variable(addr)) => *addr,
            None => {
                // 捕获发现阶段：局部未命中时查外层局部符号表。
                // 这里返回的是外层 IR Value；发现阶段的函数体是临时 CFG，
                // 不会进入 Module，正式 lowering 时由 LoadCapture 提供同值。
                if let Some(value) = self.resolve_outer_capture(identifier.name()) {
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
                if let Some(func) = self
                    .builder
                    .module()
                    .find_function_by_name(identifier.name())
                {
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
            PrefixOp::Not => self.builder.unaryop(MirUnaryOp::Not, rhs),
            PrefixOp::Neg => self.builder.unaryop(MirUnaryOp::Neg, rhs),
            PrefixOp::Len => self.builder.unaryop(MirUnaryOp::Len, rhs),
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
            BinOp::Add => self.builder.binop(MirBinaryOp::Add, lhs, rhs),
            BinOp::Sub => self.builder.binop(MirBinaryOp::Sub, lhs, rhs),
            BinOp::Mul => self.builder.binop(MirBinaryOp::Mul, lhs, rhs),
            BinOp::Div => self.builder.binop(MirBinaryOp::Div, lhs, rhs),
            BinOp::Rem => self.builder.binop(MirBinaryOp::Rem, lhs, rhs),

            BinOp::Equal => self.builder.binop(MirBinaryOp::Equal, lhs, rhs),
            BinOp::NotEqual => self.builder.binop(MirBinaryOp::NotEqual, lhs, rhs),
            BinOp::Greater => self.builder.binop(MirBinaryOp::Greater, lhs, rhs),
            BinOp::GreaterEqual => self.builder.binop(MirBinaryOp::GreaterEqual, lhs, rhs),
            BinOp::Less => self.builder.binop(MirBinaryOp::Less, lhs, rhs),
            BinOp::LessEqual => self.builder.binop(MirBinaryOp::LessEqual, lhs, rhs),

            BinOp::Range => self
                .builder
                .make_range(MirRangeOp::Range, Some(lhs), Some(rhs)),
            BinOp::RangeInclusive => {
                self.builder
                    .make_range(MirRangeOp::RangeInclusive, Some(lhs), Some(rhs))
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
        let rhs_op = if is_or {
            MirBinaryOp::Or
        } else {
            MirBinaryOp::And
        };
        let value = self.builder.binop(rhs_op, cond, rhs);
        self.builder.assign(result, value);
        self.builder.jump(merge_blk);

        self.builder.switch_to_block(short_blk);
        let short_value = self.builder.constant_operand(MirConstant::Bool(is_or));
        self.builder.assign(result, short_value);
        self.builder.jump(merge_blk);

        self.builder.switch_to_block(merge_blk);
        result
    }

    fn declare_function(&mut self, func: &FunctionDef) -> FunctionId {
        let FunctionDef { name, params, .. } = func;
        self.builder
            .module_mut()
            .declare_function(Some(name.clone()), params.len())
    }

    fn create_block(&mut self, label: &str) -> BlockId {
        self.builder.create_block(label)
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
