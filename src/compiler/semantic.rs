use super::ast::syntax::*;
use super::symbol::SymbolTable;
use super::typing::{TypeContext, TypeDef, VariantFieldTypes};
use crate::Environment;

#[derive(Debug, Clone)]
pub struct SemanticError {
    pub span: Span,
    pub kind: ErrKind,
}

impl SemanticError {
    pub fn with_span(mut self, span: Span) -> Self {
        self.span = span;
        self
    }
}

impl From<ErrKind> for SemanticError {
    fn from(value: ErrKind) -> Self {
        SemanticError {
            span: Span::new(0, 0),
            kind: value,
        }
    }
}

#[derive(Debug, Clone)]
pub enum ErrKind {
    UndefinedVariable(String),
    UndefinedType(String),
    /// 调用了不存在的内建方法。
    ///
    /// 方法名在编译期解析成内建方法 id，解析不到就是编译错误，
    /// 而不是等到运行期才报「方法不存在」。
    UnknownMethod(String),
    UnknownVariant(String),
    InvalidPattern(String),
    BreakOutsideLoop,
    ContinueOutsideLoop,
    /// 语法可解析、但 lowering/VM 尚未实现的特性：编译期明确拒绝，不让它
    /// 走到 `unimplemented!` 变成 panic。
    Unsupported(&'static str),
}

impl ErrKind {
    pub fn with_span(self, span: Span) -> SemanticError {
        SemanticError { span, kind: self }
    }
}

impl std::fmt::Display for ErrKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ErrKind::UndefinedVariable(name) => write!(f, "undefined variable `{name}`"),
            ErrKind::UndefinedType(name) => write!(f, "undefined type `{name}`"),
            ErrKind::UnknownMethod(name) => write!(f, "unknown method `{name}`"),
            ErrKind::UnknownVariant(name) => write!(f, "unknown variant `{name}`"),
            ErrKind::InvalidPattern(detail) => write!(f, "invalid pattern: {detail}"),
            ErrKind::BreakOutsideLoop => write!(f, "`break` outside loop"),
            ErrKind::ContinueOutsideLoop => write!(f, "`continue` outside loop"),
            ErrKind::Unsupported(what) => write!(f, "unsupported feature: {what}"),
        }
    }
}

impl std::fmt::Display for SemanticError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.kind)
    }
}

pub struct SemanticAnalyzer<'a> {
    type_cx: &'a TypeContext,
    loop_depth: usize,
    symbol_table: SymbolTable<()>,
    /// 宿主注册的方法名：它们和内建方法一样是合法的方法名。
    host_method_names: std::collections::BTreeSet<String>,
}

impl<'a> SemanticAnalyzer<'a> {
    pub fn new(type_cx: &'a TypeContext) -> Self {
        SemanticAnalyzer {
            type_cx,
            loop_depth: 0,
            symbol_table: SymbolTable::new(),
            host_method_names: std::collections::BTreeSet::new(),
        }
    }

    /// 对Program进行语义检查
    pub fn analyze_program(
        &mut self,
        program: &Program,
        env: &Environment,
    ) -> Result<(), SemanticError> {
        // 第一阶段：收集环境变量
        for name in env.symbols.keys() {
            self.symbol_table.insert(name.clone(), ());
        }
        // 宿主提供的方法名（宿主对象的方法表）。
        self.host_method_names = env.host_method_names();

        // 第二阶段：分析所有语句
        for stmt in &program.stmts {
            self.analyze_statement(stmt)?;
        }
        Ok(())
    }

    /// 分析语句并推断类型
    fn analyze_statement(&mut self, stmt: &StatementNode) -> Result<(), SemanticError> {
        let span = stmt.span;

        match &stmt.node {
            Statement::Expression(expr) => self.analyze_expression(expr).map(|_| ()),
            Statement::Let(let_stmt) => self.analyze_let_statement(let_stmt),
            Statement::If(if_stmt) => self.analyze_if_statement(if_stmt),
            Statement::Loop(loop_stmt) => self.analyze_loop_statement(loop_stmt),
            Statement::While(while_stmt) => self.analyze_while_statement(while_stmt),
            Statement::Repeat(repeat_stmt) => self.analyze_repeat_statement(repeat_stmt),
            Statement::For(for_stmt) => self.analyze_for_statement(for_stmt),
            Statement::Return(return_stmt) => self.analyze_return_statement(return_stmt, span),
            Statement::Break => self.analyze_break_statement(span),
            Statement::Continue => self.analyze_continue_statement(span),
            Statement::Empty => Ok(()),
            Statement::Item(ItemStatement::Function(func)) => self.analyze_function_item(func),
            Statement::Item(ItemStatement::Struct(item)) => self.analyze_struct_item(item),
            Statement::Item(ItemStatement::Enum(item)) => self.analyze_enum_item(item),
        }
    }

    fn analyze_let_statement(&mut self, let_stmt: &LetStatement) -> Result<(), SemanticError> {
        let LetStatement { name, value, .. } = let_stmt;

        self.symbol_table.insert(name, ());
        if let Some(value) = value {
            self.analyze_expression(value)?;
        }

        Ok(())
    }

    /// 分析If语句
    fn analyze_if_statement(&mut self, if_stmt: &IfStatement) -> Result<(), SemanticError> {
        // 分析条件表达式
        self.analyze_expression(&if_stmt.condition)?;

        // 分析then分支
        self.analyze_block(&if_stmt.then_branch)?;

        // 分析else分支（如果有）
        if let Some(else_branch) = &if_stmt.else_branch {
            self.analyze_block(else_branch)?;
        }

        Ok(())
    }

    fn analyze_loop_statement(&mut self, loop_stmt: &LoopStatement) -> Result<(), SemanticError> {
        // 增加循环深度
        self.loop_depth += 1;

        // 分析循环体
        let result = self.analyze_block(&loop_stmt.body);

        // 减少循环深度
        self.loop_depth -= 1;

        result
    }

    /// 分析While语句
    fn analyze_while_statement(
        &mut self,
        while_stmt: &WhileStatement,
    ) -> Result<(), SemanticError> {
        // 分析条件表达式
        self.analyze_expression(&while_stmt.condition)?;

        // 增加循环深度
        self.loop_depth += 1;

        // 分析循环体
        let result = self.analyze_block(&while_stmt.body);

        // 减少循环深度
        self.loop_depth -= 1;

        result
    }

    fn analyze_repeat_statement(
        &mut self,
        repeat_stmt: &RepeatStatement,
    ) -> Result<(), SemanticError> {
        self.analyze_expression(&repeat_stmt.condition)?;

        self.loop_depth += 1;
        let result = self.analyze_block(&repeat_stmt.body);
        self.loop_depth -= 1;

        result
    }

    /// 分析For语句
    fn analyze_for_statement(&mut self, for_stmt: &ForStatement) -> Result<(), SemanticError> {
        // 创建新的作用域
        self.symbol_table.enter_scope();

        let result = (|| {
            // 分析迭代器表达式
            // self.analyze_expression(&mut for_stmt.iterable)?;

            self.analyze_pattern(&for_stmt.pat, &for_stmt.iterable)?;

            // 增加循环深度
            self.loop_depth += 1;

            // 分析循环体
            let result = self.analyze_block(&for_stmt.body);

            // 减少循环深度
            self.loop_depth -= 1;

            result
        })();

        // 恢复作用域
        self.symbol_table.leave_scope();

        result
    }

    fn analyze_pattern(
        &mut self,
        pattern: &Pattern,
        expr: &ExpressionNode,
    ) -> Result<(), SemanticError> {
        self.analyze_expression(expr)?;

        let mut names = std::collections::BTreeSet::new();
        self.analyze_pattern_bindings(pattern, &mut names)?;
        for name in names {
            self.symbol_table.insert(name, ());
        }
        Ok(())
    }

    fn analyze_pattern_bindings(
        &mut self,
        pattern: &Pattern,
        names: &mut std::collections::BTreeSet<String>,
    ) -> Result<(), SemanticError> {
        match pattern {
            Pattern::Wildcard => Ok(()),
            Pattern::Identifier(ident) => {
                if !names.insert(ident.name().to_string()) {
                    return Err(ErrKind::InvalidPattern(format!(
                        "identifier `{}` is bound more than once in this pattern",
                        ident.name()
                    ))
                    .into());
                }
                Ok(())
            }
            Pattern::Tuple(patterns) => {
                for pattern in patterns {
                    self.analyze_pattern_bindings(pattern, names)?;
                }
                Ok(())
            }
            // `for 1 in ...` 会落到 lower_pattern 的 unimplemented!。
            Pattern::Literal(_) => Err(ErrKind::Unsupported("literal pattern").into()),
            Pattern::Struct(_) | Pattern::Enum(_) | Pattern::Or(_) => {
                Err(ErrKind::Unsupported("struct/enum/or pattern in for loop").into())
            }
        }
    }

    /// 分析Break语句
    fn analyze_break_statement(&mut self, span: Span) -> Result<(), SemanticError> {
        if self.loop_depth == 0 {
            return Err(ErrKind::BreakOutsideLoop.with_span(span));
        }
        Ok(())
    }

    /// 分析Continue语句
    fn analyze_continue_statement(&mut self, span: Span) -> Result<(), SemanticError> {
        if self.loop_depth == 0 {
            return Err(ErrKind::ContinueOutsideLoop.with_span(span));
        }
        Ok(())
    }

    /// 分析Return语句
    fn analyze_return_statement(
        &mut self,
        return_stmt: &ReturnStatement,
        _span: Span,
    ) -> Result<(), SemanticError> {
        if let Some(expr) = &return_stmt.value {
            self.analyze_expression(expr)?;
        }
        Ok(())
    }

    /// 分析代码块
    fn analyze_block(&mut self, block: &BlockStatement) -> Result<(), SemanticError> {
        // 创建新的作用域
        self.symbol_table.enter_scope();

        // 分析块中的所有语句
        for stmt in &block.0 {
            // 块内嵌套函数声明 lowering/SSA 只有半套支持（函数名不进入语义/类型
            // 作用域），这里明确拒绝，避免降到 lowering 后才出现未定义变量。
            if matches!(&stmt.node, Statement::Item(ItemStatement::Function(_))) {
                self.symbol_table.leave_scope();
                return Err(ErrKind::Unsupported("nested function item").with_span(stmt.span));
            }
            self.analyze_statement(stmt)?;
        }

        // 恢复作用域
        self.symbol_table.leave_scope();

        Ok(())
    }

    /// 分析函数定义
    fn analyze_function_item(&mut self, func: &FunctionItem) -> Result<(), SemanticError> {
        // 函数体是新的控制流边界：外层循环的 break/continue 不能穿过函数。
        // lowering 会为每个函数建立空的 loop_contexts，语义层必须同步。
        let saved_loop_depth = self.loop_depth;
        self.loop_depth = 0;
        self.symbol_table.enter_scope();

        // 添加参数到环境（重复参数名编译期拒绝）
        let mut seen_params = std::collections::BTreeSet::new();
        for param in &func.params {
            if !seen_params.insert(param.name.as_str()) {
                self.symbol_table.leave_scope();
                self.loop_depth = saved_loop_depth;
                return Err(ErrKind::InvalidPattern(format!(
                    "parameter `{}` is bound more than once",
                    param.name
                ))
                .into());
            }
            self.symbol_table.insert(&param.name, ());
        }

        // 分析函数体
        let result = self.analyze_block(&func.body);

        // 恢复环境
        self.symbol_table.leave_scope();
        self.loop_depth = saved_loop_depth;

        result
    }

    fn analyze_struct_item(&mut self, _item: &StructItem) -> Result<(), SemanticError> {
        Ok(())
    }

    fn analyze_enum_item(&mut self, _item: &EnumItem) -> Result<(), SemanticError> {
        Ok(())
    }

    /// 分析表达式并推断类型
    fn analyze_expression(&mut self, expr: &ExpressionNode) -> Result<(), SemanticError> {
        let ret = match &expr.node {
            Expression::Identifier(ident) => self.anlyze_identifier_expression(ident),
            Expression::Binary(expr) => self.analyze_binary_expression(expr),
            Expression::Prefix(expr) => self.analyze_prefix_expression(expr),
            Expression::Call(expr) => self.analyze_call_expression(expr),
            Expression::Array(expr) => self.analyze_array_expression(expr),
            Expression::Map(expr) => self.analyze_map_expression(expr),
            Expression::Table(expr) => self.analyze_table_expression(expr),
            Expression::IndexGet(expr) => self.analyze_index_get_expression(expr),
            Expression::IndexSet(expr) => self.analyze_index_set_expression(expr),
            Expression::PropertyGet(expr) => self.analyze_property_get_expression(expr),
            Expression::PropertySet(expr) => self.analyze_property_set_expression(expr),
            Expression::Assign(expr) => self.analyze_assign_expression(expr),
            Expression::Slice(expr) => self.analyze_slice_expression(expr),
            Expression::Try(expr) => self.analyze_try_expression(expr),
            Expression::Await(expr) => self.analyze_await_expression(expr),
            Expression::CallMethod(expr) => self.analyze_call_method_expression(expr),
            Expression::Closure(expr) => self.analyze_closure_expression(expr),
            Expression::StructExpr(expr) => self.analyze_struct_expression(expr),
            Expression::Match(expr) => self.analyze_match_expression(expr),
            Expression::Path(path) => self.analyze_path_expression(path),
            Expression::Literal(_) | Expression::Environment(_) => Ok(()),
            // grammar 可解析但 lowering 没有实现：在编译期明确拒绝，避免
            // 落到 `unimplemented!` 变成 panic。
            Expression::Tuple(_) => Err(ErrKind::Unsupported("tuple expression").into()),
        };

        ret.map_err(|err| {
            if err.span.is_zero() {
                err.with_span(expr.span)
            } else {
                err
            }
        })
    }

    fn anlyze_identifier_expression(
        &mut self,
        ident: &IdentifierExpression,
    ) -> Result<(), SemanticError> {
        if self.symbol_table.lookup(ident.name()).is_none()
            && self.type_cx.get_function_def(ident.name()).is_none()
        {
            return Err(ErrKind::UndefinedVariable(ident.name().to_string()).into());
        }

        Ok(())
    }

    fn analyze_binary_expression(&mut self, expr: &BinaryExpression) -> Result<(), SemanticError> {
        // `as` / `::` 有 AST 但 lowering 没有实现；类型检查对 Any 会提前放行，
        // 必须在语义层先挡住，否则会落到 `unimplemented!`。
        if matches!(expr.op, BinOp::As | BinOp::Path) {
            return Err(ErrKind::Unsupported("binary operator (`as` / `::`)").into());
        }

        self.analyze_expression(&expr.lhs)?;
        self.analyze_expression(&expr.rhs)?;

        Ok(())
    }

    fn analyze_prefix_expression(&mut self, expr: &PrefixExpression) -> Result<(), SemanticError> {
        self.analyze_expression(&expr.rhs)?;

        Ok(())
    }

    fn analyze_call_expression(&mut self, expr: &CallExpression) -> Result<(), SemanticError> {
        if let Expression::Path(path) = &expr.func.node {
            let Some((_, _, variant)) = self.type_cx.resolve_variant_path(path) else {
                return Err(ErrKind::UnknownVariant(path_text(path)).into());
            };
            let VariantFieldTypes::Tuple(types) = &variant.fields else {
                return Err(ErrKind::InvalidPattern(format!(
                    "enum variant `{}` is not a tuple variant",
                    variant.name
                ))
                .into());
            };
            if types.len() != expr.args.len() {
                return Err(ErrKind::InvalidPattern(format!(
                    "enum variant `{}` expects {} arguments, got {}",
                    variant.name,
                    types.len(),
                    expr.args.len()
                ))
                .into());
            }
            for arg in &expr.args {
                self.analyze_expression(arg)?;
            }
            return Ok(());
        }

        self.analyze_expression(&expr.func)?;

        for arg in expr.args.iter() {
            self.analyze_expression(arg)?;
        }

        Ok(())
    }

    fn analyze_path_expression(&mut self, path: &PathExpression) -> Result<(), SemanticError> {
        match self.type_cx.resolve_variant_path(path) {
            Some((_, _, variant)) => match &variant.fields {
                VariantFieldTypes::Unit => Ok(()),
                _ => Err(ErrKind::InvalidPattern(format!(
                    "enum variant `{}` requires fields",
                    variant.name
                ))
                .into()),
            },
            None => {
                if path.0.len() == 2 {
                    Err(ErrKind::UnknownVariant(path_text(path)).into())
                } else {
                    Err(ErrKind::Unsupported("path expression").into())
                }
            }
        }
    }

    fn analyze_match_expression(&mut self, expr: &MatchExpression) -> Result<(), SemanticError> {
        self.analyze_expression(&expr.scrutinee)?;

        for arm in &expr.arms {
            let bindings = self
                .collect_pattern_bindings(&arm.pattern)
                .map_err(|err| err.with_span(arm.span))?;
            self.symbol_table.enter_scope();
            for name in bindings {
                self.symbol_table.insert(name, ());
            }
            let result = (|| -> Result<(), SemanticError> {
                if let Some(guard) = &arm.guard {
                    self.analyze_expression(guard)?;
                }
                match &arm.body {
                    MatchArmBody::Expression(expression) => self.analyze_expression(expression),
                    MatchArmBody::Block(block) => self.analyze_block(block),
                }
            })();
            self.symbol_table.leave_scope();
            result?;
        }

        Ok(())
    }

    fn collect_pattern_bindings(
        &self,
        pattern: &Pattern,
    ) -> Result<std::collections::BTreeSet<String>, SemanticError> {
        let mut names = std::collections::BTreeSet::new();
        self.collect_pattern_bindings_into(pattern, &mut names)
            .map_err(SemanticError::from)?;
        Ok(names)
    }

    fn collect_pattern_bindings_into(
        &self,
        pattern: &Pattern,
        names: &mut std::collections::BTreeSet<String>,
    ) -> Result<(), ErrKind> {
        let merge = |pattern: &Pattern,
                     names: &mut std::collections::BTreeSet<String>|
         -> Result<(), ErrKind> {
            let nested = self
                .collect_pattern_bindings(pattern)
                .map_err(|err| err.kind)?;
            for name in nested {
                if !names.insert(name.clone()) {
                    return Err(ErrKind::InvalidPattern(format!(
                        "identifier `{name}` is bound more than once in this pattern"
                    )));
                }
            }
            Ok(())
        };

        match pattern {
            Pattern::Wildcard | Pattern::Literal(_) => Ok(()),
            Pattern::Identifier(ident) => {
                if !names.insert(ident.name().to_string()) {
                    return Err(ErrKind::InvalidPattern(format!(
                        "identifier `{}` is bound more than once in this pattern",
                        ident.name()
                    )));
                }
                Ok(())
            }
            Pattern::Tuple(items) => {
                for item in items {
                    merge(item, names)?;
                }
                Ok(())
            }
            Pattern::Struct(pattern) => {
                let Some(TypeDef::Struct(def)) = self.type_cx.get_type_def(&pattern.name) else {
                    return Err(ErrKind::UndefinedType(pattern.name.clone()));
                };
                let mut seen = std::collections::BTreeSet::new();
                for field in &pattern.fields {
                    if !seen.insert(field.name.as_str()) {
                        return Err(ErrKind::InvalidPattern(format!(
                            "field `{}` is mentioned more than once in pattern",
                            field.name
                        )));
                    }
                    if !def.fields.contains_key(&field.name) {
                        return Err(ErrKind::InvalidPattern(format!(
                            "struct `{}` has no field `{}`",
                            def.name, field.name
                        )));
                    }
                    merge(&field.pattern, names)?;
                }
                if !pattern.rest {
                    for field_name in def.fields.keys() {
                        if !seen.contains(field_name.as_str()) {
                            return Err(ErrKind::InvalidPattern(format!(
                                "pattern does not mention field `{field_name}`; use `..` to ignore remaining fields"
                            )));
                        }
                    }
                }
                Ok(())
            }
            Pattern::Enum(pattern) => {
                let Some((_, _, variant)) = self.type_cx.resolve_variant_path(&pattern.path) else {
                    return Err(ErrKind::UnknownVariant(path_text(&pattern.path)));
                };
                match (&pattern.fields, &variant.fields) {
                    (PatternFields::Unit, VariantFieldTypes::Unit) => Ok(()),
                    (PatternFields::Tuple(items), VariantFieldTypes::Tuple(types)) => {
                        if items.len() != types.len() {
                            return Err(ErrKind::InvalidPattern(format!(
                                "variant `{}` expects {} fields, pattern has {}",
                                variant.name,
                                types.len(),
                                items.len()
                            )));
                        }
                        for item in items {
                            merge(item, names)?;
                        }
                        Ok(())
                    }
                    (PatternFields::Struct { fields, rest }, VariantFieldTypes::Struct(types)) => {
                        let type_names: std::collections::BTreeSet<&str> =
                            types.iter().map(|(name, _)| name.as_str()).collect();
                        let mut seen = std::collections::BTreeSet::new();
                        for field in fields {
                            if !seen.insert(field.name.as_str()) {
                                return Err(ErrKind::InvalidPattern(format!(
                                    "field `{}` is mentioned more than once in pattern",
                                    field.name
                                )));
                            }
                            if !type_names.contains(field.name.as_str()) {
                                return Err(ErrKind::InvalidPattern(format!(
                                    "variant `{}` has no field `{}`",
                                    variant.name, field.name
                                )));
                            }
                            merge(&field.pattern, names)?;
                        }
                        if !rest && seen.len() != type_names.len() {
                            return Err(ErrKind::InvalidPattern(
                                "pattern does not mention all fields; use `..` to ignore remaining fields"
                                    .into(),
                            ));
                        }
                        Ok(())
                    }
                    _ => Err(ErrKind::InvalidPattern(format!(
                        "pattern shape does not match enum variant `{}`",
                        variant.name
                    ))),
                }
            }
            Pattern::Or(alternatives) => {
                let Some(first) = alternatives.first() else {
                    return Err(ErrKind::InvalidPattern("empty or-pattern".into()));
                };
                let expected = self
                    .collect_pattern_bindings(first)
                    .map_err(|err| err.kind)?;
                for alternative in &alternatives[1..] {
                    let found = self
                        .collect_pattern_bindings(alternative)
                        .map_err(|err| err.kind)?;
                    if found != expected {
                        return Err(ErrKind::InvalidPattern(
                            "all or-pattern alternatives must bind the same names".into(),
                        ));
                    }
                }
                for name in expected {
                    if !names.insert(name.clone()) {
                        return Err(ErrKind::InvalidPattern(format!(
                            "identifier `{name}` is bound more than once in this pattern"
                        )));
                    }
                }
                Ok(())
            }
        }
    }

    fn analyze_array_expression(&mut self, expr: &ArrayExpression) -> Result<(), SemanticError> {
        // 为每个元素创建临时变量并分析类型
        for elem in expr.0.iter() {
            self.analyze_expression(elem)?;
        }

        Ok(())
    }

    fn analyze_table_expression(&mut self, expr: &TableExpression) -> Result<(), SemanticError> {
        for entry in &expr.entries {
            match entry {
                TableEntry::Positional(value) => self.analyze_expression(value)?,
                TableEntry::KeyValue { key, value } => {
                    self.analyze_expression(key)?;
                    self.analyze_expression(value)?;
                }
            }
        }
        Ok(())
    }

    fn analyze_map_expression(&mut self, expr: &MapExpression) -> Result<(), SemanticError> {
        for (key, value) in expr.0.iter() {
            self.analyze_expression(key)?;
            self.analyze_expression(value)?;
        }

        Ok(())
    }

    fn analyze_index_get_expression(
        &mut self,
        expr: &IndexGetExpression,
    ) -> Result<(), SemanticError> {
        self.analyze_expression(&expr.object)?;
        self.analyze_expression(&expr.index)?;

        Ok(())
    }

    fn analyze_index_set_expression(
        &mut self,
        expr: &IndexSetExpression,
    ) -> Result<(), SemanticError> {
        self.analyze_expression(&expr.object)?;
        self.analyze_expression(&expr.index)?;
        self.analyze_expression(&expr.value)?;

        Ok(())
    }

    fn analyze_property_get_expression(
        &mut self,
        expr: &PropertyGetExpression,
    ) -> Result<(), SemanticError> {
        self.analyze_expression(&expr.object)?;
        Ok(())
    }

    fn analyze_property_set_expression(
        &mut self,
        expr: &PropertySetExpression,
    ) -> Result<(), SemanticError> {
        self.analyze_expression(&expr.object)?;
        self.analyze_expression(&expr.value)?;

        Ok(())
    }

    fn analyze_assign_expression(&mut self, expr: &AssignExpression) -> Result<(), SemanticError> {
        // 普通 `=` 只支持标识符目标（属性/索引赋值在 parser 里已降成
        // PropertySet/IndexSet）。复合赋值支持标识符、属性、索引三种 lvalue，
        // 由 lowering 一次求值后写回；其他目标在编译期拒绝。
        match (&expr.object.node, expr.op) {
            (Expression::Identifier(_), _) => {}
            (Expression::PropertyGet(_) | Expression::IndexGet(_), Some(_)) => {}
            (Expression::PropertyGet(_) | Expression::IndexGet(_), None) => {
                return Err(ErrKind::Unsupported("non-identifier assignment target").into());
            }
            _ => {
                return Err(ErrKind::Unsupported("non-identifier assignment target").into());
            }
        }

        self.analyze_expression(&expr.object)?;
        self.analyze_expression(&expr.value)?;

        Ok(())
    }

    fn analyze_range_expression(&mut self, expr: &RangeExpression) -> Result<(), SemanticError> {
        if let Some(ref begin_expr) = expr.begin {
            self.analyze_expression(begin_expr)?;
        }

        if let Some(ref end_expr) = expr.end {
            self.analyze_expression(end_expr)?
        }

        Ok(())
    }

    fn analyze_slice_expression(&mut self, expr: &SliceExpression) -> Result<(), SemanticError> {
        self.analyze_expression(&expr.object)?;
        self.analyze_range_expression(&expr.range.node)?;

        Ok(())
    }

    fn analyze_try_expression(&mut self, expr: &ExpressionNode) -> Result<(), SemanticError> {
        self.analyze_expression(expr)?;
        // `?` 在 lowering 里没有实现，原先会落到 `unimplemented!` 直接 panic。
        Err(ErrKind::Unsupported("try operator (`?`)").with_span(expr.span))
    }

    fn analyze_await_expression(&mut self, expr: &ExpressionNode) -> Result<(), SemanticError> {
        self.analyze_expression(expr)?;

        Ok(())
    }

    fn analyze_call_method_expression(
        &mut self,
        expr: &CallMethodExpression,
    ) -> Result<(), SemanticError> {
        self.analyze_expression(&expr.object)?;

        // 分析方法参数
        for arg in &expr.args {
            self.analyze_expression(arg)?;
        }

        // 方法名必须在编译期就解析成内建方法 id：运行期只按 id 取函数指针，
        // 名字匹配完全消失，所以这里解析不到就直接报编译错误。
        //
        // 宿主注册的对象也可以提供方法：环境里登记了这些方法名，它们同样
        // 是合法的（运行期再按接收者实际有没有这个方法来分派）。
        if crate::runtime::vm::builtin::builtin_method(&expr.method).is_none()
            && !self.host_method_names.contains(&expr.method)
        {
            let span = expr
                .args
                .last()
                .map(|arg| arg.span())
                .unwrap_or_else(|| expr.object.span());
            let available = crate::runtime::vm::builtin::builtin_method_names()
                .collect::<Vec<_>>()
                .join(", ");
            return Err(ErrKind::UnknownMethod(format!(
                "{} (available: {available})",
                expr.method
            ))
            .with_span(span));
        }

        Ok(())
    }

    /// 闭包体此前完全不分析，里面的未定义标识符会一路走到 lowering 的
    /// `panic!("Undefined identifier")`；这里给参数开一个独立作用域再递归。
    fn analyze_closure_expression(
        &mut self,
        closure: &ClosureExpression,
    ) -> Result<(), SemanticError> {
        // 闭包也是新的控制流边界；外层循环的 loop_depth 不能泄漏进来。
        let saved_loop_depth = self.loop_depth;
        self.loop_depth = 0;
        self.symbol_table.enter_scope();
        let mut seen_params = std::collections::BTreeSet::new();
        for param in &closure.params {
            if !seen_params.insert(param.name.as_str()) {
                self.symbol_table.leave_scope();
                self.loop_depth = saved_loop_depth;
                return Err(ErrKind::InvalidPattern(format!(
                    "parameter `{}` is bound more than once",
                    param.name
                ))
                .into());
            }
            self.symbol_table.insert(&param.name, ());
        }
        let result = self.analyze_block(&closure.body);
        self.symbol_table.leave_scope();
        self.loop_depth = saved_loop_depth;
        result
    }

    fn analyze_struct_expression(&mut self, expr: &StructExpression) -> Result<(), SemanticError> {
        let field_names: std::collections::BTreeSet<String> =
            if let Some((_, def)) = self.type_cx.resolve_struct_path(&expr.path) {
                def.fields.keys().cloned().collect()
            } else if let Some((_, _, variant)) = self.type_cx.resolve_variant_path(&expr.path) {
                match &variant.fields {
                    VariantFieldTypes::Struct(fields) => {
                        fields.iter().map(|(name, _)| name.clone()).collect()
                    }
                    _ => {
                        return Err(ErrKind::InvalidPattern(format!(
                            "enum variant `{}` is not a struct variant",
                            variant.name
                        ))
                        .into());
                    }
                }
            } else {
                return Err(ErrKind::UndefinedType(path_text(&expr.path)).into());
            };

        let mut seen = std::collections::BTreeSet::new();
        for field in &expr.fields {
            if !seen.insert(field.name.node()) {
                return Err(ErrKind::InvalidPattern("duplicate struct field".into())
                    .with_span(field.name.span()));
            }
            if !field_names.contains(field.name.node()) {
                return Err(ErrKind::InvalidPattern(format!(
                    "unknown field `{}`",
                    field.name.node()
                ))
                .with_span(field.name.span()));
            }
            self.analyze_expression(&field.value)?;
        }
        Ok(())
    }
}

fn path_text(path: &PathExpression) -> String {
    path.0
        .iter()
        .map(|segment| match segment {
            PathSeg::Name(name) => name.clone(),
            PathSeg::Super => "super".to_string(),
            PathSeg::Self_ => "self".to_string(),
            PathSeg::Crate => "crate".to_string(),
        })
        .collect::<Vec<_>>()
        .join("::")
}
