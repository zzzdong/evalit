use std::collections::{BTreeMap, BTreeSet};

use crate::{Environment, compiler::symbol::SymbolTable};

use super::ast::syntax::*;

#[derive(Debug, Clone)]
pub struct TypeError {
    pub span: Span,
    pub kind: ErrKind,
}

impl TypeError {
    pub fn new(span: Span, kind: ErrKind) -> TypeError {
        TypeError { span, kind }
    }

    pub fn with_span(mut self, span: Span) -> Self {
        if !span.is_zero() {
            self.span = span;
        }
        self
    }
}

impl std::fmt::Display for ErrKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ErrKind::Message(message) => write!(f, "{message}"),
            ErrKind::UnresovledType(name) => write!(f, "unresolved type `{name}`"),
            ErrKind::DuplicateName(name) => write!(f, "duplicate name `{name}`"),
            ErrKind::TypeMismatch { expected, actual } => {
                write!(f, "type mismatch: expected {expected:?}, got {actual:?}")
            }
            ErrKind::NonExhaustiveMatch(detail) => write!(f, "non-exhaustive match: {detail}"),
        }
    }
}

impl std::fmt::Display for TypeError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.kind)
    }
}

impl From<ErrKind> for TypeError {
    fn from(value: ErrKind) -> Self {
        TypeError {
            span: Span::new(0, 0),
            kind: value,
        }
    }
}

#[derive(Debug, Clone)]
pub enum ErrKind {
    Message(String),
    UnresovledType(String),
    DuplicateName(String),
    TypeMismatch { expected: Type, actual: Type },
    NonExhaustiveMatch(String),
}

impl ErrKind {
    pub fn with_span(self, span: Span) -> TypeError {
        TypeError { span, kind: self }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct TypeId(usize);

#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub enum Type {
    Boolean,
    Byte,
    Integer,
    Float,
    Char,
    String,
    Array,
    Tuple,
    Range,
    Enum(TypeId),
    Struct(TypeId),
    Function(Box<FunctionDef>),
    /// `null` 字面量；可赋给 `any` 或作为结构体/枚举引用字段的空值，
    /// 不能赋给 `int`/`string` 等具体类型，也不参与数值/字符串运算。
    Null,
    Any,
    #[default]
    Unknown,
}

impl Type {
    pub fn is_numeric(&self) -> bool {
        matches!(self, Type::Byte | Type::Integer | Type::Float)
    }

    pub fn is_string(&self) -> bool {
        matches!(self, Type::String)
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum TypeDef {
    Struct(StructDef),
    Enum(EnumDef),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FunctionDef {
    pub name: String,
    pub params: Vec<(String, Option<Type>)>,
    pub return_type: Option<Type>,
}

#[derive(Debug, Clone, PartialEq)]
pub enum VariantFieldTypes {
    Unit,
    Tuple(Vec<Type>),
    Struct(Vec<(String, Type)>),
}

#[derive(Debug, Clone, PartialEq)]
pub struct EnumVariantDef {
    pub name: String,
    pub fields: VariantFieldTypes,
}

#[derive(Debug, Clone, PartialEq)]
pub struct EnumDef {
    pub name: String,
    pub variants: Vec<EnumVariantDef>,
}

impl EnumDef {
    pub fn variant(&self, name: &str) -> Option<&EnumVariantDef> {
        self.variants.iter().find(|variant| variant.name == name)
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct StructDef {
    pub name: String,
    pub fields: BTreeMap<String, Type>,
}

#[derive(Debug, Clone)]
pub struct TypeContext {
    type_defs: BTreeMap<TypeId, TypeDef>,
    name_to_id: BTreeMap<String, TypeId>,

    // 迭代顺序会影响函数声明顺序、FunctionId 与指令布局，必须有序。
    functions: BTreeMap<String, Box<FunctionDef>>,

    next_id: usize,
}

impl TypeContext {
    pub fn new() -> Self {
        Self {
            type_defs: BTreeMap::new(),
            name_to_id: BTreeMap::new(),
            functions: BTreeMap::new(),
            next_id: 0,
        }
    }

    pub fn functions(&self) -> impl Iterator<Item = &FunctionDef> {
        self.functions.values().map(|func| &**func)
    }

    pub fn get_type_id(&self, name: &str) -> Option<TypeId> {
        self.name_to_id.get(name).copied()
    }

    pub fn get_type_def(&self, name: &str) -> Option<&TypeDef> {
        match self.name_to_id.get(name) {
            Some(id) => self.type_defs.get(id),
            None => None,
        }
    }

    pub fn get_function_def(&self, name: &str) -> Option<&FunctionDef> {
        self.functions.get(name).map(|v| &**v)
    }

    pub fn get_struct_def(&self, id: TypeId) -> Option<&StructDef> {
        match self.type_defs.get(&id) {
            Some(TypeDef::Struct(def)) => Some(def),
            _ => None,
        }
    }

    pub fn get_enum_def(&self, id: TypeId) -> Option<&EnumDef> {
        match self.type_defs.get(&id) {
            Some(TypeDef::Enum(def)) => Some(def),
            _ => None,
        }
    }

    /// 解析单段路径（结构体名）。
    pub fn resolve_struct_path<'a>(
        &'a self,
        path: &PathExpression,
    ) -> Option<(TypeId, &'a StructDef)> {
        let [PathSeg::Name(name)] = path.0.as_slice() else {
            return None;
        };
        let id = *self.name_to_id.get(name)?;
        match self.type_defs.get(&id) {
            Some(TypeDef::Struct(def)) => Some((id, def)),
            _ => None,
        }
    }

    /// 解析两段路径 `Enum::Variant`。
    pub fn resolve_variant_path<'a>(
        &'a self,
        path: &PathExpression,
    ) -> Option<(TypeId, &'a EnumDef, &'a EnumVariantDef)> {
        let [PathSeg::Name(enum_name), PathSeg::Name(variant_name)] = path.0.as_slice() else {
            return None;
        };
        let id = *self.name_to_id.get(enum_name)?;
        let TypeDef::Enum(def) = self.type_defs.get(&id)? else {
            return None;
        };
        Some((id, def, def.variant(variant_name)?))
    }

    pub fn check_type_def(&mut self, stmts: &[StatementNode]) -> Result<(), TypeError> {
        // round 1, decl types
        for stmt in stmts {
            match &stmt.node {
                Statement::Item(ItemStatement::Struct(StructItem { name, .. })) => {
                    self.decl_type(
                        name.clone(),
                        TypeDef::Struct(StructDef {
                            name: name.clone(),
                            fields: BTreeMap::new(),
                        }),
                    )
                    .map_err(|err| err.with_span(stmt.span))?;
                }
                Statement::Item(ItemStatement::Enum(item)) => {
                    self.decl_type(
                        item.name.clone(),
                        TypeDef::Enum(EnumDef {
                            name: item.name.clone(),
                            variants: Vec::new(),
                        }),
                    )
                    .map_err(|err| err.with_span(stmt.span()))?;
                }
                _ => {}
            }
        }

        // round 2, resolve types
        for stmt in stmts {
            match &stmt.node {
                Statement::Item(ItemStatement::Function(func)) => {
                    self.check_function_item(func)
                        .map_err(|err| err.with_span(stmt.span()))?;
                }
                Statement::Item(ItemStatement::Struct(item)) => {
                    self.check_struct_item(item)?;
                }
                Statement::Item(ItemStatement::Enum(item)) => {
                    self.check_enum_item(item)?;
                }
                _ => {
                    continue;
                }
            }
        }

        Ok(())
    }

    fn check_function_item(&mut self, item: &FunctionItem) -> Result<(), TypeError> {
        let FunctionItem {
            name,
            params,
            return_ty,
            ..
        } = item;

        let mut func = FunctionDef {
            name: name.clone(),
            params: Vec::new(),
            return_type: return_ty
                .as_ref()
                .map(|ty| self.resolve_type(ty))
                .transpose()?,
        };

        let mut seen_params = BTreeSet::new();
        for param in params {
            if !seen_params.insert(param.name.as_str()) {
                return Err(ErrKind::DuplicateName(param.name.clone()).into());
            }
            let param_type = param
                .ty
                .as_ref()
                .map(|ty| self.resolve_type(ty))
                .transpose()?;
            func.params.push((param.name.clone(), param_type));
        }

        if self.functions.contains_key(name) {
            return Err(ErrKind::DuplicateName(name.clone()).into());
        }
        self.functions.insert(name.clone(), Box::new(func));

        Ok(())
    }

    fn check_struct_item(&mut self, item: &StructItem) -> Result<TypeId, TypeError> {
        let StructItem { name, fields } = item;

        let type_id = self.name_to_id.get(name).unwrap();

        let mut resolved = BTreeMap::new();
        for field in fields {
            let ty = self.resolve_type(&field.ty)?;
            if resolved.insert(field.name.clone(), ty).is_some() {
                return Err(ErrKind::DuplicateName(field.name.clone()).into());
            }
        }

        match self.type_defs.get_mut(type_id) {
            Some(TypeDef::Struct(struct_def)) => {
                // update the struct definition
                struct_def.fields = resolved;
            }
            _ => {
                return Err(ErrKind::Message(format!("Type {} is not a struct", name)).into());
            }
        }

        Ok(*type_id)
    }

    fn check_enum_item(&mut self, item: &EnumItem) -> Result<TypeId, TypeError> {
        let EnumItem { name, variants } = item;

        let type_id = self.name_to_id.get(name).unwrap();

        let mut enum_variants = Vec::new();
        let mut seen_variants = BTreeSet::new();

        for variant in variants {
            let EnumVariant { name, fields } = variant;
            if !seen_variants.insert(name.clone()) {
                return Err(ErrKind::DuplicateName(name.clone()).into());
            }

            let fields = match fields {
                VariantFields::Unit => VariantFieldTypes::Unit,
                VariantFields::Tuple(types) => {
                    let types = types
                        .iter()
                        .map(|ty| self.resolve_type(ty))
                        .collect::<Result<Vec<_>, TypeError>>()?;
                    VariantFieldTypes::Tuple(types)
                }
                VariantFields::Struct(fields) => {
                    let mut resolved = Vec::new();
                    let mut seen_fields = BTreeSet::new();
                    for field in fields {
                        if !seen_fields.insert(field.name.clone()) {
                            return Err(ErrKind::DuplicateName(field.name.clone()).into());
                        }
                        let ty = self.resolve_type(&field.ty)?;
                        resolved.push((field.name.clone(), ty));
                    }
                    VariantFieldTypes::Struct(resolved)
                }
            };

            enum_variants.push(EnumVariantDef {
                name: name.to_string(),
                fields,
            });
        }

        match self.type_defs.get_mut(type_id) {
            Some(TypeDef::Enum(enum_def)) => {
                // update the enum definition
                enum_def.variants = enum_variants;
            }
            _ => {
                return Err(ErrKind::Message(format!("Type {} is not an enum", name)).into());
            }
        }

        Ok(*type_id)
    }

    fn decl_type(&mut self, name: String, ty: TypeDef) -> Result<TypeId, TypeError> {
        if self.name_to_id.contains_key(&name) {
            return Err(ErrKind::DuplicateName(name).into());
        }

        let id = self.next_id();
        self.type_defs.insert(id, ty);
        self.name_to_id.insert(name, id);

        Ok(id)
    }

    fn next_id(&mut self) -> TypeId {
        let id = self.next_id;
        self.next_id += 1;
        TypeId(id)
    }

    /// Try to analyze type expressions when possible, otherwise return Type::Unknown.
    fn try_resolve_type(&self, type_expr: &TypeExpression) -> Type {
        match type_expr {
            TypeExpression::Any | TypeExpression::Null => Type::Any,
            TypeExpression::Boolean => Type::Boolean,
            TypeExpression::Byte => Type::Byte,
            TypeExpression::Integer => Type::Integer,
            TypeExpression::Float => Type::Float,
            TypeExpression::Char => Type::Char,
            TypeExpression::String => Type::String,
            TypeExpression::Array(_) => Type::Array,
            TypeExpression::Tuple(_) => Type::Tuple,
            TypeExpression::UserDefined(name) => match self.name_to_id.get(name).cloned() {
                Some(id) => match self.type_defs.get(&id) {
                    Some(TypeDef::Struct(_)) => Type::Struct(id),
                    Some(TypeDef::Enum(_)) => Type::Enum(id),
                    _ => panic!("Invalid type"),
                },
                None => Type::Unknown,
            },
        }
    }

    pub fn resolve_type(&self, type_expr: &TypeExpression) -> Result<Type, TypeError> {
        match self.try_resolve_type(type_expr) {
            Type::Unknown => Err(ErrKind::UnresovledType(format!("{:?}", type_expr)).into()),
            ty => Ok(ty),
        }
    }
}

/// 静态属性访问位置：`(receiver.span.start, receiver.span.end, property)`。
/// 与 lowering 的解析键一致（同一属性表达式的接收者 span 唯一）。
pub type PropertyAccessKey = (usize, usize, String);

/// 静态解析出的脚本 struct 字段访问位置。
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ResolvedProperty {
    pub struct_name: String,
    pub slot: usize,
}

pub struct TypeChecker<'a> {
    type_cx: &'a TypeContext,
    current_function_return_type: Option<Type>,
    symbols: SymbolTable<Type>,
    /// 已知接收者为具体 `Type::Struct` 的属性访问 → `(struct 名, 字段槽)`；
    /// lowering 据此发射 `FieldGet/FieldSet`，`Any` 接收者仍走 `PropGet/PropSet`。
    property_resolutions: BTreeMap<PropertyAccessKey, ResolvedProperty>,
}

impl<'a> TypeChecker<'a> {
    pub fn new(type_cx: &'a TypeContext) -> Self {
        TypeChecker {
            type_cx,
            current_function_return_type: None,
            symbols: SymbolTable::new(),
            property_resolutions: BTreeMap::new(),
        }
    }

    /// 取出静态属性解析结果，交给 AST lowering。
    pub fn take_property_resolutions(&mut self) -> BTreeMap<PropertyAccessKey, ResolvedProperty> {
        std::mem::take(&mut self.property_resolutions)
    }

    fn record_property_resolution(
        &mut self,
        receiver_span: Span,
        property: &str,
        def: &StructDef,
        slot: usize,
    ) {
        self.property_resolutions.insert(
            (receiver_span.start, receiver_span.end, property.to_string()),
            ResolvedProperty {
                struct_name: def.name.clone(),
                slot,
            },
        );
    }

    pub fn check_program(&mut self, program: &Program, env: &Environment) -> Result<(), TypeError> {
        // all env is any
        for name in env.keys() {
            self.symbols.insert(name.to_string(), Type::Any);
        }
        // insert function type
        for func in self.type_cx.functions.values() {
            self.symbols
                .insert(func.name.clone(), Type::Function(func.clone()));
        }

        for item in &program.stmts {
            self.check_statement(item)?;
        }
        Ok(())
    }

    fn check_statement(&mut self, stmt: &StatementNode) -> Result<(), TypeError> {
        match &stmt.node {
            Statement::Let(let_stmt) => self.check_let_statement(let_stmt),
            Statement::If(if_stmt) => self.check_if_statement(if_stmt),
            Statement::While(while_stmt) => self.check_while_statement(while_stmt),
            Statement::Repeat(repeat_stmt) => self.check_repeat_statement(repeat_stmt),
            Statement::For(for_stmt) => self.check_for_statement(for_stmt),
            Statement::Loop(loop_stmt) => self.check_loop_statement(loop_stmt),
            Statement::Return(return_stmt) => self.check_return_statement(return_stmt),
            Statement::Expression(expr) => self.check_expression(expr).map(|_| ()),
            Statement::Empty => Ok(()),
            Statement::Break => Ok(()),
            Statement::Continue => Ok(()),
            Statement::Item(item_stmt) => self.check_item_statement(item_stmt),
        }
    }

    // 新增方法：检查块语句
    fn check_block_statement(&mut self, block: &BlockStatement) -> Result<(), TypeError> {
        self.symbols.enter_scope();

        for stmt in &block.0 {
            if matches!(&stmt.node, Statement::Item(ItemStatement::Function(_))) {
                self.symbols.leave_scope();
                return Err(
                    ErrKind::Message("nested function item is not supported".into())
                        .with_span(stmt.span),
                );
            }
            self.check_statement(stmt)?;
        }

        self.symbols.leave_scope();
        Ok(())
    }

    // 新增方法：检查条件语句
    fn check_if_statement(&mut self, if_stmt: &IfStatement) -> Result<(), TypeError> {
        let condition_type = self.check_expression(&if_stmt.condition)?;

        if !matches!(condition_type, Type::Boolean | Type::Any | Type::Null) {
            return Err(ErrKind::TypeMismatch {
                expected: Type::Boolean,
                actual: condition_type,
            }
            .with_span(if_stmt.condition.span));
        }

        self.check_block_statement(&if_stmt.then_branch)?;
        if let Some(else_branch) = &if_stmt.else_branch {
            self.check_block_statement(else_branch)?;
        }
        Ok(())
    }

    // 新增方法：检查循环语句
    fn check_while_statement(&mut self, while_stmt: &WhileStatement) -> Result<(), TypeError> {
        let condition_type = self.check_expression(&while_stmt.condition)?;

        if !matches!(condition_type, Type::Boolean | Type::Any | Type::Null) {
            return Err(ErrKind::TypeMismatch {
                expected: Type::Boolean,
                actual: condition_type,
            }
            .with_span(while_stmt.condition.span));
        }

        self.check_block_statement(&while_stmt.body)?;
        Ok(())
    }

    fn check_repeat_statement(&mut self, repeat_stmt: &RepeatStatement) -> Result<(), TypeError> {
        self.check_block_statement(&repeat_stmt.body)?;
        let condition_type = self.check_expression(&repeat_stmt.condition)?;

        if !matches!(condition_type, Type::Boolean | Type::Any | Type::Null) {
            return Err(ErrKind::TypeMismatch {
                expected: Type::Boolean,
                actual: condition_type,
            }
            .with_span(repeat_stmt.condition.span));
        }

        Ok(())
    }

    // 新增方法：检查 for 循环语句
    fn check_for_statement(&mut self, for_stmt: &ForStatement) -> Result<(), TypeError> {
        self.check_expression(&for_stmt.iterable)?;
        // 循环变量只属于 for 语句作用域，不能泄漏到循环之后（与 semantic/lowering 一致）。
        self.symbols.enter_scope();
        self.check_pattern(&for_stmt.pat)?;
        let result = self.check_block_statement(&for_stmt.body);
        self.symbols.leave_scope();
        result
    }

    fn check_pattern(&mut self, pattern: &Pattern) -> Result<(), TypeError> {
        let mut names = BTreeSet::new();
        self.check_pattern_into(pattern, &mut names)
    }

    fn check_pattern_into(
        &mut self,
        pattern: &Pattern,
        names: &mut BTreeSet<String>,
    ) -> Result<(), TypeError> {
        match pattern {
            Pattern::Identifier(identifier) => {
                if !names.insert(identifier.name().to_string()) {
                    return Err(ErrKind::DuplicateName(identifier.name().to_string()).into());
                }
                self.symbols.insert(identifier.name(), Type::Any);
                Ok(())
            }
            Pattern::Tuple(tuple) => {
                for pattern in tuple {
                    self.check_pattern_into(pattern, names)?;
                }
                Ok(())
            }
            Pattern::Wildcard => Ok(()),
            Pattern::Literal(_literal) => Ok(()),
            Pattern::Struct(_) | Pattern::Enum(_) | Pattern::Or(_) => Err(ErrKind::Message(
                "only binding/tuple patterns are supported in for loops".into(),
            )
            .with_span(Span::new(0, 0))),
        }
    }

    // 新增方法：检查无限循环语句
    fn check_loop_statement(&mut self, loop_stmt: &LoopStatement) -> Result<(), TypeError> {
        self.check_block_statement(&loop_stmt.body)?;
        Ok(())
    }

    // 新增方法：检查返回语句
    fn check_return_statement(&mut self, return_stmt: &ReturnStatement) -> Result<(), TypeError> {
        if let Some(expr) = &return_stmt.value {
            let return_ty = self.check_expression(expr)?;

            if let Some(expected_ty) = &self.current_function_return_type
                && !Self::field_type_compatible(expected_ty, &return_ty)
            {
                return Err(ErrKind::TypeMismatch {
                    expected: expected_ty.clone(),
                    actual: return_ty,
                }
                .with_span(expr.span()));
            }
        }
        Ok(())
    }

    // 新增方法：检查项语句
    fn check_item_statement(&mut self, item_stmt: &ItemStatement) -> Result<(), TypeError> {
        if let ItemStatement::Function(func) = item_stmt {
            self.check_function_item(func)?;
        }

        Ok(())
    }

    fn check_function_item(&mut self, func_item: &FunctionItem) -> Result<(), TypeError> {
        // new scope
        let old_return_type = self.current_function_return_type.clone();
        self.symbols.enter_scope();

        let mut seen_params = BTreeSet::new();
        for param in &func_item.params {
            if !seen_params.insert(param.name.as_str()) {
                self.symbols.leave_scope();
                self.current_function_return_type = old_return_type;
                return Err(ErrKind::DuplicateName(param.name.clone()).into());
            }
            let param_type = match param.ty.as_ref() {
                Some(ty) => self.type_cx.resolve_type(ty)?,
                None => Type::Any,
            };

            self.symbols.insert(param.name.clone(), param_type);
        }

        self.current_function_return_type = func_item
            .return_ty
            .as_ref()
            .map(|ty| self.type_cx.resolve_type(ty))
            .transpose()?;

        self.check_block_statement(&func_item.body)?;

        // restore
        self.symbols.leave_scope();
        self.current_function_return_type = old_return_type;

        Ok(())
    }

    fn check_let_statement(&mut self, let_stmt: &LetStatement) -> Result<(), TypeError> {
        let decl_ty = let_stmt
            .ty
            .as_ref()
            .map(|ty| self.type_cx.resolve_type(ty))
            .transpose()?;

        let value_ty = let_stmt
            .value
            .as_ref()
            .map(|expr| self.check_expression(expr))
            .transpose()?;

        let ty = match (decl_ty, value_ty) {
            (Some(decl_ty), Some(value_ty)) => {
                if !Self::field_type_compatible(&decl_ty, &value_ty) {
                    return Err(ErrKind::TypeMismatch {
                        expected: decl_ty,
                        actual: value_ty,
                    }
                    .with_span(let_stmt.value.as_ref().unwrap().span));
                }
                decl_ty
            }
            // 未标注 `let x = null;` 保持历史语义：推断为动态 Any（之后可重新赋值）。
            (None, Some(Type::Null)) => Type::Any,
            (Some(decl_ty), None) => decl_ty,
            (None, Some(value_ty)) => value_ty,
            (None, None) => Type::Any,
        };

        self.symbols.insert(&let_stmt.name, ty);

        Ok(())
    }

    fn check_expression(&mut self, expr: &ExpressionNode) -> Result<Type, TypeError> {
        let ret = match &expr.node {
            Expression::Literal(lit) => self.check_literal(lit),
            Expression::Identifier(id) => self.check_identifier(id),
            Expression::Binary(bin) => self.check_binary(bin),
            Expression::Prefix(prefix) => self.check_prefix(prefix),
            Expression::Call(call) => self.check_call(call),
            Expression::Environment(_env) => Ok(Type::String),
            Expression::Path(path) => self.check_path(path),
            Expression::Tuple(tuple) => self.check_tuple(tuple),
            Expression::Array(arr) => self.check_array(arr),
            Expression::Map(map) => self.check_map(map),
            Expression::Table(table) => self.check_table(table),
            Expression::Closure(closure) => self.check_closure(closure),
            Expression::Slice(slice) => self.check_slice(slice),
            Expression::Assign(assign) => self.check_assign(assign),
            Expression::IndexGet(index) => self.check_index_get(index),
            Expression::IndexSet(index) => self.check_index_set(index),
            Expression::PropertyGet(prop) => self.check_property_get(prop),
            Expression::PropertySet(prop) => self.check_property_set(prop),
            Expression::CallMethod(call) => self.check_call_method(call),
            Expression::StructExpr(struct_) => self.check_struct_expr(struct_),
            Expression::Match(match_expr) => self.check_match(match_expr),
            Expression::Await(expr) => self.check_expression(expr),
            Expression::Try(expr) => self.check_expression(expr),
            // _ => Err(ErrKind::Message(format!("Unsupported expression: {:?}", expr.node)).into()),
        };

        ret.map_err(|err| err.with_span(expr.span))
    }

    fn check_path(&self, path: &PathExpression) -> Result<Type, TypeError> {
        match self.type_cx.resolve_variant_path(path) {
            Some((id, _, variant)) => match &variant.fields {
                VariantFieldTypes::Unit => Ok(Type::Enum(id)),
                _ => Err(ErrKind::Message(format!(
                    "enum variant `{}` requires fields",
                    variant.name
                ))
                .into()),
            },
            None => Err(ErrKind::Message(format!(
                "unknown enum variant path `{}`",
                path_display(path)
            ))
            .into()),
        }
    }

    fn check_tuple(&mut self, _tuple: &TupleExpression) -> Result<Type, TypeError> {
        // 元组类型解析逻辑
        Ok(Type::Tuple)
    }

    fn check_array(&mut self, arr: &ArrayExpression) -> Result<Type, TypeError> {
        for element in &arr.0 {
            self.check_expression(element)?;
        }
        Ok(Type::Array)
    }

    fn check_map(&mut self, map: &MapExpression) -> Result<Type, TypeError> {
        for (key, value) in &map.0 {
            self.check_expression(key)?;
            self.check_expression(value)?;
        }
        Ok(Type::Any)
    }

    fn check_table(&mut self, table: &TableExpression) -> Result<Type, TypeError> {
        for entry in &table.entries {
            match entry {
                TableEntry::Positional(value) => {
                    self.check_expression(value)?;
                }
                TableEntry::KeyValue { key, value } => {
                    self.check_expression(key)?;
                    self.check_expression(value)?;
                }
            }
        }
        Ok(Type::Any)
    }

    fn check_closure(&mut self, closure: &ClosureExpression) -> Result<Type, TypeError> {
        // 闭包体必须参与类型检查：参数在独立作用域内为 Any，可读取外层已声明变量
        // （按值捕获语义不影响类型可见性）；闭包自身没有返回类型标注，return 不受
        // 外层函数返回类型约束。闭包表达式整体类型仍为 Any（动态调用）。
        let old_return_type = self.current_function_return_type.take();
        self.symbols.enter_scope();
        let mut seen_params = BTreeSet::new();
        for param in &closure.params {
            if !seen_params.insert(param.name.as_str()) {
                self.symbols.leave_scope();
                self.current_function_return_type = old_return_type;
                return Err(ErrKind::DuplicateName(param.name.clone()).into());
            }
            self.symbols.insert(param.name.clone(), Type::Any);
        }
        let result = self.check_block_statement(&closure.body);
        self.symbols.leave_scope();
        self.current_function_return_type = old_return_type;
        result?;
        Ok(Type::Any)
    }

    fn check_slice(&mut self, slice: &SliceExpression) -> Result<Type, TypeError> {
        // 字符串切片返回字符串；数组切片当前运行期尚未物化，交给 Any。
        let object_type = self.check_expression(&slice.object)?;
        for bound in [
            slice.range.node.begin.as_deref(),
            slice.range.node.end.as_deref(),
        ]
        .into_iter()
        .flatten()
        {
            let bound_type = self.check_expression(bound)?;
            if !matches!(bound_type, Type::Integer | Type::Any) {
                return Err(ErrKind::TypeMismatch {
                    expected: Type::Integer,
                    actual: bound_type,
                }
                .with_span(bound.span()));
            }
        }
        if object_type.is_string() {
            Ok(Type::String)
        } else {
            Ok(Type::Any)
        }
    }

    fn check_assign(&mut self, assign: &AssignExpression) -> Result<Type, TypeError> {
        let target_type = self.check_expression(&assign.object)?;
        let source_type = self.check_expression(&assign.value)?;
        if let Some(op) = assign.op {
            // 复合赋值：按二元运算规则推导新值类型，并要求可写回目标类型。
            let result_type =
                self.check_binary_types(op, target_type.clone(), source_type, assign.value.span())?;
            if !Self::assignable(&target_type, &result_type) {
                return Err(ErrKind::TypeMismatch {
                    expected: target_type,
                    actual: result_type,
                }
                .with_span(assign.value.span()));
            }
            return Ok(result_type);
        }
        if !Self::assignable(&target_type, &source_type) {
            return Err(ErrKind::TypeMismatch {
                expected: target_type,
                actual: source_type,
            }
            .with_span(assign.value.span()));
        }

        Ok(target_type)
    }

    /// 赋值兼容性：同类型、目标为 `Any`、`null` 赋给结构体/枚举引用，或源为 `Any`
    /// （动态容器元素/宿主值赋给具体类型变量是保留的 Any 逃生口；运行时操作会严格校验
    /// 值类型，不再做 int/float/string 隐式转换）。
    fn assignable(target: &Type, source: &Type) -> bool {
        *target == *source
            || *target == Type::Any
            || *source == Type::Any
            || Self::field_type_compatible(target, source)
    }

    fn check_index_get(&mut self, index: &IndexGetExpression) -> Result<Type, TypeError> {
        // 索引表达式必须检查 object 与 index 子表达式（此前是盲区：`a[1 + true]`
        // 会绕过类型检查直到运行期）；元素类型动态，结果保持 Any。
        self.check_expression(&index.object)?;
        self.check_expression(&index.index)?;
        Ok(Type::Any)
    }

    fn check_index_set(&mut self, index: &IndexSetExpression) -> Result<Type, TypeError> {
        self.check_expression(&index.object)?;
        self.check_expression(&index.index)?;
        self.check_expression(&index.value)
    }

    fn check_property_get(&mut self, prop: &PropertyGetExpression) -> Result<Type, TypeError> {
        let object_type = self.check_expression(&prop.object)?;
        if let Type::Struct(id) = object_type {
            let type_cx = self.type_cx;
            let def = type_cx
                .get_struct_def(id)
                .ok_or_else(|| ErrKind::Message("unknown struct type".into()))?;
            let field_type = def.fields.get(&prop.property).cloned().ok_or_else(|| {
                ErrKind::Message(format!(
                    "struct `{}` has no field `{}`",
                    def.name, prop.property
                ))
            })?;
            let slot = def
                .fields
                .keys()
                .position(|name| name == &prop.property)
                .expect("field present in sorted keys");
            self.record_property_resolution(prop.object.span(), &prop.property, def, slot);
            return Ok(field_type);
        }
        Ok(Type::Any)
    }

    fn check_property_set(&mut self, prop: &PropertySetExpression) -> Result<Type, TypeError> {
        let object_type = self.check_expression(&prop.object)?;
        let value_type = self.check_expression(&prop.value)?;
        if let Type::Struct(id) = object_type {
            let type_cx = self.type_cx;
            let def = type_cx
                .get_struct_def(id)
                .ok_or_else(|| ErrKind::Message("unknown struct type".into()))?;
            let expected = def.fields.get(&prop.property).cloned().ok_or_else(|| {
                ErrKind::Message(format!(
                    "struct `{}` has no field `{}`",
                    def.name, prop.property
                ))
            })?;
            let slot = def
                .fields
                .keys()
                .position(|name| name == &prop.property)
                .expect("field present in sorted keys");
            if !Self::field_type_compatible(&expected, &value_type) {
                return Err(ErrKind::TypeMismatch {
                    expected,
                    actual: value_type,
                }
                .with_span(prop.value.span()));
            }
            self.record_property_resolution(prop.object.span(), &prop.property, def, slot);
            return Ok(value_type);
        }
        Ok(value_type)
    }

    fn check_call_method(&mut self, call: &CallMethodExpression) -> Result<Type, TypeError> {
        // 接收者与每个实参都必须检查（此前方法调用是类型检查盲区）；方法名已在
        // 语义分析阶段校验，接收者类型错误保持运行期 MissingMethod 语义。
        self.check_expression(&call.object)?;
        for arg in &call.args {
            self.check_expression(arg)?;
        }
        Ok(Type::Any)
    }

    fn check_struct_expr(&mut self, struct_expr: &StructExpression) -> Result<Type, TypeError> {
        let (result_type, fields): (Type, Vec<(String, Type)>) = if let Some((id, def)) =
            self.type_cx.resolve_struct_path(&struct_expr.path)
        {
            (
                Type::Struct(id),
                def.fields
                    .iter()
                    .map(|(name, ty)| (name.clone(), ty.clone()))
                    .collect(),
            )
        } else if let Some((id, _, variant)) = self.type_cx.resolve_variant_path(&struct_expr.path)
        {
            let VariantFieldTypes::Struct(fields) = &variant.fields else {
                return Err(ErrKind::Message(format!(
                    "enum variant `{}` is not a struct variant",
                    variant.name
                ))
                .into());
            };
            (Type::Enum(id), fields.clone())
        } else {
            return Err(ErrKind::UnresovledType(format!(
                "`{}` is not a struct or enum variant",
                path_display(&struct_expr.path)
            ))
            .into());
        };

        let field_map: BTreeMap<&str, &Type> = fields
            .iter()
            .map(|(name, ty)| (name.as_str(), ty))
            .collect();
        let mut seen = BTreeSet::new();
        for field in &struct_expr.fields {
            if !seen.insert(field.name.node.as_str()) {
                return Err(
                    ErrKind::DuplicateName(field.name.node.clone()).with_span(field.name.span())
                );
            }
            let Some(expected_type) = field_map.get(field.name.node.as_str()) else {
                return Err(
                    ErrKind::Message(format!("unknown field `{}`", field.name.node))
                        .with_span(field.name.span()),
                );
            };
            let field_type = self.check_expression(&field.value)?;
            if !Self::field_type_compatible(expected_type, &field_type) {
                return Err(TypeError::new(
                    field.value.span(),
                    ErrKind::Message(format!(
                        "Expected type {:?} for field {:?}, found {:?}",
                        expected_type, field.name, field_type
                    )),
                ));
            }
        }

        // 既有语言语义：省略字段在运行期补 `null`，保持向后兼容。
        Ok(result_type)
    }

    fn check_match(&mut self, match_expr: &MatchExpression) -> Result<Type, TypeError> {
        let scrutinee_type = self.check_expression(&match_expr.scrutinee)?;
        let mut arm_types = Vec::new();

        for arm in &match_expr.arms {
            let bindings = self.pattern_bindings(&arm.pattern, &scrutinee_type)?;
            self.symbols.enter_scope();
            for (name, ty) in bindings {
                self.symbols.insert(name, ty);
            }
            let result = (|| -> Result<Type, TypeError> {
                if let Some(guard) = &arm.guard {
                    let guard_type = self.check_expression(guard)?;
                    if !matches!(guard_type, Type::Boolean | Type::Any | Type::Null) {
                        return Err(ErrKind::TypeMismatch {
                            expected: Type::Boolean,
                            actual: guard_type,
                        }
                        .with_span(guard.span()));
                    }
                }
                self.check_match_arm_body(&arm.body)
            })();
            self.symbols.leave_scope();
            arm_types.push(result?);
        }

        self.check_match_exhaustive(&scrutinee_type, &match_expr.arms, match_expr)?;

        let mut unified = Type::Any;
        for arm_type in arm_types {
            // Any 与 null 分支不参与统一：全 null 时仍返回 Any，其余分支保留具体类型。
            if matches!(arm_type, Type::Any | Type::Null) {
                continue;
            }
            if unified == Type::Any {
                unified = arm_type;
            } else if unified != arm_type {
                return Err(ErrKind::TypeMismatch {
                    expected: unified,
                    actual: arm_type,
                }
                .into());
            }
        }
        Ok(unified)
    }

    fn check_match_arm_body(&mut self, body: &MatchArmBody) -> Result<Type, TypeError> {
        match body {
            MatchArmBody::Expression(expr) => self.check_expression(expr),
            MatchArmBody::Block(block) => {
                self.symbols.enter_scope();
                let result = (|| -> Result<Type, TypeError> {
                    let mut tail_type = Type::Any;
                    let len = block.0.len();
                    for (index, statement) in block.0.iter().enumerate() {
                        if index + 1 == len
                            && let Statement::Expression(expr) = &statement.node
                        {
                            tail_type = self.check_expression(expr)?;
                            break;
                        }
                        self.check_statement(statement)?;
                    }
                    Ok(tail_type)
                })();
                self.symbols.leave_scope();
                result
            }
        }
    }

    fn pattern_bindings(
        &self,
        pattern: &Pattern,
        expected: &Type,
    ) -> Result<BTreeMap<String, Type>, TypeError> {
        let mut bindings = BTreeMap::new();
        self.collect_pattern_bindings(pattern, expected, &mut bindings)?;
        Ok(bindings)
    }

    fn collect_pattern_bindings(
        &self,
        pattern: &Pattern,
        expected: &Type,
        bindings: &mut BTreeMap<String, Type>,
    ) -> Result<(), TypeError> {
        match pattern {
            Pattern::Wildcard => Ok(()),
            Pattern::Identifier(ident) => {
                if bindings
                    .insert(ident.name().to_string(), expected.clone())
                    .is_some()
                {
                    return Err(ErrKind::Message(format!(
                        "identifier `{}` is bound more than once in this pattern",
                        ident.name()
                    ))
                    .into());
                }
                Ok(())
            }
            Pattern::Literal(literal) => {
                let actual = self.check_literal(literal)?;
                if *expected != Type::Any && actual != Type::Any && *expected != actual {
                    return Err(ErrKind::TypeMismatch {
                        expected: expected.clone(),
                        actual,
                    }
                    .into());
                }
                Ok(())
            }
            Pattern::Tuple(items) => {
                if !matches!(expected, Type::Tuple | Type::Array | Type::Any) {
                    return Err(ErrKind::Message(format!(
                        "tuple pattern cannot match value of type {:?}",
                        expected
                    ))
                    .into());
                }
                for item in items {
                    self.collect_pattern_bindings(item, &Type::Any, bindings)?;
                }
                Ok(())
            }
            Pattern::Struct(pattern) => {
                let Some((id, def)) = self
                    .type_cx
                    .get_type_id(&pattern.name)
                    .and_then(|id| self.type_cx.get_struct_def(id).map(|def| (id, def)))
                else {
                    return Err(ErrKind::Message(format!(
                        "`{}` is not a struct type",
                        pattern.name
                    ))
                    .into());
                };
                if *expected != Type::Any && *expected != Type::Struct(id) {
                    return Err(ErrKind::Message(format!(
                        "struct pattern `{}` cannot match value of type {:?}",
                        pattern.name, expected
                    ))
                    .into());
                }
                let mut seen = BTreeSet::new();
                for field in &pattern.fields {
                    if !seen.insert(field.name.as_str()) {
                        return Err(ErrKind::Message(format!(
                            "field `{}` is mentioned more than once in pattern",
                            field.name
                        ))
                        .into());
                    }
                    let Some(field_type) = def.fields.get(&field.name) else {
                        return Err(ErrKind::Message(format!(
                            "struct `{}` has no field `{}`",
                            def.name, field.name
                        ))
                        .into());
                    };
                    self.collect_pattern_bindings(&field.pattern, field_type, bindings)?;
                }
                if !pattern.rest {
                    for field_name in def.fields.keys() {
                        if !seen.contains(field_name.as_str()) {
                            return Err(ErrKind::Message(format!(
                                "pattern does not mention field `{field_name}`; use `..` to ignore remaining fields"
                            ))
                            .into());
                        }
                    }
                }
                Ok(())
            }
            Pattern::Enum(pattern) => {
                let Some((enum_id, _, variant)) = self.type_cx.resolve_variant_path(&pattern.path)
                else {
                    return Err(ErrKind::Message(format!(
                        "unknown enum variant path `{}`",
                        path_display(&pattern.path)
                    ))
                    .into());
                };
                if *expected != Type::Any && *expected != Type::Enum(enum_id) {
                    return Err(ErrKind::Message(format!(
                        "enum pattern `{}` cannot match value of type {:?}",
                        path_display(&pattern.path),
                        expected
                    ))
                    .into());
                }
                match (&pattern.fields, &variant.fields) {
                    (PatternFields::Unit, VariantFieldTypes::Unit) => Ok(()),
                    (PatternFields::Tuple(items), VariantFieldTypes::Tuple(types)) => {
                        if items.len() != types.len() {
                            return Err(ErrKind::Message(format!(
                                "variant `{}` expects {} fields, pattern has {}",
                                variant.name,
                                types.len(),
                                items.len()
                            ))
                            .into());
                        }
                        for (item, ty) in items.iter().zip(types.iter()) {
                            self.collect_pattern_bindings(item, ty, bindings)?;
                        }
                        Ok(())
                    }
                    (PatternFields::Struct { fields, rest }, VariantFieldTypes::Struct(types)) => {
                        let type_map: BTreeMap<&str, &Type> =
                            types.iter().map(|(n, t)| (n.as_str(), t)).collect();
                        let mut seen = BTreeSet::new();
                        for field in fields {
                            if !seen.insert(field.name.as_str()) {
                                return Err(ErrKind::Message(format!(
                                    "field `{}` is mentioned more than once in pattern",
                                    field.name
                                ))
                                .into());
                            }
                            let Some(ty) = type_map.get(field.name.as_str()) else {
                                return Err(ErrKind::Message(format!(
                                    "variant `{}` has no field `{}`",
                                    variant.name, field.name
                                ))
                                .into());
                            };
                            self.collect_pattern_bindings(&field.pattern, ty, bindings)?;
                        }
                        if !rest {
                            for (field_name, _) in types {
                                if !seen.contains(field_name.as_str()) {
                                    return Err(ErrKind::Message(format!(
                                        "pattern does not mention field `{field_name}`; use `..` to ignore remaining fields"
                                    ))
                                    .into());
                                }
                            }
                        }
                        Ok(())
                    }
                    _ => Err(ErrKind::Message(format!(
                        "pattern shape does not match enum variant `{}`",
                        variant.name
                    ))
                    .into()),
                }
            }
            Pattern::Or(alternatives) => {
                if alternatives.is_empty() {
                    return Err(ErrKind::Message("empty or-pattern".into()).into());
                }
                let mut common: Option<BTreeMap<String, Type>> = None;
                for alternative in alternatives {
                    let mut alt_bindings = BTreeMap::new();
                    self.collect_pattern_bindings(alternative, expected, &mut alt_bindings)?;
                    match &common {
                        None => common = Some(alt_bindings),
                        Some(first) => {
                            if first.len() != alt_bindings.len()
                                || first
                                    .iter()
                                    .any(|(name, ty)| alt_bindings.get(name) != Some(ty))
                            {
                                return Err(ErrKind::Message(
                                    "all or-pattern alternatives must bind the same names with the same types".into(),
                                )
                                .into());
                            }
                        }
                    }
                }
                for (name, ty) in common.unwrap_or_default() {
                    if bindings.insert(name.clone(), ty).is_some() {
                        return Err(ErrKind::Message(format!(
                            "identifier `{name}` is bound more than once in this pattern"
                        ))
                        .into());
                    }
                }
                Ok(())
            }
        }
    }

    fn check_match_exhaustive(
        &self,
        scrutinee_type: &Type,
        arms: &[MatchArm],
        _match_expr: &MatchExpression,
    ) -> Result<(), TypeError> {
        let mut rows = Vec::new();
        for arm in arms.iter().filter(|arm| arm.guard.is_none()) {
            let expanded = expand_pattern_alternatives(&arm.pattern, MAX_PATTERN_ALTERNATIVES)?;
            if rows.len() > MAX_PATTERN_ALTERNATIVES - expanded.len() {
                return Err(pattern_expansion_limit_error());
            }
            for pattern in expanded {
                rows.push(vec![pattern]);
            }
        }

        let effective_type = self.infer_scrutinee_type(scrutinee_type, &rows);
        if self.pattern_matrix_exhaustive(std::slice::from_ref(&effective_type), &rows) {
            Ok(())
        } else {
            Err(ErrKind::NonExhaustiveMatch(format!(
                "match on value of type {:?} is not exhaustive",
                scrutinee_type
            ))
            .into())
        }
    }

    /// 未标注类型的参数/宿主值在类型检查里是 `Any`；若模式全部指向同一个
    /// 枚举/结构体，就用该 ADT 类型做穷尽性分析，避免动态语言写法被迫写 `_`。
    fn infer_scrutinee_type(&self, scrutinee_type: &Type, rows: &[Vec<Pattern>]) -> Type {
        if !matches!(scrutinee_type, Type::Any | Type::Null) {
            return scrutinee_type.clone();
        }
        let mut inferred: Option<Type> = None;
        for row in rows {
            let Some(pattern) = row.first() else {
                continue;
            };
            let candidate = match pattern {
                Pattern::Wildcard | Pattern::Identifier(_) => continue,
                Pattern::Enum(enum_pattern) => self
                    .type_cx
                    .resolve_variant_path(&enum_pattern.path)
                    .map(|(id, _, _)| Type::Enum(id)),
                Pattern::Struct(struct_pattern) => self
                    .type_cx
                    .get_type_def(&struct_pattern.name)
                    .and_then(|def| match def {
                        TypeDef::Struct(def) => {
                            self.type_cx.get_type_id(&def.name).map(Type::Struct)
                        }
                        _ => None,
                    }),
                Pattern::Literal(LiteralExpression::Boolean(_)) => Some(Type::Boolean),
                _ => None,
            };
            let Some(candidate) = candidate else {
                return Type::Any;
            };
            match &inferred {
                Some(existing) if existing != &candidate => return Type::Any,
                None => inferred = Some(candidate),
                _ => {}
            }
        }
        inferred.unwrap_or(Type::Any)
    }

    /// 模式矩阵穷尽性：把构造器（bool / enum / struct）逐列特化，
    /// 递归检查每个构造器分支是否都被覆盖。无限值域类型（整数等）只有
    /// 通配模式能覆盖。
    fn pattern_matrix_exhaustive(&self, types: &[Type], rows: &[Vec<Pattern>]) -> bool {
        if types.is_empty() {
            return !rows.is_empty();
        }
        let ty = &types[0];
        let rest_types = &types[1..];

        let catch_all_row = |row: &Vec<Pattern>| {
            row.first().is_some_and(|pattern| {
                matches!(pattern, Pattern::Wildcard | Pattern::Identifier(_))
            })
        };

        if !rows.is_empty() && rows.iter().all(catch_all_row) {
            let rest_rows: Vec<Vec<Pattern>> = rows.iter().map(|row| row[1..].to_vec()).collect();
            return self.pattern_matrix_exhaustive(rest_types, &rest_rows);
        }

        let Some(constructors) = self.type_constructors(ty) else {
            let wild_rows: Vec<Vec<Pattern>> = rows
                .iter()
                .filter(|row| catch_all_row(row))
                .map(|row| row[1..].to_vec())
                .collect();
            return self.pattern_matrix_exhaustive(rest_types, &wild_rows);
        };

        if constructors.is_empty() {
            return true;
        }

        for constructor in &constructors {
            let mut specialized_rows = Vec::new();
            for row in rows {
                if catch_all_row(row) {
                    let mut new_row = vec![Pattern::Wildcard; constructor.types.len()];
                    new_row.extend(row[1..].iter().cloned());
                    specialized_rows.push(new_row);
                } else if let Some(patterns) = row
                    .first()
                    .and_then(|pattern| self.specialize_match_pattern(pattern, constructor))
                {
                    let mut new_row = patterns;
                    new_row.extend(row[1..].iter().cloned());
                    specialized_rows.push(new_row);
                }
            }
            let mut new_types = constructor.types.clone();
            new_types.extend(rest_types.iter().cloned());
            if !self.pattern_matrix_exhaustive(&new_types, &specialized_rows) {
                return false;
            }
        }
        true
    }

    fn type_constructors(&self, ty: &Type) -> Option<Vec<MatchConstructor>> {
        match ty {
            Type::Boolean => Some(vec![
                MatchConstructor {
                    kind: MatchConstructorKind::Bool(true),
                    types: Vec::new(),
                    field_names: Vec::new(),
                },
                MatchConstructor {
                    kind: MatchConstructorKind::Bool(false),
                    types: Vec::new(),
                    field_names: Vec::new(),
                },
            ]),
            Type::Struct(id) => {
                let def = self.type_cx.get_struct_def(*id)?;
                Some(vec![MatchConstructor {
                    kind: MatchConstructorKind::Struct(*id),
                    types: def.fields.values().cloned().collect(),
                    field_names: def.fields.keys().cloned().collect(),
                }])
            }
            Type::Enum(id) => {
                let def = self.type_cx.get_enum_def(*id)?;
                let constructors = def
                    .variants
                    .iter()
                    .map(|variant| {
                        let (types, field_names) = match &variant.fields {
                            VariantFieldTypes::Unit => (Vec::new(), Vec::new()),
                            VariantFieldTypes::Tuple(types) => (types.clone(), Vec::new()),
                            VariantFieldTypes::Struct(fields) => (
                                fields.iter().map(|(_, ty)| ty.clone()).collect(),
                                fields.iter().map(|(name, _)| name.clone()).collect(),
                            ),
                        };
                        MatchConstructor {
                            kind: MatchConstructorKind::EnumVariant {
                                enum_id: *id,
                                variant: variant.name.clone(),
                            },
                            types,
                            field_names,
                        }
                    })
                    .collect();
                Some(constructors)
            }
            _ => None,
        }
    }

    fn specialize_match_pattern(
        &self,
        pattern: &Pattern,
        constructor: &MatchConstructor,
    ) -> Option<Vec<Pattern>> {
        match &constructor.kind {
            MatchConstructorKind::Bool(expected) => match pattern {
                Pattern::Literal(LiteralExpression::Boolean(actual)) if actual == expected => {
                    Some(Vec::new())
                }
                _ => None,
            },
            MatchConstructorKind::Struct(expected_id) => {
                let Pattern::Struct(struct_pattern) = pattern else {
                    return None;
                };
                let (id, _) =
                    self.type_cx
                        .resolve_struct_path(&PathExpression(vec![PathSeg::Name(
                            struct_pattern.name.clone(),
                        )]))?;
                if id != *expected_id {
                    return None;
                }
                Some(self.extract_struct_fields(&constructor.field_names, &struct_pattern.fields))
            }
            MatchConstructorKind::EnumVariant {
                enum_id,
                variant: expected_variant,
            } => {
                let Pattern::Enum(enum_pattern) = pattern else {
                    return None;
                };
                let (id, _, variant) = self.type_cx.resolve_variant_path(&enum_pattern.path)?;
                if id != *enum_id || variant.name != *expected_variant {
                    return None;
                }
                match &enum_pattern.fields {
                    PatternFields::Unit => Some(Vec::new()),
                    PatternFields::Tuple(items) => Some(items.clone()),
                    PatternFields::Struct { fields, .. } => {
                        Some(self.extract_struct_fields(&constructor.field_names, fields))
                    }
                }
            }
        }
    }

    fn extract_struct_fields(
        &self,
        field_names: &[String],
        fields: &[PatternField],
    ) -> Vec<Pattern> {
        let mut extracted = vec![Pattern::Wildcard; field_names.len()];
        for field in fields {
            if let Some(index) = field_names.iter().position(|name| name == &field.name) {
                extracted[index] = field.pattern.clone();
            }
        }
        extracted
    }

    /// 具体类型只接受精确相同的类型；`any` 接受任意值。
    fn strict_type_compatible(expected: &Type, actual: &Type) -> bool {
        *expected == Type::Any || expected == actual
    }

    /// 字段/参数/返回值的兼容性：`any` 或同类型；结构体/枚举引用允许 `null`
    /// 字面量。不再允许任意 `Any` 值隐式进入具体引用字段/参数。
    fn field_type_compatible(expected: &Type, actual: &Type) -> bool {
        if Self::strict_type_compatible(expected, actual) {
            return true;
        }
        matches!(expected, Type::Struct(_) | Type::Enum(_)) && *actual == Type::Null
    }

    fn check_literal(&self, lit: &LiteralExpression) -> Result<Type, TypeError> {
        match lit {
            LiteralExpression::Null => Ok(Type::Null),
            LiteralExpression::Boolean(_) => Ok(Type::Boolean),
            LiteralExpression::Integer(_) => Ok(Type::Integer),
            LiteralExpression::Float(_) => Ok(Type::Float),
            LiteralExpression::Char(_) => Ok(Type::Char),
            LiteralExpression::String(_) => Ok(Type::String),
        }
    }

    fn check_identifier(&self, ident: &IdentifierExpression) -> Result<Type, TypeError> {
        match self.symbols.lookup(ident.name()) {
            Some(ty) => Ok(ty.clone()),
            None => Err(ErrKind::Message(format!("Undefined identifier: {}", ident.name())).into()),
        }
    }

    fn check_binary(&mut self, bin: &BinaryExpression) -> Result<Type, TypeError> {
        let lhs_type = self.check_expression(&bin.lhs)?;
        let rhs_type = self.check_expression(&bin.rhs)?;
        self.check_binary_types(
            bin.op,
            lhs_type,
            rhs_type,
            bin.lhs.span().merge(&bin.rhs.span()),
        )
    }

    /// 二元运算的类型规则（`check_binary` 与复合赋值共用，保证写回类型与表达式一致）。
    fn check_binary_types(
        &self,
        op: BinOp,
        lhs_type: Type,
        rhs_type: Type,
        _span: Span,
    ) -> Result<Type, TypeError> {
        // Handle Type::Any as compatible with any type：动态表达式整体保持 Any，
        // 具体变量赋值由 assignable 把关，运行期再做严格类型检查。
        if lhs_type == Type::Any || rhs_type == Type::Any {
            return Ok(Type::Any);
        }

        // `null` 是独立类型：支持空值比较与动态逻辑（`null && false`），
        // 但不参与算术/字符串拼接。
        if matches!(
            op,
            BinOp::Equal
                | BinOp::NotEqual
                | BinOp::Less
                | BinOp::LessEqual
                | BinOp::Greater
                | BinOp::GreaterEqual
        ) && (lhs_type == Type::Null || rhs_type == Type::Null)
        {
            return Ok(Type::Boolean);
        }
        if matches!(op, BinOp::LogicAnd | BinOp::LogicOr)
            && (lhs_type == Type::Null || rhs_type == Type::Null)
        {
            let other = if lhs_type == Type::Null {
                &rhs_type
            } else {
                &lhs_type
            };
            if matches!(other, Type::Boolean | Type::Null) {
                return Ok(Type::Boolean);
            }
        }

        match op {
            BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Rem => {
                let valid = match op {
                    BinOp::Add => matches!(
                        (&lhs_type, &rhs_type),
                        (Type::Byte, Type::Byte)
                            | (Type::Integer, Type::Integer)
                            | (Type::Float, Type::Float)
                            | (Type::String, Type::String)
                    ),
                    _ => matches!(
                        (&lhs_type, &rhs_type),
                        (Type::Byte, Type::Byte)
                            | (Type::Integer, Type::Integer)
                            | (Type::Float, Type::Float)
                    ),
                };
                if valid {
                    Ok(lhs_type)
                } else {
                    Err(ErrKind::Message(format!(
                        "Type mismatch in binary operation: {:?} and {:?}",
                        lhs_type, rhs_type
                    ))
                    .into())
                }
            }
            BinOp::Equal
            | BinOp::NotEqual
            | BinOp::Less
            | BinOp::LessEqual
            | BinOp::Greater
            | BinOp::GreaterEqual => {
                if lhs_type == rhs_type {
                    Ok(Type::Boolean)
                } else {
                    Err(ErrKind::Message(format!(
                        "Type mismatch in comparison: {:?} and {:?}",
                        lhs_type, rhs_type
                    ))
                    .into())
                }
            }
            BinOp::LogicAnd | BinOp::LogicOr => {
                if lhs_type == Type::Boolean && rhs_type == Type::Boolean {
                    Ok(Type::Boolean)
                } else {
                    Err(ErrKind::Message(format!(
                        "Type mismatch in logical operation: {:?} and {:?}",
                        lhs_type, rhs_type
                    ))
                    .into())
                }
            }
            BinOp::Range | BinOp::RangeInclusive => {
                if lhs_type == Type::Integer && rhs_type == Type::Integer {
                    Ok(Type::Range)
                } else {
                    Err(ErrKind::Message(format!(
                        "Type mismatch in range operation: {:?} and {:?}",
                        lhs_type, rhs_type
                    ))
                    .into())
                }
            }
            _ => Err(ErrKind::Message(format!("Unsupported binary operator: {:?}", op)).into()),
        }
    }

    fn check_prefix(&mut self, prefix: &PrefixExpression) -> Result<Type, TypeError> {
        let rhs_type = self.check_expression(&prefix.rhs)?;

        // Handle Type::Any as compatible with any type
        if rhs_type == Type::Any {
            return Ok(Type::Any);
        }

        match prefix.op {
            PrefixOp::Neg => {
                if rhs_type.is_numeric() {
                    Ok(rhs_type)
                } else {
                    Err(ErrKind::Message(format!(
                        "Cannot apply negation to non-numeric type: {:?}",
                        rhs_type
                    ))
                    .into())
                }
            }
            PrefixOp::Not => {
                if matches!(rhs_type, Type::Boolean | Type::Null) {
                    Ok(Type::Boolean)
                } else {
                    Err(ErrKind::Message(format!(
                        "Cannot apply logical NOT to non-boolean type: {:?}",
                        rhs_type
                    ))
                    .into())
                }
            }
            PrefixOp::Len => {
                if matches!(rhs_type, Type::String | Type::Array | Type::Any) {
                    Ok(Type::Integer)
                } else {
                    Err(ErrKind::Message(format!(
                        "Cannot take length of non-sized type: {:?}",
                        rhs_type
                    ))
                    .into())
                }
            }
        }
    }

    fn check_call(&mut self, call: &CallExpression) -> Result<Type, TypeError> {
        if let Expression::Path(path) = &call.func.node {
            let Some((enum_id, _, variant)) = self.type_cx.resolve_variant_path(path) else {
                return Err(ErrKind::Message(format!(
                    "unknown enum variant path `{}`",
                    path_display(path)
                ))
                .into());
            };
            let VariantFieldTypes::Tuple(field_types) = &variant.fields else {
                return Err(ErrKind::Message(format!(
                    "enum variant `{}` is not a tuple variant",
                    variant.name
                ))
                .into());
            };
            if field_types.len() != call.args.len() {
                return Err(ErrKind::Message(format!(
                    "enum variant `{}` expects {} arguments, got {}",
                    variant.name,
                    field_types.len(),
                    call.args.len()
                ))
                .into());
            }
            for (index, expected_type) in field_types.iter().enumerate() {
                let arg_type = self.check_expression(&call.args[index])?;
                if !Self::field_type_compatible(expected_type, &arg_type) {
                    return Err(ErrKind::Message(format!(
                        "argument {} of `{}` has type {:?}, but expected {:?}",
                        index + 1,
                        variant.name,
                        arg_type,
                        expected_type
                    ))
                    .into());
                }
            }
            return Ok(Type::Enum(enum_id));
        }

        let func_type = self.check_expression(&call.func)?;

        // 不论被调者是否已知签名/动态 Any，实参表达式都必须逐个做类型检查：
        // 否则 `let f = anyValue; f(1 + true)` 之类会绕过编译期检查。
        let arg_types = call
            .args
            .iter()
            .map(|arg| self.check_expression(arg))
            .collect::<Result<Vec<_>, _>>()?;

        // Handle Type::Any as compatible with any type
        if func_type == Type::Any {
            return Ok(Type::Any);
        }

        match func_type {
            Type::Function(func_def) => {
                // Check the number of arguments
                if func_def.params.len() != call.args.len() {
                    return Err(ErrKind::Message(format!(
                        "Expected {} arguments, but got {}",
                        func_def.params.len(),
                        call.args.len()
                    ))
                    .into());
                }

                // Check each argument type
                for (i, ((_param_name, param_type), arg_type)) in
                    func_def.params.iter().zip(arg_types.iter()).enumerate()
                {
                    if let Some(expected_type) = param_type
                        && !Self::field_type_compatible(expected_type, arg_type)
                    {
                        return Err(ErrKind::Message(format!(
                            "Argument {} has type {:?}, but expected {:?}",
                            i + 1,
                            arg_type,
                            expected_type
                        ))
                        .into());
                    }
                }

                // Return the function's return type
                Ok(func_def.return_type.unwrap_or(Type::Any))
            }
            _ => Err(
                ErrKind::Message(format!("Cannot call non-function type: {:?}", func_type)).into(),
            ),
        }
    }
}

fn path_display(path: &PathExpression) -> String {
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

struct MatchConstructor {
    kind: MatchConstructorKind,
    types: Vec<Type>,
    field_names: Vec<String>,
}

enum MatchConstructorKind {
    Bool(bool),
    EnumVariant { enum_id: TypeId, variant: String },
    Struct(TypeId),
}

/// 匹配穷尽性展开允许的最大候选模式行数（防止 or-pattern 笛卡尔积指数爆炸）。
const MAX_PATTERN_ALTERNATIVES: usize = 1024;

fn pattern_expansion_limit_error() -> TypeError {
    TypeError::from(ErrKind::Message(format!(
        "match pattern expansion exceeds {MAX_PATTERN_ALTERNATIVES} alternatives"
    )))
}

/// 把模式里任意层级的 or-pattern 展开成不含 `Pattern::Or` 的候选模式。
fn expand_pattern_alternatives(pattern: &Pattern, limit: usize) -> Result<Vec<Pattern>, TypeError> {
    match pattern {
        Pattern::Or(alternatives) => {
            let mut expanded_all = Vec::new();
            for alternative in alternatives {
                let expanded = expand_pattern_alternatives(alternative, limit)?;
                if expanded_all.len() > limit.saturating_sub(expanded.len()) {
                    return Err(pattern_expansion_limit_error());
                }
                expanded_all.extend(expanded);
            }
            Ok(expanded_all)
        }
        Pattern::Wildcard | Pattern::Identifier(_) | Pattern::Literal(_) => {
            Ok(vec![pattern.clone()])
        }
        Pattern::Tuple(items) => Ok(expand_pattern_list(items, limit)?
            .into_iter()
            .map(Pattern::Tuple)
            .collect()),
        Pattern::Struct(struct_pattern) => {
            Ok(expand_pattern_fields(&struct_pattern.fields, limit)?
                .into_iter()
                .map(|fields| {
                    Pattern::Struct(StructPattern {
                        name: struct_pattern.name.clone(),
                        fields,
                        rest: struct_pattern.rest,
                    })
                })
                .collect())
        }
        Pattern::Enum(enum_pattern) => match &enum_pattern.fields {
            PatternFields::Unit => Ok(vec![pattern.clone()]),
            PatternFields::Tuple(items) => Ok(expand_pattern_list(items, limit)?
                .into_iter()
                .map(|items| {
                    Pattern::Enum(EnumPattern {
                        path: enum_pattern.path.clone(),
                        fields: PatternFields::Tuple(items),
                    })
                })
                .collect()),
            PatternFields::Struct { fields, rest } => Ok(expand_pattern_fields(fields, limit)?
                .into_iter()
                .map(|fields| {
                    Pattern::Enum(EnumPattern {
                        path: enum_pattern.path.clone(),
                        fields: PatternFields::Struct {
                            fields,
                            rest: *rest,
                        },
                    })
                })
                .collect()),
        },
    }
}

fn expand_pattern_list(patterns: &[Pattern], limit: usize) -> Result<Vec<Vec<Pattern>>, TypeError> {
    let mut rows = vec![Vec::new()];
    for pattern in patterns {
        let alternatives = expand_pattern_alternatives(pattern, limit)?;
        if alternatives.is_empty() {
            return Ok(Vec::new());
        }
        let total = rows
            .len()
            .checked_mul(alternatives.len())
            .filter(|total| *total <= limit)
            .ok_or_else(pattern_expansion_limit_error)?;
        let mut next_rows = Vec::with_capacity(total);
        for row in rows {
            for alternative in &alternatives {
                let mut next = row.clone();
                next.push(alternative.clone());
                next_rows.push(next);
            }
        }
        rows = next_rows;
    }
    Ok(rows)
}

fn expand_pattern_fields(
    fields: &[PatternField],
    limit: usize,
) -> Result<Vec<Vec<PatternField>>, TypeError> {
    let mut rows = vec![Vec::new()];
    for field in fields {
        let alternatives = expand_pattern_alternatives(&field.pattern, limit)?;
        if alternatives.is_empty() {
            return Ok(Vec::new());
        }
        let total = rows
            .len()
            .checked_mul(alternatives.len())
            .filter(|total| *total <= limit)
            .ok_or_else(pattern_expansion_limit_error)?;
        let mut next_rows = Vec::with_capacity(total);
        for row in rows {
            for alternative in &alternatives {
                let mut next = row.clone();
                next.push(PatternField {
                    name: field.name.clone(),
                    pattern: alternative.clone(),
                });
                next_rows.push(next);
            }
        }
        rows = next_rows;
    }
    Ok(rows)
}
