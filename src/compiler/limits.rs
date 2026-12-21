//! 编译输入的静态资源上限（P0-E）。
//!
//! 解析器（pest）有原生的栈守卫，但它的预算是按「每层检查点最多 64KB」估算的；
//! debug 构建里深层 `[`/`{` 嵌套的语法规则帧远大于这个估计，守卫来不及触发就会
//! 把 2MB 线程（tokio 工作线程默认栈）打爆并 abort 进程。类型检查、lowering
//! 对深 AST 的递归同样没有上限。
//!
//! 这里在解析前做词法级嵌套深度检查（只看 `(` `[` `{`，跳过字符串 / 字符字面量 /
//! 注释），解析后再检查 AST 深度；两道限制都返回可捕获的编译错误。

use crate::compiler::ast::syntax::*;

/// 源码字节数上限（1MB）。
pub(crate) const MAX_SOURCE_BYTES: usize = 1024 * 1024;
/// 词法层括号嵌套深度上限（`(`、`[`、`{` 合计）。
pub(crate) const MAX_NESTING_DEPTH: usize = 128;
/// AST 节点嵌套深度上限（覆盖运算符/调用链等不增加括号深度的结构）。
pub(crate) const MAX_AST_DEPTH: usize = 256;

/// 解析前的输入检查：大小与括号嵌套深度。
pub(crate) fn check_source_limits(input: &str) -> Result<(), String> {
    if input.len() > MAX_SOURCE_BYTES {
        return Err(format!(
            "source is {} bytes, exceeding the {MAX_SOURCE_BYTES}-byte limit",
            input.len()
        ));
    }
    if let Some(offset) = nesting_too_deep(input, MAX_NESTING_DEPTH) {
        let (line, col) = line_col_at(input, offset);
        return Err(format!(
            "delimiter nesting exceeds the limit of {MAX_NESTING_DEPTH} at line {line}, column {col}"
        ));
    }
    Ok(())
}

/// 解析后的 AST 深度检查：拦截不增加括号深度的长链（`a + b + ...`、`else if` 链、
/// `f()()()`、前缀运算符链、类型前缀链等），避免类型检查 / lowering 递归过深。
pub(crate) fn check_ast_depth(program: &Program) -> Result<(), String> {
    for stmt in &program.stmts {
        if stmt_ok(stmt, 1).is_err() {
            return Err(format!(
                "AST nesting exceeds the limit of {MAX_AST_DEPTH} levels"
            ));
        }
    }
    Ok(())
}

/// 返回第一个让嵌套深度超过 `limit` 的开括号字节偏移。
///
/// 只识别 ASCII 定界符；UTF-8 多字节序列的任何字节都不会等于这些 ASCII 值，
/// 因此按字节扫描是安全的。字符串 / 字符字面量里的转义与注释内容不计入深度。
fn nesting_too_deep(input: &str, limit: usize) -> Option<usize> {
    let bytes = input.as_bytes();
    let mut i = 0usize;
    let mut depth = 0usize;
    while i < bytes.len() {
        match bytes[i] {
            b'"' => {
                i += 1;
                while i < bytes.len() {
                    match bytes[i] {
                        b'\\' => i += 2,
                        b'"' => {
                            i += 1;
                            break;
                        }
                        _ => i += 1,
                    }
                }
            }
            b'\'' => {
                i += 1;
                while i < bytes.len() {
                    match bytes[i] {
                        b'\\' => i += 2,
                        b'\'' => {
                            i += 1;
                            break;
                        }
                        _ => i += 1,
                    }
                }
            }
            b'/' if bytes.get(i + 1) == Some(&b'/') => {
                i += 2;
                while i < bytes.len() && bytes[i] != b'\n' {
                    i += 1;
                }
            }
            b'/' if bytes.get(i + 1) == Some(&b'*') => {
                // 语法允许嵌套块注释；这里按嵌套计数直到配对结束。
                i += 2;
                let mut comment_depth = 1usize;
                while i < bytes.len() && comment_depth > 0 {
                    if bytes.get(i) == Some(&b'/') && bytes.get(i + 1) == Some(&b'*') {
                        comment_depth += 1;
                        i += 2;
                    } else if bytes.get(i) == Some(&b'*') && bytes.get(i + 1) == Some(&b'/') {
                        comment_depth -= 1;
                        i += 2;
                    } else {
                        i += 1;
                    }
                }
            }
            b'(' | b'[' | b'{' => {
                depth += 1;
                if depth > limit {
                    return Some(i);
                }
                i += 1;
            }
            b')' | b']' | b'}' => {
                depth = depth.saturating_sub(1);
                i += 1;
            }
            _ => i += 1,
        }
    }
    None
}

fn line_col_at(input: &str, offset: usize) -> (usize, usize) {
    let prefix = &input[..offset.min(input.len())];
    let line = prefix.bytes().filter(|&b| b == b'\n').count() + 1;
    let col = prefix
        .rsplit('\n')
        .next()
        .map_or(1, |last| last.chars().count() + 1);
    (line, col)
}

type DepthResult = Result<(), ()>;

fn check_depth(depth: usize) -> DepthResult {
    if depth > MAX_AST_DEPTH {
        Err(())
    } else {
        Ok(())
    }
}

fn stmt_ok(stmt: &StatementNode, depth: usize) -> DepthResult {
    check_depth(depth)?;
    let child = depth + 1;
    match &stmt.node {
        Statement::Empty | Statement::Break | Statement::Continue => Ok(()),
        Statement::Block(block) => block_ok(block, depth),
        Statement::Item(item) => item_ok(item, child),
        Statement::Let(let_stmt) => {
            type_opt_ok(&let_stmt.ty, child)?;
            opt_expr_ok(&let_stmt.value, child)
        }
        Statement::For(for_stmt) => {
            pattern_ok(&for_stmt.pat, child)?;
            expr_ok(&for_stmt.iterable, child)?;
            block_ok(&for_stmt.body, depth)
        }
        Statement::While(while_stmt) => {
            expr_ok(&while_stmt.condition, child)?;
            block_ok(&while_stmt.body, depth)
        }
        Statement::Loop(loop_stmt) => block_ok(&loop_stmt.body, depth),
        Statement::Repeat(repeat_stmt) => {
            block_ok(&repeat_stmt.body, depth)?;
            expr_ok(&repeat_stmt.condition, child)
        }
        Statement::If(if_stmt) => {
            expr_ok(&if_stmt.condition, child)?;
            block_ok(&if_stmt.then_branch, depth)?;
            if let Some(else_branch) = &if_stmt.else_branch {
                block_ok(else_branch, depth)?;
            }
            Ok(())
        }
        Statement::Return(return_stmt) => opt_expr_ok(&return_stmt.value, child),
        Statement::Expression(expr) => expr_ok(expr, child),
    }
}

fn block_ok(block: &BlockStatement, depth: usize) -> DepthResult {
    check_depth(depth)?;
    for stmt in &block.0 {
        stmt_ok(stmt, depth + 1)?;
    }
    Ok(())
}

fn item_ok(item: &ItemStatement, depth: usize) -> DepthResult {
    check_depth(depth)?;
    let child = depth + 1;
    match item {
        ItemStatement::Enum(enum_item) => {
            for variant in &enum_item.variants {
                match &variant.fields {
                    VariantFields::Unit => {}
                    VariantFields::Tuple(types) => {
                        for ty in types {
                            type_ok(ty, child)?;
                        }
                    }
                    VariantFields::Struct(fields) => {
                        for field in fields {
                            type_ok(&field.ty, child)?;
                        }
                    }
                }
            }
            Ok(())
        }
        ItemStatement::Struct(struct_item) => {
            for field in &struct_item.fields {
                type_ok(&field.ty, child)?;
            }
            Ok(())
        }
        ItemStatement::Function(func) => {
            params_ok(&func.params, child)?;
            type_opt_ok(&func.return_ty, child)?;
            block_ok(&func.body, depth)
        }
    }
}

fn params_ok(params: &[FunctionParam], depth: usize) -> DepthResult {
    for param in params {
        type_opt_ok(&param.ty, depth)?;
    }
    Ok(())
}

fn expr_ok(expr: &ExpressionNode, depth: usize) -> DepthResult {
    check_depth(depth)?;
    let child = depth + 1;
    match &expr.node {
        Expression::Literal(_)
        | Expression::Identifier(_)
        | Expression::Environment(_)
        | Expression::Path(_) => Ok(()),
        Expression::Tuple(tuple) => {
            for item in &tuple.0 {
                expr_ok(item, child)?;
            }
            Ok(())
        }
        Expression::Array(array) => {
            for item in &array.0 {
                expr_ok(item, child)?;
            }
            Ok(())
        }
        Expression::Map(map) => {
            for (key, value) in &map.0 {
                expr_ok(key, child)?;
                expr_ok(value, child)?;
            }
            Ok(())
        }
        Expression::Table(table) => {
            for entry in &table.entries {
                match entry {
                    TableEntry::Positional(value) => expr_ok(value, child)?,
                    TableEntry::KeyValue { key, value } => {
                        expr_ok(key, child)?;
                        expr_ok(value, child)?;
                    }
                }
            }
            Ok(())
        }
        Expression::Closure(closure) => {
            params_ok(&closure.params, child)?;
            block_ok(&closure.body, depth)
        }
        Expression::Range(range) => {
            opt_box_expr_ok(range.begin.as_deref(), child)?;
            opt_box_expr_ok(range.end.as_deref(), child)
        }
        Expression::Slice(slice) => {
            expr_ok(&slice.object, child)?;
            opt_box_expr_ok(slice.range.node.begin.as_deref(), child)?;
            opt_box_expr_ok(slice.range.node.end.as_deref(), child)
        }
        Expression::Assign(assign) => {
            expr_ok(&assign.object, child)?;
            expr_ok(&assign.value, child)
        }
        Expression::Call(call) => {
            expr_ok(&call.func, child)?;
            for arg in &call.args {
                expr_ok(arg, child)?;
            }
            Ok(())
        }
        Expression::Try(inner) | Expression::Await(inner) => expr_ok(inner, child),
        Expression::Prefix(prefix) => expr_ok(&prefix.rhs, child),
        Expression::Binary(binary) => {
            expr_ok(&binary.lhs, child)?;
            expr_ok(&binary.rhs, child)
        }
        Expression::IndexGet(index) => {
            expr_ok(&index.object, child)?;
            expr_ok(&index.index, child)
        }
        Expression::IndexSet(index) => {
            expr_ok(&index.object, child)?;
            expr_ok(&index.index, child)?;
            expr_ok(&index.value, child)
        }
        Expression::PropertyGet(get) => expr_ok(&get.object, child),
        Expression::PropertySet(set) => {
            expr_ok(&set.object, child)?;
            expr_ok(&set.value, child)
        }
        Expression::CallMethod(call) => {
            expr_ok(&call.object, child)?;
            for arg in &call.args {
                expr_ok(arg, child)?;
            }
            Ok(())
        }
        Expression::StructExpr(struct_expr) => {
            for field in &struct_expr.fields {
                expr_ok(&field.value, child)?;
            }
            Ok(())
        }
        Expression::Match(match_expr) => {
            expr_ok(&match_expr.scrutinee, child)?;
            for arm in &match_expr.arms {
                pattern_ok(&arm.pattern, child)?;
                opt_expr_ok(&arm.guard, child)?;
                match &arm.body {
                    MatchArmBody::Expression(body) => expr_ok(body, child)?,
                    MatchArmBody::Block(block) => block_ok(block, depth)?,
                }
            }
            Ok(())
        }
    }
}

fn opt_expr_ok(expr: &Option<ExpressionNode>, depth: usize) -> DepthResult {
    match expr {
        Some(expr) => expr_ok(expr, depth),
        None => Ok(()),
    }
}

fn opt_box_expr_ok(expr: Option<&ExpressionNode>, depth: usize) -> DepthResult {
    match expr {
        Some(expr) => expr_ok(expr, depth),
        None => Ok(()),
    }
}

fn pattern_ok(pattern: &Pattern, depth: usize) -> DepthResult {
    check_depth(depth)?;
    let child = depth + 1;
    match pattern {
        Pattern::Wildcard | Pattern::Identifier(_) | Pattern::Literal(_) => Ok(()),
        Pattern::Tuple(items) => {
            for item in items {
                pattern_ok(item, child)?;
            }
            Ok(())
        }
        Pattern::Struct(struct_pat) => {
            for field in &struct_pat.fields {
                pattern_ok(&field.pattern, child)?;
            }
            Ok(())
        }
        Pattern::Enum(enum_pat) => match &enum_pat.fields {
            PatternFields::Unit => Ok(()),
            PatternFields::Tuple(items) => {
                for item in items {
                    pattern_ok(item, child)?;
                }
                Ok(())
            }
            PatternFields::Struct { fields, .. } => {
                for field in fields {
                    pattern_ok(&field.pattern, child)?;
                }
                Ok(())
            }
        },
        Pattern::Or(items) => {
            for item in items {
                pattern_ok(item, child)?;
            }
            Ok(())
        }
    }
}

fn type_opt_ok(ty: &Option<TypeExpression>, depth: usize) -> DepthResult {
    match ty {
        Some(ty) => type_ok(ty, depth),
        None => Ok(()),
    }
}

fn type_ok(ty: &TypeExpression, depth: usize) -> DepthResult {
    check_depth(depth)?;
    let child = depth + 1;
    match ty {
        TypeExpression::Any
        | TypeExpression::Null
        | TypeExpression::Boolean
        | TypeExpression::Byte
        | TypeExpression::Integer
        | TypeExpression::Float
        | TypeExpression::Char
        | TypeExpression::String
        | TypeExpression::UserDefined(_) => Ok(()),
        TypeExpression::Array(inner) => type_ok(inner, child),
        TypeExpression::Tuple(items) => {
            for item in items {
                type_ok(item, child)?;
            }
            Ok(())
        }
    }
}
