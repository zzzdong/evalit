mod ast;
mod limits;
mod lowering;
mod mir;
mod parser;
mod regalloc;
mod semantic;
mod symbol;
mod typing;
mod verifier;

// 挂在 compiler 下，才能访问 ir / ast / symbol 这些私有子模块里的纯函数。
#[cfg(test)]
#[path = "unit_tests.rs"]
mod unit_tests;

use std::sync::Arc;

use log::debug;
use typing::{TypeChecker, TypeContext, TypeError};

use crate::Environment;
use crate::bytecode::Module;
use crate::compiler::ast::syntax::Span;
use crate::compiler::mir::builder::MirBuilder;
use crate::compiler::mir::ids::MirFunctionId;
use crate::compiler::mir::module::{MirFunction, MirModule};
use crate::compiler::symbol::SymbolTable;
use parser::ParseError;

use lowering::ASTLower;
use semantic::{SemanticAnalyzer, SemanticError};

pub use mir::inst::SourceSpan;
pub use verifier::{VerifyError, verify};

pub fn compile<'i>(
    script: &'i str,
    env: &crate::Environment,
) -> Result<Arc<crate::Module>, CompileError<'i>> {
    Compiler::new().compile(script, env)
}

#[derive(Debug, Clone, Copy)]
struct LineCol {
    line: usize,
    col: usize,
}

impl From<(usize, usize)> for LineCol {
    fn from(value: (usize, usize)) -> Self {
        Self {
            line: value.0,
            col: value.1,
        }
    }
}

#[derive(Debug, Clone)]
pub struct CompileError<'i> {
    kind: ErrorKind,
    span: &'i str,
    line_col: LineCol,
}

/// 编译错误的对外稳定分类（不暴露内部 `ParseError` / `TypeError` 结构）。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CompileErrorKind {
    Parse,
    Type,
    Semantic,
    Verify,
    Limit,
}

impl CompileErrorKind {
    /// 小写分类名，便于日志与结构化匹配。
    pub fn as_str(self) -> &'static str {
        match self {
            CompileErrorKind::Parse => "parse",
            CompileErrorKind::Type => "type",
            CompileErrorKind::Semantic => "semantic",
            CompileErrorKind::Verify => "verify",
            CompileErrorKind::Limit => "limit",
        }
    }
}

impl std::fmt::Display for CompileErrorKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(self.as_str())
    }
}

impl<'i> CompileError<'i> {
    pub(crate) fn new(input: &'i str, error: ErrorKind) -> Self {
        let line_col = error.line_col(input).unwrap_or(LineCol { line: 0, col: 0 });
        let error_span = error.span();
        let span = span_text(input, error_span.start, error_span.end);
        Self {
            kind: error,
            span,
            line_col,
        }
    }

    /// 编译错误的稳定分类。
    pub fn kind(&self) -> CompileErrorKind {
        match &self.kind {
            ErrorKind::Parse(_) => CompileErrorKind::Parse,
            ErrorKind::Type(_) => CompileErrorKind::Type,
            ErrorKind::Semantic(_) => CompileErrorKind::Semantic,
            ErrorKind::Verify(_) => CompileErrorKind::Verify,
            ErrorKind::Limit(_) => CompileErrorKind::Limit,
        }
    }

    /// 1-based 行号。
    pub fn line(&self) -> usize {
        self.line_col.line
    }

    /// 1-based 列号。
    pub fn col(&self) -> usize {
        self.line_col.col
    }

    /// 出错的源码片段；无具体位置（如资源上限错误）时为空串。
    pub fn span_text(&self) -> &'i str {
        self.span
    }

    /// 不含位置信息的错误详情，适合日志 / 前端展示。
    pub fn detail(&self) -> String {
        self.kind.to_string()
    }
}

/// 错误 span 是字节偏移，pest 的 `Pos(n)` 错误用 `(n, n+1)` 表示「出错处
/// 的一个字符」。多字节 UTF-8 会让 `n+1` 落在字符内部，输入末尾还会越界，
/// 直接切片会 panic。这里统一收敛到合法的字符边界。
fn span_text(input: &str, start: usize, end: usize) -> &str {
    if let Some(text) = input.get(start..end.max(start)) {
        return text;
    }
    let Some(rest) = input.get(start..) else {
        return "";
    };
    match rest.chars().next() {
        Some(c) => &rest[..c.len_utf8()],
        None => "",
    }
}

impl<'i> std::fmt::Display for CompileError<'i> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if self.span.is_empty() {
            write!(
                f,
                "Compile error at line: {}, col: {}: {}",
                self.line_col.line, self.line_col.col, self.kind
            )
        } else {
            write!(
                f,
                "Error on {} at line: {}, col: {}: {}",
                self.span, self.line_col.line, self.line_col.col, self.kind
            )
        }
    }
}

impl<'i> std::error::Error for CompileError<'i> {}

#[derive(Debug, Clone)]
pub enum ErrorKind {
    // Io(std::io::Error),
    Parse(ParseError),
    Type(TypeError),
    Semantic(SemanticError),
    Verify(String),
    /// 输入超过编译期静态资源上限（源码大小、括号嵌套深度、AST 深度）。
    Limit(String),
}

impl ErrorKind {
    fn line_col(&self, input: &str) -> Option<LineCol> {
        match self {
            ErrorKind::Parse(ParseError { span, .. }) => span.line_col(input).map(Into::into),
            ErrorKind::Type(TypeError { span, .. }) => span.line_col(input).map(Into::into),
            ErrorKind::Semantic(SemanticError { span, .. }) => span.line_col(input).map(Into::into),
            ErrorKind::Verify(_) => Some(LineCol { line: 1, col: 1 }),
            ErrorKind::Limit(_) => Some(LineCol { line: 1, col: 1 }),
        }
    }

    fn span(&self) -> Span {
        match self {
            ErrorKind::Parse(ParseError { span, .. }) => *span,
            ErrorKind::Type(TypeError { span, .. }) => *span,
            ErrorKind::Semantic(SemanticError { span, .. }) => *span,
            ErrorKind::Verify(_) => Span { start: 0, end: 0 },
            ErrorKind::Limit(_) => Span { start: 0, end: 0 },
        }
    }
}

impl From<ParseError> for ErrorKind {
    fn from(error: ParseError) -> Self {
        ErrorKind::Parse(error)
    }
}

impl From<TypeError> for ErrorKind {
    fn from(error: TypeError) -> Self {
        ErrorKind::Type(error)
    }
}

impl From<SemanticError> for ErrorKind {
    fn from(error: SemanticError) -> Self {
        ErrorKind::Semantic(error)
    }
}

impl std::fmt::Display for ErrorKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ErrorKind::Parse(error) => write!(f, "Parse error: {error}"),
            ErrorKind::Type(error) => write!(f, "Type error: {error}"),
            ErrorKind::Semantic(error) => write!(f, "Semantic error: {error}"),
            ErrorKind::Verify(msg) => write!(f, "Verify error: {msg}"),
            ErrorKind::Limit(msg) => write!(f, "Limit error: {msg}"),
        }
    }
}

pub struct Compiler {}

impl Default for Compiler {
    fn default() -> Self {
        Self::new()
    }
}

impl Compiler {
    pub fn new() -> Self {
        Self {}
    }

    pub fn compile<'i>(
        &self,
        input: &'i str,
        env: &Environment,
    ) -> Result<Arc<Module>, CompileError<'i>> {
        match self.compile_inner(input, env) {
            Ok(module) => Ok(module),
            Err(err) => Err(CompileError::new(input, err)),
        }
    }

    fn compile_inner(&self, input: &str, env: &Environment) -> Result<Arc<Module>, ErrorKind> {
        // 解析前的静态资源上限：避免大输入 / 深嵌套把解析器或后续递归阶段
        // 的 Rust 栈打爆（abort 不可捕获）。
        limits::check_source_limits(input).map_err(ErrorKind::Limit)?;

        // 解析输入
        let ast = parser::parse_file(input)?;

        // 解析后的 AST 深度上限：拦截不增加括号深度的长链结构。
        limits::check_ast_depth(&ast).map_err(ErrorKind::Limit)?;

        debug!("AST: {ast:?}");

        let mut type_cx = TypeContext::new();
        type_cx.check_type_def(&ast.stmts)?;

        // 语义分析
        let mut analyzer = SemanticAnalyzer::new(&type_cx);
        analyzer.analyze_program(&ast, env)?;

        // 类型检查
        let mut checker = TypeChecker::new(&type_cx);
        checker.check_program(&ast, env)?;
        let property_resolutions = checker.take_property_resolutions();

        // AST -> MIR：唯一的中间表示。AST lowering 直接写 MirModule；
        // SSA 构造、验证与优化全部在 MIR 上进行，没有旧 HIR/SSA 层。
        let mut module = MirModule::new();
        let main_id = module.ensure_main_placeholder();
        let mut main_func = MirFunction::new(main_id, None, 0);
        {
            let mut builder = MirBuilder::new(&mut module, &mut main_func);
            let mut lower = ASTLower::new(&mut builder, SymbolTable::new(), env, &type_cx)
                .with_property_resolutions(&property_resolutions);
            lower.lower_program(ast);
        }
        main_func.name = Some("main".to_string());
        main_func.signature.name = Some("main".to_string());
        module.define_function(main_id, main_func);

        mir::ssa::convert_module_to_ssa(&mut module)
            .map_err(|e| ErrorKind::Verify(format!("MIR SSA: {e}")))?;

        let symbols: Vec<(MirFunctionId, String)> = module
            .functions
            .iter()
            .filter_map(|f| {
                let name = if f.id == MirFunctionId::new(0) {
                    "main".to_string()
                } else {
                    f.name.clone()?
                };
                Some((f.id, name))
            })
            .collect();
        for (id, name) in symbols {
            module.function_symbols.insert(id, name);
        }

        mir::verify_mir(&module).map_err(|e| ErrorKind::Verify(format!("MIR verify: {e}")))?;
        mir::optimize_mir(&mut module)
            .map_err(|e| ErrorKind::Verify(format!("MIR optimize: {e}")))?;

        let module = mir::codegen::compile_module(&module)
            .map_err(|e| ErrorKind::Verify(format!("MIR codegen: {e}")))?
            .with_source(input);

        // 字节码验证：在编译产出后对 Module 进行静态检查
        verifier::verify(&module).map_err(|e| ErrorKind::Verify(format!("{e}")))?;

        Ok(Arc::new(module))
    }
}
