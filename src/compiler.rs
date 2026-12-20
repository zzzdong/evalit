mod ast;
#[allow(dead_code)]
mod codegen;
mod ir;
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

use ir::IrUnit;
use ir::builder::{InstBuilder, IrBuilder};
use log::debug;
use typing::{TypeChecker, TypeContext, TypeError};

use crate::Environment;
use crate::bytecode::Module;
use crate::compiler::ast::syntax::Span;
use crate::compiler::symbol::SymbolTable;
use parser::ParseError;

use lowering::ASTLower;
use semantic::{SemanticAnalyzer, SemanticError};

pub(crate) use ir::Instruction;

pub use verifier::{VerifyError, verify, verify_phi_arguments};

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

impl<'i> CompileError<'i> {
    pub fn new(input: &'i str, error: ErrorKind) -> Self {
        let line_col = error.line_col(input).unwrap_or(LineCol { line: 0, col: 0 });
        let error_span = error.span();
        let span = span_text(input, error_span.start, error_span.end);
        Self {
            kind: error,
            span,
            line_col,
        }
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
        write!(
            f,
            "Error on {}@{:?}, detail: {:?}",
            self.span, self.line_col, self.kind
        )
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
}

impl ErrorKind {
    fn line_col(&self, input: &str) -> Option<LineCol> {
        match self {
            ErrorKind::Parse(ParseError { span, .. }) => span.line_col(input).map(Into::into),
            ErrorKind::Type(TypeError { span, .. }) => span.line_col(input).map(Into::into),
            ErrorKind::Semantic(SemanticError { span, .. }) => span.line_col(input).map(Into::into),
            ErrorKind::Verify(_) => Some(LineCol { line: 1, col: 1 }),
        }
    }

    fn span(&self) -> Span {
        match self {
            ErrorKind::Parse(ParseError { span, .. }) => *span,
            ErrorKind::Type(TypeError { span, .. }) => *span,
            ErrorKind::Semantic(SemanticError { span, .. }) => *span,
            ErrorKind::Verify(_) => Span { start: 0, end: 0 },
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
            ErrorKind::Type(error) => write!(f, "Type error: {error:?}"),
            ErrorKind::Semantic(error) => write!(f, "Semantic error: {error:?}"),
            ErrorKind::Verify(msg) => write!(f, "Verify error: {msg}"),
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
        // 解析输入
        let ast = parser::parse_file(input)?;

        debug!("AST: {ast:?}");

        let mut type_cx = TypeContext::new();
        type_cx.check_type_def(&ast.stmts)?;

        // 语义分析
        let mut analyzer = SemanticAnalyzer::new(&type_cx);
        analyzer.analyze_program(&ast, env)?;

        // 类型检查
        let mut checker = TypeChecker::new(&type_cx);
        checker.check_program(&ast, env)?;

        // IR生成, AST -> IR
        let mut unit = IrUnit::new();
        let builder: &mut dyn InstBuilder = &mut IrBuilder::new(&mut unit);
        let mut lower = ASTLower::new(builder, SymbolTable::new(), env, &type_cx);
        lower.lower_program(ast);

        // println!("before SSA:\n{}", unit.control_flow_graph);

        // AST -> SSA：主 CFG 与下面的每个函数 CFG 都要转换（phi 用块参数表达）。
        let mut ssa_builder = ir::SSABuilder::new(&mut unit.control_flow_graph);
        ssa_builder.convert_to_ssa();
        for func in unit.functions.iter_mut() {
            let mut ssa_builder = ir::SSABuilder::new(&mut func.control_flow_graph);
            ssa_builder.convert_to_ssa();
        }

        // phi 参数个数检查必须在 codegen 之前：字节码里没有记录实参个数，
        // 数量不一致时 `store_jump_args` 的 zip 会静默截断。
        verifier::verify_phi_arguments(&unit).map_err(|e| ErrorKind::Verify(format!("{e}")))?;

        // HIR/SSA -> MIR -> MIR verifier -> MIR 优化 -> bytecode 后端。
        let mut mir_module =
            mir::lower_ir_unit(&unit).map_err(|e| ErrorKind::Verify(format!("MIR lower: {e}")))?;
        mir::verify_mir(&mir_module).map_err(|e| ErrorKind::Verify(format!("MIR verify: {e}")))?;
        mir::optimize_mir(&mut mir_module)
            .map_err(|e| ErrorKind::Verify(format!("MIR optimize: {e}")))?;

        let module = mir::codegen::compile_module(&mir_module)
            .map_err(|e| ErrorKind::Verify(format!("MIR codegen: {e}")))?;

        // 字节码验证：在编译产出后对 Module 进行静态检查
        verifier::verify(&module).map_err(|e| ErrorKind::Verify(format!("{e}")))?;

        Ok(Arc::new(module))
    }
}
