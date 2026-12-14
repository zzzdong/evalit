mod ast;
mod codegen;
mod ir;
mod lowering;
mod parser;
mod regalloc;
mod semantic;
mod symbol;
mod typing;

// 挂在 compiler 下，才能访问 ir / ast / symbol 这些私有子模块里的纯函数。
#[cfg(test)]
#[path = "unit_tests.rs"]
mod unit_tests;

use std::collections::HashMap;
use std::sync::Arc;

use ir::IrUnit;
use ir::builder::{InstBuilder, IrBuilder};
use log::debug;
use typing::{TypeChecker, TypeContext, TypeError};

use crate::Environment;
use crate::bytecode::{Module, Register};
use crate::compiler::ast::syntax::Span;
use crate::compiler::symbol::SymbolTable;
use parser::ParseError;

use codegen::Codegen;
use lowering::ASTLower;
use semantic::{SemanticAnalyzer, SemanticError};

pub(crate) use ir::Instruction;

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

        // println!("after SSA:\n{}", unit.control_flow_graph);

        // panic!("debug");

        // code generation, IR -> bytecode
        let mut codegen = Codegen::new(&Register::general());
        let insts = codegen.generate_code(unit.control_flow_graph);

        let mut instructions = insts.to_vec();
        let mut debug_instructions = codegen.debug_insts().clone();

        let mut symtab = HashMap::new();
        // relocate symbol table
        let mut offset = instructions.len();
        for mut func in unit.functions.into_iter() {
            let mut ssa_builder = ir::SSABuilder::new(&mut func.control_flow_graph);
            ssa_builder.convert_to_ssa();

            let mut codegen = Codegen::new(&Register::general());
            // generate_code 返回的是借用 codegen 的切片，先转成 owned 再读 debug_insts。
            let insts = codegen.generate_code(func.control_flow_graph).to_vec();
            // 调试指令的函数内偏移必须先按本函数的起始 pc 重定位，再推进 offset。
            let func_offset = offset;
            symtab.insert(func.id, func_offset);
            debug_instructions.extend(
                codegen
                    .debug_insts()
                    .iter()
                    .map(|(id, inst)| (*id + func_offset, inst.clone())),
            );
            offset += insts.len();
            instructions.extend(insts);
        }

        let module = Module {
            name: None,
            constants: unit.constants,
            symtab,
            instructions: instructions.to_vec(),
            debug_instructions,
        };

        // 字节码验证：在编译产出后对 Module 进行静态检查
        verifier::verify(&module)
            .map_err(|e| ErrorKind::Verify(format!("{e:?}")))?;

        Ok(Arc::new(module))
    }
}

// ============================================================================
// 字节码验证器（内联模块，避免 src/compiler.rs 与 src/compiler/ 目录冲突）
// ============================================================================
mod verifier {
    use crate::bytecode::{Bytecode, Module, Opcode, Operand};

    /// 验证错误类型
    #[derive(Debug, PartialEq, Eq)]
    pub enum VerifyError {
        /// 跳转目标越界
        JumpTargetOutOfBounds { pc: usize, target: isize },
        /// 不支持的操作数类型
        UnsupportedOperand { pc: usize, operand: Operand },
    }

    /// 验证结果
    pub type VerifyResult = Result<(), VerifyError>;

    /// 对外公开的验证入口
    /// 检查所有跳转目标是否在指令范围内
    pub fn verify(module: &Module) -> VerifyResult {
        for (pc, inst) in module.instructions.iter().enumerate() {
            match inst.opcode {
                Opcode::Jump => {
                    let offset = match inst.operands[0] {
                        Operand::Immd(off) => off,
                        _ => return Err(VerifyError::UnsupportedOperand { pc, operand: inst.operands[0] }),
                    };
                    let target = pc as isize + offset;
                    if target < 0 || target >= module.instructions.len() as isize {
                        return Err(VerifyError::JumpTargetOutOfBounds { pc, target });
                    }
                }
                Opcode::BrIf => {
                    let true_offset = match inst.operands[1] {
                        Operand::Immd(off) => off,
                        _ => return Err(VerifyError::UnsupportedOperand { pc, operand: inst.operands[1] }),
                    };
                    let false_offset = match inst.operands[2] {
                        Operand::Immd(off) => off,
                        _ => return Err(VerifyError::UnsupportedOperand { pc, operand: inst.operands[2] }),
                    };
                    let true_target = pc as isize + true_offset;
                    let false_target = pc as isize + false_offset;
                    if true_target < 0 || true_target >= module.instructions.len() as isize {
                        return Err(VerifyError::JumpTargetOutOfBounds { pc, target: true_target });
                    }
                    if false_target < 0 || false_target >= module.instructions.len() as isize {
                        return Err(VerifyError::JumpTargetOutOfBounds { pc, target: false_target });
                    }
                }
                _ => {}
            }
        }

        Ok(())
    }

    #[cfg(test)]
    mod tests {
        use super::*;
        use crate::bytecode::Register;

        #[test]
        fn verify_jump_target_out_of_bounds() {
            let module = Module {
                name: None,
                constants: vec![],
                symtab: std::collections::HashMap::new(),
                instructions: vec![
                    Bytecode::triple(Opcode::Jump, Operand::Immd(100), Operand::Immd(0), Operand::Immd(0)),
                    Bytecode::empty(Opcode::Halt),
                ],
                debug_instructions: Default::default(),
            };

            let result = verify(&module);
            assert!(result.is_err());
            match result.unwrap_err() {
                VerifyError::JumpTargetOutOfBounds { pc, target } => {
                    assert_eq!(pc, 0);
                    assert_eq!(target, 100);
                }
                _ => panic!("expected JumpTargetOutOfBounds"),
            }
        }

        #[test]
        fn verify_valid_module() {
            let module = Module {
                name: None,
                constants: vec![],
                symtab: std::collections::HashMap::new(),
                instructions: vec![
                    Bytecode::triple(Opcode::LoadConst, Operand::Register(Register::R1), Operand::Immd(0), Operand::Immd(0)),
                    Bytecode::empty(Opcode::Halt),
                ],
                debug_instructions: Default::default(),
            };

            let result = verify(&module);
            assert!(result.is_ok());
        }
    }
}
