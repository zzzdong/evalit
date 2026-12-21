use std::sync::OnceLock;

use pest::{
    Parser,
    iterators::{Pair, Pairs},
    pratt_parser::{Assoc, Op, PrattParser},
};

use super::ast::syntax::*;

#[derive(Debug, Clone)]
pub struct ParseError {
    pub error: Box<pest::error::Error<Rule>>,
    pub span: Span,
}

impl ParseError {
    pub fn with_message(span: pest::Span<'_>, message: impl ToString) -> Self {
        let error = pest::error::Error::<Rule>::new_from_span(
            pest::error::ErrorVariant::CustomError {
                message: message.to_string(),
            },
            span,
        );
        ParseError {
            error: Box::new(error),
            span: Span::new(span.start(), span.end()),
        }
    }
}

impl std::fmt::Display for ParseError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.error)
    }
}

impl From<pest::error::Error<Rule>> for ParseError {
    fn from(e: pest::error::Error<Rule>) -> Self {
        let span = match e.location {
            pest::error::InputLocation::Pos(pos) => Span::new(pos, pos + 1),
            pest::error::InputLocation::Span(span) => Span::new(span.0, span.1),
        };

        Self {
            error: Box::new(e),
            span,
        }
    }
}

impl std::error::Error for ParseError {}

type Result<T> = std::result::Result<T, ParseError>;

impl Span {
    fn from_pair(pair: &Pair<Rule>) -> Self {
        Span::new(pair.as_span().start(), pair.as_span().end())
    }
}

#[derive(pest_derive::Parser)]
#[grammar = "compiler/ast/grammar.pest"]
struct PestParser;

pub fn parse_file(input: &str) -> Result<Program> {
    let mut pairs = PestParser::parse(Rule::program, input)?;

    let pair = pairs.next().unwrap();
    parse_program(pair)
}

pub(crate) fn parse_expression_input(input: &str) -> Result<ExpressionNode> {
    let pairs = PestParser::parse(Rule::expression, input)?;
    parse_expression_pairs(pairs)
}

pub(crate) fn parse_statement_input(input: &str) -> Result<StatementNode> {
    let pair = PestParser::parse(Rule::statement, input)
        .unwrap()
        .next()
        .unwrap();
    parse_statement(pair)
}

static PRATT_PARSER: OnceLock<PrattParser<Rule>> = OnceLock::new();

fn pratt_parser() -> &'static PrattParser<Rule> {
    // reference: https://doc.rust-lang.org/nightly/reference/expressions.html
    PRATT_PARSER.get_or_init(|| {
        PrattParser::new()
            .op(Op::infix(Rule::assign_operator, Assoc::Right)
                | Op::infix(Rule::add_assign_operator, Assoc::Right)
                | Op::infix(Rule::sub_assign_operator, Assoc::Right)
                | Op::infix(Rule::mul_assign_operator, Assoc::Right)
                | Op::infix(Rule::div_assign_operator, Assoc::Right)
                | Op::infix(Rule::rem_assign_operator, Assoc::Right))
            .op(Op::infix(Rule::range_operator, Assoc::Left))
            .op(Op::infix(Rule::or_operator, Assoc::Left))
            .op(Op::infix(Rule::and_operator, Assoc::Left))
            .op(Op::infix(Rule::equal_operator, Assoc::Left)
                | Op::infix(Rule::not_equal_operator, Assoc::Left)
                | Op::infix(Rule::less_operator, Assoc::Left)
                | Op::infix(Rule::less_equal_operator, Assoc::Left)
                | Op::infix(Rule::greater_operator, Assoc::Left)
                | Op::infix(Rule::greater_equal_operator, Assoc::Left))
            .op(Op::infix(Rule::add_operator, Assoc::Left)
                | Op::infix(Rule::sub_operator, Assoc::Left))
            .op(Op::infix(Rule::mul_operator, Assoc::Left)
                | Op::infix(Rule::div_operator, Assoc::Left)
                | Op::infix(Rule::rem_operator, Assoc::Left))
            .op(Op::infix(Rule::pow_operator, Assoc::Right))
            .op(Op::prefix(Rule::negative_operator)
                | Op::prefix(Rule::not_operator)
                | Op::prefix(Rule::length_operator))
            .op(Op::postfix(Rule::try_operator))
            .op(Op::infix(Rule::as_operator, Assoc::Left))
            .op(Op::infix(Rule::dot_operator, Assoc::Left))
            .op(Op::postfix(Rule::try_operator)
                | Op::postfix(Rule::await_operator)
                | Op::postfix(Rule::member_operator)
                | Op::postfix(Rule::call_operator)
                | Op::postfix(Rule::index_operator))
            .op(Op::postfix(Rule::slice_operator))
            .op(Op::infix(Rule::path_operator, Assoc::Left))
    })
}

fn parse_program(pair: Pair<Rule>) -> Result<Program> {
    let mut program = Program::new();
    for item in pair.into_inner() {
        match item.as_rule() {
            Rule::statement => {
                let statement = parse_statement(item)?;
                program.stmts.push(statement);
            }
            Rule::EOI => {
                break;
            }
            _ => unreachable!("{item:?}"),
        }
    }

    Ok(program)
}

fn parse_statement(pair: Pair<Rule>) -> Result<StatementNode> {
    let span = Span::from_pair(&pair);
    let pair = pair.into_inner().next().unwrap();

    let stmt = match pair.as_rule() {
        Rule::expression_statement => {
            let expression = parse_expression(pair)?;
            Statement::Expression(expression)
        }
        Rule::item_statement => {
            let stat = parse_item_statement(pair)?;
            Statement::Item(stat)
        }
        Rule::empty_statement => Statement::Empty,
        Rule::let_statement => {
            let stat = parse_let_statement(pair)?;
            Statement::Let(stat)
        }
        Rule::loop_statement => {
            let stat = parse_loop_statement(pair)?;
            Statement::Loop(stat)
        }
        Rule::while_statement => {
            let stat = parse_while_statement(pair)?;
            Statement::While(stat)
        }
        Rule::repeat_statement => {
            let stat = parse_repeat_statement(pair)?;
            Statement::Repeat(stat)
        }
        Rule::for_statement => {
            let stat = parse_for_statement(pair)?;
            Statement::For(stat)
        }
        Rule::if_statement => {
            let stat = parse_if_statement(pair)?;
            Statement::If(stat)
        }
        Rule::match_statement => {
            let inner = pair.into_inner().next().unwrap();
            let expression = parse_match_expression(inner)?;
            Statement::Expression(expression)
        }
        Rule::return_statement => {
            let stat = parse_return_statement(pair)?;
            Statement::Return(stat)
        }
        Rule::break_statement => Statement::Break,
        Rule::continue_statement => Statement::Continue,
        // grammar 保留了 switch，但 AST/lowering/VM 尚未实现；
        // 必须在解析层返回编译错误，不能让语法合法输入触发 panic。
        Rule::switch_statement => {
            return Err(ParseError::with_message(
                pair.as_span(),
                "switch statement is not supported yet",
            ));
        }
        _ => unreachable!("unknown statement: {pair:?}"),
    };

    Ok(AstNode::new(stmt, span))
}

fn parse_item_statement(pair: Pair<Rule>) -> Result<ItemStatement> {
    let stat = pair.into_inner().next().unwrap();

    match stat.as_rule() {
        Rule::enum_item => Ok(ItemStatement::Enum(parse_enum_item(stat))),
        Rule::struct_item => Ok(ItemStatement::Struct(parse_struct_item(stat))),
        Rule::fn_item => parse_function_item(stat).map(ItemStatement::Function),
        _ => unreachable!("unknown item statement: {stat:?}"),
    }
}

fn parse_enum_item(pair: Pair<Rule>) -> EnumItem {
    let mut pairs = pair.into_inner();

    let name = pairs.next().unwrap().as_str().to_string();

    // 变体列表在 grammar 里是可选的（`enum E {}`），没有 inner pair 时不能 unwrap。
    let variants = match pairs.next() {
        Some(list) => list.into_inner().map(parse_enum_field).collect(),
        None => Vec::new(),
    };

    EnumItem { name, variants }
}

fn parse_enum_field(pair: Pair<Rule>) -> EnumVariant {
    let mut pairs = pair.into_inner();

    let name = pairs.next().unwrap().as_str().to_string();
    let fields = match pairs.next() {
        None => VariantFields::Unit,
        Some(list) => match list.as_rule() {
            Rule::type_list => VariantFields::Tuple(
                list.into_inner()
                    .map(parse_type_expression)
                    .collect::<Vec<_>>(),
            ),
            Rule::struct_field_list => VariantFields::Struct(
                list.into_inner()
                    .map(parse_struct_field)
                    .collect::<Vec<_>>(),
            ),
            _ => unreachable!("unknown enum variant payload: {list:?}"),
        },
    };

    EnumVariant { name, fields }
}

fn parse_struct_item(pair: Pair<Rule>) -> StructItem {
    let mut pairs = pair.into_inner();

    let name = pairs.next().unwrap().as_str().to_string();
    // `struct S {}` 的字段列表同样可选。
    let fields = match pairs.next() {
        Some(list) => list.into_inner().map(parse_struct_field).collect(),
        None => Vec::new(),
    };

    StructItem { name, fields }
}

fn parse_struct_field(pair: Pair<Rule>) -> StructField {
    let mut pairs = pair.into_inner();

    let name = pairs.next().unwrap().as_str().to_string();
    let ty = parse_type_expression(pairs.next().unwrap());

    StructField { name, ty }
}

fn parse_function_item(pair: Pair<Rule>) -> Result<FunctionItem> {
    let mut pairs = pair.into_inner();

    let name = pairs.next().unwrap().as_str().to_string();
    let mut params = pairs.next().unwrap().into_inner();
    let params = if let Some(params) = params.next() {
        params
            .into_inner()
            .map(|param| parse_function_param(param))
            .collect()
    } else {
        Vec::new()
    };
    let mut return_type = pairs.next().unwrap().into_inner();
    let return_ty = return_type.next().map(parse_type_expression);

    let body = parse_block(pairs.next().unwrap())?;
    Ok(FunctionItem {
        name,
        params,
        return_ty,
        body,
    })
}

fn parse_function_param(pair: Pair<Rule>) -> FunctionParam {
    let mut pairs = pair.into_inner();

    let name = pairs.next().unwrap().as_str().to_string();

    let ty = pairs.next().map(|pair| parse_type_expression(pair));

    FunctionParam { name, ty }
}

fn parse_let_statement(pair: Pair<Rule>) -> Result<LetStatement> {
    let mut pairs = pair.into_inner();

    let name = pairs.next().unwrap().as_str().to_string();

    let type_annotation = pairs.next().unwrap();

    let ty = type_annotation
        .into_inner()
        .next()
        .map(|pair| parse_type_expression(pair));

    let assignment = pairs.next().unwrap();

    let value = if let Some(pair) = assignment.into_inner().next() {
        Some(parse_expression(pair)?)
    } else {
        None
    };

    Ok(LetStatement { name, ty, value })
}

fn parse_loop_statement(pair: Pair<Rule>) -> Result<LoopStatement> {
    let inner = pair.into_inner().next().unwrap();
    let body = parse_block(inner)?;
    Ok(LoopStatement { body })
}

fn parse_while_statement(pair: Pair<Rule>) -> Result<WhileStatement> {
    let mut pairs = pair.into_inner();

    let condition = parse_expression(pairs.next().unwrap())?;
    let body = parse_block(pairs.next().unwrap())?;
    Ok(WhileStatement { condition, body })
}

fn parse_repeat_statement(pair: Pair<Rule>) -> Result<RepeatStatement> {
    let mut pairs = pair.into_inner();

    let body = parse_block(pairs.next().unwrap())?;
    let condition = parse_expression(pairs.next().unwrap())?;
    Ok(RepeatStatement { body, condition })
}

fn parse_for_statement(pair: Pair<Rule>) -> Result<ForStatement> {
    let mut pairs = pair.into_inner();

    let pattern_pair = pairs.next().unwrap();
    let mut patterns = Vec::new();
    for part in pattern_pair.into_inner() {
        patterns.push(parse_pattern(part)?);
    }
    let pat = if patterns.len() == 1 {
        patterns.pop().unwrap()
    } else {
        Pattern::Tuple(patterns)
    };
    let iterable = parse_expression(pairs.next().unwrap())?;
    let body = parse_block(pairs.next().unwrap())?;

    Ok(ForStatement {
        pat,
        iterable,
        body,
    })
}

fn parse_if_statement(pair: Pair<Rule>) -> Result<IfStatement> {
    let mut pairs = pair.into_inner();

    let condition = parse_expression(pairs.next().unwrap())?;
    let then_branch = parse_block(pairs.next().unwrap())?;
    let else_branch = pairs
        .next()
        .map(|pair| {
            let span = Span::from_pair(&pair);
            match pair.as_rule() {
                Rule::block => parse_block(pair),
                Rule::if_statement => parse_if_statement(pair)
                    .map(|item| BlockStatement(vec![AstNode::new(Statement::If(item), span)])),
                _ => unreachable!("unknown else_branch: {:?}", pair),
            }
        })
        .transpose()?;

    Ok(IfStatement {
        condition,
        then_branch,
        else_branch,
    })
}

fn parse_return_statement(pair: Pair<Rule>) -> Result<ReturnStatement> {
    let mut pairs = pair.into_inner();

    let value = pairs
        .next()
        .map(|pair| parse_expression(pair))
        .transpose()?;

    Ok(ReturnStatement { value })
}

fn parse_pattern(pair: Pair<Rule>) -> Result<Pattern> {
    let mut alternatives = Vec::new();
    for alt in pair.into_inner() {
        alternatives.push(parse_alternative_pattern(alt)?);
    }
    if alternatives.len() == 1 {
        Ok(alternatives.pop().unwrap())
    } else {
        Ok(Pattern::Or(alternatives))
    }
}

fn parse_alternative_pattern(pair: Pair<Rule>) -> Result<Pattern> {
    let pat = pair.into_inner().next().unwrap();

    match pat.as_rule() {
        Rule::wildcard_pattern => Ok(Pattern::Wildcard),
        Rule::identifier => Ok(Pattern::Identifier(parse_identifier(pat)?)),
        Rule::literal => Ok(Pattern::Literal(parse_literal(pat)?)),
        Rule::literal_pattern => {
            let literal_span = pat.as_span();
            let mut inner = pat.into_inner();
            let negative = inner
                .peek()
                .is_some_and(|pair| pair.as_rule() == Rule::negative_operator);
            if negative {
                inner.next();
            }
            let literal = parse_literal(inner.next().unwrap())?;
            if negative {
                match literal {
                    LiteralExpression::Integer(i) => {
                        Ok(Pattern::Literal(LiteralExpression::Integer(-i)))
                    }
                    LiteralExpression::Float(f) => {
                        Ok(Pattern::Literal(LiteralExpression::Float(-f)))
                    }
                    _ => Err(ParseError::with_message(
                        literal_span,
                        "only numeric literals can be negated in patterns",
                    )),
                }
            } else {
                Ok(Pattern::Literal(literal))
            }
        }
        Rule::tuple_pattern => {
            let tuple = pat
                .into_inner()
                .map(parse_pattern)
                .collect::<Result<Vec<_>>>()?;
            Ok(Pattern::Tuple(tuple))
        }
        Rule::struct_pattern => {
            let mut inner = pat.into_inner();
            let name_pair = inner.next().unwrap();
            let name = name_pair.as_str().to_string();
            let (fields, rest) = parse_pattern_fields(inner.next())?;
            Ok(Pattern::Struct(StructPattern { name, fields, rest }))
        }
        Rule::enum_pattern => {
            let mut inner = pat.into_inner();
            let path_pair = inner.next().unwrap();
            let path = parse_simple_path(path_pair)?;
            let fields = match inner.next() {
                None => PatternFields::Unit,
                Some(list) => match list.as_rule() {
                    Rule::enum_tuple_fields => PatternFields::Tuple(
                        list.into_inner()
                            .map(parse_pattern)
                            .collect::<Result<Vec<_>>>()?,
                    ),
                    Rule::enum_struct_fields => {
                        let (fields, rest) = parse_pattern_fields(list.into_inner().next())?;
                        PatternFields::Struct { fields, rest }
                    }
                    _ => unreachable!("unknown enum pattern fields: {list:?}"),
                },
            };
            Ok(Pattern::Enum(EnumPattern { path, fields }))
        }
        _ => unreachable!("unknown pattern: {pat:?}"),
    }
}

fn parse_pattern_fields(pair: Option<Pair<Rule>>) -> Result<(Vec<PatternField>, bool)> {
    let Some(list) = pair else {
        return Ok((Vec::new(), false));
    };
    let mut fields = Vec::new();
    let mut rest = false;
    for item in list.into_inner() {
        let item_span = item.as_span();
        let inner = item.into_inner().next().unwrap();
        match inner.as_rule() {
            Rule::pattern_rest => {
                if rest {
                    return Err(ParseError::with_message(
                        item_span,
                        "`..` may appear at most once in a pattern",
                    ));
                }
                rest = true;
            }
            Rule::pattern_field => {
                if rest {
                    return Err(ParseError::with_message(
                        item_span,
                        "`..` must be the last item in a pattern",
                    ));
                }
                let mut parts = inner.into_inner();
                let name_pair = parts.next().unwrap();
                let name = name_pair.as_str().to_string();
                let pattern = match parts.next() {
                    Some(pattern_pair) => parse_pattern(pattern_pair)?,
                    None => Pattern::Identifier(IdentifierExpression(AstNode::new(
                        name.clone(),
                        Span::from_pair(&name_pair),
                    ))),
                };
                fields.push(PatternField { name, pattern });
            }
            _ => unreachable!("unknown pattern field: {inner:?}"),
        }
    }
    Ok((fields, rest))
}

fn parse_match_expression(pair: Pair<Rule>) -> Result<ExpressionNode> {
    let span = Span::from_pair(&pair);
    let mut pairs = pair.into_inner();

    let scrutinee = parse_expression(pairs.next().unwrap())?;
    let mut arms = Vec::new();
    for arm_pair in pairs {
        if arm_pair.as_rule() != Rule::match_arm {
            continue;
        }
        let arm_span = Span::from_pair(&arm_pair);
        let mut parts = arm_pair.into_inner();
        let pattern_pair = parts.next().unwrap();
        let pattern = parse_pattern(pattern_pair)?;

        let mut guard = None;
        let mut body_pair = None;
        for part in parts {
            match part.as_rule() {
                Rule::match_guard => {
                    guard = Some(parse_expression(part.into_inner().next().unwrap())?);
                }
                Rule::match_arm_body => {
                    body_pair = Some(part);
                }
                _ => {}
            }
        }
        let body_pair = body_pair.unwrap();
        let body_inner = body_pair.into_inner().next().unwrap();
        let body = match body_inner.as_rule() {
            Rule::block => MatchArmBody::Block(parse_block(body_inner)?),
            Rule::expression | Rule::match_expression => {
                MatchArmBody::Expression(parse_expression_node(body_inner)?)
            }
            Rule::match_return => {
                let stmt_span = Span::from_pair(&body_inner);
                let value = body_inner
                    .into_inner()
                    .next()
                    .map(parse_expression)
                    .transpose()?;
                let stmt = Statement::Return(ReturnStatement { value });
                MatchArmBody::Block(BlockStatement(vec![AstNode::new(stmt, stmt_span)]))
            }
            Rule::return_statement => {
                let stmt_span = Span::from_pair(&body_inner);
                let stmt = Statement::Return(parse_return_statement(body_inner)?);
                MatchArmBody::Block(BlockStatement(vec![AstNode::new(stmt, stmt_span)]))
            }
            Rule::break_statement => {
                let stmt_span = Span::from_pair(&body_inner);
                MatchArmBody::Block(BlockStatement(vec![AstNode::new(
                    Statement::Break,
                    stmt_span,
                )]))
            }
            Rule::continue_statement => {
                let stmt_span = Span::from_pair(&body_inner);
                MatchArmBody::Block(BlockStatement(vec![AstNode::new(
                    Statement::Continue,
                    stmt_span,
                )]))
            }
            _ => unreachable!("unknown match arm body: {body_inner:?}"),
        };
        arms.push(MatchArm {
            pattern,
            guard,
            body,
            span: arm_span,
        });
    }

    Ok(AstNode::new(
        Expression::Match(MatchExpression {
            scrutinee: Box::new(scrutinee),
            arms,
        }),
        span,
    ))
}

fn parse_expression_node(pair: Pair<Rule>) -> Result<ExpressionNode> {
    match pair.as_rule() {
        Rule::expression => parse_expression(pair),
        Rule::match_expression => parse_match_expression(pair),
        _ => unreachable!("unexpected expression node: {pair:?}"),
    }
}

fn parse_block(pair: Pair<Rule>) -> Result<BlockStatement> {
    let mut statements = Vec::new();
    for inner in pair.into_inner() {
        // grammar 的 block 允许不带分号的裸 expression；它不是 statement 包装，
        // 直接交给 parse_statement 会落到 `unreachable!` 而 panic。
        if inner.as_rule() == Rule::expression {
            let span = Span::from_pair(&inner);
            statements.push(AstNode::new(
                Statement::Expression(parse_expression(inner)?),
                span,
            ));
        } else {
            statements.push(parse_statement(inner)?);
        }
    }
    Ok(BlockStatement(statements))
}

fn parse_type_expression(pair: Pair<Rule>) -> TypeExpression {
    let pair = pair.into_inner().next().unwrap();

    match pair.as_rule() {
        Rule::type_any => TypeExpression::Any,
        Rule::type_null => TypeExpression::Null,
        Rule::type_bool => TypeExpression::Boolean,
        Rule::type_byte => TypeExpression::Byte,
        Rule::type_int => TypeExpression::Integer,
        Rule::type_float => TypeExpression::Float,
        Rule::type_char => TypeExpression::Char,
        Rule::type_string => TypeExpression::String,
        Rule::type_user_defined => TypeExpression::UserDefined(pair.as_str().to_string()),
        Rule::type_array => TypeExpression::Array(Box::new(parse_type_expression(
            pair.into_inner().next().unwrap(),
        ))),
        Rule::type_tuple => {
            let tys = pair.into_inner().map(parse_type_expression).collect();
            TypeExpression::Tuple(tys)
        }
        _ => unreachable!("unknown type expression: {pair:?}"),
    }
}

fn parse_expression(pair: Pair<Rule>) -> Result<ExpressionNode> {
    let pairs = pair.into_inner();

    parse_expression_pairs(pairs)
}

fn parse_expression_pairs(pairs: Pairs<Rule>) -> Result<ExpressionNode> {
    pratt_parser()
        .map_primary(parse_primary)
        .map_prefix(parse_prefix)
        .map_postfix(parse_postfix)
        .map_infix(parse_infix)
        .parse(pairs)
}

fn parse_primary(pair: Pair<Rule>) -> Result<ExpressionNode> {
    match pair.as_rule() {
        Rule::identifier | Rule::literal | Rule::atom => parse_atom(pair),
        Rule::expression => parse_expression(pair),
        Rule::grouped_expression => parse_expression(pair.into_inner().next().unwrap()),
        Rule::struct_expression => parse_struct_expression(pair),
        Rule::match_expression => parse_match_expression(pair),
        _ => unreachable!("unknown primary: {:?}", pair),
    }
}

fn parse_prefix(op: Pair<Rule>, rhs: Result<ExpressionNode>) -> Result<ExpressionNode> {
    // Pratt 回调收到的是 Result：子表达式解析失败（例如整数字面量溢出）时
    // 必须先把错误传出去，不能在这里 unwrap 造成 panic。
    let rhs = rhs?;
    let span = Span::from_pair(&op).merge(&rhs.span());

    let prefix_op = op
        .as_str()
        .parse::<PrefixOp>()
        .map_err(|err| ParseError::with_message(op.as_span(), err.to_string()))?;

    let expr = Expression::Prefix(PrefixExpression {
        op: prefix_op,
        rhs: Box::new(rhs),
    });

    Ok(AstNode::new(expr, span))
}

fn parse_infix(
    lhs: Result<ExpressionNode>,
    op: Pair<Rule>,
    rhs: Result<ExpressionNode>,
) -> Result<ExpressionNode> {
    let lhs = lhs?;
    let rhs = rhs?;
    let span = lhs.span().merge(&rhs.span());

    let expr = match op.as_rule() {
        Rule::assign_operator => match &lhs.node {
            Expression::PropertyGet(PropertyGetExpression { object, property }) => {
                Expression::PropertySet(PropertySetExpression {
                    object: object.clone(),
                    property: property.clone(),
                    value: Box::new(rhs),
                })
            }
            Expression::IndexGet(IndexGetExpression { object, index }) => {
                Expression::IndexSet(IndexSetExpression {
                    object: object.clone(),
                    index: index.clone(),

                    value: Box::new(rhs),
                })
            }
            _ => Expression::Assign(AssignExpression {
                object: Box::new(lhs),
                value: Box::new(rhs),
            }),
        },
        Rule::add_assign_operator => create_assign_binary_expression(lhs, rhs, span, BinOp::Add),
        Rule::sub_assign_operator => create_assign_binary_expression(lhs, rhs, span, BinOp::Sub),
        Rule::mul_assign_operator => create_assign_binary_expression(lhs, rhs, span, BinOp::Mul),
        Rule::div_assign_operator => create_assign_binary_expression(lhs, rhs, span, BinOp::Div),
        Rule::rem_assign_operator => create_assign_binary_expression(lhs, rhs, span, BinOp::Rem),
        _ => {
            // grammar 里还有 pow 等尚未实现的运算符，BinOp::from_str 会失败；
            // 显式报编译错误，不要让 unwrap 把解释器带崩。
            let bin_op = op.as_str().parse::<BinOp>().map_err(|err| {
                ParseError::with_message(
                    op.as_span(),
                    format!("unsupported binary operator `{}`: {err}", op.as_str()),
                )
            })?;
            Expression::Binary(BinaryExpression {
                op: bin_op,
                lhs: Box::new(lhs),
                rhs: Box::new(rhs),
            })
        }
    };

    Ok(AstNode::new(expr, span))
}

fn create_assign_binary_expression(
    lhs: ExpressionNode,
    rhs: ExpressionNode,
    span: Span,
    bin_op: BinOp,
) -> Expression {
    let lhs_expr = lhs;
    let rhs_expr = rhs;

    if let Expression::PropertyGet(PropertyGetExpression { object, property }) =
        &lhs_expr.clone().node
    {
        // 构造 BinaryExpression 作为 PropertySet 的 value
        let binary = Expression::Binary(BinaryExpression {
            op: bin_op,
            lhs: Box::new(lhs_expr),
            rhs: Box::new(rhs_expr),
        });

        let binary_node = AstNode::new(binary, span);

        // 构造 PropertySetExpression
        Expression::PropertySet(PropertySetExpression {
            object: object.clone(),
            property: property.clone(),
            value: Box::new(binary_node),
        })
    } else {
        // 否则构造普通的 Assign + Binary 操作
        let binary = Expression::Binary(BinaryExpression {
            op: bin_op,
            lhs: Box::new(lhs_expr.clone()),
            rhs: Box::new(rhs_expr),
        });

        let binary_node = AstNode::new(binary, span);

        Expression::Assign(AssignExpression {
            object: Box::new(lhs_expr),
            value: Box::new(binary_node),
        })
    }
}

fn parse_postfix(lhs: Result<ExpressionNode>, op: Pair<Rule>) -> Result<ExpressionNode> {
    let lhs = lhs?;
    let span = lhs.span().merge(&Span::from_pair(&op));

    let object = Box::new(lhs);

    let expr = match op.as_rule() {
        Rule::try_operator => Expression::Try(object),
        Rule::member_operator => {
            let property = op.into_inner().next().unwrap().as_str().to_string();
            let expr = PropertyGetExpression { object, property };
            Expression::PropertyGet(expr)
        }
        Rule::call_operator => {
            let args = op.into_inner().next().unwrap();
            let args: Result<Vec<ExpressionNode>> =
                args.into_inner().map(parse_expression).collect();

            match object.node {
                Expression::PropertyGet(PropertyGetExpression { object, property }) => {
                    // Convert MemberExpression + Call to MethodCall
                    Expression::CallMethod(CallMethodExpression {
                        object,
                        method: property,
                        args: args?,
                    })
                }
                _ => {
                    // Normal function call
                    Expression::Call(CallExpression {
                        func: object,
                        args: args?,
                    })
                }
            }
        }
        Rule::index_operator => {
            let index = op.into_inner().next().unwrap();
            let inner = parse_expression(index.into_inner().next().unwrap())?;
            let span = inner.span();

            match inner.node {
                Expression::Binary(BinaryExpression {
                    op: BinOp::Range,
                    lhs,
                    rhs,
                }) => {
                    let range = RangeExpression {
                        op: BinOp::Range,
                        begin: Some(lhs),
                        end: Some(rhs),
                    };

                    let expr = SliceExpression {
                        object,
                        range: AstNode::new(range, span),
                    };

                    Expression::Slice(expr)
                }
                Expression::Binary(BinaryExpression {
                    op: BinOp::RangeInclusive,
                    lhs,
                    rhs,
                }) => {
                    let range = RangeExpression {
                        op: BinOp::RangeInclusive,
                        begin: Some(lhs),
                        end: Some(rhs),
                    };

                    let expr = SliceExpression {
                        object,
                        range: AstNode::new(range, span),
                    };

                    Expression::Slice(expr)
                }
                _ => {
                    let expr = IndexGetExpression {
                        object,
                        index: Box::new(inner),
                    };

                    Expression::IndexGet(expr)
                }
            }
        }
        Rule::slice_operator => {
            let mut begin = None;
            let mut end = None;
            let mut range = BinOp::Range;

            let span: Span = Span::from_pair(&op);

            for arg in op.into_inner() {
                match arg.as_rule() {
                    Rule::slice_begin => {
                        begin = Some(Box::new(parse_expression(
                            arg.into_inner().next().unwrap(),
                        )?))
                    }
                    Rule::slice_end => {
                        end = Some(Box::new(parse_expression(
                            arg.into_inner().next().unwrap(),
                        )?))
                    }
                    Rule::range_operator => {
                        range = arg.as_str().parse::<BinOp>().unwrap();
                    }
                    r => unreachable!("{r:?}"),
                }
            }

            let range = RangeExpression {
                op: range,
                begin,
                end,
            };

            let expr = SliceExpression {
                object,
                range: AstNode::new(range, span),
            };

            Expression::Slice(expr)
        }
        Rule::await_operator => Expression::Await(object),
        _ => unreachable!("unknown postfix: {:?}", op),
    };

    Ok(AstNode::new(expr, span))
}

fn parse_struct_expression(pair: Pair<Rule>) -> Result<ExpressionNode> {
    let span = Span::from_pair(&pair);

    let mut pairs = pair.into_inner();

    let path_pair = pairs.next().unwrap();
    let path_pair = if path_pair.as_rule() == Rule::struct_expression_path {
        path_pair.into_inner().next().unwrap()
    } else {
        path_pair
    };
    let path = match path_pair.as_rule() {
        Rule::simple_path => parse_simple_path(path_pair)?,
        Rule::identifier => PathExpression(vec![PathSeg::Name(path_pair.as_str().to_string())]),
        _ => unreachable!("unknown struct expression path: {path_pair:?}"),
    };

    let fields = match pairs.next() {
        Some(fields) => fields
            .into_inner()
            .map(parse_struct_expression_field)
            .collect::<Result<Vec<_>>>()?,
        None => Vec::new(),
    };

    let expr = StructExpression { path, fields };

    Ok(AstNode::new(Expression::StructExpr(expr), span))
}

fn parse_struct_expression_field(pair: Pair<Rule>) -> Result<StructExprField> {
    let mut pairs = pair.into_inner();

    let name = pairs.next().unwrap();
    assert_eq!(name.as_rule(), Rule::identifier);
    let name_span = Span::from_pair(&name);
    let name = AstNode::new(name.as_str().to_string(), name_span);
    let value = match pairs.next() {
        Some(value_pair) => parse_expression(value_pair)?,
        None => AstNode::new(
            Expression::Identifier(IdentifierExpression(AstNode::new(
                name.node.clone(),
                name_span,
            ))),
            name_span,
        ),
    };

    Ok(StructExprField { name, value })
}

fn parse_atom(pair: Pair<Rule>) -> Result<ExpressionNode> {
    let pair = pair.into_inner().next().unwrap();
    let span = Span::from_pair(&pair);

    let expr = match pair.as_rule() {
        Rule::identifier => parse_identifier(pair).map(Expression::Identifier),
        Rule::literal => parse_literal(pair).map(Expression::Literal),
        Rule::tuple => parse_tuple(pair).map(Expression::Tuple),
        Rule::array => parse_array(pair).map(Expression::Array),
        Rule::table_literal => parse_table_literal(pair),
        Rule::closure => parse_closure(pair).map(Expression::Closure),
        Rule::env => parse_env(pair).map(Expression::Environment),
        Rule::simple_path => parse_simple_path(pair).map(Expression::Path),
        _ => unreachable!("unknown atom: {:?}", pair),
    }?;

    Ok(AstNode::new(expr, span))
}

fn parse_closure(pair: Pair<Rule>) -> Result<ClosureExpression> {
    let mut pairs = pair.into_inner();

    let params = pairs.next().unwrap().into_inner();
    let params = if let Some(params) = params.into_iter().next() {
        params
            .into_inner()
            .map(|param| parse_function_param(param))
            .collect()
    } else {
        Vec::new()
    };

    let body = parse_block(pairs.next().unwrap())?;

    Ok(ClosureExpression { params, body })
}

fn parse_identifier(pair: Pair<Rule>) -> Result<IdentifierExpression> {
    let mut pairs = pair.into_inner();
    let name = pairs.next().unwrap();

    Ok(IdentifierExpression(AstNode::new(
        name.as_str().to_string(),
        Span::from_pair(&name),
    )))
}

fn unescape_string(s: &str) -> String {
    let mut result = String::new();
    let mut chars = s.chars().peekable();

    while let Some(c) = chars.next() {
        if c == '\\' {
            match chars.next() {
                Some('n') => result.push('\n'),
                Some('t') => result.push('\t'),
                Some('r') => result.push('\r'),
                Some('"') => result.push('"'),
                Some('\'') => result.push('\''),
                Some('b') => result.push('\x08'), // 退格符
                Some('f') => result.push('\x0C'), // 换页符
                Some('0') => result.push('\0'),   // 空字符
                Some('\\') => result.push('\\'),  // 反斜杠
                Some('x') => {
                    // 处理 \x1F 格式的转义字符
                    let hex = chars.by_ref().take(2).collect::<String>();
                    if let Ok(byte) = u8::from_str_radix(&hex, 16) {
                        result.push(byte as char);
                    } else {
                        result.push_str(&format!("\\x{hex}"));
                    }
                }
                Some('u') => {
                    // 处理 \u{1234} 格式的转义字符
                    if chars.next() == Some('{') {
                        let mut hex = String::new();
                        for d in chars.by_ref() {
                            if d == '}' {
                                break;
                            }
                            hex.push(d);
                        }
                        if let Ok(code_point) = u32::from_str_radix(&hex, 16) {
                            if let Some(c) = std::char::from_u32(code_point) {
                                result.push(c);
                            } else {
                                result.push_str(&format!("\\u{{{hex}}}"));
                            }
                        } else {
                            result.push_str(&format!("\\u{{{hex}}}"));
                        }
                    } else {
                        result.push_str("\\u");
                    }
                }
                Some(c) => result.push_str(&format!("\\{c}")), // 未知转义字符，保留原始形式
                None => result.push('\\'),                     // 单独的反斜杠，保留原始形式
            }
        } else {
            result.push(c);
        }
    }

    result
}

fn parse_literal(pair: Pair<Rule>) -> Result<LiteralExpression> {
    let mut pairs = pair.into_inner();
    let value = pairs.next().unwrap();

    match value.as_rule() {
        Rule::null => Ok(LiteralExpression::Null),
        Rule::boolean => Ok(LiteralExpression::Boolean(value.as_str() == "true")),
        Rule::integer => Ok(LiteralExpression::Integer(value.as_str().parse().map_err(
            |err| ParseError::with_message(value.as_span(), format!("parse integer failed, {err}")),
        )?)),
        Rule::float => Ok(LiteralExpression::Float(value.as_str().parse().map_err(
            |err| ParseError::with_message(value.as_span(), format!("parse float failed, {err}")),
        )?)),
        Rule::string => {
            // grammar 是 quote ~ inner_str ~ quote：精确剥掉首尾各一个引号。
            // trim_matches('"') 会把 `"a\""` 结尾的转义引号一起吃掉。
            let raw = value.as_str();
            let inner = raw.get(1..raw.len().saturating_sub(1)).unwrap_or("");
            Ok(LiteralExpression::String(unescape_string(inner)))
        }
        Rule::character => {
            // 旧实现取 `value.as_str().chars().next()`，拿到的是开头的单引号，
            // 且完全不做转义；所有字符字面量都变成 '\''。
            let raw = value.as_str();
            let inner = raw.get(1..raw.len().saturating_sub(1)).unwrap_or("");
            let unescaped = unescape_string(inner);
            let mut chars = unescaped.chars();
            let Some(c) = chars.next() else {
                return Err(ParseError::with_message(
                    value.as_span(),
                    "empty character literal",
                ));
            };
            if chars.next().is_some() {
                return Err(ParseError::with_message(
                    value.as_span(),
                    "character literal must contain exactly one character",
                ));
            }
            Ok(LiteralExpression::Char(c))
        }
        _ => unreachable!("unknown literal: {:?}", value),
    }
}

fn parse_tuple(pair: Pair<Rule>) -> Result<TupleExpression> {
    let pairs = pair.into_inner();

    let elements: Result<Vec<ExpressionNode>> = pairs.map(parse_expression).collect();

    Ok(TupleExpression(elements?))
}

fn parse_array(pair: Pair<Rule>) -> Result<ArrayExpression> {
    let pairs = pair.into_inner();

    let elements: Result<Vec<ExpressionNode>> = pairs.map(parse_expression).collect();

    Ok(ArrayExpression(elements?))
}

fn parse_table_literal(pair: Pair<Rule>) -> Result<Expression> {
    let mut entries = Vec::new();
    let mut map_elements = Vec::new();
    let mut all_map = true;

    for entry_pair in pair.into_inner() {
        match entry_pair.as_rule() {
            Rule::table_named_entry => {
                all_map = false;
                let mut parts = entry_pair.into_inner();
                let name = parts.next().unwrap();
                let name_span = Span::from_pair(&name);
                let key = AstNode::new(
                    Expression::Literal(LiteralExpression::String(name.as_str().to_string())),
                    name_span,
                );
                let value = parse_expression(parts.next().unwrap())?;
                entries.push(TableEntry::KeyValue { key, value });
            }
            Rule::table_indexed_entry => {
                all_map = false;
                let mut parts = entry_pair.into_inner();
                let key = parse_expression(parts.next().unwrap())?;
                let value = parse_expression(parts.next().unwrap())?;
                entries.push(TableEntry::KeyValue { key, value });
            }
            Rule::table_colon_entry => {
                let mut parts = entry_pair.into_inner();
                let key = parse_expression(parts.next().unwrap())?;
                let value = parse_expression(parts.next().unwrap())?;
                if key.node().is_literal() && all_map {
                    map_elements.push((key.clone(), value.clone()));
                } else {
                    all_map = false;
                }
                entries.push(TableEntry::KeyValue { key, value });
            }
            Rule::expression => {
                all_map = false;
                let value = parse_expression(entry_pair)?;
                entries.push(TableEntry::Positional(value));
            }
            _ => unreachable!("unknown table entry: {entry_pair:?}"),
        }
    }

    let expr = if all_map {
        Expression::Map(MapExpression(map_elements))
    } else {
        Expression::Table(TableExpression { entries })
    };
    Ok(expr)
}

fn parse_env(pair: Pair<Rule>) -> Result<EnvironmentExpression> {
    let mut pairs = pair.into_inner();

    let name = pairs.next().unwrap();

    Ok(EnvironmentExpression(name.as_str().to_string()))
}

fn parse_simple_path(pair: Pair<Rule>) -> Result<PathExpression> {
    let pairs = pair.into_inner();

    let segments: Result<Vec<PathSeg>> = pairs.map(parse_path_segment).collect();

    Ok(PathExpression(segments?))
}

fn parse_path_segment(pair: Pair<Rule>) -> Result<PathSeg> {
    // `path_seg` 的 self/super/crate 是字面量，不产生 inner pair；
    // 直接读整个 pair 的文本，避免 `pairs.next().unwrap()` panic。
    Ok(match pair.as_str() {
        "self" => PathSeg::Self_,
        "super" => PathSeg::Super,
        "crate" => PathSeg::Crate,
        name => PathSeg::Name(name.to_string()),
    })
}

#[cfg(test)]
mod test {
    use super::*;

    fn check_identifier_expression(input: &ExpressionNode, expected: &str) {
        if let Expression::Identifier(identifier) = input.node() {
            assert_eq!(identifier.name(), expected);
        } else {
            panic!("Expected Identifier expression");
        }
    }

    #[test]
    fn test_literal_expression() {
        let input = r#"1"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        assert_eq!(
            expression.node,
            Expression::Literal(LiteralExpression::Integer(1))
        );

        let input = r#"2.0"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        assert_eq!(
            expression.node,
            Expression::Literal(LiteralExpression::Float(2.0))
        );
    }

    #[test]
    fn test_identifier_expression() {
        let input = r#"foo"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        check_identifier_expression(&expression, "foo");

        let input = r#"foo_bar"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        check_identifier_expression(&expression, "foo_bar");

        let input = r#"_foo"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        check_identifier_expression(&expression, "_foo");

        let input = r#"_"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        check_identifier_expression(&expression, "_");
    }

    #[test]
    fn test_environment_expression() {
        let input = r#"${env}"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        assert_eq!(
            expression.node,
            Expression::Environment(EnvironmentExpression("env".to_string()))
        );
    }

    #[test]
    fn test_tuple_expression() {
        let input = r#"(1, 2, 3)"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Tuple(TupleExpression(elements)) = expression.node {
            assert_eq!(elements.len(), 3);
            assert_eq!(
                elements[0].node,
                Expression::Literal(LiteralExpression::Integer(1))
            );
            assert_eq!(
                elements[1].node,
                Expression::Literal(LiteralExpression::Integer(2))
            );
            assert_eq!(
                elements[2].node,
                Expression::Literal(LiteralExpression::Integer(3))
            );
        } else {
            panic!("Expected tuple expression");
        }
    }

    #[test]
    fn test_array_expression() {
        let input = r#"[1, 2, 3]"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Array(ArrayExpression(elements)) = expression.node {
            assert_eq!(elements.len(), 3);
            assert_eq!(
                elements[0].node,
                Expression::Literal(LiteralExpression::Integer(1))
            );
            assert_eq!(
                elements[1].node,
                Expression::Literal(LiteralExpression::Integer(2))
            );
            assert_eq!(
                elements[2].node,
                Expression::Literal(LiteralExpression::Integer(3))
            );
        } else {
            panic!("Expected array expression");
        }
    }

    #[test]
    fn test_map_expression() {
        let input = r#"{"a": 1, "b": 2}"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Map(MapExpression(elements)) = expression.node {
            assert_eq!(elements.len(), 2);
            assert_eq!(
                elements[0].0.node,
                Expression::Literal(LiteralExpression::String("a".to_string()))
            );
            assert_eq!(
                elements[0].1.node,
                Expression::Literal(LiteralExpression::Integer(1))
            );
            assert_eq!(
                elements[1].0.node,
                Expression::Literal(LiteralExpression::String("b".to_string()))
            );
            assert_eq!(
                elements[1].1.node,
                Expression::Literal(LiteralExpression::Integer(2))
            );
        } else {
            panic!("Expected map expression");
        }
    }

    #[test]
    fn test_closure_expression() {
        let input = r#"|x| { return x + 1; }"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Closure(closure) = expression.node {
            // 检查参数
            assert_eq!(closure.params.len(), 1);
            assert_eq!(closure.params[0].name, "x");
            assert!(closure.params[0].ty.is_none());

            // 检查函数体
            assert_eq!(closure.body.0.len(), 1);
            if let Statement::Return(return_stmt) = &closure.body.0[0].node {
                if let Some(value) = &return_stmt.value {
                    if let Expression::Binary(binary) = &value.node {
                        assert_eq!(binary.op, BinOp::Add);
                        check_identifier_expression(&binary.lhs, "x");
                        assert_eq!(
                            binary.rhs.node,
                            Expression::Literal(LiteralExpression::Integer(1))
                        );
                    } else {
                        panic!("Expected binary expression in return value");
                    }
                } else {
                    panic!("Expected value in return statement");
                }
            } else {
                panic!("Expected return statement in closure body");
            }
        } else {
            panic!("Expected closure expression");
        }
    }

    #[test]
    fn test_index_get_expression() {
        let input = r#"a[1]"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::IndexGet(index) = expression.node {
            check_identifier_expression(&index.object, "a");
            assert_eq!(
                index.index.node,
                Expression::Literal(LiteralExpression::Integer(1))
            );
        } else {
            panic!("Expected index expression");
        }
    }

    #[test]
    fn test_slice_expression() {
        // Test case 1: a[1..3]
        let input = r#"a[1..3]"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Slice(slice) = expression.node {
            check_identifier_expression(&slice.object, "a");
            let range = &slice.range.node;
            assert_eq!(range.op, BinOp::Range);
            assert_eq!(
                range.begin.as_ref().unwrap().node,
                Expression::Literal(LiteralExpression::Integer(1))
            );
            assert_eq!(
                range.end.as_ref().unwrap().node,
                Expression::Literal(LiteralExpression::Integer(3))
            );
        } else {
            panic!("Expected slice expression");
        }

        // Test case 2: a[1..=3]
        let input = r#"a[1..=3]"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Slice(slice) = expression.node {
            check_identifier_expression(&slice.object, "a");
            let range = &slice.range.node;
            assert_eq!(range.op, BinOp::RangeInclusive);
            assert_eq!(
                range.begin.as_ref().unwrap().node,
                Expression::Literal(LiteralExpression::Integer(1))
            );
            assert_eq!(
                range.end.as_ref().unwrap().node,
                Expression::Literal(LiteralExpression::Integer(3))
            );
        } else {
            panic!("Expected slice expression");
        }

        // Test case 3: a[..]
        let input = r#"a[..]"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Slice(slice) = expression.node {
            check_identifier_expression(&slice.object, "a");
            let range = &slice.range.node;
            assert_eq!(range.op, BinOp::Range);
            assert!(range.begin.is_none());
            assert!(range.end.is_none());
        } else {
            panic!("Expected slice expression");
        }

        // Test case 4: a[1..]
        let input = r#"a[1..]"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Slice(slice) = expression.node {
            check_identifier_expression(&slice.object, "a");
            let range = &slice.range.node;
            assert_eq!(range.op, BinOp::Range);
            assert_eq!(
                range.begin.as_ref().unwrap().node,
                Expression::Literal(LiteralExpression::Integer(1))
            );
            assert!(range.end.is_none());
        } else {
            panic!("Expected slice expression");
        }

        // Test case 5: a[..=3]
        let input = r#"a[..=3]"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Slice(slice) = expression.node {
            check_identifier_expression(&slice.object, "a");
            let range = &slice.range.node;
            assert_eq!(range.op, BinOp::RangeInclusive);
            assert!(range.begin.is_none());
            assert_eq!(
                range.end.as_ref().unwrap().node,
                Expression::Literal(LiteralExpression::Integer(3))
            );
        } else {
            panic!("Expected slice expression");
        }
    }

    #[test]
    fn test_call_expression() {
        let input = r#"a(1, 2, 3)"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Call(call) = expression.node {
            check_identifier_expression(&call.func, "a");
            assert_eq!(call.args.len(), 3);
            assert_eq!(
                call.args[0].node,
                Expression::Literal(LiteralExpression::Integer(1))
            );
            assert_eq!(
                call.args[1].node,
                Expression::Literal(LiteralExpression::Integer(2))
            );
            assert_eq!(
                call.args[2].node,
                Expression::Literal(LiteralExpression::Integer(3))
            );
        } else {
            panic!("Expected call expression");
        }

        let input = r#"a()"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Call(call) = expression.node {
            check_identifier_expression(&call.func, "a");
            assert_eq!(call.args.len(), 0);
        } else {
            panic!("Expected call expression");
        }
    }

    #[test]
    fn test_try_expression() {
        let input = r#"a?"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Try(expr) = expression.node {
            check_identifier_expression(&expr, "a");
        } else {
            panic!("Expected try expression");
        }
    }

    #[test]
    fn test_await_expression() {
        let input = r#"a.await"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Await(expr) = expression.node {
            check_identifier_expression(&expr, "a");
        } else {
            panic!("Expected await expression");
        }
    }

    #[test]
    fn test_prefix_expression() {
        let input = r#"-1"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Prefix(prefix) = expression.node {
            assert_eq!(prefix.op, PrefixOp::Neg);
            assert_eq!(
                prefix.rhs.node,
                Expression::Literal(LiteralExpression::Integer(1))
            );
        } else {
            panic!("Expected prefix expression");
        }

        let input = r#"!a"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Prefix(prefix) = expression.node {
            assert_eq!(prefix.op, PrefixOp::Not);
            check_identifier_expression(&prefix.rhs, "a");
        } else {
            panic!("Expected prefix expression");
        }
    }

    #[test]
    fn test_binary_expression() {
        // 测试加法
        let input = r#"1 + 2"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Binary(binary) = expression.node {
            assert_eq!(binary.op, BinOp::Add);
            assert_eq!(
                binary.lhs.node,
                Expression::Literal(LiteralExpression::Integer(1))
            );
            assert_eq!(
                binary.rhs.node,
                Expression::Literal(LiteralExpression::Integer(2))
            );
        } else {
            panic!("Expected binary expression");
        }

        // 测试减法
        let input = r#"5 - 3"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Binary(binary) = expression.node {
            assert_eq!(binary.op, BinOp::Sub);
            assert_eq!(
                binary.lhs.node,
                Expression::Literal(LiteralExpression::Integer(5))
            );
            assert_eq!(
                binary.rhs.node,
                Expression::Literal(LiteralExpression::Integer(3))
            );
        } else {
            panic!("Expected binary expression");
        }

        // 测试乘法
        let input = r#"4 * 6"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Binary(binary) = expression.node {
            assert_eq!(binary.op, BinOp::Mul);
            assert_eq!(
                binary.lhs.node,
                Expression::Literal(LiteralExpression::Integer(4))
            );
            assert_eq!(
                binary.rhs.node,
                Expression::Literal(LiteralExpression::Integer(6))
            );
        } else {
            panic!("Expected binary expression");
        }

        // 测试除法
        let input = r#"8 / 2"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Binary(binary) = expression.node {
            assert_eq!(binary.op, BinOp::Div);
            assert_eq!(
                binary.lhs.node,
                Expression::Literal(LiteralExpression::Integer(8))
            );
            assert_eq!(
                binary.rhs.node,
                Expression::Literal(LiteralExpression::Integer(2))
            );
        } else {
            panic!("Expected binary expression");
        }

        // 测试取模
        let input = r#"7 % 3"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Binary(binary) = expression.node {
            assert_eq!(binary.op, BinOp::Rem);
            assert_eq!(
                binary.lhs.node,
                Expression::Literal(LiteralExpression::Integer(7))
            );
            assert_eq!(
                binary.rhs.node,
                Expression::Literal(LiteralExpression::Integer(3))
            );
        } else {
            panic!("Expected binary expression");
        }

        // 测试等于比较
        let input = r#"1 == 1"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Binary(binary) = expression.node {
            assert_eq!(binary.op, BinOp::Equal);
            assert_eq!(
                binary.lhs.node,
                Expression::Literal(LiteralExpression::Integer(1))
            );
            assert_eq!(
                binary.rhs.node,
                Expression::Literal(LiteralExpression::Integer(1))
            );
        } else {
            panic!("Expected binary expression");
        }

        // 测试不等于比较
        let input = r#"1 != 2"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Binary(binary) = expression.node {
            assert_eq!(binary.op, BinOp::NotEqual);
            assert_eq!(
                binary.lhs.node,
                Expression::Literal(LiteralExpression::Integer(1))
            );
            assert_eq!(
                binary.rhs.node,
                Expression::Literal(LiteralExpression::Integer(2))
            );
        } else {
            panic!("Expected binary expression");
        }

        // 测试逻辑与
        let input = r#"true && false"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Binary(binary) = expression.node {
            assert_eq!(binary.op, BinOp::LogicAnd);
            assert_eq!(
                binary.lhs.node,
                Expression::Literal(LiteralExpression::Boolean(true))
            );
            assert_eq!(
                binary.rhs.node,
                Expression::Literal(LiteralExpression::Boolean(false))
            );
        } else {
            panic!("Expected binary expression");
        }

        // 测试逻辑或
        let input = r#"true || false"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Binary(binary) = expression.node {
            assert_eq!(binary.op, BinOp::LogicOr);
            assert_eq!(
                binary.lhs.node,
                Expression::Literal(LiteralExpression::Boolean(true))
            );
            assert_eq!(
                binary.rhs.node,
                Expression::Literal(LiteralExpression::Boolean(false))
            );
        } else {
            panic!("Expected binary expression");
        }
    }

    #[test]
    fn test_empty_statement() {
        let input = r#";"#;
        let statement = parse_statement_input(input).unwrap();
        assert_eq!(statement.node, Statement::Empty);
    }

    #[test]
    fn test_break_statement() {
        let input = r#"break;"#;
        let statement = parse_statement_input(input).unwrap();
        assert_eq!(statement.node, Statement::Break);
    }

    #[test]
    fn test_continue_statement() {
        let input = r#"continue;"#;
        let statement = parse_statement_input(input).unwrap();
        assert_eq!(statement.node, Statement::Continue);
    }

    #[test]
    fn test_enum_item() {
        let input = r#"enum A { AA, BB(int) }"#;
        let item_statement = parse_statement_input(input).unwrap();
        if let Statement::Item(ItemStatement::Enum(enum_item)) = item_statement.node {
            // 检查枚举名称
            assert_eq!(enum_item.name, "A");

            // 检查变体数量
            assert_eq!(enum_item.variants.len(), 2);

            // 检查第一个变体（简单变体）
            assert_eq!(
                enum_item.variants[0],
                EnumVariant {
                    name: "AA".to_string(),
                    fields: VariantFields::Unit,
                }
            );

            // 检查第二个变体（元组载荷）
            assert_eq!(
                enum_item.variants[1],
                EnumVariant {
                    name: "BB".to_string(),
                    fields: VariantFields::Tuple(vec![TypeExpression::Integer]),
                }
            );
        } else {
            panic!("Expected enum item statement");
        }
    }

    #[test]
    fn test_struct_item() {
        let input = r#"struct A { a: int, b: float }"#;
        let item_statement = parse_statement_input(input).unwrap();
        if let Statement::Item(ItemStatement::Struct(struct_item)) = item_statement.node {
            // 检查结构体名称
            assert_eq!(struct_item.name, "A");

            // 检查字段数量
            assert_eq!(struct_item.fields.len(), 2);

            // 检查第一个字段
            assert_eq!(struct_item.fields[0].name, "a");
            assert_eq!(struct_item.fields[0].ty, TypeExpression::Integer);

            // 检查第二个字段
            assert_eq!(struct_item.fields[1].name, "b");
            assert_eq!(struct_item.fields[1].ty, TypeExpression::Float);
        } else {
            panic!("Expected struct item statement");
        }
    }

    #[test]
    fn test_function_item() {
        let input = r#"fn A(a: int, b: float) -> int { return a + b; }"#;
        let item_statement = parse_statement_input(input).unwrap();
        if let Statement::Item(ItemStatement::Function(function)) = item_statement.node {
            // 检查函数名和参数
            assert_eq!(function.name, "A");
            assert_eq!(function.params.len(), 2);
            assert_eq!(function.params[0].name, "a");
            assert_eq!(function.params[0].ty, Some(TypeExpression::Integer));
            assert_eq!(function.params[1].name, "b");
            assert_eq!(function.params[1].ty, Some(TypeExpression::Float));

            // 检查返回类型
            assert_eq!(function.return_ty, Some(TypeExpression::Integer));

            // 检查函数体
            assert_eq!(function.body.0.len(), 1);
            if let Statement::Return(return_stmt) = &function.body.0[0].node {
                if let Some(value) = &return_stmt.value {
                    if let Expression::Binary(binary) = &value.node {
                        assert_eq!(binary.op, BinOp::Add);
                        check_identifier_expression(&binary.lhs, "a");
                        check_identifier_expression(&binary.rhs, "b");
                    } else {
                        panic!("Expected binary expression in return value");
                    }
                } else {
                    panic!("Expected value in return statement");
                }
            } else {
                panic!("Expected return statement in function body");
            }
        } else {
            panic!("Expected function item statement");
        }
    }

    #[test]
    fn test_let_statement() {
        let input = r#"let a = 1;"#;
        let statement = parse_statement_input(input).unwrap();
        if let Statement::Let(let_stmt) = statement.node {
            assert_eq!(let_stmt.name, "a");
            assert!(let_stmt.ty.is_none());
            if let Some(value) = let_stmt.value {
                assert_eq!(
                    value.node,
                    Expression::Literal(LiteralExpression::Integer(1))
                );
            } else {
                panic!("Expected value in let statement");
            }
        } else {
            panic!("Expected let statement");
        }
    }

    #[test]
    fn test_let_statement_with_type() {
        let input = r#"let a: int = 1;"#;
        let statement = parse_statement_input(input).unwrap();
        if let Statement::Let(let_stmt) = statement.node {
            assert_eq!(let_stmt.name, "a");
            assert_eq!(let_stmt.ty, Some(TypeExpression::Integer));
            if let Some(value) = let_stmt.value {
                assert_eq!(
                    value.node,
                    Expression::Literal(LiteralExpression::Integer(1))
                );
            } else {
                panic!("Expected value in let statement");
            }
        } else {
            panic!("Expected let statement");
        }
    }

    #[test]
    fn test_loop_statement() {
        let input = r#"loop { break; }"#;
        let statement = parse_statement_input(input).unwrap();
        if let Statement::Loop(loop_stmt) = statement.node {
            assert_eq!(loop_stmt.body.0.len(), 1);
            assert_eq!(loop_stmt.body.0[0].node, Statement::Break);
        } else {
            panic!("Expected loop statement");
        }
    }

    #[test]
    fn test_while_statement() {
        let input = r#"while a == 1 { break; }"#;
        let statement = parse_statement_input(input).unwrap();
        if let Statement::While(while_stmt) = statement.node {
            // 检查条件
            if let Expression::Binary(binary) = while_stmt.condition.node {
                assert_eq!(binary.op, BinOp::Equal);
                check_identifier_expression(&binary.lhs, "a");
                assert_eq!(
                    binary.rhs.node,
                    Expression::Literal(LiteralExpression::Integer(1))
                );
            } else {
                panic!("Expected binary expression in condition");
            }

            // 检查循环体
            assert_eq!(while_stmt.body.0.len(), 1);
            assert_eq!(while_stmt.body.0[0].node, Statement::Break);
        } else {
            panic!("Expected while statement");
        }
    }

    #[test]
    fn test_for_statement() {
        let input = r#"for i in 0..10 {}"#;
        let statement = parse_statement_input(input).unwrap();
        if let Statement::For(for_stmt) = statement.node {
            // 检查模式

            if let Pattern::Identifier(ident) = for_stmt.pat {
                assert_eq!(ident.name(), "i");
            } else {
                panic!("Expected identifier pattern in for statement");
            }

            // 检查迭代器表达式
            if let Expression::Binary(binary) = for_stmt.iterable.node {
                assert_eq!(binary.op, BinOp::Range);
                assert_eq!(
                    binary.lhs.node,
                    Expression::Literal(LiteralExpression::Integer(0))
                );
                assert_eq!(
                    binary.rhs.node,
                    Expression::Literal(LiteralExpression::Integer(10))
                );
            } else {
                panic!("Expected binary expression in iterable");
            }

            // 检查循环体
            assert_eq!(for_stmt.body.0.len(), 0);
        } else {
            panic!("Expected for statement");
        }
    }

    #[test]
    fn test_if_statement() {
        // 测试基本的if语句
        let input = r#"if a == 1 { return 1; }"#;
        let statement = parse_statement_input(input).unwrap();
        if let Statement::If(if_stmt) = statement.node {
            // 检查条件
            if let Expression::Binary(binary) = if_stmt.condition.node {
                assert_eq!(binary.op, BinOp::Equal);
                check_identifier_expression(&binary.lhs, "a");
                assert_eq!(
                    binary.rhs.node,
                    Expression::Literal(LiteralExpression::Integer(1))
                );
            } else {
                panic!("Expected binary expression in condition");
            }

            // 检查then分支
            assert_eq!(if_stmt.then_branch.0.len(), 1);
            if let Statement::Return(return_stmt) = &if_stmt.then_branch.0[0].node {
                if let Some(value) = &return_stmt.value {
                    assert_eq!(
                        value.node,
                        Expression::Literal(LiteralExpression::Integer(1))
                    );
                } else {
                    panic!("Expected value in return statement");
                }
            } else {
                panic!("Expected return statement in then branch");
            }

            // 检查else分支
            assert!(if_stmt.else_branch.is_none());
        } else {
            panic!("Expected if statement");
        }

        // 测试带else分支的if语句
        let input = r#"if a == 2 { return 2; } else { return 3; }"#;
        let statement = parse_statement_input(input).unwrap();
        if let Statement::If(if_stmt) = statement.node {
            // 检查条件
            if let Expression::Binary(binary) = if_stmt.condition.node {
                assert_eq!(binary.op, BinOp::Equal);
                check_identifier_expression(&binary.lhs, "a");
                assert_eq!(
                    binary.rhs.node,
                    Expression::Literal(LiteralExpression::Integer(2))
                );
            } else {
                panic!("Expected binary expression in condition");
            }

            // 检查then分支
            assert_eq!(if_stmt.then_branch.0.len(), 1);
            if let Statement::Return(return_stmt) = &if_stmt.then_branch.0[0].node {
                if let Some(value) = &return_stmt.value {
                    assert_eq!(
                        value.node,
                        Expression::Literal(LiteralExpression::Integer(2))
                    );
                } else {
                    panic!("Expected value in return statement");
                }
            } else {
                panic!("Expected return statement in then branch");
            }

            // 检查else分支
            if let Some(else_branch) = if_stmt.else_branch {
                assert_eq!(else_branch.0.len(), 1);
                if let Statement::Return(return_stmt) = &else_branch.0[0].node {
                    if let Some(value) = &return_stmt.value {
                        assert_eq!(
                            value.node,
                            Expression::Literal(LiteralExpression::Integer(3))
                        );
                    } else {
                        panic!("Expected value in return statement");
                    }
                } else {
                    panic!("Expected return statement in else branch");
                }
            } else {
                panic!("Expected else branch");
            }
        } else {
            panic!("Expected if statement");
        }

        // 测试复杂条件的if语句
        let input = r#"if a > 0 && b < 10 { return 4; }"#;
        let statement = parse_statement_input(input).unwrap();
        if let Statement::If(if_stmt) = statement.node {
            // 检查条件
            if let Expression::Binary(binary) = if_stmt.condition.node {
                assert_eq!(binary.op, BinOp::LogicAnd);

                // 检查左侧条件 (a > 0)
                if let Expression::Binary(left_binary) = binary.lhs.node {
                    assert_eq!(left_binary.op, BinOp::Greater);
                    check_identifier_expression(&left_binary.lhs, "a");
                    assert_eq!(
                        left_binary.rhs.node,
                        Expression::Literal(LiteralExpression::Integer(0))
                    );
                } else {
                    panic!("Expected binary expression in left condition");
                }

                // 检查右侧条件 (b < 10)
                if let Expression::Binary(right_binary) = binary.rhs.node {
                    assert_eq!(right_binary.op, BinOp::Less);
                    check_identifier_expression(&right_binary.lhs, "b");
                    assert_eq!(
                        right_binary.rhs.node,
                        Expression::Literal(LiteralExpression::Integer(10))
                    );
                } else {
                    panic!("Expected binary expression in right condition");
                }
            } else {
                panic!("Expected binary expression in condition");
            }

            // 检查then分支
            assert_eq!(if_stmt.then_branch.0.len(), 1);
            if let Statement::Return(return_stmt) = &if_stmt.then_branch.0[0].node {
                if let Some(value) = &return_stmt.value {
                    assert_eq!(
                        value.node,
                        Expression::Literal(LiteralExpression::Integer(4))
                    );
                } else {
                    panic!("Expected value in return statement");
                }
            } else {
                panic!("Expected return statement in then branch");
            }

            // 检查else分支
            assert!(if_stmt.else_branch.is_none());
        } else {
            panic!("Expected if statement");
        }
    }

    #[test]
    fn test_return_statement() {
        let input = r#"return 1;"#;
        let statement = parse_statement_input(input).unwrap();
        if let Statement::Return(return_stmt) = statement.node {
            if let Some(value) = return_stmt.value {
                assert_eq!(
                    value.node,
                    Expression::Literal(LiteralExpression::Integer(1))
                );
            } else {
                panic!("Expected value in return statement");
            }
        } else {
            panic!("Expected return statement");
        }

        let input = r#"return;"#;
        let statement = parse_statement_input(input).unwrap();
        if let Statement::Return(return_stmt) = statement.node {
            assert!(return_stmt.value.is_none());
        } else {
            panic!("Expected return statement");
        }
    }

    #[test]
    fn test_expression_statement() {
        let input = r#"1 + 2;"#;
        let statement = parse_statement_input(input).unwrap();
        if let Statement::Expression(expr) = statement.node {
            if let Expression::Binary(binary) = expr.node {
                assert_eq!(binary.op, BinOp::Add);
                assert_eq!(
                    binary.lhs.node,
                    Expression::Literal(LiteralExpression::Integer(1))
                );
                assert_eq!(
                    binary.rhs.node,
                    Expression::Literal(LiteralExpression::Integer(2))
                );
            } else {
                panic!("Expected binary expression");
            }
        } else {
            panic!("Expected expression statement");
        }
    }

    #[test]
    fn test_property_get_expression() {
        let input = r#"a.b"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::PropertyGet(property_get) = expression.node {
            assert_eq!(property_get.property, "b");
            check_identifier_expression(&property_get.object, "a");
        } else {
            panic!("Expected property get expression");
        }

        let input = r#"a.b.c"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::PropertyGet(property_get) = expression.node {
            assert_eq!(property_get.property, "c");
            if let Expression::PropertyGet(inner_property_get) = property_get.object.node {
                assert_eq!(inner_property_get.property, "b");
                check_identifier_expression(&inner_property_get.object, "a");
            } else {
                panic!("Expected inner member expression");
            }
        } else {
            panic!("Expected member expression");
        }
    }

    #[test]
    fn test_property_set_expression() {
        let input = r#"a.b = 1"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::PropertySet(property_set) = expression.node {
            assert_eq!(property_set.property, "b");
            check_identifier_expression(&property_set.object, "a");
            assert_eq!(
                property_set.value.node,
                Expression::Literal(LiteralExpression::Integer(1))
            );
        } else {
            panic!("Expected property set expression");
        }
    }

    #[test]
    fn test_index_set_expression() {
        let input = r#"a[1] = 42"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();

        if let Expression::IndexSet(IndexSetExpression {
            object,
            index,
            value,
        }) = expression.node
        {
            check_identifier_expression(&object, "a");
            assert_eq!(
                index.node,
                Expression::Literal(LiteralExpression::Integer(1))
            );

            assert_eq!(
                value.node,
                Expression::Literal(LiteralExpression::Integer(42))
            );
        } else {
            panic!("Expected index set expression");
        }
    }

    #[test]
    fn test_call_method_expression() {
        let input = r#"a.b(1, 2)"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::CallMethod(call_method) = expression.node {
            assert_eq!(call_method.method, "b");
            check_identifier_expression(&call_method.object, "a");
            assert_eq!(call_method.args.len(), 2);
            assert_eq!(
                call_method.args[0].node,
                Expression::Literal(LiteralExpression::Integer(1))
            );
            assert_eq!(
                call_method.args[1].node,
                Expression::Literal(LiteralExpression::Integer(2))
            );
        } else {
            panic!("Expected method call expression");
        }
    }

    #[test]
    fn test_create_assign_binary_expression() {
        // 测试 PropertyGet + Assign 操作
        let input = r#"a.b = a.b + 1"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::PropertySet(property_set) = expression.node {
            assert_eq!(property_set.property, "b");
            check_identifier_expression(&property_set.object, "a");
            if let Expression::Binary(binary) = property_set.value.node {
                assert_eq!(binary.op, BinOp::Add);
                if let Expression::PropertyGet(property_get) = binary.lhs.node {
                    assert_eq!(property_get.property, "b");
                    check_identifier_expression(&property_get.object, "a");
                } else {
                    panic!("Expected PropertyGet on lhs");
                }
                assert_eq!(
                    binary.rhs.node,
                    Expression::Literal(LiteralExpression::Integer(1))
                );
            } else {
                panic!("Expected binary expression in value");
            }
        } else {
            panic!("Expected PropertySet expression");
        }

        // 测试普通变量的 Assign + Binary 操作
        let input = r#"a = a + 1"#;
        let pairs = PestParser::parse(Rule::expression, input).unwrap();
        let expression = parse_expression_pairs(pairs).unwrap();
        if let Expression::Assign(assign) = expression.node {
            check_identifier_expression(&assign.object, "a");
            if let Expression::Binary(binary) = assign.value.node {
                assert_eq!(binary.op, BinOp::Add);
                check_identifier_expression(&binary.lhs, "a");
                assert_eq!(
                    binary.rhs.node,
                    Expression::Literal(LiteralExpression::Integer(1))
                );
            } else {
                panic!("Expected binary expression in value");
            }
        } else {
            panic!("Expected Assign expression");
        }
    }
}
