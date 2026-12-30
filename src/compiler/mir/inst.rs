//! MIR 指令集：后端无关的语义操作，带效果标记和源位置。
//!
//! `MirUnaryOp` / `MirBinaryOp` 独立于 `bytecode::Opcode`；bytecode 后端
//! 再把它们映射到具体 opcode。动态操作（IndexGet / CallMethod 等）保留
//! 高层语义，由后端决定降为 VM opcode 或 runtime helper。
//!
//! 操作数采用 `MirOperand`：既可以是 SSA 值，也可以是内联常量或函数引用。
//! 这样 HIR/SSA 里的 `Value::Primitive` / `Value::Constant` / `Value::Function`
//! 可以无损降级，而不会为了物化常量而凭空增加指令或改变寄存器分配。

use std::fmt;

use super::ids::{MirBlockId, MirConstantId, MirFunctionId, MirValueId};

/// 指令的效果标记。v0 保守：动态操作多标 `may_throw`/`may_gc`，不能少标
/// 导致优化器错误消除副作用。
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct Effects {
    pub may_throw: bool,
    pub may_gc: bool,
    pub may_suspend: bool,
    /// 纯函数：不抛、不 GC、不挂起，且结果仅由输入决定。
    pub is_pure: bool,
}

impl Effects {
    pub const PURE: Effects = Effects {
        may_throw: false,
        may_gc: false,
        may_suspend: false,
        is_pure: true,
    };

    pub const THROW: Effects = Effects {
        may_throw: true,
        may_gc: false,
        may_suspend: false,
        is_pure: false,
    };

    pub const GC: Effects = Effects {
        may_throw: false,
        may_gc: true,
        may_suspend: false,
        is_pure: false,
    };

    pub const MAY_THROW_AND_GC: Effects = Effects {
        may_throw: true,
        may_gc: true,
        may_suspend: false,
        is_pure: false,
    };

    pub const SUSPEND: Effects = Effects {
        may_throw: true,
        may_gc: true,
        may_suspend: true,
        is_pure: false,
    };

    /// 有副作用但不抛异常、不分配、不挂起的指令（如环境变量写入）。
    pub const SIDE_EFFECT: Effects = Effects {
        may_throw: false,
        may_gc: false,
        may_suspend: false,
        is_pure: false,
    };
}

/// 来源位置（字节偏移），用于运行时错误定位与调试映射。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SourceSpan {
    pub start: usize,
    pub end: usize,
}

impl fmt::Display for SourceSpan {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}..{}", self.start, self.end)
    }
}

/// 指令操作数：SSA 值、常量或函数引用。
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum MirOperand {
    /// SSA 值（指令结果、参数或块参数）。
    Value(MirValueId),
    /// 常量池中的常量（HIR 的内联 Primitive 或 Constant）。
    Constant(MirConstantId),
    /// 函数引用（HIR 的 `Value::Function`）。
    Function(MirFunctionId),
}

impl From<MirValueId> for MirOperand {
    fn from(value: MirValueId) -> Self {
        MirOperand::Value(value)
    }
}

impl fmt::Display for MirOperand {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            MirOperand::Value(v) => write!(f, "{v}"),
            MirOperand::Constant(c) => write!(f, "c{c}"),
            MirOperand::Function(func) => write!(f, "f{func}"),
        }
    }
}

/// 独立于后端的单目运算。
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum MirUnaryOp {
    Not,
    Neg,
    Len,
}

impl fmt::Display for MirUnaryOp {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            MirUnaryOp::Not => write!(f, "not"),
            MirUnaryOp::Neg => write!(f, "neg"),
            MirUnaryOp::Len => write!(f, "len"),
        }
    }
}

/// 独立于后端的二元运算。
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum MirBinaryOp {
    Add,
    Sub,
    Mul,
    Div,
    Rem,
    And,
    Or,
    Less,
    LessEqual,
    Greater,
    GreaterEqual,
    Equal,
    NotEqual,
}

impl fmt::Display for MirBinaryOp {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            MirBinaryOp::Add => write!(f, "add"),
            MirBinaryOp::Sub => write!(f, "sub"),
            MirBinaryOp::Mul => write!(f, "mul"),
            MirBinaryOp::Div => write!(f, "div"),
            MirBinaryOp::Rem => write!(f, "rem"),
            MirBinaryOp::And => write!(f, "and"),
            MirBinaryOp::Or => write!(f, "or"),
            MirBinaryOp::Less => write!(f, "lt"),
            MirBinaryOp::LessEqual => write!(f, "lte"),
            MirBinaryOp::Greater => write!(f, "gt"),
            MirBinaryOp::GreaterEqual => write!(f, "gte"),
            MirBinaryOp::Equal => write!(f, "eq"),
            MirBinaryOp::NotEqual => write!(f, "ne"),
        }
    }
}

/// 范围构造操作。
#[allow(dead_code)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum MirRangeOp {
    Range,            // begin..end
    RangeInclusive,   // begin..=end
    RangeFrom,        // begin..
    RangeTo,          // ..end
    RangeToInclusive, // ..=end
    RangeFull,        // ..
}

impl fmt::Display for MirRangeOp {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            MirRangeOp::Range => write!(f, "range"),
            MirRangeOp::RangeInclusive => write!(f, "range_inclusive"),
            MirRangeOp::RangeFrom => write!(f, "range_from"),
            MirRangeOp::RangeTo => write!(f, "range_to"),
            MirRangeOp::RangeToInclusive => write!(f, "range_to_inclusive"),
            MirRangeOp::RangeFull => write!(f, "range_full"),
        }
    }
}

/// 方法调用目标（MIR 自己的类型，不直接暴露 bytecode 布局）。
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MirMethodTarget {
    /// 内建方法 id（运行期零名字分派）。
    Builtin(u32),
    /// 宿主方法，常量池下标（名字必须是 String 常量）。
    Host(MirConstantId),
}

impl fmt::Display for MirMethodTarget {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            MirMethodTarget::Builtin(id) => write!(f, "builtin#{id}"),
            MirMethodTarget::Host(const_id) => write!(f, "host#{const_id}"),
        }
    }
}

/// 单条 MIR 非终止指令。
#[derive(Debug, Clone)]
pub struct MirInst {
    pub kind: MirInstKind,
    pub effects: Effects,
    pub span: Option<SourceSpan>,
}

impl fmt::Display for MirInst {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.kind)?;
        if !self.effects.is_pure {
            write!(f, "\t; ")?;
            let mut flags = Vec::new();
            if self.effects.may_throw {
                flags.push("throw");
            }
            if self.effects.may_gc {
                flags.push("gc");
            }
            if self.effects.may_suspend {
                flags.push("suspend");
            }
            write!(f, "{}", flags.join("|"))?;
        }
        if let Some(span) = self.span {
            write!(f, " @{span}")?;
        }
        Ok(())
    }
}

/// MIR 非终止指令种类。
#[derive(Debug, Clone)]
pub enum MirInstKind {
    // ---- 值/环境/闭包 ----
    /// dst = load_arg index
    LoadArg { dst: MirValueId, index: usize },
    /// dst = load_const constant
    LoadConst {
        dst: MirValueId,
        constant: MirConstantId,
    },
    /// dst = load_env slot（环境变量槽位，见 `MirModule::env_names`）
    LoadEnv { dst: MirValueId, slot: usize },
    /// store_env slot, value（写环境变量槽位并同步运行期环境快照）
    StoreEnv { slot: usize, value: MirOperand },
    /// dst = load_capture index
    LoadCapture { dst: MirValueId, index: usize },
    /// dst = load_current_closure（当前帧绑定的闭包对象）
    LoadCurrentClosure { dst: MirValueId },
    /// dst = make_closure func captures...
    MakeClosure {
        dst: MirValueId,
        func: MirFunctionId,
        captures: Vec<MirOperand>,
    },
    /// dst = move src（SSA 后可消除，保留用于 1:1 桥接与调试）
    Move { dst: MirValueId, src: MirOperand },

    // ---- 标量/通用算术 ----
    /// dst = unary_op src
    Unary {
        op: MirUnaryOp,
        dst: MirValueId,
        src: MirOperand,
    },
    /// dst = binary_op lhs, rhs
    Binary {
        op: MirBinaryOp,
        dst: MirValueId,
        lhs: MirOperand,
        rhs: MirOperand,
    },

    // ---- 调用 ----
    /// dst = call func(args...)
    CallDirect {
        dst: MirValueId,
        func: MirFunctionId,
        args: Vec<MirOperand>,
    },
    /// dst = call_ex callable(args...)
    CallIndirect {
        dst: MirValueId,
        callable: MirOperand,
        args: Vec<MirOperand>,
    },
    /// dst = call_native func(args...)
    CallNative {
        dst: MirValueId,
        func: MirOperand,
        args: Vec<MirOperand>,
    },
    /// dst = method_call object.target(args...)
    CallMethod {
        dst: MirValueId,
        object: MirOperand,
        target: MirMethodTarget,
        args: Vec<MirOperand>,
    },

    // ---- 动态对象/结构操作 ----
    /// dst = object.property（property 是常量池里的名字）
    PropertyGet {
        dst: MirValueId,
        object: MirOperand,
        property: MirConstantId,
    },
    /// object.property = value
    PropertySet {
        object: MirOperand,
        property: MirConstantId,
        value: MirOperand,
    },
    /// dst = object[index]
    IndexGet {
        dst: MirValueId,
        object: MirOperand,
        index: MirOperand,
    },
    /// object[index] = value
    IndexSet {
        object: MirOperand,
        index: MirOperand,
        value: MirOperand,
    },

    // ---- 集合/ADT ----
    /// dst = make_array
    MakeArray { dst: MirValueId },
    /// array_push array, value
    ArrayPush {
        array: MirOperand,
        value: MirOperand,
    },
    /// dst = make_table
    MakeTable { dst: MirValueId },
    /// dst = object[range]
    MakeSlice {
        dst: MirValueId,
        object: MirOperand,
        range: MirOperand,
    },
    /// dst = make_struct layout（按固定布局分配字段槽，初值 null）
    MakeStruct { dst: MirValueId, layout: u32 },
    /// object.layout[slot] = value（脚本封闭 struct 构造/槽位写入）
    MakeStructField {
        object: MirOperand,
        layout: u32,
        slot: usize,
        value: MirOperand,
    },
    /// dst = object.layout[slot]（脚本封闭 struct 字段槽读取）
    FieldGet {
        dst: MirValueId,
        object: MirOperand,
        layout: u32,
        slot: usize,
    },
    /// object.layout[slot] = value
    FieldSet {
        object: MirOperand,
        layout: u32,
        slot: usize,
        value: MirOperand,
    },
    /// dst = make_enum tag fields...
    MakeEnum {
        dst: MirValueId,
        tag: MirConstantId,
        fields: Vec<MirOperand>,
    },
    /// dst = type_tag object
    TypeTag { dst: MirValueId, object: MirOperand },
    /// dst = enum_field object[index]
    EnumField {
        dst: MirValueId,
        object: MirOperand,
        index: usize,
    },

    // ---- 范围 ----
    /// dst = make_range op begin?..end?
    MakeRange {
        dst: MirValueId,
        op: MirRangeOp,
        begin: Option<MirOperand>,
        end: Option<MirOperand>,
    },

    // ---- 迭代 ----
    /// dst = make_iterator src
    MakeIterator { dst: MirValueId, src: MirOperand },
    /// item, has_next = iterate_next iter
    IterateNext {
        item: MirValueId,
        has_next: MirValueId,
        iter: MirOperand,
    },

    // ---- 挂起/异步 ----
    /// dst = await promise
    Await {
        promise: MirOperand,
        dst: MirValueId,
    },
}

impl fmt::Display for MirInstKind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            MirInstKind::LoadArg { dst, index } => write!(f, "{dst} = load_arg {index}"),
            MirInstKind::LoadConst { dst, constant } => {
                write!(f, "{dst} = load_const c{constant}")
            }
            MirInstKind::LoadEnv { dst, slot } => write!(f, "{dst} = load_env #{slot}"),
            MirInstKind::StoreEnv { slot, value } => {
                write!(f, "store_env #{slot} = {value}")
            }
            MirInstKind::LoadCapture { dst, index } => {
                write!(f, "{dst} = load_capture {index}")
            }
            MirInstKind::LoadCurrentClosure { dst } => {
                write!(f, "{dst} = load_current_closure")
            }
            MirInstKind::MakeClosure {
                dst,
                func,
                captures,
            } => {
                write!(f, "{dst} = make_closure f{func}")?;
                for capture in captures {
                    write!(f, ", {capture}")?;
                }
                Ok(())
            }
            MirInstKind::Move { dst, src } => write!(f, "{dst} = move {src}"),
            MirInstKind::Unary { op, dst, src } => write!(f, "{dst} = {op} {src}"),
            MirInstKind::Binary { op, dst, lhs, rhs } => {
                write!(f, "{dst} = {op} {lhs}, {rhs}")
            }
            MirInstKind::Await { promise, dst } => write!(f, "{dst} = await {promise}"),
            MirInstKind::CallDirect { dst, func, args } => {
                write!(f, "{dst} = call f{func}")?;
                for arg in args {
                    write!(f, ", {arg}")?;
                }
                Ok(())
            }
            MirInstKind::CallIndirect {
                dst,
                callable,
                args,
            } => {
                write!(f, "{dst} = call_ex {callable}")?;
                for arg in args {
                    write!(f, ", {arg}")?;
                }
                Ok(())
            }
            MirInstKind::CallNative { dst, func, args } => {
                write!(f, "{dst} = call_native {func}")?;
                for arg in args {
                    write!(f, ", {arg}")?;
                }
                Ok(())
            }
            MirInstKind::CallMethod {
                dst,
                object,
                target,
                args,
            } => {
                write!(f, "{dst} = method_call {object}.{target}")?;
                for arg in args {
                    write!(f, ", {arg}")?;
                }
                Ok(())
            }
            MirInstKind::PropertyGet {
                dst,
                object,
                property,
            } => write!(f, "{dst} = prop_get {object}.c{property}"),
            MirInstKind::PropertySet {
                object,
                property,
                value,
            } => write!(f, "prop_set {object}.c{property} {value}"),
            MirInstKind::IndexGet { dst, object, index } => {
                write!(f, "{dst} = index_get {object}[{index}]")
            }
            MirInstKind::IndexSet {
                object,
                index,
                value,
            } => write!(f, "{object}[{index}] = index_set {value}"),
            MirInstKind::MakeArray { dst } => write!(f, "{dst} = make_array"),
            MirInstKind::ArrayPush { array, value } => {
                write!(f, "array_push {array}, {value}")
            }
            MirInstKind::MakeTable { dst } => write!(f, "{dst} = make_table"),
            MirInstKind::MakeSlice { dst, object, range } => {
                write!(f, "{dst} = make_slice {object}[{range}]")
            }
            MirInstKind::MakeStruct { dst, layout } => {
                write!(f, "{dst} = make_struct l{layout}")
            }
            MirInstKind::MakeStructField {
                object,
                layout,
                slot,
                value,
            } => write!(f, "{object}.l{layout}[{slot}] = {value}"),
            MirInstKind::FieldGet {
                dst,
                object,
                layout,
                slot,
            } => write!(f, "{dst} = field_get {object}.l{layout}[{slot}]"),
            MirInstKind::FieldSet {
                object,
                layout,
                slot,
                value,
            } => write!(f, "field_set {object}.l{layout}[{slot}] = {value}"),
            MirInstKind::MakeEnum { dst, tag, fields } => {
                write!(f, "{dst} = make_enum c{tag}")?;
                for field in fields {
                    write!(f, ", {field}")?;
                }
                Ok(())
            }
            MirInstKind::TypeTag { dst, object } => write!(f, "{dst} = type_tag {object}"),
            MirInstKind::EnumField { dst, object, index } => {
                write!(f, "{dst} = enum_field {object}[{index}]")
            }
            MirInstKind::MakeRange {
                dst,
                op,
                begin,
                end,
            } => {
                write!(f, "{dst} = make_range {op} ")?;
                match (begin, end) {
                    (Some(b), Some(e)) => write!(f, "{b}..{e}"),
                    (Some(b), None) => write!(f, "{b}.."),
                    (None, Some(e)) => write!(f, "..{e}"),
                    (None, None) => write!(f, ".."),
                }
            }
            MirInstKind::MakeIterator { dst, src } => {
                write!(f, "{dst} = make_iterator {src}")
            }
            MirInstKind::IterateNext {
                item,
                has_next,
                iter,
            } => write!(f, "{item}, {has_next} = iterate_next {iter}"),
        }
    }
}

/// MIR 终结符。
#[derive(Debug, Clone)]
pub enum MirTerminator {
    /// jump target(args...)
    Jump {
        target: MirBlockId,
        args: Vec<MirOperand>,
    },
    /// br_if cond, true_block(true_args...), false_block(false_args...)
    BrIf {
        cond: MirOperand,
        true_block: MirBlockId,
        false_block: MirBlockId,
        true_args: Vec<MirOperand>,
        false_args: Vec<MirOperand>,
    },
    /// return [value]
    Return { value: Option<MirOperand> },
    /// halt（主脚本自然结束）
    Halt,
    /// trap message
    Trap { message: MirConstantId },
    /// 不可达
    Unreachable,
}

impl MirTerminator {
    pub fn successors(&self) -> Vec<MirBlockId> {
        match self {
            MirTerminator::Jump { target, .. } => vec![*target],
            MirTerminator::BrIf {
                true_block,
                false_block,
                ..
            } => vec![*true_block, *false_block],
            _ => Vec::new(),
        }
    }
}

impl fmt::Display for MirTerminator {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            MirTerminator::Jump { target, args } => {
                write!(f, "jump block{}(...", target.as_u32())?;
                for (i, arg) in args.iter().enumerate() {
                    if i > 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{arg}")?;
                }
                write!(f, ")")
            }
            MirTerminator::BrIf {
                cond,
                true_block,
                false_block,
                true_args,
                false_args,
            } => {
                write!(f, "br_if {cond}, block{}", true_block.as_u32())?;
                if !true_args.is_empty() {
                    write!(f, "(")?;
                    for (i, arg) in true_args.iter().enumerate() {
                        if i > 0 {
                            write!(f, ", ")?;
                        }
                        write!(f, "{arg}")?;
                    }
                    write!(f, ")")?;
                }
                write!(f, ", block{}", false_block.as_u32())?;
                if !false_args.is_empty() {
                    write!(f, "(")?;
                    for (i, arg) in false_args.iter().enumerate() {
                        if i > 0 {
                            write!(f, ", ")?;
                        }
                        write!(f, "{arg}")?;
                    }
                    write!(f, ")")?;
                }
                Ok(())
            }
            MirTerminator::Return { value } => {
                write!(f, "return")?;
                if let Some(v) = value {
                    write!(f, " {v}")?;
                }
                Ok(())
            }
            MirTerminator::Halt => write!(f, "halt"),
            MirTerminator::Trap { message } => write!(f, "trap c{message}"),
            MirTerminator::Unreachable => write!(f, "unreachable"),
        }
    }
}

/// 返回指令定义的所有值（`IterateNext` 有两个结果）。
pub fn mir_inst_defs(inst: &MirInst) -> Vec<MirValueId> {
    match &inst.kind {
        MirInstKind::LoadArg { dst, .. }
        | MirInstKind::LoadConst { dst, .. }
        | MirInstKind::LoadEnv { dst, .. }
        | MirInstKind::LoadCapture { dst, .. }
        | MirInstKind::LoadCurrentClosure { dst, .. }
        | MirInstKind::MakeClosure { dst, .. }
        | MirInstKind::Move { dst, .. }
        | MirInstKind::Unary { dst, .. }
        | MirInstKind::Binary { dst, .. }
        | MirInstKind::Await { dst, .. }
        | MirInstKind::CallDirect { dst, .. }
        | MirInstKind::CallIndirect { dst, .. }
        | MirInstKind::CallNative { dst, .. }
        | MirInstKind::CallMethod { dst, .. }
        | MirInstKind::PropertyGet { dst, .. }
        | MirInstKind::FieldGet { dst, .. }
        | MirInstKind::IndexGet { dst, .. }
        | MirInstKind::MakeArray { dst, .. }
        | MirInstKind::MakeTable { dst, .. }
        | MirInstKind::MakeSlice { dst, .. }
        | MirInstKind::MakeStruct { dst, .. }
        | MirInstKind::MakeEnum { dst, .. }
        | MirInstKind::TypeTag { dst, .. }
        | MirInstKind::EnumField { dst, .. }
        | MirInstKind::MakeRange { dst, .. }
        | MirInstKind::MakeIterator { dst, .. } => vec![*dst],
        MirInstKind::IterateNext { item, has_next, .. } => vec![*item, *has_next],
        MirInstKind::MakeStructField { .. }
        | MirInstKind::FieldSet { .. }
        | MirInstKind::PropertySet { .. }
        | MirInstKind::IndexSet { .. }
        | MirInstKind::ArrayPush { .. }
        | MirInstKind::StoreEnv { .. } => Vec::new(),
    }
}

fn push_operand_use(used: &mut Vec<MirValueId>, operand: &MirOperand) {
    if let MirOperand::Value(v) = operand {
        used.push(*v);
    }
}

/// 返回指令使用的所有 SSA 值（常量/函数操作数不算 SSA 使用）。
pub fn mir_inst_uses(inst: &MirInst) -> Vec<MirValueId> {
    let mut used = Vec::new();
    match &inst.kind {
        MirInstKind::LoadArg { .. }
        | MirInstKind::LoadConst { .. }
        | MirInstKind::LoadEnv { .. }
        | MirInstKind::LoadCapture { .. }
        | MirInstKind::LoadCurrentClosure { .. }
        | MirInstKind::MakeArray { .. }
        | MirInstKind::MakeTable { .. }
        | MirInstKind::MakeStruct { .. } => {}
        MirInstKind::StoreEnv { value, .. } => push_operand_use(&mut used, value),
        MirInstKind::MakeClosure { captures, .. } => {
            for capture in captures {
                push_operand_use(&mut used, capture);
            }
        }
        MirInstKind::Move { src, .. } => push_operand_use(&mut used, src),
        MirInstKind::Unary { src, .. } => push_operand_use(&mut used, src),
        MirInstKind::Binary { lhs, rhs, .. } => {
            push_operand_use(&mut used, lhs);
            push_operand_use(&mut used, rhs);
        }
        MirInstKind::Await { promise, .. } => push_operand_use(&mut used, promise),
        MirInstKind::CallDirect { args, .. } => {
            for arg in args {
                push_operand_use(&mut used, arg);
            }
        }
        MirInstKind::CallIndirect { callable, args, .. } => {
            push_operand_use(&mut used, callable);
            for arg in args {
                push_operand_use(&mut used, arg);
            }
        }
        MirInstKind::CallNative { func, args, .. } => {
            push_operand_use(&mut used, func);
            for arg in args {
                push_operand_use(&mut used, arg);
            }
        }
        MirInstKind::CallMethod { object, args, .. } => {
            push_operand_use(&mut used, object);
            for arg in args {
                push_operand_use(&mut used, arg);
            }
        }
        MirInstKind::PropertyGet { object, .. } => push_operand_use(&mut used, object),
        MirInstKind::PropertySet { object, value, .. } => {
            push_operand_use(&mut used, object);
            push_operand_use(&mut used, value);
        }
        MirInstKind::FieldGet { object, .. } => push_operand_use(&mut used, object),
        MirInstKind::FieldSet { object, value, .. } => {
            push_operand_use(&mut used, object);
            push_operand_use(&mut used, value);
        }
        MirInstKind::IndexGet { object, index, .. } => {
            push_operand_use(&mut used, object);
            push_operand_use(&mut used, index);
        }
        MirInstKind::IndexSet {
            object,
            index,
            value,
        } => {
            push_operand_use(&mut used, object);
            push_operand_use(&mut used, index);
            push_operand_use(&mut used, value);
        }
        MirInstKind::ArrayPush { array, value } => {
            push_operand_use(&mut used, array);
            push_operand_use(&mut used, value);
        }
        MirInstKind::MakeSlice { object, range, .. } => {
            push_operand_use(&mut used, object);
            push_operand_use(&mut used, range);
        }
        MirInstKind::MakeStructField { object, value, .. } => {
            push_operand_use(&mut used, object);
            push_operand_use(&mut used, value);
        }
        MirInstKind::MakeEnum { fields, .. } => {
            for field in fields {
                push_operand_use(&mut used, field);
            }
        }
        MirInstKind::TypeTag { object, .. } => push_operand_use(&mut used, object),
        MirInstKind::EnumField { object, .. } => push_operand_use(&mut used, object),
        MirInstKind::MakeRange { begin, end, .. } => {
            if let Some(begin) = begin {
                push_operand_use(&mut used, begin);
            }
            if let Some(end) = end {
                push_operand_use(&mut used, end);
            }
        }
        MirInstKind::MakeIterator { src, .. } => push_operand_use(&mut used, src),
        MirInstKind::IterateNext { iter, .. } => push_operand_use(&mut used, iter),
    }
    used
}

/// 收集终结符使用的 SSA 值。
pub fn mir_terminator_uses(
    term: &MirTerminator,
    used: &mut std::collections::BTreeSet<MirValueId>,
) {
    let mut values = Vec::new();
    match term {
        MirTerminator::Jump { args, .. } => {
            for arg in args {
                push_operand_use(&mut values, arg);
            }
        }
        MirTerminator::BrIf {
            cond,
            true_args,
            false_args,
            ..
        } => {
            push_operand_use(&mut values, cond);
            for arg in true_args {
                push_operand_use(&mut values, arg);
            }
            for arg in false_args {
                push_operand_use(&mut values, arg);
            }
        }
        MirTerminator::Return { value } => {
            if let Some(value) = value {
                push_operand_use(&mut values, value);
            }
        }
        MirTerminator::Halt | MirTerminator::Trap { .. } | MirTerminator::Unreachable => {}
    }
    used.extend(values);
}

/// 返回终结符使用的所有 SSA 值（按出现顺序，可能重复）。
pub fn mir_terminator_uses_vec(term: &MirTerminator) -> Vec<MirValueId> {
    let mut values = Vec::new();
    match term {
        MirTerminator::Jump { args, .. } => {
            for arg in args {
                push_operand_use(&mut values, arg);
            }
        }
        MirTerminator::BrIf {
            cond,
            true_args,
            false_args,
            ..
        } => {
            push_operand_use(&mut values, cond);
            for arg in true_args {
                push_operand_use(&mut values, arg);
            }
            for arg in false_args {
                push_operand_use(&mut values, arg);
            }
        }
        MirTerminator::Return { value } => {
            if let Some(value) = value {
                push_operand_use(&mut values, value);
            }
        }
        MirTerminator::Halt | MirTerminator::Trap { .. } | MirTerminator::Unreachable => {}
    }
    values
}

/// 对指令定义的所有 SSA 值调用 `f`（供 SSA 版本化改写使用）。
pub fn mir_inst_defs_mut<F: FnMut(&mut MirValueId)>(inst: &mut MirInst, mut f: F) {
    match &mut inst.kind {
        MirInstKind::LoadArg { dst, .. }
        | MirInstKind::LoadConst { dst, .. }
        | MirInstKind::LoadEnv { dst, .. }
        | MirInstKind::LoadCapture { dst, .. }
        | MirInstKind::LoadCurrentClosure { dst, .. }
        | MirInstKind::MakeClosure { dst, .. }
        | MirInstKind::Move { dst, .. }
        | MirInstKind::Unary { dst, .. }
        | MirInstKind::Binary { dst, .. }
        | MirInstKind::Await { dst, .. }
        | MirInstKind::CallDirect { dst, .. }
        | MirInstKind::CallIndirect { dst, .. }
        | MirInstKind::CallNative { dst, .. }
        | MirInstKind::CallMethod { dst, .. }
        | MirInstKind::PropertyGet { dst, .. }
        | MirInstKind::FieldGet { dst, .. }
        | MirInstKind::IndexGet { dst, .. }
        | MirInstKind::MakeArray { dst, .. }
        | MirInstKind::MakeTable { dst, .. }
        | MirInstKind::MakeSlice { dst, .. }
        | MirInstKind::MakeStruct { dst, .. }
        | MirInstKind::MakeEnum { dst, .. }
        | MirInstKind::TypeTag { dst, .. }
        | MirInstKind::EnumField { dst, .. }
        | MirInstKind::MakeRange { dst, .. }
        | MirInstKind::MakeIterator { dst, .. } => f(dst),
        MirInstKind::IterateNext { item, has_next, .. } => {
            f(item);
            f(has_next);
        }
        MirInstKind::PropertySet { .. }
        | MirInstKind::FieldSet { .. }
        | MirInstKind::IndexSet { .. }
        | MirInstKind::ArrayPush { .. }
        | MirInstKind::MakeStructField { .. }
        | MirInstKind::StoreEnv { .. } => {}
    }
}

fn visit_operand<F: FnMut(&mut MirOperand)>(f: &mut F, operand: &mut MirOperand) {
    // 访问所有操作数（包括常量/函数引用）；SSA 版本化回调只改写 Value 分支，
    // 但 flags / 函数引用分析需要能看到 Function 操作数。
    f(operand);
}

/// 对指令使用的所有值操作数调用 `f`（常量/函数引用不进入 SSA 版本栈）。
pub fn mir_inst_operands_mut<F: FnMut(&mut MirOperand)>(inst: &mut MirInst, mut f: F) {
    match &mut inst.kind {
        MirInstKind::LoadArg { .. }
        | MirInstKind::LoadConst { .. }
        | MirInstKind::LoadEnv { .. }
        | MirInstKind::LoadCapture { .. }
        | MirInstKind::LoadCurrentClosure { .. }
        | MirInstKind::MakeArray { .. }
        | MirInstKind::MakeTable { .. }
        | MirInstKind::MakeStruct { .. } => {}
        MirInstKind::StoreEnv { value, .. } => visit_operand(&mut f, value),
        MirInstKind::MakeClosure { captures, .. } => {
            for capture in captures {
                visit_operand(&mut f, capture);
            }
        }
        MirInstKind::Move { src, .. } => visit_operand(&mut f, src),
        MirInstKind::Unary { src, .. } => visit_operand(&mut f, src),
        MirInstKind::Binary { lhs, rhs, .. } => {
            visit_operand(&mut f, lhs);
            visit_operand(&mut f, rhs);
        }
        MirInstKind::Await { promise, .. } => visit_operand(&mut f, promise),
        MirInstKind::CallDirect { args, .. } => {
            for arg in args {
                visit_operand(&mut f, arg);
            }
        }
        MirInstKind::CallIndirect { callable, args, .. } => {
            visit_operand(&mut f, callable);
            for arg in args {
                visit_operand(&mut f, arg);
            }
        }
        MirInstKind::CallNative { func, args, .. } => {
            visit_operand(&mut f, func);
            for arg in args {
                visit_operand(&mut f, arg);
            }
        }
        MirInstKind::CallMethod { object, args, .. } => {
            visit_operand(&mut f, object);
            for arg in args {
                visit_operand(&mut f, arg);
            }
        }
        MirInstKind::PropertyGet { object, .. } => visit_operand(&mut f, object),
        MirInstKind::PropertySet { object, value, .. } => {
            visit_operand(&mut f, object);
            visit_operand(&mut f, value);
        }
        MirInstKind::FieldGet { object, .. } => visit_operand(&mut f, object),
        MirInstKind::FieldSet { object, value, .. } => {
            visit_operand(&mut f, object);
            visit_operand(&mut f, value);
        }
        MirInstKind::IndexGet { object, index, .. } => {
            visit_operand(&mut f, object);
            visit_operand(&mut f, index);
        }
        MirInstKind::IndexSet {
            object,
            index,
            value,
        } => {
            visit_operand(&mut f, object);
            visit_operand(&mut f, index);
            visit_operand(&mut f, value);
        }
        MirInstKind::ArrayPush { array, value } => {
            visit_operand(&mut f, array);
            visit_operand(&mut f, value);
        }
        MirInstKind::MakeSlice { object, range, .. } => {
            visit_operand(&mut f, object);
            visit_operand(&mut f, range);
        }
        MirInstKind::MakeStructField { object, value, .. } => {
            visit_operand(&mut f, object);
            visit_operand(&mut f, value);
        }
        MirInstKind::MakeEnum { fields, .. } => {
            for field in fields {
                visit_operand(&mut f, field);
            }
        }
        MirInstKind::TypeTag { object, .. } => visit_operand(&mut f, object),
        MirInstKind::EnumField { object, .. } => visit_operand(&mut f, object),
        MirInstKind::MakeRange { begin, end, .. } => {
            if let Some(begin) = begin {
                visit_operand(&mut f, begin);
            }
            if let Some(end) = end {
                visit_operand(&mut f, end);
            }
        }
        MirInstKind::MakeIterator { src, .. } => visit_operand(&mut f, src),
        MirInstKind::IterateNext { iter, .. } => visit_operand(&mut f, iter),
    }
}

/// 对终结符使用的所有值操作数调用 `f`。
pub fn mir_terminator_operands_mut<F: FnMut(&mut MirOperand)>(term: &mut MirTerminator, mut f: F) {
    match term {
        MirTerminator::Jump { args, .. } => {
            for arg in args {
                visit_operand(&mut f, arg);
            }
        }
        MirTerminator::BrIf {
            cond,
            true_args,
            false_args,
            ..
        } => {
            visit_operand(&mut f, cond);
            for arg in true_args {
                visit_operand(&mut f, arg);
            }
            for arg in false_args {
                visit_operand(&mut f, arg);
            }
        }
        MirTerminator::Return { value } => {
            if let Some(value) = value {
                visit_operand(&mut f, value);
            }
        }
        MirTerminator::Halt | MirTerminator::Trap { .. } | MirTerminator::Unreachable => {}
    }
}

/// 对指令引用的所有常量池下标调用 `f`：覆盖操作数中的 `MirOperand::Constant`，
/// 以及字段名 / 枚举 tag / 宿主方法名 / trap 消息等内嵌常量下标。供常量池压缩等
/// 模块级 pass 收集与改写引用（保证收集与改写覆盖同一组位置）。
pub fn mir_inst_constants_mut<F: FnMut(&mut MirConstantId)>(inst: &mut MirInst, mut f: F) {
    mir_inst_operands_mut(inst, |operand| {
        if let MirOperand::Constant(id) = operand {
            f(id);
        }
    });
    match &mut inst.kind {
        MirInstKind::LoadConst { constant, .. } => f(constant),
        MirInstKind::PropertyGet { property, .. } => f(property),
        MirInstKind::PropertySet { property, .. } => f(property),
        MirInstKind::MakeEnum { tag, .. } => f(tag),
        MirInstKind::CallMethod {
            target: MirMethodTarget::Host(constant),
            ..
        } => f(constant),
        _ => {}
    }
}

/// 终结符引用的常量池下标（操作数 + `Trap` 消息）。
pub fn mir_terminator_constants_mut<F: FnMut(&mut MirConstantId)>(
    term: &mut MirTerminator,
    mut f: F,
) {
    mir_terminator_operands_mut(term, |operand| {
        if let MirOperand::Constant(id) = operand {
            f(id);
        }
    });
    if let MirTerminator::Trap { message } = term {
        f(message);
    }
}
