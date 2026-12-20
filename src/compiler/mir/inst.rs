//! MIR 指令集：后端无关的语义操作，带效果标记和源位置。
//!
//! `MirUnaryOp` / `MirBinaryOp` 独立于 `bytecode::Opcode`；bytecode 后端
//! 再把它们映射到具体 opcode。动态操作（IndexGet / CallMethod 等）保留
//! 高层语义，由后端决定降为 VM opcode 或 runtime helper。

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
}

/// 来源位置（字节偏移），用于运行时错误与 AOT 调试映射。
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
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum MirRangeOp {
    Range,        // begin..end
    RangeInclusive, // begin..=end
    RangeFrom,    // begin..
    RangeTo,      // ..end
    RangeToInclusive, // ..=end
    RangeFull,    // ..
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
    /// 宿主方法，常量池下标。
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
        write!(f, "{}", self.kind)
    }
}

/// MIR 非终止指令种类。
#[derive(Debug, Clone)]
pub enum MirInstKind {
    // ---- 值/环境/闭包 ----
    /// dst = load_arg index
    LoadArg { dst: MirValueId, index: usize },
    /// dst = load_const constant
    LoadConst { dst: MirValueId, constant: MirConstantId },
    /// dst = load_env name
    LoadEnv { dst: MirValueId, name: MirConstantId },
    /// dst = load_capture index
    LoadCapture { dst: MirValueId, index: usize },
    /// dst = make_closure func captures...
    MakeClosure {
        dst: MirValueId,
        func: MirFunctionId,
        captures: Vec<MirValueId>,
    },
    /// dst = move src（SSA 后可消除，保留用于 1:1 桥接与调试）
    Move { dst: MirValueId, src: MirValueId },

    // ---- 标量/通用算术 ----
    /// dst = unary_op src
    Unary {
        op: MirUnaryOp,
        dst: MirValueId,
        src: MirValueId,
    },
    /// dst = binary_op lhs, rhs
    Binary {
        op: MirBinaryOp,
        dst: MirValueId,
        lhs: MirValueId,
        rhs: MirValueId,
    },

    // ---- 调用 ----
    /// dst = call func(args...)
    CallDirect {
        dst: MirValueId,
        func: MirFunctionId,
        args: Vec<MirValueId>,
    },
    /// dst = call_ex callable(args...)
    CallIndirect {
        dst: MirValueId,
        callable: MirValueId,
        args: Vec<MirValueId>,
    },
    /// dst = call_native func(args...)
    CallNative {
        dst: MirValueId,
        func: MirValueId,
        args: Vec<MirValueId>,
    },
    /// dst = method_call object.target(args...)
    CallMethod {
        dst: MirValueId,
        object: MirValueId,
        target: MirMethodTarget,
        args: Vec<MirValueId>,
    },

    // ---- 动态对象/结构操作 ----
    /// dst = object.property
    PropertyGet {
        dst: MirValueId,
        object: MirValueId,
        property: MirValueId,
    },
    /// object.property = value
    PropertySet {
        object: MirValueId,
        property: MirValueId,
        value: MirValueId,
    },
    /// dst = object[index]
    IndexGet {
        dst: MirValueId,
        object: MirValueId,
        index: MirValueId,
    },
    /// object[index] = value
    IndexSet {
        object: MirValueId,
        index: MirValueId,
        value: MirValueId,
    },

    // ---- 集合/ADT ----
    /// dst = make_array
    MakeArray { dst: MirValueId },
    /// array_push array, value
    ArrayPush { array: MirValueId, value: MirValueId },
    /// dst = make_map
    MakeMap { dst: MirValueId },
    /// dst = make_table
    MakeTable { dst: MirValueId },
    /// dst = object[range]
    MakeSlice {
        dst: MirValueId,
        object: MirValueId,
        range: MirValueId,
    },
    /// dst = make_struct name
    MakeStruct { dst: MirValueId, name: MirConstantId },
    /// object.field = value
    MakeStructField {
        object: MirValueId,
        field: MirValueId,
        value: MirValueId,
    },
    /// dst = make_enum tag fields...
    MakeEnum {
        dst: MirValueId,
        tag: MirConstantId,
        fields: Vec<MirValueId>,
    },
    /// dst = type_tag object
    TypeTag { dst: MirValueId, object: MirValueId },
    /// dst = enum_field object[index]
    EnumField { dst: MirValueId, object: MirValueId, index: usize },

    // ---- 范围 ----
    /// dst = make_range op begin?..end?
    MakeRange {
        dst: MirValueId,
        op: MirRangeOp,
        begin: Option<MirValueId>,
        end: Option<MirValueId>,
    },

    // ---- 迭代 ----
    /// dst = make_iterator src
    MakeIterator { dst: MirValueId, src: MirValueId },
    /// item, has_next = iterate_next iter
    IterateNext {
        item: MirValueId,
        has_next: MirValueId,
        iter: MirValueId,
    },

    // ---- 挂起/异步 ----
    /// dst = await promise
    Await { promise: MirValueId, dst: MirValueId },
    /// trap message
    Trap { message: MirValueId },
}

impl fmt::Display for MirInstKind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            MirInstKind::LoadArg { dst, index } => write!(f, "{dst} = load_arg {index}"),
            MirInstKind::LoadConst { dst, constant } => {
                write!(f, "{dst} = load_const c{constant}")
            }
            MirInstKind::LoadEnv { dst, name } => write!(f, "{dst} = load_env c{name}"),
            MirInstKind::LoadCapture { dst, index } => {
                write!(f, "{dst} = load_capture {index}")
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
            MirInstKind::CallIndirect { dst, callable, args } => {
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
            } => write!(f, "{dst} = prop_get {object}.{property}"),
            MirInstKind::PropertySet {
                object,
                property,
                value,
            } => write!(f, "prop_set {object}.{property} {value}"),
            MirInstKind::IndexGet {
                dst,
                object,
                index,
            } => write!(f, "{dst} = index_get {object}[{index}]"),
            MirInstKind::IndexSet {
                object,
                index,
                value,
            } => write!(f, "{object}[{index}] = index_set {value}"),
            MirInstKind::MakeArray { dst } => write!(f, "{dst} = make_array"),
            MirInstKind::ArrayPush { array, value } => {
                write!(f, "array_push {array}, {value}")
            }
            MirInstKind::MakeMap { dst } => write!(f, "{dst} = make_map"),
            MirInstKind::MakeTable { dst } => write!(f, "{dst} = make_table"),
            MirInstKind::MakeSlice {
                dst,
                object,
                range,
            } => write!(f, "{dst} = make_slice {object}[{range}]"),
            MirInstKind::MakeStruct { dst, name } => {
                write!(f, "{dst} = make_struct c{name}")
            }
            MirInstKind::MakeStructField {
                object,
                field,
                value,
            } => write!(f, "{object}.{field} = {value}"),
            MirInstKind::MakeEnum {
                dst,
                tag,
                fields,
            } => {
                write!(f, "{dst} = make_enum c{tag}")?;
                for field in fields {
                    write!(f, ", {field}")?;
                }
                Ok(())
            }
            MirInstKind::TypeTag { dst, object } => write!(f, "{dst} = type_tag {object}"),
            MirInstKind::EnumField {
                dst,
                object,
                index,
            } => write!(f, "{dst} = enum_field {object}[{index}]"),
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
            MirInstKind::Trap { message } => write!(f, "trap {message}"),
        }
    }
}

/// MIR 终结符。
#[derive(Debug, Clone)]
pub enum MirTerminator {
    /// jump target(args...)
    Jump { target: MirBlockId, args: Vec<MirValueId> },
    /// br_if cond, true_block(true_args...), false_block(false_args...)
    BrIf {
        cond: MirValueId,
        true_block: MirBlockId,
        false_block: MirBlockId,
        true_args: Vec<MirValueId>,
        false_args: Vec<MirValueId>,
    },
    /// return [value]
    Return { value: Option<MirValueId> },
    /// trap message
    Trap { message: MirValueId },
    /// 不可达
    Unreachable,
}

impl MirTerminator {
    pub fn is_terminator(&self) -> bool {
        matches!(
            self,
            MirTerminator::Jump { .. }
                | MirTerminator::BrIf { .. }
                | MirTerminator::Return { .. }
                | MirTerminator::Trap { .. }
                | MirTerminator::Unreachable
        )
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
                write!(
                    f,
                    "br_if {cond}, block{}",
                    true_block.as_u32()
                )?;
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
            MirTerminator::Trap { message } => write!(f, "trap {message}"),
            MirTerminator::Unreachable => write!(f, "unreachable"),
        }
    }
}

/// 返回指令定义的值（若有）。
pub fn mir_inst_dst(inst: &MirInst) -> Option<MirValueId> {
    match &inst.kind {
        MirInstKind::LoadArg { dst, .. } => Some(*dst),
        MirInstKind::LoadConst { dst, .. } => Some(*dst),
        MirInstKind::LoadEnv { dst, .. } => Some(*dst),
        MirInstKind::LoadCapture { dst, .. } => Some(*dst),
        MirInstKind::MakeClosure { dst, .. } => Some(*dst),
        MirInstKind::Move { dst, .. } => Some(*dst),
        MirInstKind::Unary { dst, .. } => Some(*dst),
        MirInstKind::Binary { dst, .. } => Some(*dst),
        MirInstKind::Await { dst, .. } => Some(*dst),
        MirInstKind::CallDirect { dst, .. } => Some(*dst),
        MirInstKind::CallIndirect { dst, .. } => Some(*dst),
        MirInstKind::CallNative { dst, .. } => Some(*dst),
        MirInstKind::CallMethod { dst, .. } => Some(*dst),
        MirInstKind::PropertyGet { dst, .. } => Some(*dst),
        MirInstKind::IndexGet { dst, .. } => Some(*dst),
        MirInstKind::MakeArray { dst, .. } => Some(*dst),
        MirInstKind::MakeMap { dst, .. } => Some(*dst),
        MirInstKind::MakeTable { dst, .. } => Some(*dst),
        MirInstKind::MakeSlice { dst, .. } => Some(*dst),
        MirInstKind::MakeStruct { dst, .. } => Some(*dst),
        MirInstKind::MakeStructField { .. } => None,
        MirInstKind::MakeEnum { dst, .. } => Some(*dst),
        MirInstKind::TypeTag { dst, .. } => Some(*dst),
        MirInstKind::EnumField { dst, .. } => Some(*dst),
        MirInstKind::MakeRange { dst, .. } => Some(*dst),
        MirInstKind::MakeIterator { dst, .. } => Some(*dst),
        MirInstKind::IterateNext { item, .. } => Some(*item),
        MirInstKind::PropertySet { .. } => None,
        MirInstKind::IndexSet { .. } => None,
        MirInstKind::ArrayPush { .. } => None,
        MirInstKind::Trap { .. } => None,
    }
}

/// 返回指令使用的所有值。
pub fn mir_inst_uses(inst: &MirInst) -> Vec<MirValueId> {
    match &inst.kind {
        MirInstKind::LoadArg { .. }
        | MirInstKind::LoadConst { .. }
        | MirInstKind::LoadEnv { .. }
        | MirInstKind::LoadCapture { .. }
        | MirInstKind::MakeArray { .. }
        | MirInstKind::MakeMap { .. }
        | MirInstKind::MakeTable { .. }
        | MirInstKind::MakeStruct { .. } => Vec::new(),
        MirInstKind::MakeClosure { captures, .. } => captures.clone(),
        MirInstKind::Move { src, .. } => vec![*src],
        MirInstKind::Unary { src, .. } => vec![*src],
        MirInstKind::Binary { lhs, rhs, .. } => vec![*lhs, *rhs],
        MirInstKind::Await { promise, .. } => vec![*promise],
        MirInstKind::CallDirect { args, .. } => args.clone(),
        MirInstKind::CallIndirect { callable, args, .. } => {
            let mut v = vec![*callable];
            v.extend(args.iter().copied());
            v
        }
        MirInstKind::CallNative { func, args, .. } => {
            let mut v = vec![*func];
            v.extend(args.iter().copied());
            v
        }
        MirInstKind::CallMethod { object, args, .. } => {
            let mut v = vec![*object];
            v.extend(args.iter().copied());
            v
        }
        MirInstKind::PropertyGet { object, property, .. } => vec![*object, *property],
        MirInstKind::PropertySet { object, property, value } => {
            vec![*object, *property, *value]
        }
        MirInstKind::IndexGet { object, index, .. } => vec![*object, *index],
        MirInstKind::IndexSet { object, index, value } => {
            vec![*object, *index, *value]
        }
        MirInstKind::ArrayPush { array, value } => vec![*array, *value],
        MirInstKind::MakeSlice { object, range, .. } => vec![*object, *range],
        MirInstKind::MakeStructField { object, field, value } => {
            vec![*object, *field, *value]
        }
        MirInstKind::MakeEnum { fields, .. } => fields.clone(),
        MirInstKind::TypeTag { object, .. } => vec![*object],
        MirInstKind::EnumField { object, .. } => vec![*object],
        MirInstKind::MakeRange { begin, end, .. } => {
            let mut v = Vec::new();
            if let Some(b) = begin {
                v.push(*b);
            }
            if let Some(e) = end {
                v.push(*e);
            }
            v
        }
        MirInstKind::MakeIterator { src, .. } => vec![*src],
        MirInstKind::IterateNext { iter, .. } => vec![*iter],
        MirInstKind::Trap { message } => vec![*message],
    }
}

/// 收集终结符使用的值。
pub fn mir_terminator_uses(term: &MirTerminator, used: &mut std::collections::BTreeSet<MirValueId>) {
    match term {
        MirTerminator::Jump { args, .. } => {
            for a in args {
                used.insert(*a);
            }
        }
        MirTerminator::BrIf {
            cond,
            true_args,
            false_args,
            ..
        } => {
            used.insert(*cond);
            for a in true_args {
                used.insert(*a);
            }
            for a in false_args {
                used.insert(*a);
            }
        }
        MirTerminator::Return { value } => {
            if let Some(v) = value {
                used.insert(*v);
            }
        }
        MirTerminator::Trap { message } => {
            used.insert(*message);
        }
        MirTerminator::Unreachable => {}
    }
}

/// 返回非终止指令的 (def, use) 值集合，供寄存器分配的活跃性分析使用。
pub fn mir_inst_defined_and_used(inst: &MirInst) -> (Vec<MirValueId>, Vec<MirValueId>) {
    let mut defined = Vec::new();
    if let Some(dst) = mir_inst_dst(inst) {
        defined.push(dst);
    }
    (defined, mir_inst_uses(inst))
}

/// 返回终结符的 (def, use) 值集合。终结符不定义新值，只使用操作数。
pub fn mir_terminator_defined_and_used(term: &MirTerminator) -> (Vec<MirValueId>, Vec<MirValueId>) {
    let mut used = Vec::new();
    match term {
        MirTerminator::Jump { args, .. } => used.extend(args.iter().copied()),
        MirTerminator::BrIf {
            cond,
            true_args,
            false_args,
            ..
        } => {
            used.push(*cond);
            used.extend(true_args.iter().copied());
            used.extend(false_args.iter().copied());
        }
        MirTerminator::Return { value } => {
            if let Some(v) = value {
                used.push(*v);
            }
        }
        MirTerminator::Trap { message } => {
            used.push(*message);
        }
        MirTerminator::Unreachable => {}
    }
    (Vec::new(), used)
}
