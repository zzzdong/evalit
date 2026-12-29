use std::{collections::BTreeMap, fmt, sync::Arc};

pub use crate::compiler::SourceSpan;

pub const MIN_REQUIRED_REGISTER: usize = 3;

/// 源码位置（行/列 1-based），供运行时错误与调用栈展示。
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SourceLocation {
    /// 触发位置的字节码 pc。
    pub pc: usize,
    /// 所属函数；`None` 表示主程序。
    pub function: Option<FunctionId>,
    /// 1-based 行号；无源码表时为 0。
    pub line: usize,
    /// 1-based 列号（按字符计）；无源码表时为 0。
    pub col: usize,
    /// 触发指令对应的源码字节区间；无 span 时为 `None`。
    pub span: Option<SourceSpan>,
}

impl fmt::Display for SourceLocation {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let function = match self.function {
            Some(id) => id.to_string(),
            None => "main".to_string(),
        };
        write!(
            f,
            "{function} at line {}, col {} (pc {})",
            self.line, self.col, self.pc
        )
    }
}

/// 脚本 `struct` 的固定字段布局（编译期确定，字段按名称升序）。
///
/// `id` 是 `Module.struct_layouts` 的下标，也是 `FieldGet/FieldSet` 操作数中
/// 打包的布局标识；`StructObject` 持有 `Arc<StructLayout>`，字段值按 `slot`
/// 存放在连续槽位中。
#[derive(Debug, Clone)]
pub struct StructLayout {
    pub id: u32,
    pub name: Arc<str>,
    pub fields: Vec<Arc<str>>,
}

impl StructLayout {
    /// 按字段名查槽位（线性扫描；脚本 struct 字段数通常很小）。
    pub fn slot(&self, field: &str) -> Option<usize> {
        self.fields.iter().position(|name| name.as_ref() == field)
    }
}

/// 字段访问操作数打包：高 16 位 layout id，低 16 位 slot。
pub const FIELD_ACCESS_SLOT_BITS: u32 = 16;
pub const FIELD_ACCESS_SLOT_MASK: isize = (1 << FIELD_ACCESS_SLOT_BITS) - 1;
pub const MAX_STRUCT_LAYOUTS: usize = 1 << FIELD_ACCESS_SLOT_BITS;
pub const MAX_STRUCT_FIELDS: usize = 1 << FIELD_ACCESS_SLOT_BITS;

/// 打包 `layout_id` 与 `slot` 成一个立即数操作数。
pub fn encode_field_access(layout_id: u32, slot: usize) -> isize {
    ((layout_id as isize) << FIELD_ACCESS_SLOT_BITS) | (slot as isize)
}

/// 解包字段访问立即数，返回 `(layout_id, slot)`。
pub fn decode_field_access(packed: isize) -> (u32, usize) {
    (
        (packed >> FIELD_ACCESS_SLOT_BITS) as u32,
        (packed & FIELD_ACCESS_SLOT_MASK) as usize,
    )
}

/// 编译产物。
///
/// 预留（本轮不实现，位置先钉住）：
/// - 异常处理：`eh_regions` 侧表，用「区域身份 + 出口集合」描述受保护范围，
///   与指令流分离，便于验证器/调试器/宿主诊断直接查表和定位函数边界。
/// - `symtab` 与 `Jump`/`BrIf` 操作数都是字节码 pc，VM 通过平铺入口表直接索引。
#[derive(Debug, Clone)]
pub struct Module {
    pub name: Option<String>,
    pub constants: Vec<Constant>,
    pub symtab: BTreeMap<FunctionId, usize>,
    /// 函数参数个数表（与 `symtab` 对齐）；供 `CallEx` / 函数对象做运行期参数个数检查。
    pub param_counts: BTreeMap<FunctionId, usize>,
    /// 脚本函数名 → `FunctionId`（宿主按名字调用脚本函数；闭包/匿名函数无名字，不在表里）。
    pub function_names: BTreeMap<String, FunctionId>,
    /// `LoadEnv` 槽位表：下标即操作数，元素为环境变量名；VM 启动时按名字预物化。
    pub env_names: Vec<Arc<str>>,
    /// 脚本 `struct` 的固定布局表；下标即 layout id。
    pub struct_layouts: Vec<StructLayout>,
    pub instructions: Vec<Bytecode>,
    /// 编译期调试信息（MIR 指令/终结符文本），仅用于调试输出。
    pub debug_instructions: BTreeMap<usize, String>,
    /// 编译输入源码（拥有所有权，便于运行期错误定位）。
    pub source: Option<Arc<str>>,
    /// 行首字节偏移表（`line_starts[0] == 0`）；无源码时为空。
    pub line_starts: Vec<usize>,
    /// pc → 源码区间映射（按指令起点记录，查询时取 `<= pc` 的最近一条）。
    pub span_map: BTreeMap<usize, SourceSpan>,
    /// pc → 该指令处活跃的局部栈槽；GC 按此扫描帧内局部槽，死亡槽位不再保活对象。
    pub live_slots: BTreeMap<usize, Vec<usize>>,
}

impl Module {
    /// 对模块做字节码静态验证（栈高度、寄存器活跃、跳转目标、函数边界、立即数范围等）。
    ///
    /// `compile` / `Script::compile` 已经自动验证；宿主自行用 [`Module::new`] 构造或
    /// 反序列化 `Module` 时，应先调用本方法（或使用 `Script::from_module` / `VM::try_new`）。
    pub fn verify(&self) -> Result<(), crate::VerifyError> {
        crate::compiler::verify(self)
    }

    pub fn new(
        name: impl Into<Option<String>>,
        constants: Vec<Constant>,
        symtab: BTreeMap<FunctionId, usize>,
        instructions: Vec<Bytecode>,
    ) -> Self {
        Self {
            name: name.into(),
            constants,
            symtab,
            param_counts: BTreeMap::new(),
            function_names: BTreeMap::new(),
            env_names: Vec::new(),
            struct_layouts: Vec::new(),
            instructions,
            debug_instructions: BTreeMap::new(),
            source: None,
            line_starts: Vec::new(),
            span_map: BTreeMap::new(),
            live_slots: BTreeMap::new(),
        }
    }

    /// 附加源码与行表；`compile_inner` 编译完成后调用。
    pub fn with_source(mut self, source: &str) -> Self {
        let mut line_starts = vec![0usize];
        for (index, byte) in source.bytes().enumerate() {
            if byte == b'\n' {
                line_starts.push(index + 1);
            }
        }
        self.source = Some(Arc::from(source));
        self.line_starts = line_starts;
        self
    }

    /// 按脚本函数名查 `FunctionId`（用于宿主 `Session::call_function`）。
    pub fn function_id(&self, name: &str) -> Option<FunctionId> {
        self.function_names.get(name).copied()
    }

    /// 返回包含 `pc` 的函数 id；主程序返回 `None`。
    ///
    /// 主程序位于 `[0, 第一个函数入口)`；每个函数覆盖从其入口到下一个函数入口
    /// （或指令流末尾）的范围。按入口 pc 取最近的前驱。
    pub fn function_at_pc(&self, pc: usize) -> Option<FunctionId> {
        self.symtab
            .iter()
            .filter(|(_, entry)| **entry <= pc)
            .max_by_key(|(_, entry)| **entry)
            .map(|(id, _)| *id)
    }

    /// 查询某条指令的源码位置（行/列/函数/span）。
    ///
    /// 没有在 `span_map` 中记录（或没有源码表且无 span）时返回 `None`。
    pub fn location(&self, pc: usize) -> Option<SourceLocation> {
        let function = self.function_at_pc(pc);
        // 只在本函数范围内查找 span，避免函数入口 prologue 误用上一个函数的最后一条位置。
        let min_pc = match function {
            Some(id) => self.symtab.get(&id).copied().unwrap_or(0),
            None => 0,
        };
        let span = self
            .span_map
            .range(min_pc..=pc)
            .next_back()
            .map(|(_, span)| *span)?;
        let (line, col) = self.line_col(span.start);
        Some(SourceLocation {
            pc,
            function,
            line,
            col,
            span: Some(span),
        })
    }

    /// 字节偏移 → (1-based 行, 1-based 字符列)。
    fn line_col(&self, offset: usize) -> (usize, usize) {
        if self.line_starts.is_empty() {
            return (0, 0);
        }
        let offset = offset.min(self.source.as_deref().map_or(0, str::len));
        let line = self.line_starts.partition_point(|&start| start <= offset);
        let line_start = self.line_starts[line.saturating_sub(1)];
        let Some(source) = self.source.as_deref() else {
            return (line, 1);
        };
        let col = source
            .get(line_start..offset)
            .map_or(1, |text| text.chars().count() + 1);
        (line, col)
    }
}
impl fmt::Display for Module {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "Module")?;
        if let Some(name) = &self.name {
            write!(f, " {name}")?;
        }
        writeln!(f)?;

        writeln!(f, "=== constants ===")?;
        for (i, constant) in self.constants.iter().enumerate() {
            writeln!(f, "{i}\t: {constant}")?;
        }

        writeln!(f, "=== symtab ===")?;
        for (function_id, &index) in &self.symtab {
            writeln!(f, "{function_id}: {index}")?;
        }

        writeln!(f, "=== instructions ===")?;
        for (i, instruction) in self.instructions.iter().enumerate() {
            write!(f, "{i}\t: {instruction}")?;
            if let Some(debug_instruction) = self.debug_instructions.get(&i) {
                writeln!(f, "\t;{debug_instruction:<16}")?;
            } else {
                writeln!(f)?;
            }
        }
        Ok(())
    }
}
#[derive(Debug, Clone, Copy)]
pub struct Bytecode {
    pub opcode: Opcode,
    pub operands: [Operand; 3],
}

impl Bytecode {
    pub fn empty(opcode: Opcode) -> Self {
        Self {
            opcode,
            operands: [Operand::Immd(0); 3],
        }
    }

    pub fn single(opcode: Opcode, operand: Operand) -> Self {
        Self {
            opcode,
            operands: [operand, Operand::Immd(0), Operand::Immd(0)],
        }
    }

    pub fn double(opcode: Opcode, dst: Operand, src: Operand) -> Self {
        Self {
            opcode,
            operands: [dst, src, Operand::Immd(0)],
        }
    }

    pub fn triple(opcode: Opcode, dst: Operand, src1: Operand, src2: Operand) -> Self {
        Self {
            opcode,
            operands: [dst, src1, src2],
        }
    }
}

impl fmt::Display for Bytecode {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.opcode)?;
        if let Some((last, operands)) = self.operands.split_last() {
            for operand in operands {
                write!(f, " {operand},")?;
            }
            write!(f, " {last}")?;
        }
        Ok(())
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Opcode {
    /// load_const dst, const_id
    LoadConst,
    /// load_env dst, name
    LoadEnv,
    /// store_env slot, value
    StoreEnv,
    /// halt
    Halt,
    /// push src
    Push,
    /// pop dst
    Pop,
    /// addc offset
    AddC,
    /// subc offset
    SubC,
    /// call func_id
    Call,
    /// call_ex callable
    CallEx,
    /// call_native callable args_count
    CallNative,
    /// ret value
    Ret,
    /// mov dst, src
    Mov,
    /// jump offset
    Jump,
    /// br_if cond, true_offset, false_offset
    BrIf,
    /// not dst, src
    Not,
    /// neg dst, src
    Neg,
    /// len dst, src
    Len,
    /// addx dst, src1, src2 (object addition)
    Addx,
    /// subx dst, src1, src2 (object subtraction)
    Subx,
    /// mulx dst, src1, src2 (object multiplication)
    Mulx,
    /// divx dst, src1, src2 (object division)
    Divx,
    /// remx dst, src1, src2 (object remainder)
    Remx,
    /// and dst, src1, src2
    And,
    /// or dst, src1, src2
    Or,
    /// less dst, src1, src2
    Less,
    /// less_equal dst, src1, src2
    LessEqual,
    /// greater dst, src1, src2
    Greater,
    /// greater_equal dst, src1, src2
    GreaterEqual,
    /// equal dst, src1, src2
    Equal,
    /// not_equal dst, src1, src2
    NotEqual,
    /// range dst, src1, src2
    /// begin..end
    Range,
    /// range_inclusive dst, src1, src2
    /// begin..=end
    RangeInclusive,
    /// range_from dst, src1, src2
    /// begin..
    RangeFrom,
    /// range_full dst, src1, src2
    /// ..
    RangeFull,
    /// range_to dst, src1, src2
    /// ..end
    RangeTo,
    /// range_to_inclusive dst, src1, src2
    /// ..=end
    RangeToInclusive,
    /// make_iter dst, src
    MakeIter,
    /// iter_next dst, has_next, src
    IterNext,
    /// make_array dst
    MakeArray,
    /// array_push dst, src
    ArrayPush,
    /// make_map dst
    MakeMap,
    /// make_table dst
    MakeTable,
    /// index_get dst, obj, idx
    IndexGet,
    /// index_set obj, idx, value
    IndexSet,
    /// make_slice dst, object, range
    MakeSlice,
    /// make_struct dst, type_name
    MakeStruct,
    /// make_struct_field obj, field, value
    MakeStructField,
    /// make_enum dst, tag, field_count (field values are pushed beforehand)
    MakeEnum,
    /// type_tag dst, obj
    TypeTag,
    /// enum_field dst, obj, index
    EnumField,
    /// trap message
    Trap,
    /// prop_get dst, obj, prop
    PropGet,
    /// prop_set obj, prop, value
    PropSet,
    /// field_get dst, obj, packed(layout_id, slot) — 脚本封闭 struct 的字段槽读取
    FieldGet,
    /// field_set obj, value, packed(layout_id, slot) — 脚本封闭 struct 的字段槽写入
    FieldSet,
    /// call_method dst, obj, method_id, argc
    ///
    /// `method_id` 是编译期解析好的内建方法 id（见 `runtime::vm::builtin`），
    /// 不是方法名：运行期按 id 取静态 `NativeSpec`，不做任何字符串匹配。
    CallMethod,
    /// make_func_obj dst, func_id, capture_count
    ///
    /// 捕获值按索引逆序压栈，VM 弹出后反转，得到与捕获索引一致的 closure。
    MakeFuncObj,
    /// load_capture dst, index
    LoadCapture,
    /// load_current_closure dst
    LoadCurrentClosure,
    /// await dst, awaitable
    Await,
}

impl fmt::Display for Opcode {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Opcode::Jump => write!(f, "br"),
            Opcode::BrIf => write!(f, "br_if"),
            Opcode::Halt => write!(f, "halt"),
            Opcode::Push => write!(f, "push"),
            Opcode::Pop => write!(f, "pop"),
            Opcode::AddC => write!(f, "addc"),
            Opcode::SubC => write!(f, "subc"),
            Opcode::Call => write!(f, "call"),
            Opcode::CallEx => write!(f, "call_ex"),
            Opcode::CallNative => write!(f, "call_native"),
            Opcode::Ret => write!(f, "ret"),
            Opcode::LoadConst => write!(f, "load_const"),
            Opcode::LoadEnv => write!(f, "load_env"),
            Opcode::StoreEnv => write!(f, "store_env"),
            Opcode::Mov => write!(f, "mov"),
            Opcode::Not => write!(f, "not"),
            Opcode::Neg => write!(f, "neg"),
            Opcode::Len => write!(f, "len"),
            Opcode::Addx => write!(f, "addx"),
            Opcode::Subx => write!(f, "subx"),
            Opcode::Mulx => write!(f, "mulx"),
            Opcode::Divx => write!(f, "divx"),
            Opcode::Remx => write!(f, "remx"),
            Opcode::And => write!(f, "and"),
            Opcode::Or => write!(f, "or"),
            Opcode::Less => write!(f, "lt"),
            Opcode::LessEqual => write!(f, "lte"),
            Opcode::Greater => write!(f, "gt"),
            Opcode::GreaterEqual => write!(f, "gte"),
            Opcode::Equal => write!(f, "eq"),
            Opcode::NotEqual => write!(f, "ne"),
            Opcode::Range => write!(f, "range"),
            Opcode::RangeInclusive => write!(f, "range_inclusive"),
            Opcode::RangeFrom => write!(f, "range_from"),
            Opcode::RangeFull => write!(f, "range_full"),
            Opcode::RangeTo => write!(f, "range_to"),
            Opcode::RangeToInclusive => write!(f, "range_to_inclusive"),
            Opcode::MakeIter => write!(f, "make_iter"),
            Opcode::IterNext => write!(f, "iter_next"),
            Opcode::MakeArray => write!(f, "make_array"),
            Opcode::ArrayPush => write!(f, "array_push"),
            Opcode::MakeMap => write!(f, "make_map"),
            Opcode::MakeTable => write!(f, "make_table"),
            Opcode::IndexGet => write!(f, "index_get"),
            Opcode::IndexSet => write!(f, "index_set"),
            Opcode::MakeSlice => write!(f, "make_slice"),
            Opcode::MakeStruct => write!(f, "make_struct"),
            Opcode::MakeStructField => write!(f, "make_struct_field"),
            Opcode::MakeEnum => write!(f, "make_enum"),
            Opcode::TypeTag => write!(f, "type_tag"),
            Opcode::EnumField => write!(f, "enum_field"),
            Opcode::Trap => write!(f, "trap"),
            Opcode::PropGet => write!(f, "prop_get"),
            Opcode::PropSet => write!(f, "prop_set"),
            Opcode::FieldGet => write!(f, "field_get"),
            Opcode::FieldSet => write!(f, "field_set"),
            Opcode::CallMethod => write!(f, "call_method"),
            Opcode::MakeFuncObj => write!(f, "make_func_obj"),
            Opcode::LoadCapture => write!(f, "load_capture"),
            Opcode::LoadCurrentClosure => write!(f, "load_current_closure"),
            Opcode::Await => write!(f, "await"),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, PartialOrd, Eq, Hash)]
pub enum Operand {
    Primitive(Primitive),
    Register(Register),
    Stack(isize),
    Immd(isize),
    Symbol(u32),
}

impl Operand {
    pub fn new_immd(immd: isize) -> Self {
        Self::Immd(immd)
    }

    pub fn new_primitive(primitive: Primitive) -> Self {
        Self::Primitive(primitive)
    }

    pub fn new_register(reg: Register) -> Self {
        Self::Register(reg)
    }

    pub fn new_stack(offset: isize) -> Self {
        Self::Stack(offset)
    }

    pub fn new_symbol(id: u32) -> Self {
        Self::Symbol(id)
    }

    pub fn as_immd(&self) -> isize {
        match self {
            Operand::Immd(immd) => *immd,
            _ => panic!("{self:?} not an immediate"),
        }
    }
}

impl fmt::Display for Operand {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Operand::Primitive(primitive) => write!(f, "{primitive}"),
            Operand::Register(reg) => write!(f, "{reg}"),
            Operand::Stack(offset) => write!(f, "[rbp{offset:+}]"),
            Operand::Immd(immd) => write!(f, "{immd}"),
            Operand::Symbol(id) => write!(f, "sym_{id}"),
        }
    }
}

impl From<Register> for Operand {
    fn from(reg: Register) -> Self {
        Operand::Register(reg)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Register {
    R0 = 0,
    R1,
    R2,
    R3,
    R4,
    R5,
    R6,
    R7,
    R8,
    R9,
    R10,
    R11,
    R12,
    R13,
    R14,
    R15,
    R16,
    R17,
    R18,
    R19,
    R20,
    R21,
    R22,
    R23,
    R24,
    R25,
    R26,
    R27,
    R28,
    R29,
    R30,
    R31,
    /// Stack pointer
    Rsp,
    /// Base pointer
    Rbp,
}

/// 调用约定的返回值寄存器：类比 x86-64 的 RAX / AArch64 的 x0。
///
/// R0 同时用于 CallEx/CallNative/CallMethod 的 callable/receiver：调用前
/// 把 callable 放进 R0，被调函数返回时把结果写回 R0；R0 也是可分配寄存器，
/// 调用点负责先把它上面的活跃值落回固定栈槽。
pub const RETURN_REGISTER: Register = Register::R0;
/// 实参寄存器个数：arg[i] 走 `ARG_REGISTERS[i]`，超出部分按旧式栈溢出传递。
pub const ARG_REGISTER_COUNT: usize = 8;
/// 实参寄存器：R1..R8（R0 保留给返回值/callable，不参与实参传递）。
pub const ARG_REGISTERS: [Register; ARG_REGISTER_COUNT] = [
    Register::R1,
    Register::R2,
    Register::R3,
    Register::R4,
    Register::R5,
    Register::R6,
    Register::R7,
    Register::R8,
];

impl Register {
    pub fn as_usize(&self) -> usize {
        *self as usize
    }

    /// 全部 32 个通用寄存器（R0..R31），含实参寄存器。
    pub fn general() -> [Register; 32] {
        [
            Register::R0,
            Register::R1,
            Register::R2,
            Register::R3,
            Register::R4,
            Register::R5,
            Register::R6,
            Register::R7,
            Register::R8,
            Register::R9,
            Register::R10,
            Register::R11,
            Register::R12,
            Register::R13,
            Register::R14,
            Register::R15,
            Register::R16,
            Register::R17,
            Register::R18,
            Register::R19,
            Register::R20,
            Register::R21,
            Register::R22,
            Register::R23,
            Register::R24,
            Register::R25,
            Register::R26,
            Register::R27,
            Register::R28,
            Register::R29,
            Register::R30,
            Register::R31,
        ]
    }

    /// 通用寄存器分配池：R0（返回值/callable）与 R9..R31；R1..R8 专用于
    /// 实参传递，不参与寄存器分配，避免调用点装载实参时覆盖临时值。
    pub fn allocatable() -> [Register; 24] {
        [
            Register::R0,
            Register::R9,
            Register::R10,
            Register::R11,
            Register::R12,
            Register::R13,
            Register::R14,
            Register::R15,
            Register::R16,
            Register::R17,
            Register::R18,
            Register::R19,
            Register::R20,
            Register::R21,
            Register::R22,
            Register::R23,
            Register::R24,
            Register::R25,
            Register::R26,
            Register::R27,
            Register::R28,
            Register::R29,
            Register::R30,
            Register::R31,
        ]
    }

    /// 单元测试/小型调用序列用的 4 个可分配寄存器。
    pub fn small_general() -> [Register; 4] {
        [Register::R0, Register::R9, Register::R10, Register::R11]
    }

    /// 全部寄存器（32 个通用 + Rsp/Rbp）。
    pub fn all() -> [Register; 34] {
        let mut all = [Register::R0; 34];
        for (index, register) in Register::general().into_iter().enumerate() {
            all[index] = register;
        }
        all[32] = Register::Rsp;
        all[33] = Register::Rbp;
        all
    }
}

impl fmt::Display for Register {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Register::R0 => write!(f, "r0"),
            Register::R1 => write!(f, "r1"),
            Register::R2 => write!(f, "r2"),
            Register::R3 => write!(f, "r3"),
            Register::R4 => write!(f, "r4"),
            Register::R5 => write!(f, "r5"),
            Register::R6 => write!(f, "r6"),
            Register::R7 => write!(f, "r7"),
            Register::R8 => write!(f, "r8"),
            Register::R9 => write!(f, "r9"),
            Register::R10 => write!(f, "r10"),
            Register::R11 => write!(f, "r11"),
            Register::R12 => write!(f, "r12"),
            Register::R13 => write!(f, "r13"),
            Register::R14 => write!(f, "r14"),
            Register::R15 => write!(f, "r15"),
            Register::R16 => write!(f, "r16"),
            Register::R17 => write!(f, "r17"),
            Register::R18 => write!(f, "r18"),
            Register::R19 => write!(f, "r19"),
            Register::R20 => write!(f, "r20"),
            Register::R21 => write!(f, "r21"),
            Register::R22 => write!(f, "r22"),
            Register::R23 => write!(f, "r23"),
            Register::R24 => write!(f, "r24"),
            Register::R25 => write!(f, "r25"),
            Register::R26 => write!(f, "r26"),
            Register::R27 => write!(f, "r27"),
            Register::R28 => write!(f, "r28"),
            Register::R29 => write!(f, "r29"),
            Register::R30 => write!(f, "r30"),
            Register::R31 => write!(f, "r31"),
            Register::Rsp => write!(f, "rsp"),
            Register::Rbp => write!(f, "rbp"),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OperateKind {
    Add,
    Subtract,
    Multiply,
    Divide,
    Remainder,
    Equal,
    Compare,
    LogicAnd,
    LogicOr,
    LogicNot,
    Negate,
    Call,
    Range,
    IndexGet,
    IndexSet,
    PropertyGet,
    PropertySet,
    PropertyCall,
    MakeIterator,
    IterateNext,
    MakeSlice,
    Display,
    TypeCast,
    Await,
    Length,
}

impl fmt::Display for OperateKind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            OperateKind::Add => write!(f, "add"),
            OperateKind::Subtract => write!(f, "subtract"),
            OperateKind::Multiply => write!(f, "multiply"),
            OperateKind::Divide => write!(f, "divide"),
            OperateKind::Remainder => write!(f, "reminder"),
            OperateKind::Equal => write!(f, "equal"),
            OperateKind::Compare => write!(f, "compare"),
            OperateKind::LogicAnd => write!(f, "logic_and"),
            OperateKind::LogicOr => write!(f, "logic_or"),
            OperateKind::LogicNot => write!(f, "logic_not"),
            OperateKind::Negate => write!(f, "negate"),
            OperateKind::Call => write!(f, "call"),
            OperateKind::Range => write!(f, "range"),
            OperateKind::IndexGet => write!(f, "index_get"),
            OperateKind::IndexSet => write!(f, "index_set"),
            OperateKind::PropertyGet => write!(f, "property_get"),
            OperateKind::PropertySet => write!(f, "property_set"),
            OperateKind::PropertyCall => write!(f, "property_call"),
            OperateKind::MakeIterator => write!(f, "make_iterator"),
            OperateKind::IterateNext => write!(f, "iterate_next"),
            OperateKind::MakeSlice => write!(f, "make_slice"),
            OperateKind::Display => write!(f, "display"),
            OperateKind::TypeCast => write!(f, "type_cast"),
            OperateKind::Await => write!(f, "await"),
            OperateKind::Length => write!(f, "length"),
        }
    }
}

impl Eq for Primitive {}

impl std::hash::Hash for Primitive {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        match self {
            Primitive::Boolean(b) => b.hash(state),
            Primitive::Byte(b) => b.hash(state),
            Primitive::Integer(i) => i.hash(state),
            Primitive::Float(f) => f.to_bits().hash(state),
            Primitive::Char(c) => c.hash(state),
            Primitive::Null => 1.hash(state),
        }
    }
}

#[derive(Default, Debug, Clone, Copy, PartialEq, PartialOrd)]
pub enum Primitive {
    #[default]
    Null,
    Boolean(bool),
    Byte(u8),
    Integer(i64),
    Float(f64),
    Char(char),
}

impl fmt::Display for Primitive {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Primitive::Boolean(b) => write!(f, "{b}"),
            Primitive::Byte(b) => write!(f, "{b}"),
            Primitive::Integer(i) => write!(f, "{i}"),
            Primitive::Float(ff) => write!(f, "{ff}"),
            Primitive::Char(c) => write!(f, "{c}"),
            Primitive::Null => write!(f, "null"),
        }
    }
}

impl From<bool> for Primitive {
    fn from(value: bool) -> Self {
        Primitive::Boolean(value)
    }
}

impl From<i64> for Primitive {
    fn from(value: i64) -> Self {
        Primitive::Integer(value)
    }
}

impl From<f64> for Primitive {
    fn from(value: f64) -> Self {
        Primitive::Float(value)
    }
}

impl From<char> for Primitive {
    fn from(value: char) -> Self {
        Primitive::Char(value)
    }
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Eq, Hash)]
pub enum Constant {
    /// 常量字符串共享同一份不可变 `Arc<str>`，`load_const` 只克隆句柄，不再
    /// 每次执行都分配新的字符串缓冲区。
    String(Arc<str>),
}

impl From<&str> for Constant {
    fn from(value: &str) -> Self {
        Constant::String(Arc::from(value))
    }
}

impl From<String> for Constant {
    fn from(value: String) -> Self {
        Constant::String(Arc::from(value))
    }
}

impl fmt::Display for Constant {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Constant::String(s) => write!(f, "\"{s}\""),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, PartialOrd, Eq, Ord, Hash)]
pub struct ConstantId(u32);

impl ConstantId {
    pub fn new(id: u32) -> Self {
        Self(id)
    }

    pub fn as_usize(&self) -> usize {
        self.0 as usize
    }

    pub fn as_isize(&self) -> isize {
        self.0 as isize
    }
}

#[derive(Debug, Clone, Copy, PartialEq, PartialOrd, Eq, Ord, Hash)]
pub struct FunctionId(u32);

impl FunctionId {
    pub fn new(id: u32) -> Self {
        Self(id)
    }

    pub fn as_usize(&self) -> usize {
        self.0 as usize
    }

    pub fn as_isize(&self) -> isize {
        self.0 as isize
    }
}

impl fmt::Display for FunctionId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.0)
    }
}
