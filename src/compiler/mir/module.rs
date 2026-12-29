//! MIR 的模块级数据结构：MirModule、MirFunction、MirBlock、MirConstant、MirType 等。
//!
//! MIR 不出现 bytecode::Opcode / Operand / Register / Rsp / Rbp 等后端概念；
//! AST lowering 期间 `MirBuilder` 可临时用同一 `MirValueId` 表示可重复赋值的
//! 变量，经 `mir::ssa` 版本化后即为最终 SSA 形式（函数参数、块参数、指令结果）。

use std::collections::{BTreeMap, BTreeSet};
use std::fmt;

use crate::bytecode::Constant;

use super::ids::{MirBlockId, MirConstantId, MirFunctionId, MirValueId};

/// MIR 常量。与 `bytecode::Constant` 不同，MIR 常量是自包含的，不依赖
/// 运行时对象布局；浮点数以 `to_bits()` 存储，保证 `Eq`/`Hash` 确定性。
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum MirConstant {
    Null,
    Bool(bool),
    #[allow(dead_code)]
    Byte(u8),
    Int(i64),
    Float(u64),
    Char(char),
    String(String),
}

impl fmt::Display for MirConstant {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            MirConstant::Null => write!(f, "null"),
            MirConstant::Bool(b) => write!(f, "{b}"),
            MirConstant::Byte(b) => write!(f, "b{b}"),
            MirConstant::Int(i) => write!(f, "{i}"),
            MirConstant::Float(bits) => write!(f, "{}", f64::from_bits(*bits)),
            MirConstant::Char(c) => write!(f, "{c}"),
            MirConstant::String(s) => write!(f, "\"{s}\""),
        }
    }
}

/// 从 `bytecode::Constant` 到 MIR 常量的转换（lossless）。
impl From<&Constant> for MirConstant {
    fn from(constant: &Constant) -> Self {
        match constant {
            Constant::String(s) => MirConstant::String(s.to_string()),
        }
    }
}

/// MIR 值的静态类型。v0 保守：只有明确可知的字面量给具体类型，
/// 其余用 `Dynamic` / `Unknown`。
#[allow(dead_code)]
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum MirType {
    Unit,
    Never,
    Bool,
    Int,
    Float,
    Char,
    String,
    Array,
    Map,
    Table,
    Struct(String),
    Enum(String),
    Function,
    Dynamic,
    Unknown,
}

impl fmt::Display for MirSignature {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "fn({})", self.param_count)?;
        if let Some(ref name) = self.name {
            write!(f, " {name}")?;
        }
        Ok(())
    }
}

impl fmt::Display for MirType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            MirType::Unit => write!(f, "()"),
            MirType::Never => write!(f, "!"),
            MirType::Bool => write!(f, "bool"),
            MirType::Int => write!(f, "int"),
            MirType::Float => write!(f, "float"),
            MirType::Char => write!(f, "char"),
            MirType::String => write!(f, "string"),
            MirType::Array => write!(f, "array"),
            MirType::Map => write!(f, "map"),
            MirType::Table => write!(f, "table"),
            MirType::Struct(name) => write!(f, "struct {name}"),
            MirType::Enum(name) => write!(f, "enum {name}"),
            MirType::Function => write!(f, "fn"),
            MirType::Dynamic => write!(f, "dynamic"),
            MirType::Unknown => write!(f, "?"),
        }
    }
}

/// 函数级效果标记。
#[derive(Debug, Clone, Default)]
pub struct MirFunctionFlags {
    pub has_await: bool,
    pub has_spawn_or_suspend: bool,
    pub uses_host: bool,
    pub uses_environment_lookup: bool,
}

/// 函数签名（名称 + 参数个数）。
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MirSignature {
    pub name: Option<String>,
    pub param_count: usize,
}

/// MIR 基本块。
#[derive(Debug, Clone)]
pub struct MirBlock {
    pub id: MirBlockId,
    /// 块参数（phi 实参对应位置）。
    pub params: Vec<MirValueId>,
    pub insts: Vec<super::inst::MirInst>,
    pub terminator: super::inst::MirTerminator,
}

/// MIR 函数。
#[derive(Debug, Clone)]
pub struct MirFunction {
    pub id: MirFunctionId,
    pub name: Option<String>,
    pub signature: MirSignature,
    /// 函数参数（SSA 定义）。
    pub params: Vec<MirValueId>,
    pub blocks: Vec<MirBlock>,
    pub entry: MirBlockId,
    pub flags: MirFunctionFlags,
}

impl MirFunction {
    /// 构造一个尚未填充块的 MIR 函数（前端 builder / 占位声明使用）。
    pub fn new(id: MirFunctionId, name: Option<String>, param_count: usize) -> Self {
        Self {
            id,
            name: name.clone(),
            signature: MirSignature { name, param_count },
            params: Vec::new(),
            blocks: Vec::new(),
            entry: MirBlockId::new(0),
            flags: MirFunctionFlags::default(),
        }
    }
}

/// MIR 层的脚本结构体字段布局（字段按名称升序，与 `StructDef.fields` 一致）。
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MirStructLayout {
    pub name: String,
    pub fields: Vec<String>,
}

/// MIR 模块：主函数 + 所有普通函数 + 常量池。
#[derive(Debug, Clone)]
pub struct MirModule {
    pub functions: Vec<MirFunction>,
    pub constants: Vec<MirConstant>,
    pub main: MirFunctionId,
    /// 命名函数的稳定映射（便于错误信息与宿主按名调用）。
    pub function_symbols: BTreeMap<MirFunctionId, String>,
    /// 本模块实际引用的环境变量名；`LoadEnv` 的 `slot` 即此表下标。
    /// 按 lowering 首次遇到的名字顺序分配，跨进程确定。
    pub env_names: Vec<String>,
    /// 脚本 `struct` 的固定布局表；下标是 layout id（`FieldGet/FieldSet` 操作数）。
    pub struct_layouts: Vec<MirStructLayout>,
    /// 需要闭包对象才能调用的函数（捕获列表非空）：不能裸 `CallDirect` /
    /// 作为裸 `MirOperand::Function` 值使用。
    closure_functions: BTreeSet<MirFunctionId>,
}

impl MirModule {
    pub fn new() -> Self {
        Self {
            functions: Vec::new(),
            constants: Vec::new(),
            main: MirFunctionId::new(0),
            function_symbols: BTreeMap::new(),
            env_names: Vec::new(),
            struct_layouts: Vec::new(),
            closure_functions: BTreeSet::new(),
        }
    }

    /// 标记函数带捕获（需要闭包对象）。
    pub fn mark_closure_function(&mut self, id: MirFunctionId) {
        self.closure_functions.insert(id);
    }

    /// 函数是否需要闭包对象（捕获列表非空）。
    pub fn requires_closure(&self, id: MirFunctionId) -> bool {
        self.closure_functions.contains(&id)
    }

    /// 为环境变量名分配/复用槽位索引（`LoadEnv` 操作数）。
    pub fn intern_env_slot(&mut self, name: &str) -> usize {
        if let Some(index) = self.env_names.iter().position(|seen| seen == name) {
            return index;
        }
        let index = self.env_names.len();
        self.env_names.push(name.to_string());
        index
    }

    /// 为脚本结构体布局分配/复用 id（字段顺序必须已由调用方按确定顺序给出）。
    pub fn intern_struct_layout(&mut self, name: &str, fields: &[String]) -> u32 {
        if let Some(index) = self
            .struct_layouts
            .iter()
            .position(|layout| layout.name == name && layout.fields == fields)
        {
            return index as u32;
        }
        let id = self.struct_layouts.len() as u32;
        self.struct_layouts.push(MirStructLayout {
            name: name.to_string(),
            fields: fields.to_vec(),
        });
        id
    }

    pub fn get_function(&self, id: MirFunctionId) -> Option<&MirFunction> {
        self.functions.get(id.as_usize())
    }

    /// 规范化常量池：已存在等值常量时复用 id，否则追加到末尾。
    /// 顺序由首次出现决定，跨进程稳定。
    pub fn intern_constant(&mut self, constant: MirConstant) -> MirConstantId {
        if let Some(index) = self.constants.iter().position(|c| c == &constant) {
            return MirConstantId::new(index as u32);
        }
        let id = MirConstantId::new(self.constants.len() as u32);
        self.constants.push(constant);
        id
    }

    pub fn find_function_by_name(&self, name: &str) -> Option<&MirFunction> {
        self.functions
            .iter()
            .find(|f| f.id != self.main && f.name.as_deref() == Some(name))
    }

    /// 前端用：预留 main 函数占位（id 固定为 0，name 暂为 None，避免与
    /// 用户函数名冲突，等 main 构造完再 `define_function` 填入）。
    pub fn ensure_main_placeholder(&mut self) -> MirFunctionId {
        if self.functions.is_empty() {
            let id = MirFunctionId::new(0);
            self.functions.push(MirFunction::new(id, None, 0));
            self.main = id;
            id
        } else {
            MirFunctionId::new(0)
        }
    }

    /// 前端用：声明函数。具名函数按 (name, param_count) 去重；匿名闭包
    /// 各自分配独立 id。返回的 id 可在定义前被引用。
    pub fn declare_function(&mut self, name: Option<String>, param_count: usize) -> MirFunctionId {
        if let Some(ref name) = name
            && let Some(existing) = self.functions.iter().find(|f| {
                f.id != self.main
                    && f.name.as_deref() == Some(name.as_str())
                    && f.signature.param_count == param_count
            })
        {
            return existing.id;
        }
        let id = MirFunctionId::new(self.functions.len() as u32);
        self.functions.push(MirFunction::new(id, name, param_count));
        id
    }

    /// 前端用：把构造好的函数体写入模块。
    pub fn define_function(&mut self, id: MirFunctionId, func: MirFunction) {
        let index = id.as_usize();
        if index < self.functions.len() {
            self.functions[index] = func;
        } else {
            while self.functions.len() < index {
                let hole_id = MirFunctionId::new(self.functions.len() as u32);
                self.functions.push(MirFunction::new(hole_id, None, 0));
            }
            self.functions.push(func);
        }
    }
}

impl Default for MirModule {
    fn default() -> Self {
        Self::new()
    }
}

impl fmt::Display for MirModule {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(f, "MirModule")?;
        if !self.constants.is_empty() {
            writeln!(f, "=== constants ===")?;
            for (i, constant) in self.constants.iter().enumerate() {
                writeln!(f, "{i}\t: {constant}")?;
            }
        }
        writeln!(f, "=== functions ===")?;
        for function in &self.functions {
            writeln!(f, "{function}")?;
        }
        Ok(())
    }
}

impl fmt::Display for MirFunction {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(f, "function {} ({})", self.id, self.signature)?;
        if !self.params.is_empty() {
            write!(f, "  params: ")?;
            for (i, p) in self.params.iter().enumerate() {
                if i > 0 {
                    write!(f, ", ")?;
                }
                write!(f, "{p}")?;
            }
            writeln!(f)?;
        }
        writeln!(f, "  entry: block{}", self.entry.as_u32())?;
        if self.flags.has_await {
            writeln!(f, "  flags: has_await")?;
        }
        if self.flags.has_spawn_or_suspend {
            writeln!(f, "  flags: has_spawn_or_suspend")?;
        }
        if self.flags.uses_host {
            writeln!(f, "  flags: uses_host")?;
        }
        if self.flags.uses_environment_lookup {
            writeln!(f, "  flags: uses_environment_lookup")?;
        }
        for block in &self.blocks {
            writeln!(f, "{block}")?;
        }
        Ok(())
    }
}

impl fmt::Display for MirBlock {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "block{}", self.id.as_u32())?;
        if !self.params.is_empty() {
            write!(f, "(")?;
            for (i, p) in self.params.iter().enumerate() {
                if i > 0 {
                    write!(f, ", ")?;
                }
                write!(f, "{p}")?;
            }
            write!(f, ")")?;
        }
        writeln!(f)?;
        for inst in &self.insts {
            writeln!(f, "\t{inst}")?;
        }
        writeln!(f, "\t{}", self.terminator)?;
        Ok(())
    }
}
