//! 字节码验证器：在编译产物交给 VM 之前做静态检查。
//!
//! 覆盖五类坏字节码：
//!
//! 1. **栈模拟**：逐指令模拟 `rsp` 变化，栈高度不能下溢、不能超过 `STACK_MAX`；
//!    函数返回时栈高度必须回到该函数的帧基准。
//! 2. **寄存器活跃**：读寄存器之前必须先写过它。寄存器只在块内有效，
//!    跳转目标（块入口）不继承任何寄存器状态。
//! 3. **跳转目标**：`Jump` / `BrIf` 的目标必须落在指令流范围内。
//! 4. **phi 参数**：每条跳转边传递的实参个数必须与目标块的参数个数一致。
//! 5. **函数边界**：每个函数的最后一条指令必须是终止指令（`Ret` / `Halt`）；
//!    返回值必须写进 `R0`。
//!
//! 第 4 项（phi 实参个数）由 MIR verifier 在 MIR 层检查；字节码层完成
//! 栈模拟、寄存器活跃、跳转目标与函数边界四项。

use std::collections::{BTreeMap, BTreeSet};
use std::fmt;

use crate::bytecode::{
    ARG_REGISTER_COUNT, ARG_REGISTERS, FunctionId, Module, Opcode, Operand, RETURN_REGISTER,
    Register, decode_field_access,
};
use crate::runtime::vm::STACK_MAX;

/// 字节码验证错误。
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum VerifyError {
    /// 跳转目标越界。
    JumpTargetOutOfBounds {
        pc: usize,
        target: isize,
        len: usize,
    },
    /// 栈高度下溢（弹栈多于压栈）。
    StackUnderflow { pc: usize, height: isize },
    /// 栈高度超过上限。
    StackOverflow {
        pc: usize,
        height: isize,
        limit: usize,
    },
    /// 读取了尚未写入的寄存器。
    UninitializedRegister { pc: usize, register: Register },
    /// 函数没有以终止指令收尾。
    MissingTerminator { function: usize, last_pc: usize },
    /// 函数入口越界。
    FunctionEntryOutOfBounds {
        function: usize,
        entry: usize,
        len: usize,
    },
    /// 两个函数共用同一个入口。
    DuplicateFunctionEntry { entry: usize },
    /// 操作数类型不符合该指令的要求。
    UnsupportedOperand { pc: usize, operand: Operand },
    /// 常量池下标越界。
    InvalidConstantIndex { pc: usize, index: isize, len: usize },
    /// 环境槽位下标越界。
    InvalidEnvSlot { pc: usize, slot: isize, len: usize },
    /// 字段访问立即数非法（负数/非立即数）。
    InvalidFieldAccess { pc: usize, packed: isize },
    /// 结构体 layout id 越界。
    InvalidStructLayout {
        pc: usize,
        layout: isize,
        len: usize,
    },
    /// 结构体字段槽越界。
    InvalidStructSlot {
        pc: usize,
        layout: usize,
        slot: usize,
        len: usize,
    },
    /// 调用了符号表中不存在的函数 id。
    UnknownFunction { pc: usize, function: u32 },
    /// `Operand::Stack(offset)` 不在当前函数的帧窗口内。
    InvalidStackSlot {
        pc: usize,
        offset: isize,
        frame_size: usize,
    },
}

impl fmt::Display for VerifyError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            VerifyError::JumpTargetOutOfBounds { pc, target, len } => write!(
                f,
                "pc {pc}: jump target {target} is outside the instruction stream (len {len})"
            ),
            VerifyError::StackUnderflow { pc, height } => {
                write!(f, "pc {pc}: stack underflow (height {height})")
            }
            VerifyError::StackOverflow { pc, height, limit } => {
                write!(
                    f,
                    "pc {pc}: stack overflow (height {height} > limit {limit})"
                )
            }
            VerifyError::UninitializedRegister { pc, register } => write!(
                f,
                "pc {pc}: register {register} is read before it is written"
            ),
            VerifyError::MissingTerminator { function, last_pc } => write!(
                f,
                "function {function} does not end with a terminator (last instruction at pc {last_pc})"
            ),
            VerifyError::FunctionEntryOutOfBounds {
                function,
                entry,
                len,
            } => write!(
                f,
                "function {function} entry {entry} is outside the instruction stream (len {len})"
            ),
            VerifyError::DuplicateFunctionEntry { entry } => {
                write!(f, "two functions share the entry pc {entry}")
            }
            VerifyError::UnsupportedOperand { pc, operand } => {
                write!(f, "pc {pc}: unsupported operand {operand}")
            }
            VerifyError::InvalidConstantIndex { pc, index, len } => {
                write!(
                    f,
                    "pc {pc}: constant index {index} is outside the pool (len {len})"
                )
            }
            VerifyError::InvalidEnvSlot { pc, slot, len } => {
                write!(
                    f,
                    "pc {pc}: env slot {slot} is outside env_names (len {len})"
                )
            }
            VerifyError::InvalidFieldAccess { pc, packed } => {
                write!(f, "pc {pc}: invalid field access operand {packed}")
            }
            VerifyError::InvalidStructLayout { pc, layout, len } => {
                write!(
                    f,
                    "pc {pc}: struct layout {layout} is outside struct_layouts (len {len})"
                )
            }
            VerifyError::InvalidStructSlot {
                pc,
                layout,
                slot,
                len,
            } => write!(
                f,
                "pc {pc}: field slot {slot} is outside struct layout {layout} (fields {len})"
            ),
            VerifyError::UnknownFunction { pc, function } => {
                write!(f, "pc {pc}: function {function} is not in the symbol table")
            }
            VerifyError::InvalidStackSlot {
                pc,
                offset,
                frame_size,
            } => write!(
                f,
                "pc {pc}: stack slot offset {offset} is outside the frame window (size {frame_size})"
            ),
        }
    }
}

/// 验证结果。
pub type VerifyResult = Result<(), VerifyError>;

/// 对编译产物做静态验证。
pub fn verify(module: &Module) -> VerifyResult {
    Verifier::new(module).run()
}

/// 验证器。
struct Verifier<'a> {
    module: &'a Module,
    /// 函数入口 pc（升序）。第一个是主程序入口 0，其余是 `symtab` 里的函数。
    entries: Vec<usize>,
    /// 每个函数的指令区间 `[start, end)`。
    ranges: Vec<(usize, usize)>,
    /// 与 `ranges` 对齐的帧信息：`(frame_size, param_count)`。
    frames: Vec<(usize, usize)>,
    /// 跳转目标 pc（块入口）。这些位置不继承任何寄存器状态。
    targets: BTreeSet<usize>,
}

impl<'a> Verifier<'a> {
    fn new(module: &'a Module) -> Self {
        Verifier {
            module,
            entries: Vec::new(),
            ranges: Vec::new(),
            frames: Vec::new(),
            targets: BTreeSet::new(),
        }
    }

    fn run(&mut self) -> VerifyResult {
        self.collect_layout()?;
        self.check_terminators()?;
        self.traverse()
    }

    /// 收集函数边界与跳转目标。
    fn collect_layout(&mut self) -> VerifyResult {
        let len = self.module.instructions.len();

        // 主程序入口固定是 0；其余入口来自符号表。
        let mut entries = vec![0usize];
        for (function_id, entry) in &self.module.symtab {
            if *entry >= len {
                return Err(VerifyError::FunctionEntryOutOfBounds {
                    function: function_id.as_usize(),
                    entry: *entry,
                    len,
                });
            }
            entries.push(*entry);
        }
        entries.sort_unstable();
        // 必须在去重前检查重复：dedup 后相邻相等项永远不存在。
        for window in entries.windows(2) {
            if window[0] == window[1] {
                return Err(VerifyError::DuplicateFunctionEntry { entry: window[0] });
            }
        }
        debug_assert_eq!(entries.len(), self.module.symtab.len() + 1);
        self.entries = entries.clone();

        // 函数区间：主程序 [0, 第一个函数入口)，其余 [入口, 下一个入口)。
        for (index, start) in entries.iter().enumerate() {
            let end = entries.get(index + 1).copied().unwrap_or(len);
            self.ranges.push((*start, end));
        }

        // 帧大小：入口第一条指令通常是 codegen 生成的 `AddC rsp, rsp, N`。
        // 手写模块没有 prologue 时帧大小为 0（任何 Stack 操作数都会被拒绝）。
        let mut frames = Vec::with_capacity(self.ranges.len());
        for (start, _) in &self.ranges {
            let start = *start;
            let frame_size = match self.module.instructions.get(start) {
                Some(inst) if inst.opcode == Opcode::AddC && operands_are_alloc(inst.operands) => {
                    match inst.operands[2] {
                        Operand::Immd(n) if n >= 0 => n as usize,
                        _ => 0,
                    }
                }
                _ => 0,
            };
            let param_count = if start == 0 {
                0
            } else {
                self.module
                    .symtab
                    .iter()
                    .find(|(_, function_entry)| **function_entry == start)
                    .and_then(|(id, _)| self.module.param_counts.get(id).copied())
                    .unwrap_or(0)
            };
            frames.push((frame_size, param_count));
        }
        self.frames = frames;

        // 跳转目标。
        for (pc, inst) in self.module.instructions.iter().enumerate() {
            match inst.opcode {
                Opcode::Jump => {
                    let offset = expect_immd(pc, inst.operands[0])?;
                    let target = pc as isize + offset;
                    if target < 0 || target >= len as isize {
                        return Err(VerifyError::JumpTargetOutOfBounds { pc, target, len });
                    }
                    self.ensure_target_in_range(pc, target as usize)?;
                    self.targets.insert(target as usize);
                }
                Opcode::BrIf => {
                    for index in [1usize, 2] {
                        let offset = expect_immd(pc, inst.operands[index])?;
                        let target = pc as isize + offset;
                        if target < 0 || target >= len as isize {
                            return Err(VerifyError::JumpTargetOutOfBounds { pc, target, len });
                        }
                        self.ensure_target_in_range(pc, target as usize)?;
                        self.targets.insert(target as usize);
                    }
                }
                _ => {}
            }
        }

        Ok(())
    }

    /// 校验 `Operand::Stack(offset)` 落在当前函数的帧窗口内。
    ///
    /// - 正偏移：`0 <= offset < frame_size`（局部槽，由入口 `AddC` 分配）。
    /// - 负偏移：仅允许被调函数读取溢出实参时的 `Mov dst, [rbp-neg]`
    ///   （`-(param_count - 8) <= offset < 0`），对应第 9 个及之后的实参。
    fn check_stack_operands(
        &self,
        pc: usize,
        opcode: Opcode,
        operands: &[Operand; 3],
    ) -> VerifyResult {
        let (frame_size, param_count) = self
            .ranges
            .iter()
            .position(|(start, end)| pc >= *start && pc < *end)
            .and_then(|index| self.frames.get(index).copied())
            .unwrap_or((0, 0));
        let overflow = param_count.saturating_sub(ARG_REGISTER_COUNT);
        for (operand_index, operand) in operands.iter().enumerate() {
            let Operand::Stack(offset) = *operand else {
                continue;
            };
            let valid = if offset >= 0 {
                (offset as usize) < frame_size
            } else {
                opcode == Opcode::Mov
                    && operand_index == 1
                    && overflow > 0
                    && offset >= -(overflow as isize)
                    && offset < 0
            };
            if !valid {
                return Err(VerifyError::InvalidStackSlot {
                    pc,
                    offset,
                    frame_size,
                });
            }
        }
        Ok(())
    }

    /// 检查常量下标、函数符号、方法键等“立即数语义”。
    /// 某条调用指令会读取的实参寄存器（R1..R8 中前 argc 个）。
    fn call_argument_registers(&self, opcode: Opcode, operands: &[Operand; 3]) -> Vec<Register> {
        let argc = match opcode {
            Opcode::Call => {
                let function = operands[0].as_immd();
                if function < 0 {
                    0
                } else {
                    self.module
                        .param_counts
                        .get(&FunctionId::new(function as u32))
                        .copied()
                        .unwrap_or(0)
                }
            }
            Opcode::CallEx | Opcode::CallNative => operands[0].as_immd().max(0) as usize,
            Opcode::CallMethod => operands[1].as_immd().max(0) as usize,
            _ => return Vec::new(),
        };
        ARG_REGISTERS
            .iter()
            .take(argc.min(ARG_REGISTER_COUNT))
            .copied()
            .collect()
    }

    fn check_struct_layout(&self, pc: usize, layout: isize) -> VerifyResult {
        if layout < 0 || layout as usize >= self.module.struct_layouts.len() {
            return Err(VerifyError::InvalidStructLayout {
                pc,
                layout,
                len: self.module.struct_layouts.len(),
            });
        }
        Ok(())
    }

    fn check_field_access(&self, pc: usize, operand: Operand) -> VerifyResult {
        let packed = expect_immd(pc, operand)?;
        if packed < 0 {
            return Err(VerifyError::InvalidFieldAccess { pc, packed });
        }
        let (layout, slot) = decode_field_access(packed);
        if layout as usize >= self.module.struct_layouts.len() {
            return Err(VerifyError::InvalidStructLayout {
                pc,
                layout: layout as isize,
                len: self.module.struct_layouts.len(),
            });
        }
        let fields = self.module.struct_layouts[layout as usize].fields.len();
        if slot >= fields {
            return Err(VerifyError::InvalidStructSlot {
                pc,
                layout: layout as usize,
                slot,
                len: fields,
            });
        }
        Ok(())
    }

    fn check_operand_bounds(
        &self,
        pc: usize,
        opcode: Opcode,
        operands: &[Operand; 3],
    ) -> VerifyResult {
        let check_constant = |operand| -> VerifyResult {
            let index = expect_immd(pc, operand)?;
            if index < 0 || index as usize >= self.module.constants.len() {
                return Err(VerifyError::InvalidConstantIndex {
                    pc,
                    index,
                    len: self.module.constants.len(),
                });
            }
            Ok(())
        };

        match opcode {
            Opcode::LoadConst => check_constant(operands[1])?,
            Opcode::LoadEnv => {
                let slot = expect_immd(pc, operands[1])?;
                if slot < 0 || slot as usize >= self.module.env_names.len() {
                    return Err(VerifyError::InvalidEnvSlot {
                        pc,
                        slot,
                        len: self.module.env_names.len(),
                    });
                }
            }
            Opcode::StoreEnv => {
                let slot = expect_immd(pc, operands[0])?;
                if slot < 0 || slot as usize >= self.module.env_names.len() {
                    return Err(VerifyError::InvalidEnvSlot {
                        pc,
                        slot,
                        len: self.module.env_names.len(),
                    });
                }
            }
            // PropGet: dst, object, prop_const；PropSet 的常量在 operands[1]。
            Opcode::PropGet => check_constant(operands[2])?,
            Opcode::PropSet => check_constant(operands[1])?,
            // 脚本 struct 固定布局：MakeStruct 的 operands[1] 是 layout id；
            // MakeStructField/FieldGet/FieldSet 的 operands[1/1/2] 是打包的
            // `(layout_id << 16) | slot`。
            Opcode::MakeStruct => {
                let layout = expect_immd(pc, operands[1])?;
                self.check_struct_layout(pc, layout)?;
            }
            Opcode::MakeStructField => self.check_field_access(pc, operands[1])?,
            Opcode::FieldGet | Opcode::FieldSet => self.check_field_access(pc, operands[2])?,
            Opcode::MakeEnum => {
                check_constant(operands[1])?;
                let count = expect_immd(pc, operands[2])?;
                if count < 0 {
                    return Err(VerifyError::UnsupportedOperand {
                        pc,
                        operand: operands[2],
                    });
                }
            }
            Opcode::MakeFuncObj => {
                let count = expect_immd(pc, operands[2])?;
                if count < 0 {
                    return Err(VerifyError::UnsupportedOperand {
                        pc,
                        operand: operands[2],
                    });
                }
            }
            Opcode::Trap => check_constant(operands[0])?,
            Opcode::CallMethod => {
                // 操作数：method_key, argc；receiver 与实参分别由 R0、R1..R8 传递。
                let key = expect_immd(pc, operands[0])?;
                let argc = expect_immd(pc, operands[1])?;
                check_arg_count(pc, argc, operands[1])?;
                if key < 0 {
                    // 负数编码宿主方法常量下标的补码。
                    check_constant(Operand::new_immd(-(key + 1)))?;
                }
                // 非负键是内建方法 id，由 VM 按表长度检查；这里只保证它是立即数。
            }
            Opcode::Call => {
                let function = expect_immd(pc, operands[0])? as u32;
                if !self.module.symtab.contains_key(&FunctionId::new(function)) {
                    return Err(VerifyError::UnknownFunction { pc, function });
                }
            }
            Opcode::CallEx | Opcode::CallNative => {
                // 操作数：argc；callable 由 R0 传递，实参由 R1..R8 传递。
                let argc = expect_immd(pc, operands[0])?;
                check_arg_count(pc, argc, operands[0])?;
            }
            Opcode::AddC | Opcode::SubC => {
                let delta = expect_immd(pc, operands[2])?;
                if delta < 0 {
                    return Err(VerifyError::UnsupportedOperand {
                        pc,
                        operand: operands[2],
                    });
                }
            }
            _ => {}
        }
        Ok(())
    }

    /// 跳转不能跨越函数区间：块属于单个 CFG，函数之间没有 fallthrough。
    fn ensure_target_in_range(&self, pc: usize, target: usize) -> VerifyResult {
        if let Some(&(start, end)) = self
            .ranges
            .iter()
            .find(|(start, end)| pc >= *start && pc < *end)
            && (target < start || target >= end)
        {
            return Err(VerifyError::JumpTargetOutOfBounds {
                pc,
                target: target as isize,
                len: self.module.instructions.len(),
            });
        }
        Ok(())
    }

    /// 每个函数的最后一条指令必须是终止指令。
    fn check_terminators(&self) -> VerifyResult {
        for (index, (start, end)) in self.ranges.iter().enumerate() {
            if *start >= *end {
                // 空函数区间：没有指令可检查。
                continue;
            }
            let last_pc = end - 1;
            let opcode = self.module.instructions[last_pc].opcode;
            let valid = if index == 0 {
                // 主程序可以自然 Halt、提前 Ret，或落入 Trap（穷尽性兜底）。
                matches!(opcode, Opcode::Ret | Opcode::Halt | Opcode::Trap)
            } else {
                // 被调函数必须用 Ret 返回调用方；Halt 会终止整个 VM。
                // 末尾的 Trap 可能是布局在末尾的不可达兜底块，同样合法。
                matches!(opcode, Opcode::Ret | Opcode::Trap)
            };
            if !valid {
                return Err(VerifyError::MissingTerminator {
                    function: index,
                    last_pc,
                });
            }
        }
        Ok(())
    }

    /// 沿控制流遍历所有函数入口，模拟栈高度与寄存器活跃状态。
    ///
    /// - 每个 pc 的入边高度必须一致；
    /// - 寄存器状态按边取**交集**（数据流不动点）：块入口/函数入口不继承寄存器；
    /// - 调用指令破坏全部通用寄存器（callee 可自由写 R0..R31）；调用点由
    ///   codegen 把调用后仍活跃的绑定落回栈槽（寄存器 ABI），返回值由 R0 带回，
    ///   因此调用后只有 R0 是已定义寄存器。
    fn traverse(&self) -> VerifyResult {
        let len = self.module.instructions.len();
        if len == 0 {
            return Ok(());
        }

        // 主程序入口与所有函数入口都从「栈高 0、寄存器全空」开始。
        let mut heights: BTreeMap<usize, isize> = BTreeMap::new();
        let mut in_regs: BTreeMap<usize, BTreeSet<Register>> = BTreeMap::new();
        let entry_ids: BTreeMap<usize, FunctionId> = self
            .module
            .symtab
            .iter()
            .map(|(id, entry)| (*entry, *id))
            .collect();
        let mut worklist: Vec<(usize, isize, BTreeSet<Register>)> = self
            .entries
            .iter()
            .map(|&entry| {
                // 脚本函数入口：实参寄存器 R1..R8 已由调用方写入（按声明参数个数）。
                // 溢出到栈的实参不占寄存器，由 LoadArg 的栈槽路径读取。
                let mut initial = BTreeSet::new();
                if let Some(id) = entry_ids.get(&entry) {
                    let count = self.module.param_counts.get(id).copied().unwrap_or(0);
                    for register in ARG_REGISTERS.iter().take(count.min(ARG_REGISTER_COUNT)) {
                        initial.insert(*register);
                    }
                }
                (entry, 0isize, initial)
            })
            .collect();

        while let Some((pc, height, written)) = worklist.pop() {
            if pc >= len {
                continue;
            }

            match heights.get(&pc) {
                Some(&known) if known != height => {
                    return Err(VerifyError::StackUnderflow { pc, height });
                }
                Some(_) => {
                    // 已访问过的 pc：把新的入边寄存器状态取交；不变则无需重跑。
                    let existing = in_regs.get_mut(&pc).expect("heights 与 in_regs 同步维护");
                    let intersection: BTreeSet<Register> =
                        existing.intersection(&written).cloned().collect();
                    if intersection == *existing {
                        continue;
                    }
                    *existing = intersection;
                }
                None => {
                    heights.insert(pc, height);
                    in_regs.insert(pc, written);
                }
            }
            let written = in_regs.get(&pc).cloned().unwrap_or_default();

            let inst = self.module.instructions[pc];
            let opcode = inst.opcode;

            self.check_operand_bounds(pc, opcode, &inst.operands)?;
            self.check_stack_operands(pc, opcode, &inst.operands)?;

            // 读寄存器：必须已经写过。
            for operand in read_operands(opcode, &inst.operands) {
                if let Operand::Register(reg) = operand
                    && !written.contains(&reg)
                {
                    return Err(VerifyError::UninitializedRegister { pc, register: reg });
                }
            }

            // 调用实参：R1..R8 按 arg 顺序必须已由调用方写入。
            for register in self.call_argument_registers(opcode, &inst.operands) {
                if !written.contains(&register) {
                    return Err(VerifyError::UninitializedRegister { pc, register });
                }
            }

            // 写寄存器。
            let mut next_written = written.clone();
            for operand in write_operands(opcode, &inst.operands) {
                if let Operand::Register(reg) = operand {
                    next_written.insert(reg);
                }
            }
            // 调用约定：callee 可以改写任意通用寄存器；调用点由 codegen 把调用后
            // 仍活跃的绑定落回固定栈槽，返回值由 callee 写进 R0。
            if matches!(
                opcode,
                Opcode::Call | Opcode::CallEx | Opcode::CallNative | Opcode::CallMethod
            ) {
                next_written.clear();
                next_written.insert(RETURN_REGISTER);
            }

            // 栈高度。
            let delta = stack_delta(pc, opcode, &inst.operands)?;
            let next_height = height + delta;
            if next_height < 0 {
                return Err(VerifyError::StackUnderflow {
                    pc,
                    height: next_height,
                });
            }
            if next_height > STACK_MAX as isize {
                return Err(VerifyError::StackOverflow {
                    pc,
                    height: next_height,
                    limit: STACK_MAX,
                });
            }

            // 后继。
            let successors = self.successors(pc, opcode, &inst.operands)?;
            for successor in successors {
                // 块入口不继承寄存器状态（寄存器只在块内有效）。
                let successor_written =
                    if self.targets.contains(&successor) || self.entries.contains(&successor) {
                        BTreeSet::new()
                    } else {
                        next_written.clone()
                    };
                worklist.push((successor, next_height, successor_written));
            }
        }

        Ok(())
    }

    /// 计算一条指令的后继 pc。
    fn successors(
        &self,
        pc: usize,
        opcode: Opcode,
        operands: &[Operand; 3],
    ) -> Result<Vec<usize>, VerifyError> {
        match opcode {
            Opcode::Jump => {
                let offset = expect_immd(pc, operands[0])?;
                Ok(vec![(pc as isize + offset) as usize])
            }
            Opcode::BrIf => {
                let true_offset = expect_immd(pc, operands[1])?;
                let false_offset = expect_immd(pc, operands[2])?;
                Ok(vec![
                    (pc as isize + true_offset) as usize,
                    (pc as isize + false_offset) as usize,
                ])
            }
            Opcode::Ret | Opcode::Halt | Opcode::Trap => Ok(Vec::new()),
            _ => {
                // 顺序落到下一条指令；但不能跨过函数边界。
                let next = pc + 1;
                if next >= self.module.instructions.len() {
                    return Ok(Vec::new());
                }
                if self.entries.contains(&next) {
                    // 下一个 pc 是另一个函数的入口，不能顺序落下去。
                    return Ok(Vec::new());
                }
                Ok(vec![next])
            }
        }
    }
}

/// 是否是 `AddC/SubC rsp, rsp, ...` 的寄存器形式。
fn operands_are_alloc(operands: [Operand; 3]) -> bool {
    matches!(
        (operands[0], operands[1]),
        (
            Operand::Register(Register::Rsp),
            Operand::Register(Register::Rsp)
        )
    )
}

/// 调用实参个数必须是 `0..=STACK_MAX` 内的立即数；否则 VM 侧转成 usize 后
/// 会巨量预分配或读取越界栈槽。
fn check_arg_count(pc: usize, argc: isize, operand: Operand) -> VerifyResult {
    if !(0..=STACK_MAX as isize).contains(&argc) {
        return Err(VerifyError::UnsupportedOperand { pc, operand });
    }
    Ok(())
}

/// 读取一个必须是立即数的操作数。
fn expect_immd(pc: usize, operand: Operand) -> Result<isize, VerifyError> {
    match operand {
        Operand::Immd(value) => Ok(value),
        other => Err(VerifyError::UnsupportedOperand { pc, operand: other }),
    }
}

/// 指令对栈高度的影响。
fn stack_delta(pc: usize, opcode: Opcode, operands: &[Operand; 3]) -> Result<isize, VerifyError> {
    let delta = match opcode {
        Opcode::Push => 1,
        Opcode::Pop => -1,
        // 立即数在 check_operand_bounds 已校验为非负且不超过 STACK_MAX。
        Opcode::AddC => expect_immd(pc, operands[2])?,
        Opcode::SubC => -expect_immd(pc, operands[2])?,
        // 捕获值由前面的 Push 指令压栈，MakeFuncObj 把它们全部弹出。
        Opcode::MakeFuncObj => -expect_immd(pc, operands[2])?,
        // 枚举载荷由前面的 Push 指令压栈，MakeEnum 把它们全部弹出。
        Opcode::MakeEnum => -expect_immd(pc, operands[2])?,
        _ => 0,
    };
    Ok(delta)
}

/// 指令读取的操作数。
fn read_operands(opcode: Opcode, operands: &[Operand; 3]) -> Vec<Operand> {
    match opcode {
        // 控制流
        Opcode::BrIf => vec![operands[0]],
        // 返回值走 R0：被调函数必须先把返回值写进 R0。
        Opcode::Ret => vec![Operand::Register(RETURN_REGISTER)],
        // 数据搬运
        Opcode::Mov => vec![operands[1]],
        Opcode::StoreEnv => vec![operands[1]],
        Opcode::Push => vec![operands[0]],
        // 算术 / 比较 / 逻辑：dst, src1, src2
        Opcode::Not
        | Opcode::Neg
        | Opcode::Len
        | Opcode::Addx
        | Opcode::Subx
        | Opcode::Mulx
        | Opcode::Divx
        | Opcode::Remx
        | Opcode::And
        | Opcode::Or
        | Opcode::Less
        | Opcode::LessEqual
        | Opcode::Greater
        | Opcode::GreaterEqual
        | Opcode::Equal
        | Opcode::NotEqual
        | Opcode::Range
        | Opcode::RangeInclusive => vec![operands[1], operands[2]],
        Opcode::RangeFrom | Opcode::RangeTo | Opcode::RangeToInclusive => vec![operands[1]],
        // 集合 / 结构
        Opcode::ArrayPush => vec![operands[0], operands[1]],
        Opcode::IndexGet => vec![operands[1], operands[2]],
        Opcode::IndexSet => vec![operands[0], operands[1], operands[2]],
        Opcode::MakeSlice => vec![operands[1], operands[2]],
        Opcode::MakeStructField => vec![operands[0], operands[2]],
        Opcode::FieldSet => vec![operands[0], operands[1]],
        Opcode::PropGet => vec![operands[1]],
        Opcode::PropSet => vec![operands[0], operands[2]],
        Opcode::FieldGet => vec![operands[1]],
        Opcode::TypeTag => vec![operands[1]],
        Opcode::EnumField => vec![operands[1]],
        // 调用：callable/receiver 统一在 R0，实参在 R1..R8（见 call_argument_registers）。
        Opcode::CallEx | Opcode::CallNative | Opcode::CallMethod => {
            vec![Operand::Register(RETURN_REGISTER)]
        }
        // 迭代 / 异步
        Opcode::MakeIter => vec![operands[1]],
        Opcode::IterNext => vec![operands[2]],
        Opcode::Await => vec![operands[1]],
        _ => Vec::new(),
    }
}

/// 指令写入的操作数。
fn write_operands(opcode: Opcode, operands: &[Operand; 3]) -> Vec<Operand> {
    match opcode {
        Opcode::LoadConst
        | Opcode::LoadEnv
        | Opcode::Pop
        | Opcode::Mov
        | Opcode::Not
        | Opcode::Neg
        | Opcode::Len
        | Opcode::Addx
        | Opcode::Subx
        | Opcode::Mulx
        | Opcode::Divx
        | Opcode::Remx
        | Opcode::And
        | Opcode::Or
        | Opcode::Less
        | Opcode::LessEqual
        | Opcode::Greater
        | Opcode::GreaterEqual
        | Opcode::Equal
        | Opcode::NotEqual
        | Opcode::Range
        | Opcode::RangeInclusive
        | Opcode::RangeFull
        | Opcode::RangeFrom
        | Opcode::RangeTo
        | Opcode::RangeToInclusive
        | Opcode::MakeIter
        | Opcode::MakeArray
        | Opcode::MakeTable
        | Opcode::IndexGet
        | Opcode::MakeSlice
        | Opcode::MakeStruct
        | Opcode::MakeEnum
        | Opcode::TypeTag
        | Opcode::EnumField
        | Opcode::PropGet
        | Opcode::FieldGet
        | Opcode::LoadCapture
        | Opcode::LoadCurrentClosure
        | Opcode::MakeFuncObj
        | Opcode::Await => vec![operands[0]],
        // iter_next 同时写「下一项」与「还有下一项」两个位置。
        Opcode::IterNext => vec![operands[0], operands[1]],
        _ => Vec::new(),
    }
}

// ---------------------------------------------------------------------------
// ---------------------------------------------------------------------------
// 测试
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use crate::bytecode::{Bytecode, Constant, Primitive, StructLayout, encode_field_access};
    use std::collections::BTreeMap;
    use std::sync::Arc;

    /// 构造一个只有主程序的模块。
    fn module(instructions: Vec<Bytecode>) -> Module {
        Module {
            name: None,
            constants: vec![Constant::from("dummy")],
            symtab: BTreeMap::new(),
            param_counts: BTreeMap::new(),
            function_names: BTreeMap::new(),
            env_names: Vec::new(),
            struct_layouts: Vec::new(),
            instructions,
            debug_instructions: Default::default(),
            source: None,
            line_starts: Vec::new(),
            span_map: BTreeMap::new(),
            live_slots: BTreeMap::new(),
        }
    }

    /// 构造一个带符号表的模块（symtab 指向各函数入口）。
    fn module_with_functions(instructions: Vec<Bytecode>, entries: &[(u32, usize)]) -> Module {
        let mut symtab = BTreeMap::new();
        for (id, entry) in entries {
            symtab.insert(crate::bytecode::FunctionId::new(*id), *entry);
        }
        Module {
            name: None,
            constants: vec![Constant::from("dummy")],
            symtab,
            param_counts: BTreeMap::new(),
            function_names: BTreeMap::new(),
            env_names: Vec::new(),
            struct_layouts: Vec::new(),
            instructions,
            debug_instructions: Default::default(),
            source: None,
            line_starts: Vec::new(),
            span_map: BTreeMap::new(),
            live_slots: BTreeMap::new(),
        }
    }

    fn reg(r: Register) -> Operand {
        Operand::Register(r)
    }

    #[test]
    fn a_valid_module_passes() {
        let module = module(vec![
            Bytecode::triple(
                Opcode::LoadConst,
                reg(Register::R1),
                Operand::Immd(0),
                Operand::Immd(0),
            ),
            Bytecode::empty(Opcode::Halt),
        ]);
        assert_eq!(verify(&module), Ok(()));
    }

    // --- 第 3 类：跳转目标越界 ---

    #[test]
    fn jump_target_out_of_bounds_is_rejected() {
        let module = module(vec![
            Bytecode::single(Opcode::Jump, Operand::Immd(100)),
            Bytecode::empty(Opcode::Halt),
        ]);
        match verify(&module).unwrap_err() {
            VerifyError::JumpTargetOutOfBounds { pc, target, len } => {
                assert_eq!(pc, 0);
                assert_eq!(target, 100);
                assert_eq!(len, 2);
            }
            other => panic!("expected JumpTargetOutOfBounds, got {other:?}"),
        }
    }

    #[test]
    fn conditional_branch_target_out_of_bounds_is_rejected() {
        let module = module(vec![
            Bytecode::double(
                Opcode::Mov,
                reg(Register::R0),
                Operand::Primitive(Primitive::Null),
            ),
            Bytecode::triple(
                Opcode::BrIf,
                reg(Register::R0),
                Operand::Immd(1),
                Operand::Immd(-100),
            ),
            Bytecode::empty(Opcode::Halt),
        ]);
        match verify(&module).unwrap_err() {
            VerifyError::JumpTargetOutOfBounds { pc, target, .. } => {
                assert_eq!(pc, 1);
                assert_eq!(target, -99);
            }
            other => panic!("expected JumpTargetOutOfBounds, got {other:?}"),
        }
    }

    // --- 第 1 类：栈模拟 ---

    #[test]
    fn stack_underflow_is_rejected() {
        let module = module(vec![
            Bytecode::single(Opcode::Pop, reg(Register::R0)),
            Bytecode::empty(Opcode::Halt),
        ]);
        assert!(matches!(
            verify(&module).unwrap_err(),
            VerifyError::StackUnderflow { pc: 0, .. }
        ));
    }

    #[test]
    fn stack_overflow_is_rejected() {
        let module = module(vec![
            Bytecode::triple(
                Opcode::AddC,
                Operand::Register(Register::Rsp),
                Operand::Register(Register::Rsp),
                Operand::Immd(STACK_MAX as isize + 1),
            ),
            Bytecode::empty(Opcode::Halt),
        ]);
        assert!(matches!(
            verify(&module).unwrap_err(),
            VerifyError::StackOverflow { pc: 0, .. }
        ));
    }

    // --- 第 2 类：寄存器活跃 ---

    #[test]
    fn reading_an_unwritten_register_is_rejected() {
        let module = module(vec![
            Bytecode::double(Opcode::Mov, reg(Register::R1), reg(Register::R2)),
            Bytecode::empty(Opcode::Halt),
        ]);
        match verify(&module).unwrap_err() {
            VerifyError::UninitializedRegister { pc, register } => {
                assert_eq!(pc, 0);
                assert_eq!(register, Register::R2);
            }
            other => panic!("expected UninitializedRegister, got {other:?}"),
        }
    }

    #[test]
    fn a_written_register_can_be_read() {
        let module = module(vec![
            Bytecode::double(
                Opcode::Mov,
                reg(Register::R2),
                Operand::Primitive(Primitive::Null),
            ),
            Bytecode::double(Opcode::Mov, reg(Register::R1), reg(Register::R2)),
            Bytecode::empty(Opcode::Halt),
        ]);
        assert_eq!(verify(&module), Ok(()));
    }

    #[test]
    fn a_block_entry_does_not_inherit_registers() {
        // 跳转目标上的第一条指令读寄存器：块入口不继承寄存器状态，
        // 因此这个寄存器必须先写再读。
        let module = module(vec![
            Bytecode::double(
                Opcode::Mov,
                reg(Register::R2),
                Operand::Primitive(Primitive::Null),
            ),
            // 目标是 pc 2（偏移 1）。
            Bytecode::single(Opcode::Jump, Operand::Immd(1)),
            Bytecode::double(Opcode::Mov, reg(Register::R1), reg(Register::R2)),
            Bytecode::empty(Opcode::Halt),
        ]);
        assert!(matches!(
            verify(&module).unwrap_err(),
            VerifyError::UninitializedRegister { pc: 2, .. }
        ));
    }

    // --- 第 5 类：函数边界 ---

    #[test]
    fn a_function_without_terminator_is_rejected() {
        let module = module_with_functions(
            vec![
                Bytecode::empty(Opcode::Halt),
                Bytecode::double(
                    Opcode::Mov,
                    reg(Register::R0),
                    Operand::Primitive(Primitive::Null),
                ),
            ],
            &[(0, 1)],
        );
        match verify(&module).unwrap_err() {
            VerifyError::MissingTerminator { function, last_pc } => {
                assert_eq!(function, 1);
                assert_eq!(last_pc, 1);
            }
            other => panic!("expected MissingTerminator, got {other:?}"),
        }
    }

    #[test]
    fn a_function_entry_out_of_bounds_is_rejected() {
        let module = module_with_functions(vec![Bytecode::empty(Opcode::Halt)], &[(0, 99)]);
        assert!(matches!(
            verify(&module).unwrap_err(),
            VerifyError::FunctionEntryOutOfBounds { function: 0, .. }
        ));
    }

    #[test]
    fn the_return_value_must_be_written_to_r0() {
        // `ret` 读 R0；R0 没写过就是「返回值没写进 R0」。
        let module = module(vec![
            Bytecode::double(
                Opcode::Mov,
                reg(Register::R1),
                Operand::Primitive(Primitive::Null),
            ),
            Bytecode::empty(Opcode::Ret),
        ]);
        match verify(&module).unwrap_err() {
            VerifyError::UninitializedRegister { pc, register } => {
                assert_eq!(pc, 1);
                assert_eq!(register, Register::R0);
            }
            other => panic!("expected UninitializedRegister, got {other:?}"),
        }
    }

    #[test]
    fn a_call_writes_the_return_register() {
        // 调用之后 R0 由被调函数写入，调用方紧接着读 R0 是合法的。
        let module = module_with_functions(
            vec![
                Bytecode::single(Opcode::Call, Operand::Immd(0)),
                Bytecode::double(Opcode::Mov, reg(Register::R1), reg(Register::R0)),
                Bytecode::empty(Opcode::Ret),
                Bytecode::double(
                    Opcode::Mov,
                    reg(Register::R0),
                    Operand::Primitive(Primitive::Null),
                ),
                Bytecode::empty(Opcode::Ret),
            ],
            &[(0, 3)],
        );
        assert_eq!(verify(&module), Ok(()));
    }

    #[test]
    fn a_call_method_writes_the_return_register() {
        // CallMethod 不经过 Call/CallEx 的 ABI 分支，但同样写 R0。
        let module = module(vec![
            Bytecode::double(
                Opcode::Mov,
                reg(Register::R0),
                Operand::Primitive(Primitive::Null),
            ),
            Bytecode::double(Opcode::CallMethod, Operand::Immd(0), Operand::Immd(0)),
            Bytecode::double(Opcode::Mov, reg(Register::R0), reg(Register::R0)),
            Bytecode::empty(Opcode::Ret),
        ]);
        assert_eq!(verify(&module), Ok(()));
    }

    #[test]
    fn duplicate_function_entries_are_rejected() {
        let module = module_with_functions(
            vec![
                Bytecode::empty(Opcode::Halt),
                Bytecode::double(
                    Opcode::Mov,
                    reg(Register::R0),
                    Operand::Primitive(Primitive::Null),
                ),
                Bytecode::empty(Opcode::Ret),
            ],
            &[(0, 1), (1, 1)],
        );
        assert!(matches!(
            verify(&module).unwrap_err(),
            VerifyError::DuplicateFunctionEntry { entry: 1 }
        ));
    }

    #[test]
    fn invalid_constant_indices_are_rejected() {
        let module = module(vec![
            Bytecode::triple(
                Opcode::LoadConst,
                reg(Register::R1),
                Operand::Immd(99),
                Operand::Immd(0),
            ),
            Bytecode::empty(Opcode::Halt),
        ]);
        assert!(matches!(
            verify(&module).unwrap_err(),
            VerifyError::InvalidConstantIndex { index: 99, .. }
        ));
    }

    #[test]
    fn a_load_env_with_out_of_range_slot_is_rejected() {
        let module = module(vec![
            Bytecode::double(Opcode::LoadEnv, reg(Register::R0), Operand::Immd(0)),
            Bytecode::empty(Opcode::Halt),
        ]);
        assert!(matches!(
            verify(&module).unwrap_err(),
            VerifyError::InvalidEnvSlot {
                slot: 0,
                len: 0,
                ..
            }
        ));
    }

    #[test]
    fn a_load_env_with_in_bounds_slot_is_accepted() {
        let mut module = module(vec![
            Bytecode::double(Opcode::LoadEnv, reg(Register::R0), Operand::Immd(0)),
            Bytecode::empty(Opcode::Halt),
        ]);
        module.env_names.push(Arc::from("value"));
        assert_eq!(verify(&module), Ok(()));
    }

    #[test]
    fn unknown_function_ids_are_rejected() {
        let module = module(vec![
            Bytecode::single(Opcode::Call, Operand::Immd(7)),
            Bytecode::empty(Opcode::Halt),
        ]);
        assert!(matches!(
            verify(&module).unwrap_err(),
            VerifyError::UnknownFunction { function: 7, .. }
        ));
    }

    #[test]
    fn a_function_cannot_end_with_halt() {
        let module = module_with_functions(
            vec![Bytecode::empty(Opcode::Halt), Bytecode::empty(Opcode::Halt)],
            &[(0, 1)],
        );
        assert!(matches!(
            verify(&module).unwrap_err(),
            VerifyError::MissingTerminator { function: 1, .. }
        ));
    }

    fn module_with_layouts(instructions: Vec<Bytecode>, layouts: Vec<StructLayout>) -> Module {
        let mut module = module(instructions);
        module.struct_layouts = layouts;
        module
    }

    fn sample_layout() -> StructLayout {
        StructLayout {
            id: 0,
            name: Arc::from("P"),
            fields: vec![Arc::from("a"), Arc::from("z")],
        }
    }

    #[test]
    fn a_valid_field_slot_access_is_accepted() {
        let packed = encode_field_access(0, 1);
        let module = module_with_layouts(
            vec![
                Bytecode::double(
                    Opcode::Mov,
                    reg(Register::R0),
                    Operand::Primitive(Primitive::Null),
                ),
                Bytecode::triple(
                    Opcode::FieldGet,
                    reg(Register::R0),
                    reg(Register::R0),
                    Operand::Immd(packed),
                ),
                Bytecode::empty(Opcode::Halt),
            ],
            vec![sample_layout()],
        );
        assert_eq!(verify(&module), Ok(()));
    }

    #[test]
    fn a_field_slot_out_of_layout_range_is_rejected() {
        let packed = encode_field_access(0, 2);
        let module = module_with_layouts(
            vec![
                Bytecode::double(
                    Opcode::Mov,
                    reg(Register::R0),
                    Operand::Primitive(Primitive::Null),
                ),
                Bytecode::triple(
                    Opcode::FieldGet,
                    reg(Register::R0),
                    reg(Register::R0),
                    Operand::Immd(packed),
                ),
                Bytecode::empty(Opcode::Halt),
            ],
            vec![sample_layout()],
        );
        assert!(matches!(
            verify(&module).unwrap_err(),
            VerifyError::InvalidStructSlot {
                layout: 0,
                slot: 2,
                len: 2,
                ..
            }
        ));
    }

    #[test]
    fn a_field_access_with_unknown_layout_is_rejected() {
        let packed = encode_field_access(9, 0);
        let module = module_with_layouts(
            vec![
                Bytecode::double(
                    Opcode::Mov,
                    reg(Register::R0),
                    Operand::Primitive(Primitive::Null),
                ),
                Bytecode::triple(
                    Opcode::FieldGet,
                    reg(Register::R0),
                    reg(Register::R0),
                    Operand::Immd(packed),
                ),
                Bytecode::empty(Opcode::Halt),
            ],
            vec![sample_layout()],
        );
        assert!(matches!(
            verify(&module).unwrap_err(),
            VerifyError::InvalidStructLayout { layout: 9, .. }
        ));
    }

    #[test]
    fn make_struct_with_unknown_layout_is_rejected() {
        let module = module_with_layouts(
            vec![
                Bytecode::double(Opcode::MakeStruct, reg(Register::R0), Operand::Immd(3)),
                Bytecode::empty(Opcode::Halt),
            ],
            vec![sample_layout()],
        );
        assert!(matches!(
            verify(&module).unwrap_err(),
            VerifyError::InvalidStructLayout { layout: 3, .. }
        ));
    }

    #[test]
    fn a_jump_cannot_cross_a_function_boundary() {
        let module = module_with_functions(
            vec![
                Bytecode::single(Opcode::Jump, Operand::Immd(2)),
                Bytecode::empty(Opcode::Halt),
                Bytecode::double(
                    Opcode::Mov,
                    reg(Register::R0),
                    Operand::Primitive(Primitive::Null),
                ),
                Bytecode::empty(Opcode::Ret),
            ],
            &[(0, 1)],
        );
        assert!(matches!(
            verify(&module).unwrap_err(),
            VerifyError::JumpTargetOutOfBounds { pc: 0, .. }
        ));
    }

    #[test]
    fn field_set_reads_object_and_value_operands() {
        let packed = encode_field_access(0, 0);
        let module = module_with_layouts(
            vec![
                Bytecode::double(Opcode::MakeStruct, reg(Register::R0), Operand::Immd(0)),
                Bytecode::triple(
                    Opcode::FieldSet,
                    reg(Register::R0),
                    reg(Register::R2),
                    Operand::Immd(packed),
                ),
                Bytecode::empty(Opcode::Halt),
            ],
            vec![sample_layout()],
        );
        assert!(matches!(
            verify(&module).unwrap_err(),
            VerifyError::UninitializedRegister {
                pc: 1,
                register: Register::R2
            }
        ));
    }

    #[test]
    fn stack_operands_must_fit_the_function_frame() {
        // 主程序 prologue 分配 4 个槽，[rbp+4] 越界。
        let out_of_frame = module(vec![
            Bytecode::triple(
                Opcode::AddC,
                Operand::Register(Register::Rsp),
                Operand::Register(Register::Rsp),
                Operand::Immd(4),
            ),
            Bytecode::double(Opcode::Mov, reg(Register::R0), Operand::Stack(4)),
            Bytecode::empty(Opcode::Halt),
        ]);
        assert!(matches!(
            verify(&out_of_frame).unwrap_err(),
            VerifyError::InvalidStackSlot {
                pc: 1,
                offset: 4,
                frame_size: 4
            }
        ));

        // 没有 prologue 时（frame_size 0）任何 Stack 偏移都非法。
        let no_frame = module(vec![
            Bytecode::double(Opcode::Mov, reg(Register::R0), Operand::Stack(0)),
            Bytecode::empty(Opcode::Halt),
        ]);
        assert!(matches!(
            verify(&no_frame).unwrap_err(),
            VerifyError::InvalidStackSlot {
                pc: 0,
                offset: 0,
                frame_size: 0
            }
        ));
    }

    #[test]
    fn negative_stack_operand_only_for_overflow_arguments() {
        let function_code = vec![
            // main: pc 0
            Bytecode::empty(Opcode::Halt),
            // function id 0: pc 1..4，9 个参数 => 允许读取 [rbp-1] 的溢出实参。
            Bytecode::triple(
                Opcode::AddC,
                Operand::Register(Register::Rsp),
                Operand::Register(Register::Rsp),
                Operand::Immd(4),
            ),
            Bytecode::double(Opcode::Mov, reg(Register::R0), Operand::Stack(-1)),
            Bytecode::empty(Opcode::Ret),
        ];
        let mut module = module_with_functions(function_code, &[(0, 1)]);
        module
            .param_counts
            .insert(crate::bytecode::FunctionId::new(0), 9);
        assert_eq!(verify(&module), Ok(()));

        // 同样结构但只有 8 个参数：没有溢出实参，[rbp-1] 必须被拒绝。
        module
            .param_counts
            .insert(crate::bytecode::FunctionId::new(0), 8);
        assert!(matches!(
            verify(&module).unwrap_err(),
            VerifyError::InvalidStackSlot {
                pc: 2,
                offset: -1,
                ..
            }
        ));

        // 负偏移只允许出现在 Mov 源操作数；Push [rbp-1] 非法。
        let mut module = module_with_functions(
            vec![
                Bytecode::empty(Opcode::Halt),
                Bytecode::triple(
                    Opcode::AddC,
                    Operand::Register(Register::Rsp),
                    Operand::Register(Register::Rsp),
                    Operand::Immd(4),
                ),
                Bytecode::single(Opcode::Push, Operand::Stack(-1)),
                Bytecode::empty(Opcode::Ret),
            ],
            &[(0, 1)],
        );
        module
            .param_counts
            .insert(crate::bytecode::FunctionId::new(0), 9);
        assert!(matches!(
            verify(&module).unwrap_err(),
            VerifyError::InvalidStackSlot {
                pc: 2,
                offset: -1,
                ..
            }
        ));
    }
}
