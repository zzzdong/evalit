//! 寄存器分配：精确活跃区间分组着色 + 按 live interval 复用的栈槽交接。
//!
//! 跨块正确性依赖这几条不变量：
//! 1. 每个变量在生成期间有**稳定**槽位（`stack_slot` 不变），但不同变量按
//!    冲突区间复用槽位：活跃区间/def 点/边复制约束不重叠的值可以共享同一槽。
//!    槽位仍是跨块的权威值（块边界经内存交接）；冲突区间 `slot_ranges` 比
//!    寄存器着色区间 `ranges` 多包含 def 点与「目标块参数在前驱终结符处」，
//!    防止顺序边复制或死亡旧值 spill 覆盖新值槽位。
//! 2. 寄存器只是块内的加速副本：块入口清空 `reg_set`，块出口把**仍活跃**的
//!    绑定值写回栈槽（死亡绑定不再 spill，因为其槽位可能已复用）；块参数
//!    （phi）由每条边写槽交接。单趟、按布局顺序的 codegen 无法知道真正执行
//!    的是哪条前驱路径，编译期 `reg_set` 在块入口不可信，所以块边界只经
//!    内存交接。
//! 3. `alloc` 返回按序执行的动作列表（先 Spill 被驱逐者，再 Restore 目标），
//!    调用方必须全部发射；旧实现只取一个动作，被驱逐的值会被静默丢掉。
//! 4. 同一条 IR 指令内已生成的操作数寄存器被锁定，驱逐时不得覆盖。
//! 5. codegen 每条指令/终结符前调用 `begin_instruction(index)`，与 liveness
//!    索引对齐；没有活跃区间的死 def / 未知临时只写不读，共享最后一个 scratch 槽。
//!
//! 预留：AOT 阶段应把「寄存器 / 栈槽」抽象成 `Location`，这里分配的 R0..R15
//! 是虚拟机寄存器，重定位到物理寄存器的入口留在本模块；异常边一旦引入，
//! handler 入口同样走「清空 reg_set + 从栈槽 Restore」这条路径。

use std::{
    collections::{BTreeMap, BTreeSet},
    fmt,
};

use log::trace;

use crate::{
    bytecode::{MIN_REQUIRED_REGISTER, RETURN_REGISTER, Register},
    compiler::mir::{
        cfg::MirBlockLayout,
        ids::{MirBlockId, MirValueId},
        inst::{mir_inst_defs, mir_inst_uses, mir_terminator_uses_vec},
        module::MirFunction,
    },
};

#[derive(Debug, Clone, Copy)]
pub struct LiveRange {
    start: usize,
    end: usize,
}

#[derive(Debug, Clone)]
pub struct LiveInterval {
    var: MirValueId,
    start: usize,
    end: usize,
    /// 寄存器着色用的精确活跃区间。
    ranges: Vec<LiveRange>,
    /// 栈槽复用用的冲突区间：活跃区间 + def 点 + 边复制约束（比 `ranges` 保守）。
    slot_ranges: Vec<LiveRange>,
    reg: Option<Register>,
    stack: Option<usize>,
}

impl LiveInterval {
    fn new(var: MirValueId) -> Self {
        LiveInterval {
            var,
            start: usize::MAX,
            end: 0,
            ranges: Vec::new(),
            slot_ranges: Vec::new(),
            reg: None,
            stack: None,
        }
    }

    /// 用精确活跃索引重建区间。旧实现只在 def/use 打点、靠 `update_end`
    /// 拉长末端，跨块 live-through 的索引全是空洞；这里逐索引记录后合并。
    fn rebuild(&mut self, indices: &BTreeSet<usize>) {
        self.ranges.clear();
        self.start = usize::MAX;
        self.end = 0;

        for &index in indices {
            match self.ranges.last_mut() {
                Some(last) if last.end + 1 == index => last.end = index,
                _ => self.ranges.push(LiveRange {
                    start: index,
                    end: index,
                }),
            }
        }

        if let Some(first) = self.ranges.first() {
            self.start = first.start;
        }
        if let Some(last) = self.ranges.last() {
            self.end = last.end;
        }
    }

    /// 精确重叠判定：任一活跃区间相交即冲突，不再只比整体 [start, end]。
    fn overlaps(&self, other: &LiveInterval) -> bool {
        ranges_overlap(&self.ranges, &other.ranges)
    }

    fn rebuild_slot_ranges(&mut self, indices: &BTreeSet<usize>) {
        self.slot_ranges = merge_indices(indices);
    }
}

fn merge_indices(indices: &BTreeSet<usize>) -> Vec<LiveRange> {
    let mut ranges: Vec<LiveRange> = Vec::new();
    for &index in indices {
        match ranges.last_mut() {
            Some(last) if last.end + 1 == index => last.end = index,
            _ => ranges.push(LiveRange {
                start: index,
                end: index,
            }),
        }
    }
    ranges
}

fn ranges_overlap(a: &[LiveRange], b: &[LiveRange]) -> bool {
    a.iter()
        .any(|x| b.iter().any(|y| x.start <= y.end && y.start <= x.end))
}

#[derive(Debug, Clone, Default)]
pub(crate) struct Liveness {
    intervals: BTreeMap<MirValueId, LiveInterval>,
    next_stack: usize,
    /// 只写不读的值（死 def / 未知临时）统一使用的 scratch 槽。
    scratch_slot: Option<usize>,
}

impl Liveness {
    fn interval_mut(&mut self, var: MirValueId) -> &mut LiveInterval {
        self.intervals
            .entry(var)
            .or_insert_with(|| LiveInterval::new(var))
    }

    fn intervals(&self) -> Vec<LiveInterval> {
        self.intervals.values().cloned().collect()
    }

    fn set_register(&mut self, var: MirValueId, reg: Register) {
        self.interval_mut(var).reg = Some(reg);
    }

    fn stack(&self, var: MirValueId) -> Option<usize> {
        self.intervals.get(&var).and_then(|interval| interval.stack)
    }

    /// 按活跃区间复用的槽位分配：两两 `slot_ranges` 不重叠的值共享槽位。
    ///
    /// 排序按首次出现索引 + 变量 id 保证确定性；每个槽位维护已占用的
    /// `LiveRange` 列表，新值选第一个不冲突的槽（first-fit），否则开新槽。
    fn assign_stack_slots(&mut self) {
        let mut intervals: Vec<LiveInterval> = self
            .intervals
            .values()
            .filter(|interval| !interval.slot_ranges.is_empty())
            .cloned()
            .collect();
        intervals.sort_by_key(|interval| {
            (
                interval
                    .slot_ranges
                    .first()
                    .map(|range| range.start)
                    .unwrap_or(usize::MAX),
                interval.var.as_u32(),
            )
        });

        let mut slot_ranges: Vec<Vec<LiveRange>> = Vec::new();
        for interval in intervals {
            let slot = match slot_ranges
                .iter()
                .position(|ranges| !ranges_overlap(&interval.slot_ranges, ranges))
            {
                Some(slot) => slot,
                None => {
                    slot_ranges.push(Vec::new());
                    slot_ranges.len() - 1
                }
            };
            slot_ranges[slot].extend(interval.slot_ranges.iter().copied());
            self.interval_mut(interval.var).stack = Some(slot);
        }
        self.next_stack = slot_ranges.len();
        self.scratch_slot = None;
    }

    /// 槽位分配是稳定的：同一变量的槽位在生成期间不变。
    ///
    /// 没有活跃/冲突区间的值（死 def / 未知临时）只写不读，共享一个 scratch 槽；
    /// scratch 槽排在所有活跃槽之后，因此写入它不会覆盖任何活跃值。
    fn ensure_stack(&mut self, var: MirValueId) -> usize {
        if let Some(slot) = self.stack(var) {
            return slot;
        }
        let slot = match self.scratch_slot {
            Some(slot) => slot,
            None => {
                let slot = self.next_stack;
                self.next_stack += 1;
                self.scratch_slot = Some(slot);
                slot
            }
        };
        self.interval_mut(var).stack = Some(slot);
        slot
    }

    fn stack_size(&self) -> usize {
        self.next_stack
    }
}

/// 块索引区间 + 每个块的 live_out 集合。
type LivenessSets = (
    BTreeMap<MirBlockId, (usize, usize)>,
    BTreeMap<MirBlockId, BTreeSet<MirValueId>>,
);

pub struct LiveIntervalAnalyzer;

impl LiveIntervalAnalyzer {
    pub fn scan(function: &MirFunction, layout: &MirBlockLayout) -> Liveness {
        let (block_ranges, live_out) = Self::compute_liveness_sets(function, layout);
        Self::build_intervals(function, layout, &block_ranges, &live_out)
    }

    /// 标准块级数据流：`live_out[b] = ∪ live_in[succ]`，
    /// `live_in[b] = (live_out[b] - defs) ∪ uses`。块参数在入口定义，不穿透。
    ///
    /// 旧实现把反向扫描后的集合同时写进 `live_in` 和 `live_out`，导致
    /// 「live_out」里存的其实是 live_in；这里分开保存。
    fn compute_liveness_sets(function: &MirFunction, layout: &MirBlockLayout) -> LivenessSets {
        let mut block_ranges = BTreeMap::new();
        let mut index = 0;
        for block in layout.iter(function) {
            let start = index;
            index += block.insts.len() + 1;
            block_ranges.insert(block.id, (start, index));
        }

        let mut live_in: BTreeMap<MirBlockId, BTreeSet<MirValueId>> = BTreeMap::new();
        let mut live_out: BTreeMap<MirBlockId, BTreeSet<MirValueId>> = BTreeMap::new();
        for block in layout.iter(function) {
            live_in.insert(block.id, BTreeSet::new());
            live_out.insert(block.id, BTreeSet::new());
        }

        loop {
            let mut changed = false;
            for block in layout.iter_rev(function) {
                let mut out = BTreeSet::new();
                for succ in block.terminator.successors() {
                    if let Some(set) = live_in.get(&succ) {
                        out.extend(set.iter().copied());
                    }
                }
                // 块参数在块入口定义：只在计算 live_in 时从 `cur` 移除，
                // 不能从 live_out 移除——块参数可以被后继块使用，仍属于本块
                // 的 live-out（否则活跃区间/栈槽复用会与块内临时值重叠）。
                let mut cur = out.clone();
                // 终结符视为块内最后一条指令：只使用操作数，不定义值。
                for used in mir_terminator_uses_vec(&block.terminator) {
                    cur.insert(used);
                }
                for inst in block.insts.iter().rev() {
                    let defined = mir_inst_defs(inst);
                    let used = mir_inst_uses(inst);
                    for var in defined {
                        cur.remove(&var);
                    }
                    for var in used {
                        cur.insert(var);
                    }
                }
                for param in &block.params {
                    cur.remove(param);
                }

                if live_in.get(&block.id) != Some(&cur) {
                    live_in.insert(block.id, cur);
                    changed = true;
                }
                if live_out.get(&block.id) != Some(&out) {
                    live_out.insert(block.id, out);
                    changed = true;
                }
            }
            if !changed {
                break;
            }
        }

        (block_ranges, live_out)
    }

    /// 逐块后向存活扫描：以 `live_out` 为种子，把变量在**真正活跃的每条
    /// 指令索引**上都记录下来，再合并成连续区间。
    fn build_intervals(
        function: &MirFunction,
        layout: &MirBlockLayout,
        block_ranges: &BTreeMap<MirBlockId, (usize, usize)>,
        live_out: &BTreeMap<MirBlockId, BTreeSet<MirValueId>>,
    ) -> Liveness {
        let mut active: BTreeMap<MirValueId, BTreeSet<usize>> = BTreeMap::new();
        // 栈槽复用额外约束：def 点（与同点最后使用的旧值冲突）与边复制
        // （目标块参数在前驱终结符处也必须与边实参槽位冲突）。
        let mut extra: BTreeMap<MirValueId, BTreeSet<usize>> = BTreeMap::new();

        for block in layout.iter(function) {
            let (start, _) = block_ranges[&block.id];
            let mut live = live_out.get(&block.id).cloned().unwrap_or_default();

            // 终结符位于块内指令最后的位置。
            let term_index = start + block.insts.len();
            for used in mir_terminator_uses_vec(&block.terminator) {
                live.insert(used);
            }
            for var in &live {
                active.entry(*var).or_default().insert(term_index);
            }

            for (i, inst) in block.insts.iter().enumerate().rev() {
                let defined = mir_inst_defs(inst);
                let used = mir_inst_uses(inst);
                // 定义后仍活跃的值：def 点也算进栈槽冲突区间，避免与同一条指令
                // 最后使用的旧值共享槽位（旧值 spill 可能后写覆盖新值）。
                for var in &defined {
                    if live.contains(var) {
                        extra.entry(*var).or_default().insert(start + i);
                    }
                }
                for var in defined {
                    live.remove(&var);
                }
                for var in used {
                    live.insert(var);
                }
                for var in &live {
                    active.entry(*var).or_default().insert(start + i);
                }
            }

            // 块参数与入口活跃值在块首即活跃（空块也要有区间）。
            for param in &block.params {
                active.entry(*param).or_default().insert(start);
            }
            for var in live {
                active.entry(var).or_default().insert(start);
            }
        }

        // 边复制约束：目标块参数在前驱终结符处也占用槽位，防止顺序写参数槽
        // 覆盖尚未读取的边实参/跨边存活值。
        for block in layout.iter(function) {
            let (start, _) = block_ranges[&block.id];
            let term_index = start + block.insts.len();
            for succ in block.terminator.successors() {
                if let Some(target) = function.blocks.get(succ.as_usize()) {
                    for param in &target.params {
                        extra.entry(*param).or_default().insert(term_index);
                    }
                }
            }
        }

        let mut liveness = Liveness::default();
        let vars: BTreeSet<MirValueId> = active.keys().chain(extra.keys()).copied().collect();
        for var in vars {
            let live_indices = active.get(&var).cloned().unwrap_or_default();
            let slot_indices = match extra.get(&var) {
                Some(extra_indices) => live_indices.union(extra_indices).copied().collect(),
                None => live_indices.clone(),
            };
            let interval = liveness.interval_mut(var);
            interval.rebuild(&live_indices);
            interval.rebuild_slot_ranges(&slot_indices);
        }
        liveness
    }
}

#[derive(Debug, Clone)]
pub struct RegAlloc {
    liveness: Liveness,
    pub(super) reg_set: RegisterSet,
    /// 当前正在生成/处理的 MIR 索引（与 liveness 索引一致），用于判断
    /// 寄存器里的旧绑定是否已经死亡——死亡绑定不再 spill，避免覆盖已复用的栈槽。
    position: usize,
}

impl RegAlloc {
    pub fn new(registers: &[Register]) -> Self {
        if registers.len() <= MIN_REQUIRED_REGISTER {
            panic!("Not enough registers");
        }
        Self {
            liveness: Liveness::default(),
            reg_set: RegisterSet::new(registers),
            position: 0,
        }
    }

    pub fn load_arg(&mut self, arg: usize) -> isize {
        0 - ((arg as isize) + 1)
    }

    /// 调用点需要备份的寄存器。返回值寄存器是 caller-clobbered：调用前由
    /// `spill_return_register` 落栈，调用后不能再 Pop 回来覆盖返回值。
    pub fn in_use_registers(&self) -> Vec<Register> {
        self.reg_set
            .registers
            .iter()
            .filter(|reg| reg.variable.is_some() && reg.register != RETURN_REGISTER)
            .map(|reg| reg.register)
            .collect()
    }

    /// 调用备份集：只保留**当前指令之后仍活跃**的绑定（并排除 R0）。
    ///
    /// 仅作为本次实参/callable/receiver 使用、调用后即死的值已经被消费，不需要
    /// Push/Pop 备份；调用点仍会按活跃性决定是否落槽。空集是常见情况（叶子调用）。
    pub fn in_use_registers_live_after(&self) -> Vec<Register> {
        let next = self.position + 1;
        self.in_use_registers()
            .into_iter()
            .filter(|register| {
                self.reg_set
                    .holder(*register)
                    .is_some_and(|var| self.is_live_at(var, next))
            })
            .collect()
    }

    pub fn stack_size(&self) -> usize {
        self.liveness.stack_size()
    }

    /// 某个 MIR 索引处需要保活的局部栈槽（供 GC 按活跃槽扫描）。
    ///
    /// 使用 `slot_ranges`（活跃区间 + def 点 + 边复制约束）而不是寄存器着色的
    /// `ranges`：终结符处目标块参数可能已被 `store_jump_args` 写入槽位（边约束
    /// 已把该槽标为活跃），而 phi 参数本身要到目标块起点才进入 `ranges`；
    /// 只按 `ranges` 扫描会在分支前的 GC 安全点漏掉这些边值。死 def 没有
    /// `slot_ranges`，不会产生额外 GC 根。
    pub fn live_stack_slots(&self, index: usize) -> Vec<usize> {
        let mut slots: Vec<usize> = self
            .liveness
            .intervals
            .values()
            .filter(|interval| {
                interval
                    .slot_ranges
                    .iter()
                    .any(|range| range.start <= index && index <= range.end)
            })
            .filter_map(|interval| interval.stack)
            .collect();
        slots.sort_unstable();
        slots.dedup();
        slots
    }

    /// 变量在当前函数中的稳定栈槽；未参与复用的死值使用 scratch 槽。
    pub fn stack_slot(&mut self, var: MirValueId) -> usize {
        self.liveness.ensure_stack(var)
    }

    /// 设置当前 MIR 索引（codegen 在每条指令与终结符前调用）。
    pub fn begin_instruction(&mut self, position: usize) {
        self.position = position;
    }

    fn is_live_at(&self, var: MirValueId, position: usize) -> bool {
        self.liveness.intervals.get(&var).is_some_and(|interval| {
            interval
                .ranges
                .iter()
                .any(|range| range.start <= position && position <= range.end)
        })
    }

    /// 块入口：编译期寄存器状态跨块不可信，全部解绑。
    pub fn begin_block(&mut self) {
        self.reg_set.clear();
    }

    /// 块参数（phi）已经由某条边写入栈槽，寄存器里的旧副本作废。
    pub fn invalidate(&mut self, var: MirValueId) {
        self.reg_set.release(var);
    }

    /// 调用前：返回值寄存器会被被调函数覆写。若它当前绑定了变量，先把值
    /// 写回固定栈槽并解绑，调用方之后从槽 Restore，不会丢值。
    pub fn spill_return_register(&mut self) -> Option<Action> {
        let var = self.reg_set.holder(RETURN_REGISTER)?;
        self.reg_set.release(var);
        // 调用后仍活跃才需要写回栈槽；只作为 callable/实参在调用点使用一次的值
        // 在调用后已死亡，R0 会被返回值覆写，无需落槽。
        if !self.is_live_at(var, self.position + 1) {
            return None;
        }
        let stack = self.stack_slot(var);
        Some(Action::Spill {
            register: RETURN_REGISTER,
            stack,
        })
    }

    /// 操作数被消费后释放寄存器：只有调用后仍活跃的变量才写回固定栈槽。
    ///
    /// 实参/捕获/枚举字段等 Push 后即消费的值如果调用后已死亡，只需要解除绑定，
    /// 不能把旧值 spill 到可能已被复用给别的活跃值的栈槽。
    pub fn release_register_after_use(&mut self, register: Register) -> Option<Action> {
        let var = self.reg_set.holder(register)?;
        self.reg_set.release(var);
        if !self.is_live_at(var, self.position + 1) {
            return None;
        }
        let stack = self.stack_slot(var);
        Some(Action::Spill { register, stack })
    }

    /// 调用返回后丢弃已死亡的 callable/receiver 绑定。
    ///
    /// `Call*` 破坏全部通用寄存器；若该寄存器上的变量调用后不再活跃，绑定必须
    /// 直接解除（不能 spill：寄存器里已经是返回值/垃圾，且栈槽可能已复用）。
    pub fn discard_dead_binding(&mut self, register: Register) {
        let Some(var) = self.reg_set.holder(register) else {
            return;
        };
        if !self.is_live_at(var, self.position + 1) {
            self.reg_set.release(var);
        }
    }

    /// 块出口：把当前绑定在寄存器中的变量全部写回各自的固定栈槽。
    /// 这同时保证终止符里的跳转实参读到的是最新值。
    pub fn spill_all_bound(&mut self) -> Vec<Action> {
        let holds = self.reg_set.registers.clone();
        let mut actions = Vec::new();
        for hold in holds {
            if let Some(var) = hold.variable {
                // 已死亡的值无需再写回栈槽：它的槽位可能已复用给别的活跃值。
                if !self.is_live_at(var, self.position) {
                    continue;
                }
                let stack = self.stack_slot(var);
                actions.push(Action::Spill {
                    register: hold.register,
                    stack,
                });
            }
        }
        actions
    }

    /// 分配寄存器，返回**按序**执行的动作：先 Spill 被驱逐者，再 Restore 目标。
    /// `locked` 是本条 IR 指令已经生成的操作数寄存器，驱逐时必须跳过。
    pub fn alloc(
        &mut self,
        var: MirValueId,
        locked: &[Register],
    ) -> Result<(Register, Vec<Action>), String> {
        self.alloc_inner(var, locked, true)
    }

    /// 定义位置：值马上会被覆盖，只分配位置与必要的驱逐动作，不发 Restore。
    /// 调用返回值的目标必须走这里，否则 Restore 会抢先覆写 R0 里的返回值。
    pub fn alloc_def(
        &mut self,
        var: MirValueId,
        locked: &[Register],
    ) -> Result<(Register, Vec<Action>), String> {
        self.alloc_inner(var, locked, false)
    }

    fn alloc_inner(
        &mut self,
        var: MirValueId,
        locked: &[Register],
        restore: bool,
    ) -> Result<(Register, Vec<Action>), String> {
        if let Some(register) = self.reg_set.find(var) {
            return Ok((register, Vec::new()));
        }

        let stack = self.stack_slot(var);
        // 静态分配的固定寄存器若正被本条指令的某个操作数占着，不能抢占：
        // 否则第二个 gen_operand 会把第一个操作数的值覆盖掉。此时退化为
        // 动态分配（free/evictable 都会跳过 locked）。
        let fixed = self
            .liveness
            .intervals
            .get(&var)
            .and_then(|i| i.reg)
            .filter(|reg| {
                !locked.contains(reg)
                    || self.reg_set.holder(*reg).is_none()
                    || self.reg_set.holder(*reg) == Some(var)
            });
        let mut actions = Vec::new();

        let register = match fixed {
            Some(reg) => {
                if let Some(holder) = self.reg_set.holder(reg)
                    && holder != var
                {
                    if self.is_live_at(holder, self.position) {
                        let holder_stack = self.stack_slot(holder);
                        actions.push(Action::Spill {
                            register: reg,
                            stack: holder_stack,
                        });
                    }
                    self.reg_set.release(holder);
                }
                reg
            }
            None => match self.reg_set.free(locked) {
                Some(reg) => reg,
                None => {
                    // 找不到空闲寄存器就驱逐一个非锁定、优先非固定的占用者。
                    // 若所有寄存器都被当前指令锁定，说明 codegen 同时要求
                    // 超过寄存器文件容量的操作数驻留；必须显式编译错误，
                    // 绝不能返回被锁定的寄存器静默覆盖操作数。
                    match self.reg_set.evictable(locked) {
                        Some(victim) => {
                            if let Some(holder) = victim.variable {
                                if self.is_live_at(holder, self.position) {
                                    let holder_stack = self.stack_slot(holder);
                                    actions.push(Action::Spill {
                                        register: victim.register,
                                        stack: holder_stack,
                                    });
                                }
                                self.reg_set.release(holder);
                            }
                            victim.register
                        }
                        None => {
                            return Err(format!(
                                "register exhaustion while allocating {var}: all registers are locked by one instruction"
                            ));
                        }
                    }
                }
            },
        };

        self.reg_set.bind(register, var, fixed.is_some());
        if restore {
            // 栈槽是权威值：绑定建立后从槽恢复；定义位置跳过，避免覆盖
            // 即将写入的返回值（多出的 Mov 由 golden 快照记录）。
            actions.push(Action::Restore { stack, register });
        }
        Ok((register, actions))
    }

    pub fn arrange(&mut self, function: &MirFunction, block_layout: &MirBlockLayout) {
        self.liveness = LiveIntervalAnalyzer::scan(function, block_layout);
        // 1. 按 live interval 复用栈槽（确定性 first-fit）。
        self.liveness.assign_stack_slots();

        // 2. 精确区间分组着色。
        let registers: Vec<Register> = self
            .reg_set
            .registers
            .iter()
            .map(|reg| reg.register)
            .collect();

        let mut intervals = self.liveness.intervals();
        intervals.retain(|interval| !interval.ranges.is_empty());
        intervals.sort_by_key(|interval| (interval.start, interval.var.as_u32()));

        let mut groups: Vec<Vec<LiveInterval>> = Vec::new();
        for interval in intervals {
            match groups
                .iter_mut()
                .find(|group| group.iter().all(|existing| !interval.overlaps(existing)))
            {
                Some(group) => group.push(interval),
                None => groups.push(vec![interval]),
            }
        }

        // 寄存器够用时全部分配；不够时保留前 MIN_REQUIRED_REGISTER 个作临时
        // 寄存器池，其余按活跃区间密度优先分配，剩下的组只走栈槽。
        let fixed_regs: &[Register] = if groups.len() <= registers.len() {
            &registers
        } else {
            groups.sort_by(|a, b| {
                let a_ranges: usize = a.iter().map(|interval| interval.ranges.len()).sum();
                let b_ranges: usize = b.iter().map(|interval| interval.ranges.len()).sum();
                (b_ranges, a[0].var.as_u32()).cmp(&(a_ranges, b[0].var.as_u32()))
            });
            &registers[MIN_REQUIRED_REGISTER..]
        };

        for (i, group) in groups.iter().enumerate() {
            trace!("Group[{i}]: {group:?}");
            if let Some(&reg) = fixed_regs.get(i) {
                for interval in group {
                    self.liveness.set_register(interval.var, reg);
                }
            }
        }

        self.reg_set.clear();
    }
}

#[derive(Debug, Clone)]
pub(super) struct RegisterSet {
    registers: Vec<RegisterHold>,
}

impl RegisterSet {
    fn new(registers: &[Register]) -> Self {
        let registers = registers
            .iter()
            .map(|addr| RegisterHold::new(*addr))
            .collect();
        Self { registers }
    }

    fn clear(&mut self) {
        for hold in &mut self.registers {
            hold.variable = None;
            hold.is_fixed = false;
        }
    }

    fn find(&self, variable: MirValueId) -> Option<Register> {
        self.registers
            .iter()
            .find(|hold| hold.variable == Some(variable))
            .map(|hold| hold.register)
    }

    fn holder(&self, register: Register) -> Option<MirValueId> {
        self.registers
            .iter()
            .find(|hold| hold.register == register)
            .and_then(|hold| hold.variable)
    }

    fn bind(&mut self, register: Register, variable: MirValueId, is_fixed: bool) {
        for hold in &mut self.registers {
            if hold.register == register {
                hold.variable = Some(variable);
                hold.is_fixed = is_fixed;
                return;
            }
        }
    }

    fn release(&mut self, variable: MirValueId) -> Option<Register> {
        match self
            .registers
            .iter_mut()
            .find(|hold| hold.variable == Some(variable))
        {
            Some(hold) => {
                hold.variable = None;
                hold.is_fixed = false;
                Some(hold.register)
            }
            None => None,
        }
    }

    fn free(&self, locked: &[Register]) -> Option<Register> {
        self.registers
            .iter()
            .find(|hold| hold.variable.is_none() && !locked.contains(&hold.register))
            .map(|hold| hold.register)
    }

    /// 优先驱逐临时（非固定）寄存器，顺序按寄存器编号，保证确定性。
    fn evictable(&self, locked: &[Register]) -> Option<RegisterHold> {
        self.registers
            .iter()
            .filter(|hold| hold.variable.is_some() && !locked.contains(&hold.register))
            .min_by_key(|hold| (hold.is_fixed, hold.register.as_usize()))
            .copied()
    }
}

impl fmt::Display for RegisterSet {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        for register in self.registers.iter() {
            match register.variable {
                Some(var) => write!(f, "{var}"),
                None => write!(f, "-"),
            }?;
            write!(f, "\t|")?;
        }
        Ok(())
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
struct RegisterHold {
    register: Register,
    variable: Option<MirValueId>,
    is_fixed: bool,
}

impl RegisterHold {
    fn new(register: Register) -> Self {
        Self {
            register,
            variable: None,
            is_fixed: false,
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub enum Action {
    Restore { stack: usize, register: Register },
    Spill { register: Register, stack: usize },
}

#[cfg(test)]
mod tests {
    use super::*;

    fn mark_live(ra: &mut RegAlloc, var: MirValueId, indices: &[usize]) {
        ra.liveness
            .interval_mut(var)
            .rebuild(&indices.iter().copied().collect());
    }

    #[test]
    fn rebuilt_intervals_have_no_holes() {
        let mut interval = LiveInterval::new(MirValueId::new(0));
        interval.rebuild(&[0, 1, 2, 5, 6].into_iter().collect());
        assert_eq!(interval.ranges.len(), 2);
        assert_eq!((interval.start, interval.end), (0, 6));
        assert_eq!((interval.ranges[0].start, interval.ranges[0].end), (0, 2));
        assert_eq!((interval.ranges[1].start, interval.ranges[1].end), (5, 6));

        // 空洞 [3,4] 不与任何精确区间相交；旧的整体 [0,6] 判定会误报冲突。
        let mut hole = LiveInterval::new(MirValueId::new(1));
        hole.rebuild(&[3, 4].into_iter().collect());
        assert!(!interval.overlaps(&hole));

        let mut crossing = LiveInterval::new(MirValueId::new(2));
        crossing.rebuild(&[2, 3, 4].into_iter().collect());
        assert!(interval.overlaps(&crossing));
    }

    #[test]
    fn alloc_emits_spill_before_restore() {
        let mut ra = RegAlloc::new(&Register::general()[..4]);
        let v0 = MirValueId::new(0);
        let v1 = MirValueId::new(1);
        mark_live(&mut ra, v0, &[0]);
        mark_live(&mut ra, v1, &[0]);
        ra.stack_slot(v0);
        ra.stack_slot(v1);
        ra.liveness.set_register(v0, Register::R0);
        ra.liveness.set_register(v1, Register::R0);

        let (reg0, first) = ra.alloc(v0, &[]).expect("alloc v0");
        assert_eq!(reg0, Register::R0);
        assert!(matches!(first[..], [Action::Restore { .. }]));

        let (reg1, second) = ra.alloc(v1, &[]).expect("alloc v1");
        assert_eq!(reg1, Register::R0);
        assert_eq!(second.len(), 2);
        assert!(matches!(second[0], Action::Spill { .. }));
        assert!(matches!(second[1], Action::Restore { .. }));
    }

    #[test]
    fn fixed_register_does_not_steal_a_locked_operand() {
        let mut ra = RegAlloc::new(&Register::general()[..4]);
        let v0 = MirValueId::new(0);
        let v1 = MirValueId::new(1);
        ra.stack_slot(v0);
        ra.stack_slot(v1);
        ra.liveness.set_register(v0, Register::R0);
        ra.liveness.set_register(v1, Register::R0);

        let (reg0, _) = ra.alloc(v0, &[]).expect("alloc v0");
        let (reg1, _) = ra.alloc(v1, &[reg0]).expect("alloc v1");
        assert_eq!(reg0, Register::R0);
        assert_ne!(reg1, reg0);
        assert_eq!(ra.reg_set.find(v0), Some(Register::R0));
    }

    #[test]
    fn spill_return_register_saves_the_live_value() {
        let mut ra = RegAlloc::new(&Register::general()[..4]);
        let v0 = MirValueId::new(0);
        // 位置 0 是调用点，位置 1 仍活跃 -> 必须写回栈槽。
        mark_live(&mut ra, v0, &[0, 1]);
        ra.stack_slot(v0);
        ra.liveness.set_register(v0, RETURN_REGISTER);

        let (reg, _) = ra.alloc(v0, &[]).expect("alloc v0");
        assert_eq!(reg, RETURN_REGISTER);

        match ra.spill_return_register() {
            Some(Action::Spill { register, .. }) => assert_eq!(register, RETURN_REGISTER),
            _ => panic!("expected a spill of the live value in R0"),
        }
        assert!(ra.reg_set.find(v0).is_none());
        assert!(ra.spill_return_register().is_none());
    }

    #[test]
    fn spill_return_register_skips_value_dead_after_call() {
        let mut ra = RegAlloc::new(&Register::general()[..4]);
        let v0 = MirValueId::new(0);
        mark_live(&mut ra, v0, &[0]);
        ra.stack_slot(v0);
        ra.liveness.set_register(v0, RETURN_REGISTER);

        let (reg, _) = ra.alloc(v0, &[]).expect("alloc v0");
        assert_eq!(reg, RETURN_REGISTER);

        // 调用点使用后即死：不落槽（栈槽可能已复用），但解除绑定。
        assert!(ra.spill_return_register().is_none());
        assert!(ra.reg_set.find(v0).is_none());
    }

    #[test]
    fn call_backup_includes_only_values_live_after_call() {
        let mut ra = RegAlloc::new(&Register::general()[..4]);
        let live = MirValueId::new(0);
        let arg_only = MirValueId::new(1);
        mark_live(&mut ra, live, &[0, 1]);
        mark_live(&mut ra, arg_only, &[0]);
        ra.stack_slot(live);
        ra.stack_slot(arg_only);
        ra.liveness.set_register(live, Register::R1);
        ra.liveness.set_register(arg_only, Register::R2);

        ra.alloc(live, &[]).expect("alloc live");
        ra.alloc(arg_only, &[]).expect("alloc arg_only");
        assert_eq!(ra.in_use_registers_live_after(), vec![Register::R1]);
    }

    #[test]
    fn release_after_use_spills_only_if_live_after() {
        let mut ra = RegAlloc::new(&Register::general()[..4]);
        let live = MirValueId::new(0);
        let arg_only = MirValueId::new(1);
        mark_live(&mut ra, live, &[0, 1]);
        mark_live(&mut ra, arg_only, &[0]);
        ra.stack_slot(live);
        ra.stack_slot(arg_only);
        ra.liveness.set_register(live, Register::R1);
        ra.liveness.set_register(arg_only, Register::R2);

        ra.alloc(live, &[]).expect("alloc live");
        ra.alloc(arg_only, &[]).expect("alloc arg_only");

        // 参数取用后已死亡：只释放绑定，不写回栈槽。
        assert!(ra.release_register_after_use(Register::R2).is_none());
        assert!(ra.reg_set.find(arg_only).is_none());
        // 取用后仍活跃：必须写回栈槽。
        match ra.release_register_after_use(Register::R1) {
            Some(Action::Spill { register, .. }) => assert_eq!(register, Register::R1),
            _ => panic!("expected a spill for the live value"),
        }
        assert!(ra.reg_set.find(live).is_none());
    }

    #[test]
    fn alloc_def_does_not_restore() {
        let mut ra = RegAlloc::new(&Register::general()[..4]);
        let v0 = MirValueId::new(0);
        ra.stack_slot(v0);
        let (_, actions) = ra.alloc(v0, &[]).expect("alloc v0");
        assert!(
            actions
                .iter()
                .any(|action| matches!(action, Action::Restore { .. }))
        );

        let v1 = MirValueId::new(1);
        ra.stack_slot(v1);
        let (_, actions) = ra.alloc_def(v1, &[]).expect("alloc_def v1");
        assert!(
            !actions
                .iter()
                .any(|action| matches!(action, Action::Restore { .. }))
        );
    }

    #[test]
    fn stack_slots_are_stable_and_dead_values_share_scratch() {
        // 未经过 arrange 的未知/死值只写不读，统一落在 scratch 槽；槽位分配稳定。
        let mut ra = RegAlloc::new(&Register::general()[..4]);
        let a = MirValueId::new(3);
        let b = MirValueId::new(7);
        assert_eq!(ra.stack_slot(a), 0);
        assert_eq!(ra.stack_slot(b), 0);
        assert_eq!(ra.stack_slot(a), 0);
        assert_eq!(ra.stack_size(), 1);
    }

    #[test]
    fn backup_list_excludes_the_return_register() {
        let mut ra = RegAlloc::new(&Register::general()[..4]);
        let v0 = MirValueId::new(0);
        let v1 = MirValueId::new(1);
        ra.stack_slot(v0);
        ra.stack_slot(v1);
        ra.liveness.set_register(v0, RETURN_REGISTER);
        ra.liveness.set_register(v1, Register::R1);
        ra.alloc(v0, &[]).expect("alloc v0");
        ra.alloc(v1, &[]).expect("alloc v1");

        let in_use = ra.in_use_registers();
        assert!(!in_use.contains(&RETURN_REGISTER));
        assert!(in_use.contains(&Register::R1));
    }

    #[test]
    fn empty_live_interval_never_overlaps() {
        let mut empty = LiveInterval::new(MirValueId::new(0));
        let empty_set: std::collections::BTreeSet<usize> = Default::default();
        empty.rebuild(&empty_set);
        assert!(empty.ranges.is_empty());
        assert_eq!(empty.start, usize::MAX);
        assert_eq!(empty.end, 0);

        let mut other = LiveInterval::new(MirValueId::new(1));
        other.rebuild(&[0, 1].into_iter().collect());
        assert!(!empty.overlaps(&other));
        assert!(!other.overlaps(&empty));
    }
}
