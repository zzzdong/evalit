//! 分块非移动精确 GC：移植自 biujs 核心实现。
//!
//! 设计要点：
//! - `Gc<T>` 为 Copy 句柄，生成计数编码在指针高 16 位（64 位平台），句柄保持 8 字节
//! - `Heap` 由若干 `Chunk` 组成，每个 Chunk 包含固定大小的 `Slot` 数组
//! - `Slot { state: Cell<SlotState>, generation: Cell<u16>, mark_epoch: Cell<u32>, cell: RefCell<Option<Box<Object>>> }`
//! - 分配显式接收 `&mut Heap`；释放完全由 `Heap::collect` 控制
//! - `Gc` 无 `Drop`、无引用计数，不得活过所属 `Heap`/`VM`
//! - 只有分配需要接触堆，`Gc::borrow` 直接解引用
//! - `Trace` 精确根协议：`VM` 实现 `Trace`，枚举 `data_stack`/`registers`/全局对象

use std::{
    cell::{Cell, RefCell},
    fmt,
    marker::PhantomData,
    mem,
    ptr::NonNull,
};

use crate::runtime::Object;

/// GC 句柄：指针低 48 位存地址，高 16 位存 generation（64 位平台）。
#[derive(Debug)]
pub struct Gc<T: ?Sized> {
    ptr: NonNull<Slot>,
    _marker: PhantomData<*const T>,
}

impl<T: ?Sized> Copy for Gc<T> {}

/// `Gc<T>` 可以跨线程移动。
///
/// # Safety 契约
///
/// 句柄指向的槽位属于某个 `Heap`，而 `Heap` **由 `VM` 独占**。因此：
///
/// - 移动一个 `Gc` 句柄本身不改变堆的状态，句柄仍然指向同一个槽位；
/// - 只要 `Heap` 不被两个线程同时访问，把句柄（以及持有它的 `Value` / `VM`）
///   整体移动到另一个线程是安全的——堆也跟着一起移动了；
/// - 句柄**不得**在 `VM` 被销毁后继续使用（这本来就是 `Gc` 的既有契约）。
///
/// 这条性质是「脚本引擎可以在 tokio 上跑」的前提：宿主 future 可能在另一个
/// 线程上完成，届时需要把结果 `Value` 送回持有堆的那一侧。
unsafe impl<T: ?Sized> Send for Gc<T> {}

// `Gc<T>` 故意不实现 `Sync`：它只是裸指针，`borrow`/`borrow_mut` 通过
// `RefCell` 访问槽位，而 `RefCell` 没有线程同步。VM 只需要把句柄（以及
// 持有它的 `Value`）跨线程**移动**，`Send` 已经足够；若未来要跨线程共享，
// 必须通过 `Arc<Mutex<..>>` 等显式同步封装，而不是让裸句柄变成 `Sync`。

impl<T: ?Sized> Clone for Gc<T> {
    fn clone(&self) -> Self {
        *self
    }
}

impl<T: ?Sized> PartialEq for Gc<T> {
    fn eq(&self, other: &Self) -> bool {
        let (ptr_a, _) = Self::untag_pointer(self.ptr);
        let (ptr_b, _) = Self::untag_pointer(other.ptr);
        ptr_a == ptr_b
    }
}

impl<T: ?Sized> Eq for Gc<T> {}

impl<T: ?Sized> std::hash::Hash for Gc<T> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        let (ptr, _) = Self::untag_pointer(self.ptr);
        ptr.hash(state);
    }
}

impl<T: ?Sized> PartialOrd for Gc<T> {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl<T: ?Sized> Ord for Gc<T> {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        let (ptr_a, _) = Self::untag_pointer(self.ptr);
        let (ptr_b, _) = Self::untag_pointer(other.ptr);
        ptr_a.cmp(&ptr_b)
    }
}

impl<T: ?Sized> Gc<T> {
    /// 比较两个 Gc 是否指向同一个槽位（用于 Value::PartialEq）。
    pub fn ptr_eq(a: &Gc<T>, b: &Gc<T>) -> bool {
        let (ptr_a, _) = Self::untag_pointer(a.ptr);
        let (ptr_b, _) = Self::untag_pointer(b.ptr);
        ptr_a == ptr_b
    }

    /// 获取底层 Slot 引用（包含 generation 校验）。
    fn slot(&self) -> &Slot {
        let (ptr, handle_gen) = Self::untag_pointer(self.ptr);
        let slot = unsafe { &*ptr.as_ptr() };
        debug_assert!(slot.state.get() != SlotState::Free, "Gc use after free");
        debug_assert_eq!(
            handle_gen,
            slot.generation.get(),
            "stale Gc: generation mismatch"
        );
        slot
    }

    /// 受控版本：供弱容器/ephemeron 使用，不 panic 而是返回 None。
    pub(crate) fn try_slot(&self) -> Option<&Slot> {
        let (ptr, handle_gen) = Self::untag_pointer(self.ptr);
        let slot = unsafe { &*ptr.as_ptr() };
        if slot.state.get() == SlotState::Free || handle_gen != slot.generation.get() {
            return None;
        }
        Some(slot)
    }

    /// 指针标记：将 generation 编码到高 16 位。
    #[cfg(target_pointer_width = "64")]
    fn tag_pointer(ptr: NonNull<Slot>, gen_val: u16) -> NonNull<Slot> {
        const ADDRESS_BITS: usize = 48;
        const ADDRESS_MASK: usize = (1 << ADDRESS_BITS) - 1;
        let raw = ptr.as_ptr();
        debug_assert_eq!(raw.addr() & !ADDRESS_MASK, 0);
        // 用 `map_addr` 保留 provenance：`as usize` 再转回指针会丢掉 provenance
        // （Miri 下成为 wildcard 指针，Stacked Borrows 会报 UB）。
        let tagged = raw.map_addr(|addr| addr | ((gen_val as usize) << ADDRESS_BITS));
        unsafe { NonNull::new_unchecked(tagged) }
    }

    /// 指针去标记：分离地址与 generation。
    #[cfg(target_pointer_width = "64")]
    fn untag_pointer(tagged: NonNull<Slot>) -> (NonNull<Slot>, u16) {
        const ADDRESS_BITS: usize = 48;
        const ADDRESS_MASK: usize = (1 << ADDRESS_BITS) - 1;
        let raw = tagged.as_ptr();
        let gen_val = (raw.addr() >> ADDRESS_BITS) as u16;
        let real = raw.map_addr(|addr| addr & ADDRESS_MASK);
        (unsafe { NonNull::new_unchecked(real) }, gen_val)
    }

    /// 32 位平台回退：不编码 generation（仅用于测试环境）。
    #[cfg(not(target_pointer_width = "64"))]
    fn tag_pointer(ptr: NonNull<Slot>, _gen: u16) -> NonNull<Slot> {
        ptr
    }

    #[cfg(not(target_pointer_width = "64"))]
    fn untag_pointer(tagged: NonNull<Slot>) -> (NonNull<Slot>, u16) {
        (tagged, 0)
    }
}

/// `Gc<Object>` 的专用方法。
impl Gc<Object> {
    /// 借用内部值（不可变）。
    pub fn borrow(&self) -> std::cell::Ref<'_, Object> {
        let borrowed: std::cell::Ref<'_, Option<Box<Object>>> = self.slot().cell.borrow();
        std::cell::Ref::map(borrowed, |boxed| {
            boxed.as_deref().expect("live slot has object")
        })
    }

    /// 借用内部值（可变）。
    pub fn borrow_mut(&self) -> std::cell::RefMut<'_, Object> {
        let borrowed: std::cell::RefMut<'_, Option<Box<Object>>> = self.slot().cell.borrow_mut();
        std::cell::RefMut::map(borrowed, |boxed| {
            boxed.as_deref_mut().expect("live slot has object")
        })
    }

    /// 仅在对象仍存活时借用；用于内存计费等只读遍历（不 panic）。
    pub(crate) fn try_borrow_live(&self) -> Option<std::cell::Ref<'_, Object>> {
        let slot = self.try_slot()?;
        if !slot.is_live() {
            return None;
        }
        let borrowed = slot.cell.try_borrow().ok()?;
        if borrowed.is_none() {
            return None;
        }
        Some(std::cell::Ref::map(borrowed, |boxed| {
            boxed.as_deref().expect("live slot has object")
        }))
    }
}

/// Slot 状态机：标记阶段不修改 `state`，改用 `Slot::mark_epoch` 与 `Heap::mark_epoch`
/// 比较，避免 trace 中途 panic 留下永久的 `Marked` 槽位。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum SlotState {
    Free,
    Live,
}

/// 堆槽位：存储对象、状态、generation、最近标记 epoch。
#[derive(Debug)]
pub(crate) struct Slot {
    state: Cell<SlotState>,
    generation: Cell<u16>,
    /// 最近一次标记该槽位的 GC epoch（`Heap::mark_epoch`）；每轮 GC 递增，
    /// 旧标记自动失效。放在独立的 `Cell` 而不是 `SlotState::Marked`，保证
    /// 标记阶段只写这个字段，panic 展开不会破坏槽位状态机。
    mark_epoch: Cell<u32>,
    /// 只有存活槽位持有对象；`None` 避免每个新 chunk 预分配 4096 个占位对象。
    cell: RefCell<Option<Box<Object>>>,
}

/// 每个存活对象占用一个 `Slot`；内存计费把它计入对象自身成本。
pub(crate) const SLOT_BYTES: usize = std::mem::size_of::<Slot>();

impl Slot {
    /// 复用已存在的槽位：只通过共享引用 + 内部可变性写入。
    ///
    /// `generation` 必须由分配方从旧槽位的 generation 递增得到，不能在复用时清零，
    /// 否则陈旧 `Gc` 会与重新分配的槽位混淆。
    ///
    /// 不能在 `slots[idx]` 上取 `&mut Slot`：`Gc` 句柄是直接指向槽位的裸指针，
    /// 一旦对槽位数组（或其元素）做唯一借用，Stacked Borrows 会让已发出的
    /// 句柄失效，之后即使句柄仍指向存活对象也会被 Miri 判为 UB。
    fn reuse(&self, obj: Object, generation: u16) {
        self.state.set(SlotState::Live);
        self.generation.set(generation);
        *self.cell.borrow_mut() = Some(Box::new(obj));
    }

    fn is_live(&self) -> bool {
        self.state.get() == SlotState::Live
    }
}

/// 堆分块：每个 Chunk 固定容量，内含 free list。
const CHUNK_CAPACITY: usize = 4096;

struct Chunk {
    slots: Box<[Slot; CHUNK_CAPACITY]>,
    free_list: Vec<usize>, // slot indices within this chunk
    allocated: usize,
}

impl Chunk {
    fn new() -> Self {
        let mut slots: Vec<Slot> = Vec::with_capacity(CHUNK_CAPACITY);
        // 空槽位不预分配对象（惰性）——新 chunk 只初始化 4096 个空 RefCell。
        for _ in 0..CHUNK_CAPACITY {
            slots.push(Slot {
                state: Cell::new(SlotState::Free),
                generation: Cell::new(0),
                mark_epoch: Cell::new(0),
                cell: RefCell::new(None),
            });
        }
        let slots = slots.into_boxed_slice().try_into().unwrap();
        let free_list = (0..CHUNK_CAPACITY).rev().collect();
        Self {
            slots,
            free_list,
            allocated: 0,
        }
    }

    /// 分配槽位并返回 `(槽指针, 本次 generation)`。
    /// 每次分配（含复用）都递增 generation，使旧句柄在复用后仍然可识别。
    fn allocate(&mut self, obj: Object) -> Option<(NonNull<Slot>, u16)> {
        let idx = self.free_list.pop()?;
        // 只拿共享引用：槽位内的可变状态全部由 `Cell`/`RefCell` 提供。
        let slot = &self.slots[idx];
        let generation = slot.generation.get().wrapping_add(1);
        slot.reuse(obj, generation);
        self.allocated += 1;
        Some((NonNull::from(slot), generation))
    }

    fn is_full(&self) -> bool {
        self.free_list.is_empty()
    }
}

/// 堆的原始统计（不含从 VM 根可达 payload 的近似计费）。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct HeapStats {
    /// 当前存活对象数（chunk 中 Live 槽位）。
    pub live_objects: usize,
    /// 已分配的槽位字节数（`live_objects * size_of::<Object>()`，GC 后更新）。
    pub slot_bytes: usize,
    /// 下次触发 GC 的阈值。
    pub next_collect_threshold: usize,
    /// 阈值下限。
    pub min_collect_threshold: usize,
    /// 累计 GC 次数。
    pub collections: u64,
    /// 累计分配次数。
    pub allocations: u64,
    /// 当前 chunk 数。
    pub chunks: usize,
}

/// 堆：管理多个 Chunk，提供分配与标记清除。
pub struct Heap {
    /// 每个 Chunk 单独放在 `Box` 里，保持 Chunk 自身地址稳定。
    ///
    /// 不能直接用 `Vec<Chunk>`：`Vec` 扩容会移动已有 `Chunk`（连同其中的
    /// `slots: Box<[Slot; N]>` 字段），在 Stacked Borrows 下这次移动会把槽位数组的
    /// tag 以 Unique 重新标记，使已发出的 `Gc` 句柄（包括存活对象）失效。
    /// 外层 `Box<Chunk>` 移动的只是指针，槽位数组本身不再移动。
    #[allow(clippy::vec_box)] // 见上：必须固定 Chunk 地址，避免 Vec 扩容移动 slots Box
    chunks: Vec<Box<Chunk>>,
    worklist: Vec<Gc<Object>>,
    /// 当前标记 epoch；每轮 `collect` 递增，用于判断槽位是否在本轮可达。
    /// 从 0 开始，递增到 0 时回绕：先把所有槽位的 `mark_epoch` 清零再从 1 开始。
    mark_epoch: u32,
    bytes_allocated: usize,
    next_gc_threshold: usize,
    /// 分配越过阈值后置位的 GC 请求；由 VM 在安全点检查并回收。
    ///
    /// 不在 `alloc` 内直接回收：分配点可能正持有只在 Rust 局部变量里的
    /// `Value`（例如 `MakeEnum` 刚从数据栈弹出的字段），此时 GC 会误回收。
    /// `alloc` 只做“根据堆字节决定是否需要 GC”的置位，实际回收到安全点再做。
    gc_pending: bool,
    /// GC 触发阈值的下限。默认 1MB；设置内存护栏时会调低，让垃圾对象
    /// 在触及上限前就被回收，避免「反复分配垃圾」绕过 live-bytes 检查。
    min_collect_threshold: usize,
    /// 当前存活对象数（GC 后更新；分配后由 stats 重新统计 chunk）。
    live_objects: usize,
    collections: u64,
    allocations: u64,
}

impl Default for Heap {
    fn default() -> Self {
        Self::new()
    }
}

impl std::fmt::Debug for Heap {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Heap")
            .field("chunks", &self.chunks.len())
            .field("bytes_allocated", &self.bytes_allocated)
            .field("next_gc_threshold", &self.next_gc_threshold)
            .finish()
    }
}

impl Heap {
    pub fn new() -> Self {
        let mut heap = Self {
            chunks: Vec::new(),
            worklist: Vec::new(),
            mark_epoch: 0,
            bytes_allocated: 0,
            next_gc_threshold: 1024 * 1024, // 1MB 初始阈值
            gc_pending: false,
            min_collect_threshold: 1024 * 1024,
            live_objects: 0,
            collections: 0,
            allocations: 0,
        };
        heap.chunks.push(Box::new(Chunk::new()));
        heap
    }

    /// 分配新对象，返回 Gc 句柄。
    pub fn alloc(&mut self, obj: Object) -> Gc<Object> {
        let chunk_idx = self.chunks.iter().position(|c| !c.is_full());
        let (ptr, generation) = match chunk_idx {
            Some(idx) => {
                let chunk = &mut self.chunks[idx];
                chunk.allocate(obj).expect("chunk has space")
            }
            None => {
                // 先在独立的 `Box<Chunk>` 里分配，再把它挂到 `chunks`；槽位数组随
                // 外层 Box 固定在堆上，不会因 `Vec` 扩容被移动（见 `Heap::chunks`）。
                let mut chunk = Box::new(Chunk::new());
                let allocated = chunk.allocate(obj).expect("new chunk must have space");
                self.chunks.push(chunk);
                allocated
            }
        };
        self.bytes_allocated += mem::size_of::<Object>();
        self.live_objects += 1;
        self.allocations += 1;
        // 分配时按堆字节决定是否请求 GC；实际回收延后到 VM 安全点，
        // 避免在分配器内部对尚未入根的临时值做回收。
        if self.bytes_allocated >= self.next_gc_threshold {
            self.gc_pending = true;
        }
        Gc {
            ptr: Gc::<Object>::tag_pointer(ptr, generation),
            _marker: PhantomData,
        }
    }

    /// 当前是否有待处理的 GC 请求（分配越过阈值时置位；安全点消费）。
    pub fn should_collect(&self) -> bool {
        self.gc_pending
    }

    /// 返回已分配的字节数（用于内存护栏）。
    pub fn bytes_allocated(&self) -> usize {
        self.bytes_allocated
    }

    /// 是否有存活槽位正被可变借用（`RefCell::borrow_mut`，例如宿主读改写宿主
    /// 可见对象时）。GC 需要共享借用每个对象展开子引用；若此时强行回收会 panic
    /// 并在堆里留下半标记状态，因此预先检测并放弃本次回收。
    fn any_live_slot_borrowed(&self) -> bool {
        self.chunks.iter().any(|chunk| {
            chunk
                .slots
                .iter()
                .any(|slot| slot.state.get() != SlotState::Free && slot.cell.try_borrow().is_err())
        })
    }

    /// 执行标记-清除 GC。
    ///
    /// 若宿主正持有某个存活对象的可变借用，本次回收直接延后（保持
    /// `gc_pending`），不修改任何槽位状态；借用释放后的下一个安全点会重试。
    ///
    /// 标记使用独立的 epoch（`Slot::mark_epoch == Heap::mark_epoch`）而不是把
    /// `SlotState` 改成 `Marked`：若 `Trace` 实现在标记/清除阶段 panic，展开后
    /// 所有旧标记都不属于下一轮 epoch；panic guard 清理 worklist、保持
    /// `gc_pending` 并按槽位实际状态重算字节计数，heap 仍保持一致，下一安全点重试。
    pub fn collect(&mut self, roots: &mut impl Trace) {
        if self.any_live_slot_borrowed() {
            self.gc_pending = true;
            return;
        }

        let epoch = self.begin_mark_epoch();
        let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            self.mark_and_sweep(roots, epoch);
        }));
        if let Err(payload) = result {
            self.worklist.clear();
            self.gc_pending = true;
            self.recount_after_aborted_collect();
            std::panic::resume_unwind(payload);
        }
    }

    /// 开始新一轮标记：epoch 递增，回绕到 0 时重置所有槽位标记后从 1 开始。
    fn begin_mark_epoch(&mut self) -> u32 {
        let next = self.mark_epoch.wrapping_add(1);
        if next == 0 {
            for chunk in &self.chunks {
                for slot in chunk.slots.iter() {
                    slot.mark_epoch.set(0);
                }
            }
            self.mark_epoch = 1;
        } else {
            self.mark_epoch = next;
        }
        self.mark_epoch
    }

    fn mark_and_sweep(&mut self, roots: &mut impl Trace, epoch: u32) {
        // 1. 标记阶段
        self.worklist.clear();
        roots.trace(&mut self.worklist);

        // `Trace for Gc` 只负责入队；这里弹出一个就标记一个，再展开它的字段。
        // 这样环和共享引用都不会造成递归，也不会把尚未标记的节点重复展开。
        while let Some(gc) = self.worklist.pop() {
            if let Some(slot) = gc.try_slot()
                && slot.is_live()
                && slot.mark_epoch.get() != epoch
            {
                slot.mark_epoch.set(epoch);
                // 此处只借用当前对象的 cell；子引用只会被推入 worklist，
                // 不会在这里借它们的 cell，因此不存在嵌套借用冲突。
                if let Ok(borrowed) = slot.cell.try_borrow()
                    && let Some(object) = borrowed.as_deref()
                {
                    object.trace(&mut self.worklist);
                }
            }
        }

        // 2. 清除阶段
        let mut live_bytes = 0;
        for chunk in &mut self.chunks {
            // 只用共享引用遍历槽位；写槽位走 `Cell`/`RefCell`，避免唯一借用
            // 让已发出的 `Gc` 句柄在 Stacked Borrows 下失效（见 `Slot::reuse`）。
            for (idx, slot) in chunk.slots.iter().enumerate() {
                if slot.state.get() != SlotState::Live {
                    continue;
                }
                if slot.mark_epoch.get() == epoch {
                    live_bytes += mem::size_of::<Object>();
                } else {
                    // 未被标记：释放
                    slot.state.set(SlotState::Free);
                    slot.generation.set(slot.generation.get().wrapping_add(1));
                    if let Ok(mut cell) = slot.cell.try_borrow_mut() {
                        *cell = None;
                    }
                    chunk.free_list.push(idx);
                    chunk.allocated -= 1;
                }
            }
        }

        self.bytes_allocated = live_bytes;
        self.live_objects = live_bytes / mem::size_of::<Object>();
        self.collections += 1;
        // 动态调整下次触发阈值：2x 存活字节，最小 min_collect_threshold（默认 1MB）
        self.next_gc_threshold = (live_bytes * 2).max(self.min_collect_threshold);
        self.gc_pending = false;
    }

    /// 回收中途 panic 后的兜底：按槽位实际状态重算字节/对象计数。
    fn recount_after_aborted_collect(&mut self) {
        // 清除阶段只做 Cell/RefCell 写入（失败也不会 panic），因此通常不会有
        // 半清除槽位；这里仍按实际存活槽位重算，避免计数与槽位不一致。
        let mut live = 0usize;
        for chunk in &self.chunks {
            for slot in chunk.slots.iter() {
                if slot.state.get() == SlotState::Live {
                    live += 1;
                }
            }
        }
        self.bytes_allocated = live * mem::size_of::<Object>();
        self.live_objects = live;
    }

    /// 调整 GC 触发阈值下限（内存护栏用）；阈值高于该下限时同步调低，
    /// 否则低内存限制下垃圾会在触发 GC 前堆积到默认 1MB 阈值。
    pub fn set_min_collect_threshold(&mut self, bytes: usize) {
        self.min_collect_threshold = bytes.max(4096);
        if self.next_gc_threshold > self.min_collect_threshold {
            self.next_gc_threshold = self.min_collect_threshold;
        }
        self.gc_pending = self.bytes_allocated >= self.next_gc_threshold;
    }

    /// 显式配置 GC 触发阈值（`Limits::gc_threshold_bytes` / `VM::with_gc_threshold`）：
    /// 同时设置下限并把下一次阈值立即调到该值（可低于默认的 1MB）。
    pub fn set_gc_threshold(&mut self, bytes: usize) {
        let threshold = bytes.max(4096);
        self.min_collect_threshold = threshold;
        self.next_gc_threshold = threshold;
        self.gc_pending = self.bytes_allocated >= self.next_gc_threshold;
    }

    /// 恢复默认 GC 阈值（`VM::with_limits(Limits::new())` 全量替换语义）。
    pub fn reset_collect_threshold(&mut self) {
        const DEFAULT_THRESHOLD: usize = 1024 * 1024;
        self.min_collect_threshold = DEFAULT_THRESHOLD;
        self.next_gc_threshold = DEFAULT_THRESHOLD;
        self.gc_pending = self.bytes_allocated >= self.next_gc_threshold;
    }

    /// 当前堆统计；存活对象数由 chunk 槽位实时统计，避免只依赖 GC 后的缓存。
    pub fn stats(&self) -> HeapStats {
        let live_objects = self
            .chunks
            .iter()
            .map(|chunk| chunk.slots.iter().filter(|slot| slot.is_live()).count())
            .sum();
        HeapStats {
            live_objects,
            slot_bytes: live_objects * mem::size_of::<Object>(),
            next_collect_threshold: self.next_gc_threshold,
            min_collect_threshold: self.min_collect_threshold,
            collections: self.collections,
            allocations: self.allocations,
            chunks: self.chunks.len(),
        }
    }
}

/// Trace trait：精确根枚举协议。
pub trait Trace {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>);
}

impl Trace for Gc<Object> {
    /// 只把句柄放进 worklist，绝不在这里递归访问其他对象。
    /// 真正的字段展开由 `Heap::collect` 在标记该句柄时完成。
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        if let Some(slot) = self.try_slot()
            && slot.is_live()
        {
            worklist.push(*self);
        }
    }
}

/// 为 Option<Gc<Object>> 实现 Trace
impl Trace for Option<Gc<Object>> {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        if let Some(gc) = self {
            gc.trace(worklist);
        }
    }
}

/// 为 Vec<Gc<Object>> 实现 Trace
impl Trace for Vec<Gc<Object>> {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        for gc in self {
            gc.trace(worklist);
        }
    }
}

/// 为数组实现 Trace（固定大小）
impl<T: Trace> Trace for [T] {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        for item in self {
            item.trace(worklist);
        }
    }
}

impl<T> fmt::Display for Gc<T>
where
    T: fmt::Debug,
{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.try_slot() {
            Some(slot) => match slot.cell.borrow().as_deref() {
                Some(object) => write!(f, "Gc({object:?})"),
                None => write!(f, "Gc(<freed>)"),
            },
            None => write!(f, "Gc(<freed>)"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::runtime::{Object, Value};

    struct EmptyRoots;
    impl Trace for EmptyRoots {
        fn trace(&self, _worklist: &mut Vec<Gc<Object>>) {}
    }

    struct Roots {
        root: Gc<Object>,
    }
    impl Trace for Roots {
        fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
            self.root.trace(worklist);
        }
    }

    fn new_array(heap: &mut Heap) -> Gc<Object> {
        heap.alloc(Object::Array(Default::default()))
    }

    fn push_array_item(array: Gc<Object>, value: Value) {
        let mut borrowed = array.borrow_mut();
        let Object::Array(items) = &mut *borrowed else {
            panic!("expected array object");
        };
        items.push(value);
    }

    #[test]
    fn gc_basic_alloc_and_collect() {
        let mut heap = Heap::new();
        let obj = heap.alloc(Object::Ordinary(Default::default()));

        // 手动触发 GC（模拟根为空）
        heap.collect(&mut EmptyRoots);
        // 对象无根引用，应被回收
        assert!(obj.try_slot().is_none());
    }

    #[test]
    fn gc_keeps_reachable() {
        let mut heap = Heap::new();
        let child = new_array(&mut heap);
        let parent = new_array(&mut heap);
        push_array_item(parent, Value::Object(child));

        heap.collect(&mut Roots { root: parent });
        // parent 可达，child 由 parent 持有，也必须存活。
        assert!(parent.try_slot().is_some());
        assert!(child.try_slot().is_some());
        assert_eq!(parent.borrow().type_name(), "array");
    }

    #[test]
    fn gc_marks_cycles_without_recursing() {
        let mut heap = Heap::new();
        let a = new_array(&mut heap);
        let b = new_array(&mut heap);
        push_array_item(a, Value::Object(b));
        push_array_item(b, Value::Object(a));

        // 从 a 出发的两个对象构成环；标记必须终止且两个对象都存活。
        heap.collect(&mut Roots { root: a });
        assert!(a.try_slot().is_some());
        assert!(b.try_slot().is_some());

        // 没有根时整个环都必须被回收。
        heap.collect(&mut EmptyRoots);
        assert!(a.try_slot().is_none());
        assert!(b.try_slot().is_none());
    }

    #[test]
    fn gc_reused_slot_invalidates_stale_handle() {
        let mut heap = Heap::new();
        let stale = heap.alloc(Object::Ordinary(Default::default()));

        heap.collect(&mut EmptyRoots);
        assert!(stale.try_slot().is_none());

        let fresh = heap.alloc(Object::Ordinary(Default::default()));
        // 回收后的槽位被复用；generation 必须已经变化，旧句柄不得重新生效。
        assert!(Gc::ptr_eq(&stale, &fresh));
        assert!(fresh.try_slot().is_some());
        assert!(stale.try_slot().is_none());
    }

    struct TwoRoots {
        a: Gc<Object>,
        b: Gc<Object>,
    }
    impl Trace for TwoRoots {
        fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
            self.a.trace(worklist);
            self.b.trace(worklist);
        }
    }

    #[test]
    fn gc_handles_survive_chunk_growth_and_collect() {
        let mut heap = Heap::new();
        let first = heap.alloc(Object::Ordinary(Default::default()));
        // 强制下一个对象进入新 chunk（清空当前 chunk 的 free list）；同时触发
        // `chunks` Vec 重新分配，验证已有句柄不会因新增 chunk 而失效。
        heap.chunks[0].free_list.clear();
        let second = heap.alloc(Object::Ordinary(Default::default()));
        assert_eq!(heap.chunks.len(), 2);
        // 再在第一个 chunk 分配一个对象，使两个 chunk 都有句柄。
        heap.chunks[0].free_list.push(1);
        let third = heap.alloc(Object::Ordinary(Default::default()));
        assert!(first.try_slot().is_some());
        assert!(second.try_slot().is_some());
        assert!(third.try_slot().is_some());

        // 只保留 first（chunk 0）与 second（chunk 1）为根；third 是垃圾。
        heap.collect(&mut TwoRoots {
            a: first,
            b: second,
        });
        assert!(first.try_slot().is_some());
        assert!(second.try_slot().is_some());
        assert!(third.try_slot().is_none());

        // 复用 third 的槽位；旧句柄保持失效，存活句柄仍然有效。
        let stale = third;
        let fresh = heap.alloc(Object::Ordinary(Default::default()));
        assert!(fresh.try_slot().is_some());
        assert!(stale.try_slot().is_none());
        assert!(first.try_slot().is_some());
        assert!(second.try_slot().is_some());
    }

    #[test]
    fn gc_pending_is_latched_by_allocation_and_cleared_by_collect() {
        let mut heap = Heap::new();
        heap.set_gc_threshold(4096);
        assert!(!heap.should_collect(), "fresh heap must not request GC");

        let mut objects = Vec::new();
        while !heap.should_collect() {
            objects.push(heap.alloc(Object::Ordinary(Default::default())));
            assert!(
                objects.len() < 4096,
                "allocation must eventually cross the configured threshold"
            );
        }
        assert!(heap.bytes_allocated() >= 4096);
        assert!(heap.should_collect());

        // collect 清掉 pending，并按存活量重算阈值；空根下存活为 0，阈值回落到 min。
        heap.collect(&mut EmptyRoots);
        assert!(
            !heap.should_collect(),
            "collect must clear the pending request"
        );
        assert_eq!(heap.bytes_allocated(), 0);
        assert!(objects.iter().all(|obj| obj.try_slot().is_none()));

        // 再次越过阈值会重新置位（分配驱动，不依赖循环/指令轮询）。
        objects.clear();
        while !heap.should_collect() {
            objects.push(heap.alloc(Object::Ordinary(Default::default())));
            assert!(objects.len() < 4096);
        }
        assert!(heap.should_collect());

        // 用户改高阈值后，尚未处理的请求应被撤销（按当前阈值重新判断）。
        heap.set_gc_threshold(1024 * 1024);
        assert!(!heap.should_collect());
    }

    #[test]
    fn gc_bytes_accounting_is_consistent() {
        let mut heap = Heap::new();
        let obj = heap.alloc(Object::Ordinary(Default::default()));
        assert_eq!(heap.bytes_allocated(), mem::size_of::<Object>());

        heap.collect(&mut Roots { root: obj });
        assert_eq!(heap.bytes_allocated(), mem::size_of::<Object>());

        heap.collect(&mut EmptyRoots);
        assert_eq!(heap.bytes_allocated(), 0);
    }

    struct PanicOnFirstTrace {
        root: Gc<Object>,
        panicked: std::cell::Cell<bool>,
    }

    impl Trace for PanicOnFirstTrace {
        fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
            if !self.panicked.replace(true) {
                panic!("simulated trace failure");
            }
            self.root.trace(worklist);
        }
    }

    #[test]
    fn gc_panic_during_trace_keeps_heap_consistent() {
        let mut heap = Heap::new();
        let live = new_array(&mut heap);
        let garbage = new_array(&mut heap);
        let mut roots = PanicOnFirstTrace {
            root: live,
            panicked: std::cell::Cell::new(false),
        };
        let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            heap.collect(&mut roots);
        }));
        assert!(result.is_err());
        // panic 后保持 GC 请求、不留下半标记槽位：对象尚未清除，计数重新对齐。
        assert!(heap.should_collect());
        assert!(live.try_slot().is_some());
        assert!(garbage.try_slot().is_some());
        assert_eq!(heap.bytes_allocated(), 2 * mem::size_of::<Object>());

        // 下一轮 epoch 递增，旧标记自动失效，垃圾正常回收。
        heap.collect(&mut roots);
        assert!(live.try_slot().is_some());
        assert!(garbage.try_slot().is_none());
        assert!(!heap.should_collect());
        assert_eq!(heap.bytes_allocated(), mem::size_of::<Object>());
    }

    #[test]
    fn gc_mark_epoch_wraps_without_losing_roots() {
        let mut heap = Heap::new();
        let live = new_array(&mut heap);
        let garbage = new_array(&mut heap);
        heap.mark_epoch = u32::MAX;
        heap.collect(&mut Roots { root: live });
        assert!(live.try_slot().is_some());
        assert!(garbage.try_slot().is_none());
        heap.collect(&mut Roots { root: live });
        assert!(live.try_slot().is_some());
    }
}
