# evalit Cranelift AOT 草案分析

> **状态：草案（Draft），仅作架构评估，不绑定实现。** 用户已明确 AOT 暂不开工；当前只有 `src/compiler/mir/aot.rs` 的能力校验与接口占位。
> 更新（2026-12-21）：前端已收敛为单一 MIR（`ASTLower(MirBuilder) → MirModule → mir::ssa → verify/optimize`），AOT 预留入口在 `src/compiler/mir/aot.rs`（能力校验 + `AotBackend`/`CraneliftBackend` 占位）；下文提到 `SSA IR / IrUnit` 的部分对应现在唯一 IR `MirModule`。旧 MIR 迁移草案已归档到 `docs/archive/MIR-REFACTOR-DESIGN.md`。
> 目标：使用 Cranelift 将 evalit 脚本 AOT 编译为原生代码，配合 Rust 实现的薄 runtime，产出单个可执行文件
> 记录时间：2026-12-20

---

## 0. 结论摘要

**可以实现，技术上可行，而且 evalit 当前编译流水线前半段适合复用；但它不是简单替换 codegen，而是一次“新后端 + runtime 拆分 + ABI/GC 根模型设计”。**

- 只做“脚本打进单个 exe”不等于原生 AOT：把现有 `Module` 字节码嵌入 Rust binary 由 VM 解释执行，工程上容易得多，但不是 Cranelift 原生代码，性能与沙箱边界不变。
- 真正的 Cranelift AOT 建议从 **SSA IR** 直接降为 CLIF，**不要复用现有字节码 codegen/regalloc**；当前 `regalloc.rs` 的按活跃区间复用栈槽与 reg/stack 调用约定继续服务解释器后端，Cranelift 自己负责寄存器分配。
- 最大难点不是生成指令，而是：
  1. 原生栈/寄存器里的精确 GC 根追踪；
  2. Rust `Value` / `Object` / `Arc<str>` / generation-tagged `Gc` 的稳定 ABI 与所有权；
  3. `await`/任务调度在原生调用栈上的挂起语义；
  4. `error`/`assert`/`pcall` 的错误传播 ABI；
  5. 薄 runtime 从解释器/VM 中抽离；
  6. 宿主绑定与静态链接成单可执行文件的构建模型。
- 建议先做同步子集 AOT MVP：数值/布尔/控制流/函数调用 → runtime helper；GC 根用显式 frame slots/shadow stack；`await`/`spawn` 等异步能力后置，或暂时回退解释器。

---

## 1. 当前架构哪些能复用，哪些不能

### 1.1 可复用部分

当前编译流水线前半段：

```text
parse → 语义/类型检查 → AST lowering → IR/CFG(SSA) → ...
```

适合 AOT 的部分：

- `IrUnit` / `ControlFlowGraph` 的块参数 phi 可以映射到 Cranelift block arguments；
- `Jump` / `BrIf`、`Return`、`LoadArg`、`Call`、`MakeClosure` 等 IR 语义清晰；
- `MakeStruct` / `MakeEnum` / `MakeTable` / `IndexGet` / `PropertyGet` 等动态操作可以降为 runtime helper 调用；
- `verifier` 可以在 AOT lowering 前继续做 IR/CFG 校验；
- 现有 smoke/feature/correctness/performance 测试可以直接做 AOT 与解释器的差分测试。

### 1.2 不能直接复用/需要重新定位的部分

#### 现有 regalloc + reg/stack 字节码约定

`src/compiler/regalloc.rs` 与字节码调用约定（按 live interval 复用的栈槽、R0 返回、Rsp/Rbp、spill/restore）是为自定义 VM 后端设计的：

- 使用 Cranelift 时，寄存器分配由 Cranelift 完成；
- 把现有字节码或 regalloc 结果硬塞进 Cranelift，只会得到“解释器语义的 native 壳”，复杂且无优化收益。

合理分层：

```text
                 ┌→ 字节码 codegen → 解释器 VM（保留）
SSA IR / CFG ────┤
                 └→ Cranelift backend → native object（AOT 新增）
```

AOT 从 SSA IR 降为 CLIF；`regalloc.rs` 继续服务解释器。

#### 当前 runtime 与 VM 的耦合

当前 `src/runtime/` 中不少能力直接依赖 VM/解释器：

- `builtin.rs` / `stdlib.rs` 的 native 函数签名直接收 `&mut VM`；
- `HostObject` / `Environment` / `Object` / `Value` / `GC` 与 VM 状态混在一起；
- `spawn_task`、`TaskTable`、`State` 调度属于解释器执行模型；
- `bytecode::Module`、`Opcode`、`Constant` 等类型被 runtime error/value 间接依赖。

AOT 薄 runtime 需要先把执行引擎与运行时核心拆开：

```text
runtime_core
  - Value / RtValue
  - Heap / Gc / Trace
  - Object 类型与属性/索引/迭代协议
  - Environment / HostObject / native trampoline
  - 内建函数（type/tostring/table/string/math...）
  - 错误类型 / error value
  - RootScope / frame root slots

aot_runtime
  - runtime_core
  - 可选：同步错误边界
  - 可选：async scheduler（较重，默认不打包）

vm_runtime / interpreter
  - 现有 VM、bytecode、run_core/scheduler、TaskTable
```

否则所谓“薄 runtime”最终会把整个解释器一起静态链接进去。

---

## 2. 单可执行文件的目标构建形态

推荐链路：

```text
script.evalit
    │
    ├─ evalit compiler front-end → SSA IR
    │
    └─ Cranelift backend → script.o / .obj
                                  │
host Rust crate                  │
(runtime_core + bindings + main) ┤
                                  └─ 链接 → 单个可执行文件
```

实现要点：

- 使用 `cranelift-codegen` + `cranelift-frontend` 将 IR 降为 CLIF；
- 使用 `cranelift-object` 生成目标平台 object（ELF/COFF/Mach-O）；
- 通过 `cc`/系统链接器把 object 与 Rust 编写的薄 runtime、宿主代码链接；
- 生成代码只依赖一组 `extern "C"` runtime 符号；
- 最终 exe 包含：
  - 编译后的脚本 native code；
  - runtime_core（GC、Value、动态操作、内建函数、宿主回调）；
  - 用户 Rust `main` 与宿主注册逻辑；
  - 可选：嵌入源码/调试表，用于运行时错误行号与调用栈。

### 2.1 “单文件”的两种含义

1. **构建期 AOT（推荐形态）**：脚本固定，编译时生成 object 并链接进 exe。
2. **运行期加载任意脚本再编译**：需要动态代码内存映射，本质是 JIT 或自带原生编译器，不属于“静态单文件 AOT”。

### 2.2 宿主绑定约束

脚本调用的 Rust `HostObject`、native 函数、serde 类型等，单文件 exe 里必须包含对应 Rust 代码。因此 AOT 工具通常需要生成/链接宿主 harness，而不是任意 `.evalit` 脚本都套同一个空壳 exe。

---

## 3. 最大架构难点：GC 精确根

当前 GC 是精确 mark-sweep + `Gc` 句柄，`VMRoots` 追踪：

- 当前 `VM.state.data_stack[0..rsp]`
- `registers`
- `frames[].closure`
- Environment / global
- 挂起脚本任务的 `State`
- 主任务挂起栈 `suspended_main`
- `TaskTable` 中 Ready/Failed 值
- `RootStack`（宿主 `VM::root` 守卫）

解释器阶段值都在 `data_stack` / `registers` 中，GC 在固定指令安全点运行。

AOT 后值在：

- Cranelift 分配的机器寄存器；
- 原生 stack frame 局部区；
- C ABI 参数区。

Cranelift 不提供可直接依赖的完整 GC 栈映射机制。两种方案：

### 方案 A：显式 frame slots / shadow stack（推荐）

生成代码维护 runtime 可见的根帧：

- 每个 script frame 有一组受管理的值槽；
- 所有可能在 safepoint 后被 GC 引用的对象/字符串写入根帧槽；
- 函数入口/出口调用 runtime 的 `enter_frame` / `leave_frame` 或 root scope；
- GC 只遍历活跃帧链与挂起帧。

示意：

```text
script_main(ctx):
  frame = rt_enter_frame(ctx, slot_count)
  frame.slots[i] = ...
  ...
  rt_call_helper(ctx, frame, ...)
  ...
  rt_leave_frame(ctx, frame)
```

这也正好需要补上**作用域级 GC 辅助 `RootScope`**：目前仓库只有单值 `Root`（`VM::root`）RAII 守卫，没有作用域批量根管理。AOT 的脚本 frame slot 数组本质就是“有作用域生命周期的根表”。

优点：

- 不依赖平台栈映射；
- 保持精确 GC；
- 对挂起任务/异步帧同样适用；
- 热点整数/标量仍可留在寄存器，只把跨 safepoint 存活的值放槽。

缺点：

- 生成代码需要管理 slot 读写；
- root 生命周期分析必须严格，漏 root 会在 `VM::with_gc_stress(true)` 下暴露；
- 需要处理 `Arc<str>` 引用计数或改为 GC 管理字符串。

### 方案 B：保守扫描原生栈（不推荐）

问题：

- 会漏掉仅存在寄存器中的对象引用（除非保存寄存器集合）；
- 容易把非指针数据误判为指针；
- 与 generation-tagged `Gc` 句柄、`Arc` 字符串不兼容；
- 违背当前“精确 GC”契约。

---

## 4. Runtime ABI 与 Value 表示

当前 `Value` 是 Rust enum：

```rust
enum Value {
    Null, Bool(bool), Int(i64), Float(f64), Char(char),
    String(Arc<str>),
    Object(Gc<Object>),
    Promise(TaskId),
}
```

它不是 `#[repr(C)]`，也不是 `Copy`（`String` 含 `Arc`），`Gc` 是带 generation 位编码的 arena 句柄。**不能让 Cranelift 生成代码直接按 Rust enum 布局操作 `Value`。**

建议独立定义 C ABI：

```rust
#[repr(C)]
#[derive(Clone, Copy)]
pub struct RtValue {
    tag: u64,
    payload: u64,
}
```

### 路线 1：RtValue 是 Value 的稳定低层表示

- 整数/浮点/布尔/空值直接放 payload；
- 字符串/对象/闭包放 runtime 句柄；
- 动态操作通过 runtime helper：
  - `rt_add(ctx, a, b) -> RtResult`
  - `rt_index_get(ctx, obj, key) -> RtResult`
  - `rt_make_array/table/struct/enum`
  - `rt_make_closure(ctx, func_ptr, captures...)`
- 热点路径可内联简单判断（如 int 标签 + `add`），失败 fallback 到 `rt_add`；
- GC 只认识 runtime 句柄，生成代码在 safepoint 把存活 `RtValue` 放进 frame slots。

需要先解决 `Arc<str>` 的 clone/drop 与 GC 管理混合问题；可选项：

- 字符串改为 GC 管理/intern 字符串；
- 或所有所有权操作经 runtime helper，但生成代码槽位所有权管理较复杂，不推荐长期保留 `Arc` + GC 混合模型。

### 路线 2：生成代码只操作 runtime 槽位索引

- 所有脚本值放 runtime 管理的 frame slots，生成代码操作 slot index 或临时 scalar；
- 简单可靠，GC/所有权由 runtime 统一管理；
- 动态操作多一层间接，性能不如路线 1 的内联快路径。

建议：**先用路线 2 做 MVP 验证正确性与 GC 安全，再对热点数值运算演进到路线 1/混合模式。**

---

## 5. 错误传播与 `pcall`

当前脚本有 `error` / `assert` / `pcall`，AOT 后不能依赖 VM 的 Rust `Result` 自动冒泡。

不建议在 AOT 中直接搬长跳/SEH；更薄、更可移植的是**显式错误状态返回**：

```text
每个 script function 返回：
  RtCallResult { value: RtValue, error: RtValue }  // 或 tag + value
```

- helper 出错返回 error tag；
- 每次可能失败的调用后生成检查分支，错误沿函数返回传播；
- `pcall` 捕获该状态，转换为 `[false, error]`；
- 未来 `finally`/异常区域可再引入 IR 异常边 + landing block，并复用 `Module.eh_regions` 的 pc→native offset 重定位思路。

---

## 6. 护栏、安全与 AOT 边界

AOT 后生成代码直接运行循环，**不再经过 VM `run_core` 主循环**，当前三档护栏不会自动生效：

- `step_limit`：需在循环 backedge、函数调用点、分配点插入 runtime tick 检查；
- `timeout`：依赖插入的 safepoint 检查；
- `memory_limit`：分配走 runtime helper，可在 helper 内检查；
- 无限纯计算循环：必须有 backedge tick，否则无法中断。

需要明确产品选择：

- 性能优先/可信脚本：可关闭 step/time 插桩，或只保留粗粒度 checkpoint；
- 嵌入式不可信脚本：guard safepoint 必须作为 AOT lowering 的固定部分，频率可配置。

同时，AOT 生成了真实机器码，**沙箱边界从字节码验证器变为链接后的原生代码**。如果脚本来源不可信，AOT 不能算安全边界，只能限制脚本能调用的 runtime helpers 与宿主能力。

---

## 7. `async/await`、任务调度与 generator 的 AOT 约束

当前状态（2026-12-20）：

- `VM::run_core` 已改为基于 `poll_scheduler` 的协作调度器；
- 每个脚本任务拥有独立 `State`（data_stack/registers/frames/pc）；
- `spawn` 创建脚本任务，`await` 可等待脚本任务或宿主 promise；
- 宿主 pending future 通过 waker 由调度器轮询推进；
- 挂起任务上下文已纳入 GC trace。

即便如此，AOT 下挂起仍是难点：

- Cranelift 生成的 native 函数没有可直接保存/恢复的 Rust future 状态机；
- 普通 native 调用栈不能在 `await` 处直接挂起；
- 想保留 `await`/`spawn`，必须：
  - 把相关函数做 CPS / 状态机拆分（每个 `await` 切成 basic block，局部变量放入 runtime task frame）；
  - 或实现 stackful 上下文切换（ucontext/boost context/手写汇编），跨平台、GC 根、Rust runtime 交互都很重；
  - 或采用混合模式：同步热路径 AOT，含 `await`/`spawn` 的函数继续走解释器/VM。

建议 AOT MVP 先限定同步子集：

- 支持：函数、闭包、控制流、算术/比较、结构体/枚举/match、数组/Map/Table、字符串、内建/宿主调用、`pcall`；
- 暂不支持或 fallback：`await`、`spawn`、挂起任务；
- 后续若 AOT 异步，先把 IR 层 `Await` 改为显式 continuation/state-machine 形式再 lowering。

---

## 8. Cranelift 工程问题

### 8.1 工具链形态

- `cranelift-jit`：适合先做内存 JIT 原型，验证 IR→CLIF 语义、helper 调用与控制流；
- 最终 AOT 单文件：`cranelift-object` 生成 `.o/.obj`，再通过系统链接器/`cc` 链接 Rust runtime；
- 需要处理：
  - 目标 ISA（x86_64/aarch64）；
  - Windows MSVC COFF / Linux ELF / macOS Mach-O；
  - PIE/重定位；
  - C ABI 调用约定；
  - Rust 静态链接选项（Linux musl、Windows `+crt-static` 等）对“单文件”程度的影响；
  - 调试信息/符号前向兼容。

### 8.2 目标代码结构示意

```text
外层 Rust host main:
  evalit_rt::init()
  env = register_host_apis()
  rt = evalit_rt::Runtime::new(env)
  script_main(rt_ctx)
```

Cranelift 生成代码：

```text
script_main(ctx):
  rt_enter_frame(...)
  fast path int/bool 运算内联
  dynamic ops -> extern "C" rt_* helpers
  safepoint/backedge -> rt_tick(ctx)
  直接函数调用（编译期已知函数表）
  closure/native/host 调用 -> rt_call(ctx, ...)
  errors -> 返回错误状态
```

---

## 9. 分阶段落地路线

### Phase 0：AOT 可行性原型（不改架构）

- 用 `cranelift-jit` 试编译最小 IR 子集：
  - int/float/bool 常量、算术、比较、分支、直接函数调用；
  - 一个 `rt_add`/`rt_print_int` helper；
- 验证 SSA IR 块参数 → Cranelift block args；
- 建立 AOT 与解释器的差分测试雏形。

### Phase 1：抽取 runtime_core + 定义 AOT ABI

- 拆出 `runtime_core`（不依赖 parser/compiler/bytecode/VM）；
- 定义稳定的 `RtValue`/`RtContext`/`extern "C"` helper 表面；
- 补作用域根管理（`RootScope`/frame slot）并让 GC 测试覆盖；
- 确定字符串/对象所有权策略（GC 管理或边界 drop helper）。

### Phase 2：同步子集 AOT

- SSA IR → Cranelift CLIF；
- 数值/布尔/分支/循环/函数调用优先，复杂对象操作走 runtime helper；
- 生成 frame slots/root safepoint；
- 错误状态返回 + `pcall`；
- 用差分测试覆盖核心测试集；
- `cranelift-object` 生成 object，`cc` 链接 Rust host 成单 exe。

### Phase 3：完整同步语义

- 闭包、struct/enum/match、Table/Map/Array、内建/宿主对象；
- guard safepoint；
- 源码 span/错误栈；
- 性能基准对比解释器/VM。

### Phase 4：再决定 async/task AOT

- 不做 continuation/state machine 改造：AOT 只支持同步脚本，含 `await`/`spawn` 的脚本回退解释器；
- 要做：IR 层引入显式 continuation/state-machine lowering，再生成 CLIF；
- 不建议为了 AOT 做跨平台原生栈切换的 stackful coroutine。

---

## 10. 风险与开放问题

| 风险/问题 | 影响 | 建议 |
|---|---|---|
| 精确 GC 根遗漏 | GC stress 下崩溃/悬空 | 显式 frame slots + 严格生成代码规则 |
| `Arc<str>` 与 GC 所有权混合 | 泄漏或双重释放 | 长期建议字符串 GC 化；MVP 可用 runtime 槽位隔离 |
| `await`/`spawn` 无原生状态机 | 异步无法直接 AOT | 先同步子集，或 IR 级 CPS/state-machine 后置 |
| `pcall`/错误跨原生调用 | 传播复杂 | 显式错误状态返回，避免 SEH/长跳 |
| 护栏失效 | 无限循环不可中断 | backedge/call safepoint 插桩 |
| 单文件宿主绑定 | 无法给任意脚本套通用壳 | 生成宿主 harness，与 runtime 静态链接 |
| 跨平台 object/link | Windows/Linux/macOS 差异 | 先单平台原型，再扩 target |
| 运行时变“厚” | 没达到薄 runtime 目标 | 先拆 runtime_core，feature-gate async/VM |

---

## 11. 最终判断

- **可行，且单 exe 目标不是问题；真正工程量在 runtime 边界和 GC/挂起语义。**
- 如果目标是“把 evalit 脚本编译成高性能 native 单文件”：Cranelift + 薄 runtime 是合理路线，但必须接受：
  - 从 SSA IR 新建后端，不复用字节码/现有 regalloc；
  - 设计新的 `RtValue` ABI 与 GC 根栈；
  - 把 runtime 从解释器中拆出来；
  - 先限定同步子集，`await`/`spawn` 后置或 fallback。
- 如果目标是“尽快得到单个可执行文件”：把现有 `Module` 字节码和 VM 嵌入 Rust exe 更快，但并非 Cranelift AOT。
- 如果目标是“运行期动态加载并编译新脚本”：那是 JIT 而非 AOT，需要保留 Cranelift JIT 或解释器 fallback。

一句话：**AOT 可以做，Cranelift 能胜任代码生成；建议把它当作“新后端 + runtime_core 重构”，先做同步数值子集原型，把 GC 根和 ABI 定死，再逐步扩展完整语言，避免做成保留大量 VM 语义的混合体。**
