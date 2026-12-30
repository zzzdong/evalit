# evalit 当前工作看板

> 本文件只记录**当前状态与开放项**。已完成的历史实施记录见 `docs/archive/`
> （`ARCH-REFACTOR-FROM-BIUJS.md`、`CODE-REVIEW.md`、`MIR-REFACTOR-DESIGN.md`）。
> 架构与约定以根目录 `AGENTS.md` 为准，测试体系见 `docs/TESTING.md`，GC 见 `docs/GC-DESIGN.md`。

## 已完成（里程碑）

| 里程碑 | 时间 | 产出 |
|---|---|---|
| 值表示与 GC 重构 | 2026-12-15 | `Value` 枚举直存、`Object` 具体枚举、`Gc<T>` 分块非移动堆、单数据栈 + 显式帧 |
| 零名字分派 + 字节码验证器 | 2026-12-15 | 方法名编译期解析为 `BuiltinMethod` id、`mir::verify_mir` + `verifier::verify` |
| 异步与 Rust 集成 | 2026-12-15 | `run`/`run_async` 共用核心循环、`Script`、`serde` 桥接、`HostObject`、网关示例 |
| 正确性修复 WP-A~WP-G | 2026-12-15 | GC 迭代标记、确定性编译、闭包捕获、求值顺序、验证器补漏 |
| 三档护栏 + 基线比较 | 2026-12-15 | step/timeout/memory、`artifact.jsonl` + `compare_artifacts.py` |
| 单一 MIR 主线（rev2） | 2026-12-21 | 删除 HIR/SSA 旧 IR 与桥接，`MirBuilder` 直构 MIR，Cranelift 只留接口占位 |
| 标准库扩充 | 2026-12-21 | 数值/字符串/数组/映射方法、全局函数、`json_parse` / `json_stringify` |
| 工程配置 | 2026-12-21 | `serde` 默认开启、`Cargo.lock` 纳入版本控制、`criterion 0.8` |
| P0-A/B 值所有权 + async 重构 | 2026-12-21 | `OwnedValue` host 边界、`Thrown(OwnedValue)`、HostAwaitable + Resolver、单状态 `poll_run`、删除 Promise/TaskTable/`spawn` |
| P0-D/E/G 部分修复 | 2026-12-21 | 编译/运行 panic 加固、编译输入上限、`Script` 错误透传、`CompileError` 访问器、回调重入深度上限 |
| P0 + P1 收尾（P1-A~G） | 2026-12-21 | GC 精确活跃槽 + 观测/阈值、源码位置与调用栈、`Session`、寄存器调用约定修复、复合赋值/切片/类型检查一致性、`pcall`/数组回调改为 VM 帧+续体 |
| P1-H 工程收尾 | 2026-12-21 | MSRV 1.88 + CI `msrv`/`nightly-advisory`（Miri/ASan）、cargo-fuzz 目标、确定性 fuzz-lite、基准拆 `compile/startup/steady/gc/host`、文档与基线刷新 |
| 运行性能优化（P0/P1 + 寄存器 ABI） | 2026-12-21 | 定义操作数 `alloc_def` + 自拷贝 Mov 消除 + verifier `Len` 修复；主循环护栏局部计数；调用点 live-after 备份/死实参不再落槽；`Arc<str>` 常量共享；MIR 复制传播 + 块参数 live-out 活跃区间修复；宿主调用小实参缓冲；寄存器文件扩到 32 个并改用 R1..R8 寄存器传参（>8 溢出栈）+ callable R0；移除 AOT/Cranelift 占位（项目定位嵌入式脚本引擎） |
| P2 环境槽位 + Any 收紧 + 封闭 struct 布局 | 2026-12-22 | 环境变量改为编译期槽位并预物化/缓存原生函数；`Type::Null` 独立、运行期禁止 Any 隐式数值/字符串转换、具体 struct 字段拒绝任意 Any；脚本 struct 封闭字段 + 固定布局 + `FieldGet/FieldSet` 槽位（layout 运行期守卫、宿主同名 struct 布局匹配、pattern 字段槽） |
| Miri/Stacked Borrows GC 修复 | 2026-12-22 | `Gc` 指针标记改用 `addr()`/`map_addr` 保留 provenance；槽位分配/GC 只经共享 `&Slot` + `Cell`/`RefCell`；`Heap.chunks` 改为 `Vec<Box<Chunk>>` 固定槽位地址；新增多 chunk 回归；本地 Miri 全 lib 与 ASan `gc_roots` 通过 |
| await-only yield（移除 `PollBudget`） | 2026-12-22 | 删除 `PollBudget`/每指令预算检查/预算 self-wake；`VM::poll_run(cx)` 与 `Session::poll(cx)` 仅在等待未完成 host awaitable 时 `Pending`，无 await 的 CPU 脚本一次 poll 跑完；CPU 密集脚本改由 `run_blocking` + `spawn_blocking` 或 VM `with_timeout`/`with_step_limit` 控制；预算测试改为 await-only 回归 |
| GC 操作点优化（分配驱动 + 安全点） | 2026-12-22 | `Heap::alloc` 越过阈值只置 `gc_pending`；主循环正常路径不再每指令查 GC 阈值；基本块/循环回边、分配指令结果入根、调用/续体、`Await`、1024 步检查点作为安全点；`gc_stress` 用 const 泛型保留每指令慢路径；新增 pending/直线分配/回边测试，lib 176、system 129、总数 573 |
| 全项目审查修复与重构（2026-12-29/30） | 2026-12-30 | 修复切片/内建缺参 panic、并行复制与 `BrIf` 双分支写槽、`StoreEnv`、闭包捕获调用、`Root::value()` 移除、serde/JSON 环与深度、验证器栈窗口、SSA 必定义；类型检查补口/重复声明诊断/or-pattern 预算；统一 MIR 操作数/CFG 遍历、删除死代码；GC 惰性槽 + 独立 mark epoch/panic guard；MIR 常量池压缩；`Script` `&self` 可重复执行；`pcall` 一等化、Tuple 统一、JSON 无条件导出；基线刷新为 600 条全部通过（细节见 `docs/review/20261229/README.md`） |

## 开放项

### 当前主线

- [x] `docs/REFACTOR-PLAN.md` 的 P0/P1 已全部收尾（P0 全量、P1-A~P1-H）；逐项记录与偏差见
      `docs/REFACTOR-LOG.md`，async 现行契约见 `docs/ASYNC-DESIGN.md`。
- [ ] 后续可选方向（未开工，需用户裁决）：可 poll 的 host→script 异步调用（`Session` 目前
      `call_function` 同步）、回调内真正可挂起（内建回调目前同步完成，pending await 报
      `CannotSuspend`）、`try/catch/finally`；性能方面可继续做数值 `for` range 特化、
      内建方法（如 `push`）MIR 指令选择、表结构/GC 优化（见 `docs/REFACTOR-LOG.md` 性能条目）。

### 已裁决不做 / 暂不开工

- **脚本 struct 封闭字段与 Any 收紧**：用户裁决（2026-12-22）：脚本 struct 不允许动态增删字段；
  `Any` 路径运行期不做隐式数值/字符串转换，具体 struct 字段不接受任意 `Any`（`null` 除外）；
  动态键值对象继续用 table/ordinary/host；`Any` 写入具体变量保留为动态容器逃生口。
- **AOT / Cranelift**：用户明确放弃（2026-12-21）：项目只作为可嵌入的脚本引擎，不保留
  `src/compiler/mir/aot.rs`、Cranelift 占位或为 AOT 预留的抽象；`docs/AOT-CRANELIFT-DRAFT.md`
  已删除，历史讨论只留在归档文档里。
- **异常语义**：`try/catch/finally/throw` 仍是保留字，没有语法 / AST / lowering / VM 实现。
  调研结论（Exception Region 静态区域表）已存档，等待用户改口。
- **`?` 表达式**：语法可解析，但语义层 `ErrKind::Unsupported` 明确拒绝；lowering / MIR /
  字节码 / VM 均未实现，避免落到 `unimplemented!`。enum 声明已实现，见 `AGENTS.md` 与
  `tests/feature/match_and_enums.rs`。

### 按需语义模块（Phase 4 遗留）

- [ ] `IndexedElements` 数组单一所有者（加数组 splice/accessor 时）
- [ ] `FrameCompletion` + `EhRegion` + `SehStack`（实现 try/catch/finally 时）
- [ ] 生成器快照仅存帧几何（实现 generator 时）
- [ ] WTF-8 字符串（需处理孤立代理位时）
- [ ] RegExp 翻译层（加正则支持时）

### 工程质量

- [ ] `BudgetAllocator` 全局分配器：当前 `heap.bytes_allocated()` 已覆盖脚本侧 GC 对象，
      宿主侧 Rust 分配是编译期常量；真正需要完整全局分配器时（如 test262 runner）再做。
- [x] 单测 / 集成测护栏改为显式 `Limits` / `with_*` 配置（`VM::new` 不再读取
      `EVALIT_*` 环境变量）；护栏用例见 `tests/performance/guardrails.rs` 与
      `tests/system/gc_roots.rs`。
- [x] 刷新 `docs/test-baseline.jsonl`：2026-12-22 环境槽位 + Any 收紧 + struct 固定布局 + Miri GC
      修复 + await-only poll + GC 安全点后生成（573 条全部通过，README 通过率 100.00%）；此前新增
      17 条测试（lib 验证器 6、feature Any/null 2、regression struct_layout 6、system 环境槽位 2、
      lib GC 多 chunk 1）；await-only 改造把两条预算测试改写为 await-only 回归；GC 安全点新增 3 条
      （lib `gc_pending_is_latched_by_allocation_and_cleared_by_collect`、system
      `straight_line_allocations_trigger_gc_at_allocation_safepoint`、
      `loop_back_edge_collects_gc_requested_by_host_getter`）。比较器把「基线通过但当前被删除」的测试视为回退。
- [x] 工具链：`Cargo.toml` 不再固定 `rust-version`（edition 2024 + let-chains，需 ≥1.88 工具链）；
      CI `msrv` 作业当前用 stable 跑 build/lib/smoke；Miri/ASan 以 CI advisory 作业 +
      `docs/TESTING.md` 命令说明；2026-12-22 已在本地 nightly 跑通 Miri（全 lib 175 条）与 ASan
      `gc_roots`（8 条）；GC 安全点改造后本地重跑 Miri `runtime::vm::gc::tests`（7 条）、
      release/ASan `gc_roots`（8 条）通过，未重跑完整 Miri，CI advisory 继续运行。fuzz 目标在
      `fuzz/`（cargo-fuzz 未安装），确定性 fuzz-lite 回归在
      `tests/correctness/robustness.rs`。

## 约定

- 每项勾选前必须跑通相关测试；里程碑结束需全量绿。
- 用户偏好「修复好一处，提交一次代码」；提交无需 push。
- 新写文件使用 LF 行尾；仓库文本以 LF 存储。
