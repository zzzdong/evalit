# evalit P0/P1 改造计划

> 状态：**P0/P1 全部完成**（P0 全量；P1-A~P1-H 已完成；P0-D/E/G 的剩余项分别并入 P1-C/P1-H）。逐项记录与偏差见 `docs/REFACTOR-LOG.md`。
>
> 历史说明（2026-12-22）：本文 P0-B 中的“有预算 `poll_run` / 预算 self-wake”已被 await-only yield 取代（移除 `PollBudget`），当前契约以 `docs/ASYNC-DESIGN.md` 与 `AGENTS.md` 为准；本文其余内容保留为历史计划记录。
>
> 关联：`AGENTS.md`（架构事实）、`docs/ASYNC-DESIGN.md`（async 目标设计）、`docs/GC-DESIGN.md`、`docs/TESTING.md`、`docs/TODO.md`。

## 1. 合并结论：async 设计与 P0/P1 能否融合

**能融合，且应合并为同一条主线；但不能把 async 改造当成旧 P0/P1 之外的附加项，也不能保留旧 TaskTable/Promise 做兼容。**

原计划中与 async 相关的部分作如下裁决：

| 原计划项 | 融合后处理 |
|---|---|
| P0-1 值所有权 / `Value`/`Gc` 边界 | **保留并作为 async 前提**；跨 host 边界使用 `OwnedValue`，Resolver 只交换 owned 数据/错误 |
| P0-2 GC root（异步 future 部分） | **删除 async future root 路径**；host future 不再持有 `Value`/`Gc`。Enumerator、数组回调、HostObject 等 root 缺陷仍保留在 P0 |
| P0-5 任务表上限/回收、等待 host future 超时 | **删除任务表相关项**；无脚本任务/无 TaskTable，awaitable 生命周期由 Resolver 管理；等待超时归 host executor，VM 只保留脚本执行预算/内存计费 |
| P0-6 错误边界 | **扩展**：`Script` 不再把错误包成 `Internal(Debug)`；awaitable 取消/已消费/非法 await 使用结构化错误；`Thrown` 使用 owned 值 |
| P1-3 Session/HostContext | **保留并改写 host async API**：`HostContext::create_awaitable` + `Resolver`；`Session::poll` 作为宿主驱动入口 |
| P1-4 脚本任务生命周期/取消/公平调度 | **整体删除**；引擎无脚本任务、无内部调度器。只保留 host awaitable 取消与宿主 executor 超时 |
| P1-6 语言/类型一致性 | **调整**：`await` 严格只接受 `HostAwaitable`；删除 Promise 缓存/重复 await 语义和相关测试 |
| P1-7 工程/测试/文档 | **保留，并按 Resolver 模型重写 async 测试矩阵和文档** |

结论：async 重构并入 P0-1/P0-2/P0-5/P0-6/P1-3/P1-6；原本涉及 VM 内部多任务的工作项直接删除，计划总规模反而下降。

## 2. 不变原则与约束

- 架构优先，允许破坏性 API 变更；不提供旧 Promise/TaskTable 兼容层。
- 单一 MIR、确定性编译、reg+stack 寄存器约定、GC 精确根契约、字节码 golden、验证器继续保留。
- 引擎不支持脚本 `spawn`，不内置多任务调度；一个 VM 同时只有一个活动脚本执行状态。
- 脚本不创建 Promise；Future/Promise 只来自 host 封装，Resolver 模式由 host 调度。
- `Gc`/VM 内部 `Value` 不得逃逸到 host 线程；host 边界只传 owned 数据。
- 异常处理、弱引用/finalizer、完整模块系统继续后置；**AOT/Cranelift 已按 2026-12-21 用户裁决放弃**（项目定位可嵌入脚本引擎，只保留字节码 VM 后端）。
- 每个工作包独立测试、独立提交；改动契约时同步专题文档。

## 3. P0 工作包（阻断安全/正确性）

| ID | 目标 | 主要改动 | 验收 |
|---|---|---|---|
| **P0-A** | 值所有权与跨 VM 边界安全 | 内部 `Value`/`Gc` 只属于 VM；新增 host 边界 `OwnedValue`；`Script`/`Interpreter`/`Environment`/`RuntimeError` 不再泄漏裸 `Gc`；跨 VM 注入被拒绝；host 与 VM 线程边界明确 | 安全 API 无法得到悬垂对象；`error({a=1})` 可安全显示；`Script::run_with`/owned 转换路径可用；编译/运行测试覆盖跨 VM 与错误值 |
| **P0-B** | Async 目标架构落地 | 删除 `spawn`、`Value::Promise(TaskId)`、`TaskTable`/`TaskSlot`、脚本任务调度和 `poll_scheduler`；引入 `HostAwaitable` + `Resolver` + 单 `State` + 有预算 `poll_run`；host async 函数改为返回 awaitable 并由 host 调度；`run_blocking` 遇到 pending awaitable 明确报错 | 无脚本 Promise/`spawn`；Resolver 状态机/one-shot/waker/取消测试通过；`poll_run` 预算 yield；host tokio/手动 poll 测试通过；GC stress 下无 async root 特例 |
| **P0-C** | GC root 完整性 | `Enumerator` 改具体可 Trace 状态；数组 `map/filter/find/find_index/for_each/every/some/reduce` root 快照元素/中间结果；HostObject 不能存放裸 `Value` 或提供安全 host root；清理相关 UAF | 新增 GC stress 回归全部通过；无 `Gc use after free`/generation mismatch；现有 GC 单测保持通过 |
| **P0-D** | 编译器 P0 修复 | 删除 regalloc `None => registers[0]` 兜底；`load_args` 逐操作数处理，修复 ≥17 操作数错误编译；统一名字解析（局部优先、命名函数闭包/自递归/函数身份）；闭包参数解析；`if/while/for` 结构体字面量歧义 | 17 实参返回 15；遮蔽函数返回 50；捕获函数调用正确或明确编译错误；多参数闭包与 `if x {}` 可编译；golden 按预期更新 |
| **P0-E** | Panic/abort 与编译 DoS | stdlib/builtin 输入校验（merge、pad、format、last_index_of、abs、数字格式等）；JSON/serde 深度+环检测；native 回调递归深度上限；编译输入大小/深度限制与兜底错误转换；脚本级坏输入 fuzz 语料 | 已知 panic 脚本全部返回 `Err`；2MB 栈回调用例不再 abort；JSON 环返回错误；编译深嵌套返回 `CompileError` |
| **P0-F** | 资源沙箱与能力边界 | 显式 `Limits`/配置；内存按可达对象真实字节计费（容器容量/字符串/迭代器快照/Slot 等）；step 全局化（`pcall`/`call_value` 不重置）；惰性 Range 迭代；`Environment::empty`/builtin allowlist；移除 `VM::new` 隐式读取环境变量；awaitable 状态由 host 管理生命周期 | 64KB 下数组/字符串触发 `LimitExceeded`；range 惰性迭代不占内存；pcall 不绕过 step；await 等待超时由 host 测试覆盖；能力白名单可禁用 print 等 |
| **P0-G** | 错误边界 | `Script::run_*` 保留原 `RuntimeError` 分类；结构化 `LimitExceeded`/取消/awaitable 错误；`Thrown(OwnedValue)`；`Error` 实现 `Display + std::error::Error`；`CompileError` 访问器 | `Script` 与 `run_*_as` 错误行为一致；类型分类不再被 `Internal(Debug)` 抹平；错误测试覆盖 |
| **P0-H** | P0 回归与 CI gate | 新增以上全部回归；GC stress CI 作业（`tests/system/gc_roots.rs` debug + release）；No-default-features；fmt + clippy 清理并加 `-D warnings`；基线/README/工具预算修正 | P0 复现用例全部转正；GC stress 回归在 debug 与 release 通过；CI gate 生效 |

### P0-A/P0-B 的不可分割性

P0-A 和 P0-B 属于同一次契约变更，必须作为一个里程碑完成：

- 中间态不能保留旧的 `Value::Promise` + 手动 root 规则，否则会把新所有权模型与旧 async 任务表混用；
- 分支内可按“OwnedValue 引入 → awaitable/Resolver → 删除旧 TaskTable/Promise/spawn → 调用方/测试迁移”分步提交，但**合并前两者都完成且全量测试绿**；
- 不发布半完成版本；建议在版本号中体现破坏性变更。

## 4. P1 工作包

| ID | 目标 | 主要内容 | 验收 |
|---|---|---|---|
| **P1-A** | 验证器完整覆盖 | 字节码 verifier 遍历所有函数入口，Join 寄存器状态正确取交，Call 破坏 caller-saved；MIR verifier 增加 effects 下界、phi/边并行复制、LoadArg/入口块等不变量；`Module` 公共入口验证 | 函数体内部坏字节码可被拦截；负向测试覆盖；MIR 优化不依赖过乐观 effects |
| **P1-B** | 栈槽/调用约定 | 寄存器固定栈槽按 live interval 复用，修复长函数假 StackOverflow；函数对象记录 `param_count`，`CallEx`/`Any` 调用运行期检查参数个数；统一缺参/多参策略 | 2100 局部变量低活跃函数可运行；缺参不再读取调用者旧栈；黄金快照更新并验证 |
| **P1-C** | 源码位置与诊断 | MIR 填充 AST span；Module 行表/函数表；RuntimeError 带 pc/函数/行列/调用栈；CompileError/ErrorKind 访问器；错误格式化统一 | 运行期错误能定位源码；链路包含函数调用栈；`Error` 可自然参与 `?`/`Box<dyn Error>` |
| **P1-D** | Session 与宿主驱动集成 | `Session`/host context 可 poll VM、调用脚本函数、读写全局；host async 函数使用 `HostContext::create_awaitable` + Resolver；提供 tokio/手动 Resolver 适配参考；Session 单活动调用约束 | host 可持有 VM 跨多次 poll；host 可 await/调用脚本；锁外 wake/取消测试；无内部任务表 |
| **P1-E** | 统一脚本调用帧 | 移除 async 路径的 `run_sync_until_depth` Rust 递归；host→script 调用、`pcall`、native 回调统一到 VM 帧/续体模型；明确 await 在回调中的可用性或错误 | await 语义在脚本帧中一致；2MB 栈递归安全；step 计数和帧上限统一；旧递归执行模型删除 |
| **P1-F** | GC 可观测与精确活跃 | 公开 GC 统计/显式 collect/阈值配置；根守卫类型可命名；死亡栈槽清理或按活跃槽扫描；Host awaitable/Resolver 资源生命周期边界 | 死槽位不再长期保活大对象；宿主可观测 GC；GC 行为有测试 |
| **P1-G** | 语言/类型一致性 | 类型检查盲区（index/call_method/closure body/for scope）；函数身份、复合赋值单次求值/索引复合赋值、数组 slice、数值溢出/除零/Char 比较策略统一；闭包捕获语义写清并决策 | 相关语义测试通过；`await` 仅接受 `HostAwaitable`；README/语言规范一致 |
| **P1-H** | 工程化/文档/基准 | fmt、MSRV 1.85、clippy 全 targets `-D warnings`、GC stress/fuzz/Miri/ASan 作业；基线/README/`gen_doc_numbers.sh` 修正；`compare_artifacts.py` 删除测试视为回归；benchmark 拆 compile/startup/steady/GC/host；清理 dead code | CI 门槛与文档事实一致；基准可重复且不混淆编译成本；旧 async 文档全部迁移到 `ASYNC-DESIGN.md` |

## 5. 实施波次与依赖

### Wave 0：测试/CI 防线

- 先把评审中复现的 P0 缺陷写成失败/待修测试；
- 加 GC stress、任意脚本 no-panic、2MB 栈、无 `spawn`/Promise 的契约测试；
- 修正基线/README/工具脚本的明显漂移，作为后续变更的对照。

### Wave 1：不破坏公共 API 的正确性止血

- P0-D 编译器静默错误编译；
- P0-E panic/abort、JSON 递归、native 深度、编译 DoS；
- P0-G 错误保留与 `Error` trait（可先做不依赖 async 的部分）。

### Wave 2：值所有权 + Async 主重构（必须成套）

- P0-A 值所有权/`OwnedValue`/线程边界；
- P0-B 删除 Promise/TaskTable/`spawn`，引入 HostAwaitable/Resolver/单状态 `poll_run`；
- 迁移 host async 注册、示例、所有 async 测试；
- 更新 `AGENTS.md` async 章节和 `docs/ASYNC-DESIGN.md` 状态（从“目标设计”变为“现行”）。

### Wave 3：GC root 与沙箱

- P0-C GC root 修复；
- P0-F 真实内存计费、全局 step、惰性 range、能力白名单、限流；
- 接入 P0-H 的完整 CI gate。

### Wave 4：P1 正确性与调用模型

- P1-A 验证器、P1-B 栈槽/调用约定；
- P1-G 语言/类型一致性；
- P1-E 统一调用帧（与 P1-D 协同）。

### Wave 5：宿主生态与诊断

- P1-C 源码位置/运行时错误；
- P1-D Session/HostContext/Resolver 适配层；
- P1-F GC 可观测/精确活跃；
- P1-H 工程化收尾。

## 6. P0 完成标准

- 代码中不存在脚本 `spawn`、`Value::Promise`、`TaskId` 公开导出、`TaskTable`/`TaskSlot`、VM 内部任务调度器；
- 一个 VM 只有一个活动执行状态；`poll_run` 有预算、wake 正确、sync 入口语义明确；
- 安全 API 无法产生悬垂 `Gc`；无脚本可达 panic/abort；
- 所有 P0 复现用例、GC stress、2MB 栈、无 Promise/spawn 契约测试通过；
- 资源护栏无法通过字符串/数组/range/任务等绕过（host awaitable 由 host 调度负责）；
- 全量测试、release、no-default-features、clippy/fmt/CI gate 通过；
- 文档（`AGENTS.md`、`ASYNC-DESIGN.md`、`GC-DESIGN.md`、`TESTING.md`、README）与实现一致。

## 7. 明确后置

- `try/catch/finally/throw`（按既有裁决暂缓）；
- AOT/Cranelift（已放弃，不保留接口占位）；
- 弱引用/finalizer/代际或增量 GC；
- 完整模块系统/imports、字节码序列化、热重载；
- C ABI/wasm/`no_std`、完整调试器/REPL。

## 8. 提交与文档约定

- 每个工作包拆成可独立验证的提交，避免把编译器修复、async 重写、GC 修复混在一起；
- P0-A/P0-B 是唯一允许跨多个提交但必须一起合并的契约变更；
- 修改 codegen/regalloc/ABI 后，先验证语义测试，再更新字节码 golden；
- 契约变更完成后同步更新 `AGENTS.md`、`ASYNC-DESIGN.md`（状态和契约）、`GC-DESIGN.md`、`TESTING.md`、`TODO.md` 与基线；
- 旧 async 测试不能只删除不替换：`spawn`/Promise 用例迁移为 host awaitable/Resolver 用例，保留语义覆盖。
