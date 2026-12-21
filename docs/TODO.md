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

## 开放项

### 当前主线

- [ ] 按 `docs/REFACTOR-PLAN.md` 继续执行剩余 P0/P1：Wave 3（P0-C GC root、P0-F 资源沙箱）、
      P0-H 回归/CI gate，以及 P1-A~P1-H。P0-A/B 已完成（见 `docs/REFACTOR-LOG.md`），
      async 现行契约见 `docs/ASYNC-DESIGN.md`。

### 暂不开工（用户已裁决）

- **AOT / Cranelift**：只保留 `src/compiler/mir/aot.rs` 的能力校验与占位接口，
  分析见 `docs/AOT-CRANELIFT-DRAFT.md`。不要把 MIR 降到字节码 regalloc 约定。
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
- [ ] 刷新 `docs/test-baseline.jsonl`：当前快照为 2026-12-15 的 309 条，用例已扩充到 448 条；
      比较器忽略新增用例，因此不构成 CI 回退，但基线数字应与 README 通过率同步。

## 约定

- 每项勾选前必须跑通相关测试；里程碑结束需全量绿。
- 用户偏好「修复好一处，提交一次代码」；提交无需 push。
- 新写文件使用 LF 行尾；仓库文本以 LF 存储。
