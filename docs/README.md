# evalit 文档索引

## 现行文档

| 文档 | 用途 | 何时读 |
|---|---|---|
| `AGENTS.md`（仓库根目录） | 命令、架构、不变量、仓库约定；**唯一总入口** | 接手项目 / 改代码前 |
| `TESTING.md` | 测试组件划分、各组件职责、运行方式、推荐工作顺序 | 改代码后决定跑哪些测试 |
| `GC-DESIGN.md` | GC 数据结构、不变量、契约、Trace 协议、调试手段 | 改运行时 / 堆 / 根守卫 |
| `ASYNC-DESIGN.md` | Async 现行契约：HostAwaitable / Resolver / `poll_run`（P0-B 已实施；P1-D/E 待办） | 评估 / 改造 async 时 |
| `REFACTOR-PLAN.md` | P0/P1 改造计划与实施顺序（**执行中**：P0-A/B 已完成，Wave 3+ 待办） | 安排修复工作 / 确认优先级时 |
| `AOT-CRANELIFT-DRAFT.md` | Cranelift AOT 可行性分析（**草案，暂不开工**） | 评估 AOT 路线时 |
| `TODO.md` | 当前状态与开放项 | 找下一步工作 / 确认哪些已裁决不做 |
| `test-baseline.jsonl` | 逐 test ID 的基线快照（2026-12-15，309 条） | CI 基线比较 |

## 归档文档

已完成阶段的原始设计 / 审查记录放在 `docs/archive/`，**不代表当前实现**，
索引与归档原因见 `docs/archive/README.md`：

- `ARCH-REFACTOR-FROM-BIUJS.md` — 4 阶段回源重构计划（已完成）
- `CODE-REVIEW.md` — R-01~R-09 审查与修复记录（已修复）
- `MIR-REFACTOR-DESIGN.md` — MIR 迁移设计草案（单一 MIR 主线已落地）

## 维护约定

- 架构事实只在 `AGENTS.md` 维护一份；其他文档引用它，不重复抄写。
- 契约变更（GC / 寄存器 / 验证器 / 测试组件）需同步更新 `AGENTS.md` 与对应专题文档。
- 历史设计完成后移入 `docs/archive/` 并在其顶部加「已归档」标记，不直接删除。
