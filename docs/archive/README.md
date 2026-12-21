# 归档文档

本目录存放**已完成的阶段性设计与审查记录**，仅作历史追溯，不代表当前实现。
当前架构与约定以仓库根目录 `AGENTS.md` 及 `docs/` 下的现行文档为准。

| 文档 | 归档原因 | 现行替代 |
|---|---|---|
| `ARCH-REFACTOR-FROM-BIUJS.md` | 4 阶段回源重构（Phase 1~3）及 Phase 4 按需模块均已落地；计划中的 `Value` 枚举、`Gc<T>`、零名字分派、三档护栏等已实现 | `AGENTS.md` 架构章节、`GC-DESIGN.md` |
| `CODE-REVIEW.md` | 2026-12-15 代码审查的 R-01~R-09 已按工作包全部修复并提交 | `TODO.md` 的「已完成」记录 |
| `MIR-REFACTOR-DESIGN.md` | 单一 MIR 主线（rev2，2026-12-21）已落地；文中 HIR/SSA→MIR 迁移草案、旧 `IrUnit`/桥接步骤已被实现取代 | `AGENTS.md` 编译流水线章节、`AOT-CRANELIFT-DRAFT.md` |

归档文档中的源码路径、行号、类型名可能已随重构失效；阅读时请对照当前代码。
