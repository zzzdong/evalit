# evalit 改造操作日志

> 对应 `docs/REFACTOR-PLAN.md`。记录工作包、提交、验证结果与执行中的偏差点。

## 2026-12-21

- `66294f2` docs: 添加 async 目标设计与 P0/P1 改造计划。
  - 新增 `docs/ASYNC-DESIGN.md`、`docs/REFACTOR-PLAN.md`，更新文档索引与 TODO。
  - 下一步从 Wave 1（不破坏公共 API 的正确性修复）开始。

- P0-D（部分）：寄存器分配不再在耗尽时回退到 R0 并静默覆盖操作数。
  - `RegAlloc::alloc/alloc_def` 改为返回 `Result`；删除被锁定寄存器耗尽时的
    `registers[0]` 兜底。
  - codegen 改为逐个生成实参/捕获/枚举字段并立即 Push、写回并释放寄存器，
    避免一条 MIR 指令要求超过寄存器文件容量的操作数同时驻留。
  - 修复 `store_jump_args` 中 `locked` 跨实参累积导致大量 phi 实参耗尽寄存器。
  - 新增 17 实参调用与 17 捕获闭包回归测试；更新受影响字节码 golden。
  - 偏差：无。golden 变化仅限 `call_with_live_values.txt`（调用序列语义等价，
    操作数生成顺序调整）。
