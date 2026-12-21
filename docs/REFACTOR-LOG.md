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

- P0-D（部分）：修复闭包参数解析与条件位置的结构体字面量歧义。
  - `closure` 语法改用与函数一致的 `fn_params`，`parse_closure` 遍历完整参数列表；
    支持多参数/可选类型注解，`|a, b|` 不再丢失第二个参数。
  - `if`/`while` 条件和 `for` 迭代器改用 `scrutinee_expression`，避免 `if x {}`
    被解析成空结构体字面量。
  - 新增多参数闭包、map 双参数回调、空块条件/迭代测试。
  - 偏差：无。语义/类型检查与 lowering 原本就支持多参数闭包，仅修复解析入口；
    golden 不受影响。

- P0-D（部分）：统一名字解析、命名函数捕获与函数身份。
  - `lower_call` 改为局部绑定优先，局部闭包遮蔽同名顶层函数时走间接调用；
    静态无捕获函数仍保留直接 `Call`。
  - 具名函数提前声明，带捕获具名函数在第二趟通过新增
    `LoadCurrentClosure` MIR/bytecode opcode 获取当前闭包，支持捕获函数自递归。
  - VM 增加按 `FunctionId` 缓存的静态函数对象并纳入 GC roots，保证 `f == f`
    且避免每次取函数值都分配对象。
  - 新增遮蔽、捕获命名函数、捕获递归、函数身份测试。
  - 偏差：新增了一个仅用于闭包自引用的 `LoadCurrentClosure` opcode；
    嵌套具名函数仍受既有语义/类型检查器不支持的限制（非本工作包引入）。
