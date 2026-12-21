> **已归档（2026-12-21）**：R-01~R-09 均已修复并提交，仅为历史审查记录。当前状态见 `docs/TODO.md` 与 `AGENTS.md`。

# evalit 代码审查与修复改造设计

> 日期：2026-12-15
> 范围：架构设计、编译流水线、IR/SSA、寄存器分配与 codegen、字节码验证器、GC/VM、运行时对象模型、解析器/语义、测试体系与代码组织
> 状态：审查完成；R-01～R-08 已按工作包修复并提交（见文末“改造实施记录”），R-09 剩余少量 dead code 待清理

---

## 0. 结论摘要

项目的核心方向是正确的：流水线分层清晰、寄存器+栈模型为 AOT 预留、单数据栈与显式帧、零名字方法分派、同步/异步共用核心循环、按组件测试，这些都值得保留。

但当前实现存在会直接影响正确性的关键问题，且现有测试通过不能覆盖：

| 编号 | 级别 | 问题 | 主要位置 |
|------|------|------|----------|
| R-01 | P0 | GC 标记遍历遇到环会无限递归；槽位复用时 generation 被重置，陈旧句柄无法识别 | `src/runtime/vm/gc.rs` |
| R-02 | P0 | 编译产物跨进程不确定（函数表、结构体字段均遍历 `HashMap`） | `src/compiler/typing.rs`、`src/compiler/lowering.rs`、`src/compiler/ir/builder.rs` |
| R-03 | P0 | 语法合法输入触发编译器 panic：`switch`、函数/闭包内 `break`、非标识符调用 | `src/compiler/parser.rs:185`、`src/compiler/lowering.rs:555,783` |
| R-04 | P0 | 闭包被接受但不捕获外部变量，运行期读取未初始化局部槽 | `src/compiler/lowering.rs:334-381`、`src/runtime/vm.rs:362-408` |
| R-05 | P1 | 表达式求值顺序不一致（赋值/索引/属性/方法调用/切片/结构体） | `src/compiler/lowering.rs` |
| R-06 | P1 | 字节码验证器漏 `CallMethod` 写 `R0`，重复函数入口检查因 `dedup()` 成为死代码 | `src/compiler/verifier.rs:165-174,280-282,424-462` |
| R-07 | P1 | GC 测试覆盖不足且 `EVALIT_GC_STRESS` 未实现；GC 设计文档契约与源码不一致 | `src/runtime/vm/gc.rs:455-494`、`docs/GC-DESIGN.md` |
| R-08 | P2 | 运行时对象模型/未完成接口：字符串双表示、Map 迭代 TODO、RangeFrom 100 上限、`Constant::Object` 变 `Null`、`Not`/`Neg` 共用实现 | `src/runtime/value.rs`、`src/runtime/vm/builtin.rs`、`src/runtime/vm.rs` |
| R-09 | P2 | 大量 dead code/未使用告警；部分文档命令（如 `EVALIT_STEP_LIMIT` 等）未接到实现 | 全仓库 |

> 说明：全量测试此前可运行通过；本文列出的问题均通过源码审查与具体复现确认，修复时应补对应回归测试，而不是只依赖现有用例。

---

## 1. 架构设计评价

### 1.1 值得保留的设计

1. **编译流水线边界清晰**
   `src/compiler.rs:191-269` 固定执行 parse → `TypeContext::check_type_def` → 语义 → 类型检查 → lowering → 逐 CFG 的 SSA → phi 校验 → codegen → 字节码验证。IR 层与字节码层职责分离，`verify_phi_arguments` 与 `verifier::verify` 分别检查 IR 和字节码约束，这个划分合理。

2. **寄存器分配与调用约定有明确目标**
   `src/compiler/regalloc.rs` 采用“固定栈槽 + 块内寄存器缓存”，`R0` 作为返回值寄存器，调用点统一 spill/restore，并为未来 AOT 留了抽象空间。不要为了简单退回纯栈帧。

3. **运行时与异步模型统一**
   `VM::run` / `VM::run_async` 共用 `run_core`（`src/runtime/vm.rs:95-189`）；promise 任务表由 VM 独占且不进 GC，符合自引用 future 的约束。

4. **零名字方法分派与验证器方向正确**
   内建方法编译期解析为 id，运行期直接取静态 `NativeSpec`；验证器在编译产物进入 VM 前检查不变量。两项目标都值得继续投入。

5. **测试按职责划分**
   smoke / feature / system / correctness / regression / performance 及 golden 快照的层次清晰，后续只需补盲区。

### 1.2 架构层面的主要隐忧

- **闭包词法作用域没有闭环**：lowering 复制外层符号表，但运行时函数对象没有构建捕获环境，导致“能编译、结果错”。
- **确定性的约束只落在局部**：SSA 阶段刻意使用有序容器，但 lowering/typing 的 `HashMap` 迭代破坏了整条流水线。
- **验证器元数据与 ABI 手工同步**：读写集合由验证器手写且匹配带 `_` 通配，新增/现有 opcode 容易漂移。
- **未实现特性存在 panic/静默降级两套风格**：有的在语义层报错，有的走 `unreachable!`/`unimplemented!`，还有的静默返回 `Null`（`Constant::Object`）。
- **文档状态与实现偏差**：`docs/GC-DESIGN.md` 的不变量在 `gc.rs` 中未完全遵守；`AGENTS.md` 列出的部分验收环境变量在 `src/` 中不存在。

---

## 2. 缺陷详述与证据

### R-01 GC 标记遍历与 generation 复用

#### 2.1.1 环引用导致无限递归

位置：`src/runtime/vm/gc.rs:350-363`、`398-408`。

```rust
impl Trace for Gc<Object> {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        if let Some(slot) = self.try_slot() {
            if slot.is_live() {
                worklist.push(*self);
                // 递归追踪对象内部的 Gc 引用
                slot.cell.borrow().trace(worklist);
            }
        }
    }
}
```

`Heap::collect` 先 `roots.trace(&mut self.worklist)`，此时所有已分配槽位都是 `Live`。若对象图存在环 `A -> B -> A`：

- `A.trace` 调用 `B.trace`；
- `B.trace` 再次调用 `A.trace`；
- `A` 尚未被标记为 `Marked`，`slot.is_live()` 仍为真；
- 无限递归直到栈溢出。

即使非根对象在标记阶段被弹出，`gc.slot().cell.borrow().trace(&mut self.worklist)` 仍会在 `Gc::trace` 内继续递归，处在未标记环中的对象相同风险。

#### 2.1.2 generation 在槽位复用时被清零

- `Slot::new` 固定 `generation: Cell::new(0)`（`gc.rs:207-213`）。
- `Chunk::allocate` 用 `self.slots[idx] = Slot::new(obj)` 覆盖旧槽（`gc.rs:256-261`）。
- `Heap::alloc` 返回 `tag_pointer(ptr, 0)`（`gc.rs:333-336`）。
- `collect` 释放时把旧 generation 加一（`gc.rs:376-380`），但下一次分配 `Slot::new` 又回到 0。

结果：旧句柄和重新分配的槽位 generation 都是 0，`try_slot()` 的 `handle_gen != slot.generation.get()` 检测失效；release 下陈旧 `Gc` 会访问到新对象。`Chunk::deallocate`（`gc.rs:263-274`）也未在 `collect` 中使用。

#### 2.1.3 `Sync` 与 `RefCell` 的健全性风险

`gc.rs:46-49` 声明 `unsafe impl<T: ?Sized> Sync for Gc<T>`，同时 `Gc<Object>::borrow_mut(&self)`（`gc.rs:175-178`）只要求共享引用。`Value` 持有 `Gc` 且可以跨线程传递；如果宿主把 `Value` 共享到多个线程，并发借用同一个 `RefCell` 会导致未定义行为。当前安全性依赖“Heap 只由 VM 访问”的文档契约，但 API 没有强制。

#### 2.1.4 存活字节统计量纲错误

`collect` 中 `live_bytes += mem::size_of_val(&*slot.cell.borrow())`（`gc.rs:372`），统计的是 `Box<Object>`（指针大小），而分配累加的是 `mem::size_of::<Object>()`（`gc.rs:332`）。GC 后 `bytes_allocated` 会显著偏小，影响阈值与内存护栏。

#### 2.1.5 测试与文档缺口

- `gc_keeps_reachable`（`gc.rs:475-493`）虽然分配了 `child` 与 `parent`，但没有把 `child` 放入 `parent`，实际未验证引用追踪。
- 无环引用测试、无槽位复用后的陈旧句柄测试、无深链/共享 DAG 测试。
- `AGENTS.md`、`docs/TODO.md` 提到 `EVALIT_GC_STRESS=1`，但 `src/` 中没有任何该环境变量的实现。
- `docs/GC-DESIGN.md` 规定 `SlotState::Unmarked` 与“每次分配（含复用）generation 递增”，实现使用 `Live/Marked` 且复用重置 generation，二者需统一。

---

### R-02 编译产物跨进程不确定

复现：同一份含两个顶层函数的脚本，多次运行 `verify --dump | sha256sum`，哈希在多次运行间不一致。

根因：

1. `TypeContext.functions` 为 `HashMap<String, Box<FunctionDef>>`（`src/compiler/typing.rs`）。
   `ASTLower::lower_program` 直接遍历它声明函数（`src/compiler/lowering.rs:63-65`）。`HashMap` 的随机种子决定声明顺序，从而影响：
   - 函数 `FunctionId` 分配；
   - `unit.functions` 顺序；
   - `symtab` 与指令追加顺序；
   - `debug_instructions` 偏移。
2. `lower_struct_expr` 把字段收集成 `HashMap`（`src/compiler/lowering.rs:460-491`），missing 字段补齐后再次转成 `HashMap` 交给 `builder.make_struct`；`IrBuilder::make_struct` 遍历 `HashMap` 发射 `MakeStructField`（`src/compiler/ir/builder.rs` 的 `make_struct`）。
   这会导致字段常量池下标和 `MakeStructField` 顺序跨进程变化。

现有 `tests/correctness/determinism.rs` 在同一进程内重复编译，不能稳定暴露不同进程的哈希种子差异。

---

### R-03 可达的编译器 panic

#### 3.1 `switch` 语法存在但解析器没有分支

- `src/compiler/ast/grammar.pest` 定义了 `switch_statement`、`case_statement`、`case_statement_list`，并列入 `statement`。
- `src/compiler/parser.rs:150-186` 的 `parse_statement` 没有 `Rule::switch_statement` 分支，落入 `_ => unreachable!`。

实际运行：

```text
$ cargo run -q --example verify -- /tmp/evalit_sw.js
# 输入: switch 1 { case 1: { } }
thread 'main' panicked at src/compiler/parser.rs:185:14:
internal error: entered unreachable code: unknown statement: Pair { rule: switch_statement, ... }
```

#### 3.2 函数/闭包继承外层 `loop_depth`

`SemanticAnalyzer.loop_depth` 是单一全局计数：

- `analyze_loop_statement` / `analyze_while_statement` / `analyze_for_statement` 增减它（`src/compiler/semantic.rs:143-198`）；
- `analyze_function_item`（`semantic.rs:273-289`）和 `analyze_closure_expression`（`semantic.rs:514-525`）进入新作用域时未清零/保存恢复 `loop_depth`。

因此：

```evalit
loop { let f = || { break; }; }
```

可通过语义分析；但 `lower_function` 新建的 `ASTLower` 的 `loop_contexts` 为空（`lowering.rs:353-357`），执行 `lower_break_stmt` 时 panic：

```text
thread 'main' panicked at src/compiler/lowering.rs:783:35:
not in loop context
```

同类问题存在于嵌套 `fn` 定义。

#### 3.3 非标识符调用直接 `unreachable!`

parser 对 `(|x| { ... })(1)`、`f()()` 等会生成 `Expression::Call`，其 `func` 不是 `Identifier`；语义 `analyze_call_expression` 未拒绝；lowering 只处理 `Expression::Identifier` 并对其余情况 `unreachable!`（`lowering.rs:536-557`）。

实际运行 `(|x| { return x; })(1);`：

```text
thread 'main' panicked at src/compiler/lowering.rs:555:17:
internal error: entered unreachable code: call expression must be a member expression or identifier expression
```

#### 3.4 其他潜在 panic 面

- `lower_expression` 末尾 `_ => unimplemented!`（`lowering.rs:403`）。
- `lower_binary` 末尾 `_ => unimplemented!`（`lowering.rs:710`），目前由语义检查部分兜底，但需要与 AST 变体一一核对。
- `lower_identifier` 中 `panic!("Undefined identifier")`（`lowering.rs:662`），语义与环境校验需保证不可达。
- 运行时 `unwrap`/`expect`/`unreachable!` 多处，如常量池/栈索引直接访问需要靠验证器保证安全。

---

### R-04 闭包捕获未实现但被接受

`lower_function` 把外层 `self.symbols` 整个克隆给函数内部（`src/compiler/lowering.rs:353`）：

```rust
let symbols = self.symbols.clone();
let mut func_lower = ASTLower::new(&mut func_builder, symbols, self.env, self.type_cx);
```

但运行时函数对象没有捕获值。`FunctionObject` 虽有 `closure: Vec<Value>` 字段（`src/runtime/object.rs`），代码中从未在用户函数调用路径填充；`Opcode::Call`/`CallEx` 调用 `open_frame` 时只传 `callee_pc`。

实际编译：

```evalit
let x = 10;
let f = || { return x; };
let y = f();
```

函数体反汇编为：

```text
15 : addc rsp, rsp, 4
16 : mov r0, [rbp+0], 0   ; return v0
17 : mov r0, r0, 0
18 : ret 0, 0, 0
```

函数内只从自身帧的 `[rbp+0]` 读值，从未加载外层的 `x`；结果不是 10。语义/类型检查却完全接受。需要实现真实捕获或在语义阶段明确拒绝。

---

### R-05 求值顺序不一致

当前 lowering 的求值顺序：

| 表达式 | 当前顺序 | 位置 |
|--------|----------|------|
| `obj[idx]` | object → index | `lowering.rs:413-419` |
| `obj[idx] = value` | **value → object → index** | `lowering.rs:421-434` |
| `obj.prop = value` | **value → object** | `lowering.rs:444-458` |
| `recv.method(args)` | **args → recv** | `lowering.rs:494-507` |
| `ident = value` | **value → ident** | `lowering.rs:560-568` |
| `obj[range]` | **range → object** | `lowering.rs:626-634` |
| 结构体字面量 | 显式字段按源码顺序求值，但缺省补齐与 `make_struct` 发射按 `HashMap` 顺序 | `lowering.rs:460-491` |

若语言规范未明确右值先于左值，这种不一致会在有副作用的表达式中让用户结果与常规语言语义相反。结构体字面量还在收集阶段用 `HashMap` 覆盖重复字段：重复字段不报错，但每个字段右侧表达式都会求值。

---

### R-06 验证器遗漏与死代码

1. **`CallMethod` 缺少 `R0` 写标记**
   - `gen_method_call` 在 `CallMethod` 后执行 `Mov result_reg, R0`（`src/compiler/codegen.rs:510-558`）。
   - `write_operands` 无 `Opcode::CallMethod`（`verifier.rs:424-462`）。
   - `traverse` 只为 `Call | CallEx | CallNative` 插入 `RETURN_REGISTER`（`verifier.rs:280-282`）。
   - 当前用例能通过，往往是因为同块之前有 `LoadConst`/`MakeArray`/`LoadArg` 等指令恰好写过 `R0`；一旦 `R0` 未在块内被写过，方法调用后的 `Mov result, R0` 会被错误判为 `UninitializedRegister`。

2. **重复函数入口检查永远不触发**
   `collect_layout` 先 `sort_unstable()` + `dedup()`（`verifier.rs:165-166`），之后 `entries.windows(2)` 检查 `window[0] == window[1]`（`verifier.rs:167-173`）。`dedup()` 后不存在相等相邻项，`DuplicateFunctionEntry` 分支不可达；`entries.len() != symtab.len() + 1` 只会在 `dedup` 已经缩掉重复时进入，随后窗口循环却找不到错误。

3. **缺少操作数边界/形态检查**
   验证器未检查常量下标是否在 `Module.constants` 范围内，未检查 `Call` 的函数 id / `CallEx` 的符号在 `symtab` 中，未检查调用/跳转目标是否落在同一函数区间，也未检查 `MakeStructField`/`PropGet`/`PropSet` 的常量索引形态等。验证器目前覆盖范围比文档描述的“完整验证”要窄。

---

### R-07 测试盲区与文档偏差

除 R-01 的 GC 测试缺口外：

- `EVALIT_GC_STRESS`、`EVALIT_STEP_LIMIT`、`EVALIT_TIMEOUT_MS`、`EVALIT_MEMORY_MB` 在 `AGENTS.md` 的命令表中列出，但 `src/` 中未读取这些环境变量；目前只能通过 `VM/ Script` API 设置护栏。
- `docs/TODO.md` Phase 2.2 已勾选验证器完成，但实际存在 R-06 的漏项。
- 现有测试没有覆盖：跨进程确定性、switch/闭包边界 panic、闭包捕获、求值顺序、字符串 UTF-8 语义、Map/RangeFrom 迭代、GC 环与槽位复用、`CallMethod` 在块首的验证。

---

### R-08 运行时对象模型与未完成接口

1. **字符串双表示不一致**
   字面量是 `Value::String(Arc<str>)`（`src/compiler/lowering.rs:643` → `Constant::String`），但 `Value::index_get`、`property_get`、`make_iterator`、`make_slice` 只匹配 `Value::Object` 并分派 `Object`（`src/runtime/value.rs`）。`Object::String` 包装的字符串与普通字面量行为不同。

2. **字符串长度按字节**
   `builtin.rs` 的 `call_len` 对字符串返回 `text.len() as i64`（UTF-8 字节数），而索引/字符迭代通常按字符边界处理，多字节字符串会出现 `.len()` 与下标/迭代范围不一致。

3. **未完成接口静默/受限行为**
   - `Object::make_iterator` 对 `Object::Map` 返回空迭代器（TODO）。
   - `Range::From` 的迭代被硬编码为 `begin..begin+100`（仅覆盖前 100 项）。
   - `Value::from_constant` 对 `Constant::Object` 返回 `Value::Null`，而非报错或物化。
   - `Value::index_get` / `make_slice` / `make_iterator` 对非 `Object` 的值返回错误，覆盖不到 `Value::String`、`Value::Null` 等的明确语义。

4. **一元运算 `Not` / `Neg` 共用 `negate_value`**
   VM 中 `Opcode::Not | Opcode::Neg => self.negate_value(value)`（`src/runtime/vm.rs:511-515`）。静态类型检查通常拒绝不匹配类型，但动态 `Any` 路径会让 `!5` 走算术取负、`-true` 走布尔取反。int 取负使用 `-i` 也存在 `i64::MIN` 溢出风险（debug panic / release 回绕），与 add/sub/mul 的 saturating 策略不一致。

5. **对象运算/相等语义需要明确**
   `Object` 的 `add/sub/mul/div/rem/equal/compare/logic_and/logic_or/negate` 多为返回错误的占位；`Value::equal` 对 `Object` 与非对象调用 `obj.equal(&rhs)` 会得到错误而非布尔结果。需要统一规定并测试（如对象与原始值比较返回 `false`，或明确报类型错误）。

6. **护栏检查粒度**
   `run_core` 每 `GUARD_CHECK_INTERVAL=1024` 步才检查 `step_limit`/`timeout`/`memory`（`src/runtime/vm.rs:132-153`），所以 `with_step_limit(1)` 实际可运行上千步；若语义要求严格限额需调整检查逻辑或明确文档说明间隔容忍。

---

### R-09 代码组织与工程质量

1. **编译告警与 dead code 较多**
   构建时有大量 `unused imports`、`dead_code`、`never used`、`private_interfaces` 告警。例如：
   - `gc.rs`：`Slot::is_free`、`is_marked`、`Chunk::deallocate`、`DummyTrace`、`NonZero`；
   - `runtime/object.rs`：`Object::call`、`UserFunction`/`Immd`/`TupleObject` 等旧类型；
   - `parser.rs`：`parse_expression_input` / `parse_statement_input` 未使用；
   - `ir/cfg.rs`：旧布局/循环分析函数（`loop_aware_reverse_postorder`、`NaturalLoop` 等）；
   - `runtime/vm.rs`、`codegen.rs`、`bytecode.rs` 等处未使用导入。

2. **文档与代码状态不同步**
   - `docs/GC-DESIGN.md`：Slot 状态名与 generation 递增规则和实现不一致；
   - `docs/TODO.md`：Phase 1/2 勾选状态偏乐观，GC stress 与验证器覆盖未完全落地；
   - `AGENTS.md`：重构验收环境变量命令在 `src/` 中未实现。

3. **测试与源码中重复的约定容易漂移**
   验证器读写表、VM 和 codegen 各自维护 opcode 约定；建议抽出共享的静态元数据，或至少让验证器匹配穷尽。

---

## 3. 修复改造设计

下面按工作包给出可以直接实施的设计。建议每个工作包独立提交，并在每步跑对应组件与全量回归。

### WP-A：GC 修复（对应 R-01、R-07）

#### A.1 设计原则与不变量

沿用 `docs/GC-DESIGN.md` 的方向，但把不变量写死在实现中：

- **INV-G1**：槽位状态机为 `Free -> Unmarked -> Marked -> Unmarked`（或 `Free -> Live -> Marked -> Live`，二选一并统一文档/代码）。
- **INV-G2**：`generation` 在每次分配（包括复用槽位）时递增；`Gc` 句柄编码的 generation 必须等于目标槽位当前 generation。
- **INV-G3**：标记遍历必须是“标记后展开子引用”，遇到环或共享引用不能无限递归。
- **INV-G4**：`Trace for Gc` 只负责把句柄放入 worklist，不递归遍历对象图；遍历由 `collect` 循环驱动。
- **INV-G5**：`bytes_allocated` 与 `live_bytes` 使用同一口径统计（建议统一 `size_of::<Slot>()` 或 `size_of::<Object>()`）。
- **INV-G6**：若只需跨线程移动 VM，保留 `Send`，**不要**无约束地暴露 `Sync` + `&self` 可变借用。

#### A.2 标记算法（迭代工作列表）

```rust
pub trait Trace {
    /// 只负责收集引用：不得在这里递归访问其他对象。
    fn trace(&self, worklist: &mut Vec<Gc<Object>>);
}

impl Trace for Gc<Object> {
    fn trace(&self, worklist: &mut Vec<Gc<Object>>) {
        if let Some(slot) = self.try_slot() {
            if slot.state.get() == SlotState::Unmarked {
                worklist.push(*self);
            }
        }
    }
}

impl Heap {
    pub fn collect(&mut self, roots: &mut impl Trace) {
        self.worklist.clear();
        roots.trace(&mut self.worklist);

        // MARK：弹出时标记，再展开子引用；Gc::trace 只入队不递归。
        while let Some(gc) = self.worklist.pop() {
            let Some(slot) = gc.try_slot() else { continue };
            if slot.state.get() != SlotState::Unmarked {
                continue;
            }
            slot.state.set(SlotState::Marked);
            slot.cell.borrow().trace(&mut self.worklist);
        }

        // SWEEP：Marked -> Unmarked 并累计存活字节；Unmarked -> Free。
        let mut live_bytes = 0;
        for chunk in &mut self.chunks {
            for (idx, slot) in chunk.slots.iter_mut().enumerate() {
                match slot.state.get() {
                    SlotState::Marked => {
                        slot.state.set(SlotState::Unmarked);
                        live_bytes += mem::size_of::<Object>();
                    }
                    SlotState::Unmarked => {
                        slot.state.set(SlotState::Free);
                        // 槽位 generation 保留，不在这里或分配时清零
                        if !slot.in_free_list {
                            chunk.free_list.push(idx);
                        }
                    }
                    SlotState::Free => {}
                }
            }
        }
        self.bytes_allocated = live_bytes;
        self.next_gc_threshold = (live_bytes * 2).max(1024 * 1024);
    }
}
```

要点：

- 标记阶段借用的 `slot.cell.borrow()` 内只调用 `Object::trace`，后者只会把字段中的 `Gc` 入队（`Gc::trace` 不触碰其他 `RefCell`），不会嵌套借用导致运行时 panic。
- 即使同一对象被重复入队，弹出时状态已是 `Marked` 直接跳过；复杂度和内存上界为 O(V+E)。
- 若对象图非常深，迭代 worklist 不会耗尽 Rust 栈。

#### A.3 generation 与槽位复用

```rust
impl Slot {
    fn new(obj: Object, generation: u16) -> Self {
        Self {
            state: Cell::new(SlotState::Unmarked),
            generation: Cell::new(generation),
            cell: RefCell::new(Box::new(obj)),
        }
    }
}

impl Chunk {
    /// 返回槽指针与本次分配的 generation。
    fn allocate(&mut self, obj: Object) -> Option<(NonNull<Slot>, u16)> {
        let idx = self.free_list.pop()?;
        let next_gen = self.slots[idx].generation.get().wrapping_add(1);
        self.slots[idx] = Slot::new(obj, next_gen);
        self.allocated += 1;
        Some((NonNull::from(&mut self.slots[idx]), next_gen))
    }
}

impl Heap {
    pub fn alloc(&mut self, obj: Object) -> Gc<Object> {
        // ...
        let (ptr, gen_val) = /* chunk.allocate(obj) */;
        self.bytes_allocated += mem::size_of::<Slot>();
        Gc {
            ptr: Gc::<Object>::tag_pointer(ptr, gen_val),
            _marker: PhantomData,
        }
    }
}
```

- 新 chunk 的初始槽位 generation 为 0，第一次分配得到 1；释放槽位时保持 generation 不变，下一次复用递增到 n+1。
- 旧句柄 `handle_gen = n` 在槽位释放后 `state == Free` 被拒；槽位复用后 `slot.generation == n+1` 同样被拒。
- 注意 `u16` generation 在极端复用 65536 次后会回绕；如果要求严格防止 ABA，可考虑：
  - 扩展 generation 位宽（例如改用 side table 索引句柄，或 48 位地址下取更多高位）；
  - 至少在 debug 构建加全局分配计数/断言，并在文档注明 16 位回绕边界。
- 若采用 `SlotState::Unmarked/Live` 名称，需与 `docs/GC-DESIGN.md` 同步，不要在代码与文档使用两套状态名。

#### A.4 `bytes_allocated` 与内存护栏

- 统一统计单位：`alloc` 增加 `mem::size_of::<Slot>()`，`collect` 的 `live_bytes` 也加 `mem::size_of::<Slot>()`（或统一 `Object` 大小 + 堆外载荷估算），避免 `Box<Object>` 指针大小混入。
- 若需要更精确的内存护栏，后续再为数组/字符串/Map 载荷累加或按对象类型估算；当前至少先做到前后一致。

#### A.5 `Send`/`Sync` 收敛

- 为避免 `Gc` 在共享引用下触发 `RefCell` 数据竞争：
  - 仅有 `VM`/`Value` 跨线程**移动**需求时，保留 `unsafe impl Send for Gc<T>`，删除 `unsafe impl Sync for Gc<T>`；
  - `Value` 会因此自动变为 `Send` 但不是 `Sync`，宿主 future 可 `move` 拥有 `Value`，但不能通过 `Arc<Value>` 多线程共享；
  - 若未来需要跨线程共享，必须通过 `Arc<Mutex<...>>` 等显式同步封装，而不是让裸 `Gc` 实现 `Sync`。
- 在 `gc.rs` 的 `# Safety` 注释中同步修改契约说明。

#### A.6 测试与 `EVALIT_GC_STRESS`

新增：

1. **环引用测试**：构造 `a = [null]; a[0] = a;`（或两个对象互指）作为根执行 GC，断言标记完成且对象存活；去掉根后执行 GC，断言两个槽位均 `Free`。
2. **自引用测试**：`a[0] = a`。
3. **槽位复用 UAF 测试**：
   - 分配 `A`，不保留根，执行 `collect`，断言 `A.try_slot().is_none()`；
   - 再分配 `B`（应复用刚释放槽位），断言 `A.try_slot().is_none()` 且 `B.try_slot().is_some()`；
   - 若复用未发生，可循环分配直到填充该 chunk。
4. **共享 DAG 测试**：两个根指向同一对象，GC 后对象存活且只处理一次。
5. **GC 压力模式**：在 `VM` 构造/配置中读取 `EVALIT_GC_STRESS`（只读一次缓存 bool），在 `run_core` 安全点满足 `gc_stress || heap.should_collect()` 时执行 `gc_collect()`；同时确保所有临时 `Value` 持有者（例如 `get_value` 返回后尚未写入寄存器/栈的值、宿主 future 捕获值）都在根中，否则压力模式会暴露 rooting 漏点。可先在测试目标中开启，文档注明开销。

---

### WP-B：编译确定性（对应 R-02）

#### B.1 类型与排序规则

1. **函数声明顺序**
   - 首选：`TypeContext.functions` 改为 `BTreeMap<String, Box<FunctionDef>>`（按名称字典序稳定）；
   - 或者保留 `HashMap` 但 `lower_program` 收集 `Vec<&FunctionDef>` 后 `sort_by(|a, b| a.name.cmp(...))` 再 `declare_function`。
   - 推荐改 `BTreeMap`，让 `functions()` 迭代天然有序；如 `FunctionDef` 不含显式 name 或签名名称可能为匿名，需补充稳定 key（名称或声明索引）。

2. **结构体定义与字段表**
   - `TypeDef::Struct(StructDef { fields })` 的 `fields` 改为 `BTreeMap<String, Type>`（或 `Vec<(String, Type)> + 查找表`），消除 `decl_fields.keys()` 的不确定迭代。
   - 若需要保留源码声明顺序用于展示/诊断，使用 `Vec` 存顺序，另建 `BTreeMap` 索引；不要用 `HashMap` 做迭代来源。

3. **结构体字面量的求值与发射顺序**
   - 在 lowering 中维护 `seen: BTreeMap<String, ()>` 与 `ordered: Vec<(String, Value)>`：
     1. 按源码顺序遍历 `fields`，逐个求值右侧表达式（保持求值顺序与副作用语义）；
     2. 如字段重复，报告语义错误（或在 parser/语义阶段报错；至少在 lowering 前保证不静默覆盖）；
     3. 对声明中存在但字面量未提供的字段，按稳定顺序（声明顺序或字段名字典序）追加 `Null`；
     4. 按 `ordered` 顺序 `make_constant(name)` 并生成 `MakeStructField`。
   - `InstBuilder::make_struct` 的字段参数改为有序 `Vec<(Value, Value)>`（或 `BTreeMap<Value, Value>` 但 `Value` 需有稳定意义；推荐 `Vec` 保持顺序），并同步更新 `IrBuilder`、`FunctionBuilder`、codegen 与测试。

4. **审计所有影响产物顺序的集合**
   建议全局审计 `HashMap`/`HashSet` 的 `iter()`/`keys()`/`values()` 仅用于查找还是用于产生指令/常量/类型 id：
   - 已知安全：仅 `get` 查找、无输出顺序影响；
   - 已知危险：函数列表、结构体字段列表、任何未来用于生成符号表/常量池/指令顺序的集合；
   - 可加入检查清单到 `docs/TODO.md` 3.4。

#### B.2 跨进程确定性测试

- 在 `tests/correctness/determinism.rs` 增加固定脚本（多顶层函数、递归调用、结构体字面量、方法调用、控制流），连续编译多次比较 `Module::Display` 与常量/指令快照。
- 真正覆盖跨进程随机种子：可在测试中构造子进程执行当前测试二进制并带环境变量子模式，或提供一个 `examples/verify --dump` 的 CI 步骤，比较多次运行/两个进程的哈希；也可在单测中使用不同 `RandomState` 构造的 `HashMap` 入口验证排序函数本身。
- golden 目录新增一个“多函数 + 结构体字段”的快照，确保此后的顺序变化会触发 golden diff。

---

### WP-C：消除编译器 panic 与错误边界（对应 R-03）

#### C.1 `switch`：先报错，后实现

**短期最小修复（建议先提交）：**

在 `parse_statement` 增加：

```rust
Rule::switch_statement => {
    return Err(ParseError::with_message(
        pair.as_span(),
        "switch statement is not supported yet",
    ));
}
```

并加测试：包含 `switch` 的源码应返回 `Err(CompileError)`，而不是进程 panic。

**后续完整设计（如要支持 switch）：**

AST：

```rust
pub struct SwitchStatement {
    pub expr: ExpressionNode,
    pub cases: Vec<SwitchCase>,
}

pub struct SwitchCase {
    pub pattern: Pattern,
    pub body: BlockStatement,
}
```

语义/类型规则：

1. 判别式 `expr` 只求值一次；类型检查分析一次。
2. case 模式 MVP 仅支持 `Literal` 与 `Wildcard`：
   - `Literal` 与判别式做相等比较；
   - `Wildcard` 等价于 default（首个匹配优先）；语法若没有 default 可另行扩展。
   - `Identifier` / `Tuple` 明确报 `Unsupported`，避免“绑定还是常量”的歧义（后续若扩展再定义）。
3. case 之间不隐式贯穿（每个 block 结束跳转到 merge 块），若需要 fallthrough 再设计显式语法。

lowering 设计：

```text
entry:
    d = lower(expr)
    br_if(Eq(d, case0_pattern), case0_blk, test1_blk)
test1:
    br_if(Eq(d, case1_pattern), case1_blk, test2_blk)
    ...
    jump merge_blk
case_i:
    lower_block(body_i)
    jump merge_blk
merge:
    ...
```

每个 `Eq` 沿用现有 `Instruction::BinaryOp(Opcode::Equal)`，可保证确定性且复用 SSA/验证器；case 模式需要支持常量折叠或直接比较字面量时，按值类型生成对应比较。

#### C.2 函数/闭包边界重置 `loop_depth`

在语义分析进入函数/闭包时保存并清零，退出时恢复（注意错误路径也要恢复）：

```rust
fn analyze_function_body(&mut self, body: &BlockStatement, params: &[FunctionParam]) -> Result<(), SemanticError> {
    let saved_loop_depth = self.loop_depth;
    self.loop_depth = 0;
    self.symbol_table.enter_scope();
    for param in params {
        self.symbol_table.insert(&param.name, ());
    }
    let result = self.analyze_block(body);
    self.symbol_table.leave_scope();
    self.loop_depth = saved_loop_depth;
    result
}
```

要点：

- `break`/`continue` 在函数/闭包内无论外层是否处于循环，都视为 `BreakOutsideLoop` / `ContinueOutsideLoop`。
- 同时修复 `analyze_loop_statement` 等使用 `?` 提前返回导致 `loop_depth`/作用域未恢复的问题：可引入作用域守卫或在 `let result = ...; cleanup; result` 后返回，防止后续复用 analyzer 时状态泄漏（即使当前编译失败即丢弃 analyzer，也建议保持状态不变量）。
- lowering 的 `lower_function` 已使用独立 `ASTLower`（空 `loop_contexts`），语义修复后不会再进入 panic 路径；可再加 `debug_assert`/错误返回而非 panic 作为双保险。

#### C.3 通用可调用表达式调用

语义层：

- `analyze_call_expression` 允许任意 `ExpressionNode` 作为 `func`，分析 `func` 与所有 `args`；不要求必须是标识符或成员表达式（成员调用由 parser 转成 `CallMethod`）。
- parser 中 `f()()`、`(|x|{})(1)` 目前会生成嵌套 `Expression::Call`，应能通过语义并正确区分被调用者类型由运行期检查。

lowering 设计：

```rust
fn lower_call(&mut self, expr: CallExpression) -> Value {
    let CallExpression { func, args } = expr;

    // 统一从左到右：先求值被调用者，再求值实参
    match &func.node {
        Expression::Identifier(ident) => {
            if let Some(f) = self.builder.module().find_function(ident.name()) {
                let arg_vals = self.lower_args(args); // 求值实参
                return self.builder.call_function(f.id, arg_vals);
            }
            if let Some(var) = self.symbols.lookup(ident.name()) {
                let callable = *var.0; // 局部变量中的函数值
                let arg_vals = self.lower_args(args);
                return self.builder.make_call(callable, arg_vals);
            }
            // 环境函数/值：LoadEnv + CallNative（脚本语义允许运行期报错）
            let callable = self.builder.load_external_variable(ident.name().to_string());
            let arg_vals = self.lower_args(args);
            return self.builder.make_call_native(callable, arg_vals);
        }
        _ => {
            // 闭包表达式、调用结果、其他可调用表达式
            let callable = self.lower_expression(*func);
            let arg_vals = self.lower_args(args);
            return self.builder.make_call(callable, arg_vals);
        }
    }
}
```

注意：

- 对标识符为被调用者的既有路径保持 `Call`（直接字节码 `Call`）与局部变量 `CallEx`、环境 `CallNative` 的区分，避免破坏现有 ABI/性能。
- 对非标识符 callable 使用 `CallEx`（`Value::Function` 会生成 Symbol 操作数，运行期 `CallEx` 已支持 `Symbol` 和寄存器/栈中的函数对象；若 `callable` 是 `Value::Constant` 等非法调用值，运行期返回 `InvalidOperand`）。
- 如果 `Value` 后续支持闭包捕获，`make_closure` 返回的是变量（`MakeClosure` 指令写入临时变量），同样交给 `make_call`。
- 同时审核 `lower_expression` 与 `lower_binary` 的 `_ => unimplemented!`，确保语义分析对每个 AST 变体都有对应处理或明确拒绝；补测试覆盖 `Path`、`Tuple`、`Try`、`switch`、非标识符调用等。

---

### WP-D：闭包捕获语义（对应 R-04）

这是本项目中语义层与运行时层需要统一设计的部分。建议分两步走，先消除静默错误，再实现完整捕获。

#### D.1 短期兜底：拒绝跨边界的闭包捕获

如果暂不实现捕获，必须在语义分析阶段禁止闭包/函数读取外层局部变量：

- 将 `SymbolTable` 的值类型从 `()` 扩展为绑定信息，例如：
  ```rust
  enum BindingKind {
      Env,        // 环境变量（允许在任意函数/闭包内访问）
      Function,   // 顶层函数名（允许）
      Local,      // 普通局部变量/参数
  }
  ```
- 在进入函数/闭包时记录当前作用域边界；解析标识符时若命中外层 `Local`，返回 `ErrKind::Unsupported("closure captures outer variable")`（或“nested function captures outer variable”），只允许访问：
  - 当前函数/闭包自己的参数和局部变量；
  - 环境变量（`env.get`）；
  - 模块函数名字。
- 注意当前 `lower_identifier` 对函数名/环境回退处理；语义层需要对应识别，避免误伤已有的无捕获闭包测试。
- 这样程序会得到明确的编译错误，而不是运行期读取未初始化栈槽。

#### D.2 完整设计：按值捕获闭包

目标语义建议先定义为**创建闭包时按值捕获**（简单、可预测；后续如需可变共享再引入 cell）。

1. **IR 层新增指令**
   在 `src/compiler/ir/instruction.rs`、`builder.rs`、`ssabuilder.rs`、`codegen.rs`、`verifier.rs`、`runtime/vm.rs`、`bytecode.rs` 同步新增：
   - `Instruction::MakeClosure { dst: Variable, func: FunctionId, captures: Vec<Value> }`
   - `Instruction::LoadCapture { dst: Variable, index: usize }`
   - 对应 bytecode：
     - `Opcode::MakeFuncObj { dst, func_id, capture_count }`（参数按现有 `store_args`/`Push` 约定压栈，VM 弹出 capture_count 个值，构造 `FunctionObject { id, closure }` 并写回 dst）；
     - `Opcode::LoadCapture { dst, index }`（从当前帧的 closure 捕获表取 index 写入 dst）。
   - codegen `store_jump_args`/调用序列等不涉及新指令的栈规则，但 `MakeFuncObj` 需明确栈增量与验证器 `read/write/stack_delta`。

2. **运行时表示与帧**
   - `FunctionObject` 已有 `closure: Vec<Value>` 和 `Trace` 实现（`src/runtime/object.rs`），复用它。
   - `Instruction::Call`（直接命名函数）创建/调用时 closure 为空；
   - `Opcode::CallEx` 在寄存器/栈分支中已拿到 `Value::Object(obj)`，当 `Object::Function(func)` 时，除了读取 `func.id` 还要保留 `obj` 作为 closure 句柄传给 `open_frame`；
   - `Opcode::Call` / `CallEx(Symbol)` 知道直接函数 id，也可能由函数引用（`get_value(Operand::Symbol)` 创建的 FunctionObject 为空捕获）调用；
   - `State::open_frame` 签名扩展为 `open_frame(callee_pc, closure: Option<Gc<Object>>)`；
   - `Frame`（`src/runtime/vm.rs` 的 `struct Frame { return_pc, base }`）增加 `closure: Option<Gc<Object>>`；
   - `VMRoots` 的 `Trace` 实现中追踪每个 `Frame.closure`（避免被 GC 回收，尤其闭包正在执行/等待 GC 时）；
   - `LoadCapture` 从当前 `Frame.closure` 取 `Object::Function(f).closure.get(index)`；没有 closure 或 index 越界返回 `RuntimeError::internal`；
   - 注意 `open_frame` 前不要长期持有 `borrow()`，先复制 `FunctionId`/`Gc` 后释放借用，避免 `CallEx` 调用的递归/分配导致借用冲突。

3. **Lowering 作用域与捕获分析**
   当前 `ASTLower` 只有一个 `symbols: SymbolTable<Variable>`；改为每个函数/闭包拥有独立局部表，并明确父作用域：

   ```rust
   struct FunctionLowerEnv {
       /// 本函数/闭包自己的局部变量（参数 + let/循环变量）
       locals: SymbolTable<Variable>,
       /// 外层可见变量的 IR Value（闭包捕获候选），不含当前 locals
       outer: Option<...>,
       /// 已捕获变量：name -> capture index
       captures: Vec<(String, Value)>, // 外层 IR Value
       capture_indices: HashMap<String, usize>,
   }
   ```

   实现方式二选一：
   - **方案 1（推荐）**：在语义分析阶段做 free-variable 分析，给每个函数/闭包附带“自由变量集合及绑定顺序”；lowering 在函数入口为捕获变量分配 `LoadCapture` 变量并插入函数局部表。好处：捕获顺序确定、无需 lowering 时回溯外层运行值、语义错误可提前报告。
   - **方案 2**：lowering 时当函数体内 `lookup` 在 `locals` 未命中、但外层作用域存在时，记录捕获名并把外层 `Value` 放进 `captures`；在该函数体内的使用处生成 `LoadCapture` 临时变量。需要保证捕获顺序由 AST 遍历顺序决定（同一源文件确定）且避免先使用后捕获；若函数体分块/循环内首次使用，在函数入口统一预加载更容易保证 SSA 支配关系。

   推荐方案 1 + 函数入口预加载：

   ```text
   // 函数入口（params LoadArg 之后）
   for (idx, cap_name) in captures.enumerate() {
       let tmp = builder.load_capture(idx); // Instruction::LoadCapture
       locals.insert(cap_name, tmp);
   }
   // 函数体正常 lower，locals 命中即可
   ```

   在闭包表达式创建点（外层 lowering）：

   ```text
   let func_id = lower_function_body(...); // 已生成 IrFunction
   if captures.is_empty() {
       Value::Function(func_id)
   } else {
       let capture_vals: Vec<Value> = capture_exprs in outer scope;
       builder.make_closure(func_id, capture_vals) // 返回临时变量 Value
   }
   ```

   `MakeClosure` 的 captures 按捕获索引顺序求值；lowering 再次保证与函数入口 `LoadCapture` 的 index 对齐。

4. **函数项与闭包边界**
   - 顶层 `fn` 默认不允许引用外层局部变量（除非定义为嵌套函数并明确允许多层捕获；建议 MVP 仅允许闭包捕获，嵌套 `fn` 不允许捕获或同样按闭包处理）。
   - `lower_program` 声明顶层函数与降低函数体仍保持确定性顺序（结合 WP-B）。
   - 闭包内 `return`/`break` 作用域由 WP-C 的语义规则保证。

5. **GC 与验证器**
   - `FunctionObject` 的 `closure: Vec<Value>` 已在 `Trace` 中遍历；确保 `Value::Object` 字段均被追踪（已有实现，补测试）。
   - `VMRoots::trace` 必须新增 `frames` 中 `closure` 的追踪，否则闭包对象可能在调用期间被 GC 回收（尽管其捕获值中若有对象也需根）。
   - 验证器需新增 `MakeFuncObj`/`LoadCapture` 的读写/栈效应与测试；如果 `MakeFuncObj` 压栈捕获值，注意 `Opcode` 的 stack_delta 是 `-capture_count`（弹出）还是显式 `Pop` 指令序列，需与 codegen 一致，并加入堆栈模拟。
   - 新增测试：
     - `let x=10; let f=||{return x;}; f()` 返回 10；
     - 闭包捕获对象数组后，外层修改/GC 不破坏捕获值；
     - 闭包作为变量存储、传递、从函数返回后调用；
     - 嵌套闭包/多次调用；
     - 捕获值在 GC 压力下存活。

---

### WP-E：统一求值顺序（对应 R-05）

建议在语言文档/注释中明确以下顺序（若已有规范以规范为准，但代码必须统一）：

- 表达式按从左到右求值；
- 二元运算：先 lhs 再 rhs（短路运算保持短路，不先求 rhs）；
- 数组/Map 字面量：元素从左到右（Map 每个 key、value 按源码顺序）；
- 函数/方法调用：先求值可调用者/接收者，再从左到右求值实参；
- 赋值：`lhs = rhs` 先求值目标对象/索引（若动态属性/索引），再求值 rhs，最后执行写入；
- 索引读写：`obj[idx]` 和 `obj[idx] = v` 均先 object，再 index，后者再 value；
- 属性赋值：`obj.prop = v` 先 object，再 value；
- 切片：先 object，再 range 的 begin/end；
- 结构体字面量：显式字段按源码顺序求值并检查重复字段；缺失字段按稳定顺序补 `Null`；发射顺序与求值顺序一致。

对应修改点：

| 函数 | 修改 |
|------|------|
| `lower_index_set` | `object` → `index` → `value`（当前是 value → object → index） |
| `lower_set_property` | `object` → `value` |
| `lower_call_method` | `object` → args 左到右（当前 args → object） |
| `lower_assign` | 目标（当前仅标识符也可统一）→ value |
| `lower_slice` | `object` → range（当前 range → object） |
| `lower_call` | 可调用者 → args（对标识符路径无副作用但统一顺序） |
| `lower_struct_expr` | 使用有序 Vec + 重复字段错误 + 稳定补齐（结合 WP-B） |
| `lower_binary` | 已先 lhs 再 rhs，保持；短路 `lower_short_circuit` 已正确避免无条件求值 |

验证：添加带副作用的测试（宿主 native 函数记录调用顺序、或通过可变数组/宿主对象计数器），断言 `obj[idx] = value`、`obj.prop = value`、`recv.method(arg)`、`obj[a..b]` 的求值顺序；全量回归确认没有依赖旧顺序的测试需要更新。

---

### WP-F：验证器加固（对应 R-06）

#### F.1 用穷尽匹配替代手写通配

当前 `read_operands`、`write_operands`、`stack_delta` 对未列出的 opcode 使用 `_` 默认值，导致 `CallMethod` 漏写完全不被编译器提醒。建议：

- 为 `Opcode` 提供集中的 effect 描述（至少移除 `_ => Vec::new()` 的兜底，或新增 `OpcodeEffects` 表），让新增 opcode 必须同步填写；
- 在 `verifier.rs` 中：
  - `write_operands` 增加 `Opcode::CallMethod => vec![Operand::Register(RETURN_REGISTER)]`，或至少在 `traverse` 的调用集合加入 `Opcode::CallMethod`；
  - 明确 `Call`/`CallEx`/`CallNative`/`CallMethod` 都写 `R0`，且 `Ret` 读 `R0`；
  - 为 `Not`/`Neg` 等单目运算只读取 `operands[1]`（检查当前 `read_operands` 是否把 `operands[2]` 也放进读取列表——若 `operands[2]` 恒为 immediate 则无寄存器误报，但语义上应精确）。
- 增加“逐 opcode 构造最小合法/非法模块”的验证器单测，或对现有所有编译测试模块调用 `verify` 并断言成功，防止漏项。

#### F.2 修复重复入口检查

```rust
let mut entries = vec![0usize];
for (function_id, entry) in &self.module.symtab {
    if *entry >= len {
        return Err(VerifyError::FunctionEntryOutOfBounds { /* ... */ });
    }
    entries.push(*entry);
}
entries.sort_unstable();
// 先去重前检查重复，保留 DuplicateFunctionEntry 的语义
for window in entries.windows(2) {
    if window[0] == window[1] {
        return Err(VerifyError::DuplicateFunctionEntry { entry: window[0] });
    }
}
// 此时 len == symtab.len() + 1
```

补充测试：两个函数共享同一入口、函数入口与主程序入口 0 重合，都应返回 `DuplicateFunctionEntry`。

#### F.3 增加边界与结构检查

- 常量操作数：`LoadConst`、`LoadEnv`、`PropGet`、`PropSet`、`MakeStructField`、`MakeSlice`/Range 相关常量索引必须在 `module.constants` 范围内；`PropGet/PropSet` 的字符串常量类型正确。
- 符号操作数：`Call` 的 immediate 函数 id、`CallEx` 的 `Operand::Symbol(id)` 必须在 `symtab` 中存在；`CallMethod` 的内建 id/host 常量为负数时的补码常量索引需合法。
- 目标区间：`Jump`/`BrIf` 目标必须位于当前函数范围 `[start, end)`；函数最后一条指令：函数区间要求 `Ret`，主程序允许 `Ret` 或 `Halt`（`check_terminators` 当前区分不够细，可加强）。
- 错误类型：将栈高度合并不一致从 `StackUnderflow` 改为专门的 `StackHeightMismatch`（属于诊断改进）；栈边界 `STACK_MAX` 检查保持。
- 验证器在 `compile_inner` 中仍应保持编译期强校验；增加 `examples/verify` 对坏字节码的更多用例。

---

### WP-G：运行时语义与对象模型清理（对应 R-08）

#### G.1 字符串统一

推荐统一以 `Value::String(Arc<str>)` 为主表示，移除或停止使用 `Object::String`（除非宿主 API 明确需要包装对象）：

- 在 `Value` 上直接实现：
  - `index_get(&Value::String, index)`：按字符索引返回单字符字符串，越界返回 `IndexOutOfBounds`；
  - `make_slice(&Value::String, range)`：按字符范围构造新 `Arc<str>`，正确处理 UTF-8 边界与 `RangeTo/RangeFrom/Full`；
  - `make_iterator(&Value::String)`：按 `chars()` 产生迭代器；
  - `property_get(&Value::String, prop)`：至少支持与 `Object::String` 一致的属性（如 `"len"`），或明确不支持并报错；
- `builtin.rs` 的字符串方法（`len`、切片、字符访问等）统一使用同一长度单位。建议 `.len()` 返回 Unicode 标量字符数 `text.chars().count()`；`index_get`/`slice`/迭代也按字符索引，并增加多字节（如 `"你好"`、emoji）测试。若决定坚持字节语义，则必须把索引/切片也改为字节并明确文档，不能两边混用。
- 如宿主对象需要 `Object::String`，可保留但将其方法委托同一套逻辑，避免分叉。

#### G.2 Map 与 Range 迭代

- `Object::Map::make_iterator`：定义迭代产出的值。结合现有 `for` 支持 tuple pattern 的 lowering（`lower_pattern` 对 tuple 通过 `index_get(0/1)`），建议产出 2 元数组 `[key, value]` 或明确按语言规范产出；增加 `for (k, v) in map` / `for k in map` 测试。若暂不实现，应返回明确的 `RuntimeError::Unsupported` 而不是空迭代器静默跳过。
- `Range::From`：`make_iterator` 不应硬编码只产生 100 项；设计 `Range` 迭代器状态保存 `current` 与 `end: Option<i64>`/inclusive 标志，`From` 代表无上界，由 VM step limit / 用户 `break` 终止。增加 `for i in 1..`（带 break）测试与 `RangeTo`/`RangeToInclusive` 边界测试。

#### G.3 `Constant::Object`、一元运算与相等语义

- `Constant::Object`：当前 `Value::from_constant` 静默返回 `Null`（`src/runtime/value.rs`）。在常量对象真正可用之前，建议从 `Constant` 枚举中移除或让 `from_constant` 返回错误/在编译期拒绝，避免静默错误。
- `Not` / `Neg` 分开实现：
  ```rust
  Opcode::Not => {
      let v = self.get_value(operands[1])?;
      self.set_value(operands[0], Value::Bool(!v.is_truthy()))?;
  }
  Opcode::Neg => {
      let v = self.get_value(operands[1])?;
      let out = match v {
          Value::Int(i) => Value::Int(i.saturating_neg()),
          Value::Float(f) => Value::Float(-f),
          other => return Err(RuntimeError::invalid_operation(/* Neg */, ...)),
      };
      self.set_value(operands[0], out)?;
  }
  ```
  静态类型拒绝非法组合的前提下，动态路径也得到一致且不 panic 的行为；`i64::MIN` 使用 saturating 或返回明确 overflow 错误。
- 对象运算/相等：明确 `equal_values` 对跨类型（Object vs 基础值）返回 `false` 还是错误；建议与类型系统一致，跨类型比较返回 `false`，`Object` 与同类型对象按引用或结构相等定义并测试，不调用未实现的 `Object::equal` 占位返回错误。
- 护栏：评估是否把 step/timeout/memory 检查改为每次循环检查或保留间隔但在文档明确；若 `with_step_limit(1)` 期望严格 1 步，应改为每步检查（性能影响可后续优化）。同时把 `EVALIT_STEP_LIMIT`/`EVALIT_TIMEOUT_MS`/`EVALIT_MEMORY_MB`/`EVALIT_GC_STRESS` 接到 `VM::new`/测试支持层，兑现 `AGENTS.md` 与 `docs/TODO.md` 的承诺。

---

### WP-H：代码组织与工程质量（对应 R-09）

1. **清理告警与死代码**
   - 先运行 `cargo build` 与 `cargo clippy --lib --tests` 记录基线，按模块删除/标注 `#[allow(dead_code)]` 不允许的遗留代码：
     - `runtime/object.rs` 旧 `Object::call` / `UserFunction` / `Immd` / `TupleObject`（先确认无测试/宿主 API 使用）；
     - `gc.rs` 未使用方法与 `DummyTrace`；
     - `parser.rs` 未使用入口；
     - `ir/cfg.rs` 未使用布局算法/结构；
     - 未使用 import。
   - 清理后将 `cargo clippy --lib --tests` 纳入本地检查（CI 可先不强制，避免既有告警一次性卡住；`src/runtime/value.rs` 的 `approx_constant` 既有告警可单独修）。

2. **同步文档与 TODO**
   - 更新 `docs/GC-DESIGN.md` 与 `src/runtime/vm/gc.rs` 的状态机/ generation/ allocations 口径；
   - 在 `docs/TODO.md` 增补 Phase 5（代码审查修复）或把 R-01~R-09 拆成勾选项，避免“Phase 1/2 已完成”与实现偏差；
   - `AGENTS.md` 的环境变量命令与实现对齐（实现或明确标注未接线）。

3. **测试补充清单**
   - `tests/feature`：闭包捕获（若实现）、求值顺序、字符串 UTF-8、Map/Range 迭代、一元运算；
   - `tests/correctness`：跨进程/多次编译确定性、验证器边界（常量/symtab/重复入口/CallMethod R0）；
   - `tests/regression`：GC 环/槽位复用（可作为 lib 单测或 system 测试）、多函数+结构体 golden；
   - `tests/system`：`EVALIT_GC_STRESS` 下的完整系统测试。

---

## 4. 分阶段实施顺序与验收

建议按“先数据正确性，再语义正确性，再清理”的顺序独立提交，避免一次改动过大难以定位。

| 批次 | 工作包 | 变更摘要 | 验收 |
|------|--------|----------|------|
| 1 | WP-A | GC 迭代标记、generation 保留、字节统计、去掉无条件 Sync、环/复用测试 | `cargo test --lib`、`cargo test --test smoke`、`EVALIT_GC_STRESS=1 cargo test`（需先接线） |
| 2 | WP-B | 函数表/结构体字段改有序、结构体字面量有序发射、确定性测试 | `cargo test --test correctness`、`cargo test --test regression`（golden）、两次进程 dump 哈希一致 |
| 3 | WP-C | switch 解析错误、函数/闭包 loop_depth 边界、通用调用 lowering、panic 审计 | `cargo test --all-targets --no-fail-fast`、新增 panic 回归用例 |
| 4 | WP-D | 先拒绝捕获（或直接实现捕获）→ `MakeFuncObj`/`LoadCapture`/Frame closure/GC trace → 捕获测试 | `cargo test --test feature`、`cargo test --test system`、GC 压力下闭包测试 |
| 5 | WP-E | 统一求值顺序、重复字段语义 | 求值顺序测试 + 全量回归 |
| 6 | WP-F | 验证器 CallMethod/重复入口/边界检查、穷尽匹配/测试 | `cargo test --lib`、`cargo test --test correctness -- verify`、坏字节码用例 |
| 7 | WP-G | 字符串统一、Map/Range 迭代、Not/Neg、Constant::Object、护栏环境变量 | 相关 feature/system 测试 + 全量回归 |
| 8 | WP-H | 清理告警/dead code、同步文档/TODO、补充 CI/文档命令 | `cargo clippy --lib --tests`（告警清零或记录白名单）、文档与实现一致 |

### 推荐的具体提交粒度

1. `fix(gc): iterative mark and preserve slot generation`
2. `fix(compiler): deterministic function and struct field ordering`
3. `fix(compiler): reject switch and isolate loop scope in functions/closures`
4. `fix(compiler): support general callable expressions in lowering`（或与 3 合并）
5. `fix(closures): reject outer captures first` → 后续 `feat(closures): capture values in function objects`
6. `fix(compiler): unify expression evaluation order`
7. `fix(verifier): track CallMethod return register and validate operands`
8. `fix(runtime): unify string operations and complete iteration semantics`
9. `chore: remove dead code, sync docs and test env guards`

每个提交后至少跑：

```bash
cargo test --lib
cargo test --test smoke
```

涉及编译产物/IR 的提交追加：

```bash
cargo test --test feature
cargo test --test correctness
cargo test --test regression
```

最终合并前按 `AGENTS.md` 跑完整回归：

```bash
cargo test --all-targets --no-fail-fast
cargo test --no-default-features
cargo test --features serde --all-targets
```

---

## 5. 复现记录与定位速查

| 项 | 复现/定位 |
|----|-----------|
| GC 递归/ generation | `src/runtime/vm/gc.rs:256-261, 318-337, 350-408`；`gc_keeps_reachable` 在 `gc.rs:475-493` |
| 非确定性 | `src/compiler/lowering.rs:63-65`（`type_cx.functions()`）、`lowering.rs:460-491`（struct fields `HashMap`）、`src/compiler/typing.rs`（`functions: HashMap`）、`src/compiler/ir/builder.rs`（`make_struct` 遍历 `HashMap`） |
| `switch` panic | `cargo run -q --example verify -- <含 switch 的脚本>` → `src/compiler/parser.rs:185` |
| 闭包 break panic | `loop { let f = || { break; }; }` → `src/compiler/lowering.rs:783`；语义 `loop_depth` 见 `src/compiler/semantic.rs:143-198, 273-289, 514-525` |
| 非标识符调用 panic | `(|x| { return x; })(1);` → `src/compiler/lowering.rs:555` |
| 闭包捕获错误 | `let x = 10; let f = || { return x; }; let y = f();` 编译后函数体只读自身 `[rbp+0]`，无捕获加载 |
| 求值顺序 | `lowering.rs:421-434`（index set）、`:444-458`（set property）、`:494-507`（call method）、`:560-568`（assign）、`:626-634`（slice） |
| 验证器 CallMethod | `src/compiler/verifier.rs:280-282`（调用写 R0 列表）、`:424-462`（`write_operands`） |
| 验证器重复入口 | `src/compiler/verifier.rs:165-174`（`dedup` 后检查窗口） |
| 文档偏差 | `docs/GC-DESIGN.md`（状态机/generation 设计 vs `gc.rs`）；`docs/TODO.md`（Phase 1/2 勾选与实现覆盖）；`AGENTS.md` 环境变量命令未在 `src/` 读取 |

---

## 6. 改造实施记录（2026-12-15）

按“修复一处、提交一次”的顺序实施，所有提交均未 push：

| 提交 | 工作包 | 内容 |
|------|--------|------|
| `506b564` | WP-A | GC 迭代标记、generation 保留、`size_of::<Object>()` 统计口径、去掉 `Gc: Sync`，补环/复用/字节测试 |
| `670d4b2` | WP-B | 函数与结构体字段有序化，结构体字面量按源码顺序求值/发射，跨进程哈希一致 |
| `0f5f32d` | WP-C | `switch` 编译错误、函数/闭包 `loop_depth` 边界、通用可调用表达式 lowering |
| `9e946c2` | WP-D | 闭包按值捕获：`MakeFuncObj`/`LoadCapture`/`Frame.closure`，捕获值参与 GC trace |
| `be900a0` | WP-E | 统一赋值/索引/属性/方法调用/切片求值顺序 |
| `e3d5f81` | WP-F | 验证器补 `CallMethod` R0、重复入口、常量/symtab/跳转/终止符检查 |
| `f7bfed8` | WP-G | `Not`/`Neg` 分离；字符串按字符统一；`split`、Map 迭代、`RangeFrom` 无上界；护栏环境变量 |
| 本批次 | WP-H | 未使用 import/GC 死代码清理；`GC-DESIGN`/`TODO` 与实现同步 |

验证摘要：

- `cargo test --all-targets --no-fail-fast`：全绿；
- `cargo test --features serde --all-targets`：全绿；
- `EVALIT_GC_STRESS=1 cargo test --all-targets --no-fail-fast`：全绿；
- 多函数 + 结构体字面量脚本连续 6 次 `verify --dump | sha256sum` 哈希一致；
- 闭包捕获脚本连续 4 次 dump 哈希一致。

尚未处理：R-09 中其余历史 dead code（`NaturalLoop`/`DomExt`/`Instructions`、旧 AST 节点等）仍未清零；它们不影响正确性，留作后续清理。
