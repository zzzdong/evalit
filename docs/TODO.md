# evalit 架构重构 TODO 追踪

> 基于 `docs/ARCH-REFACTOR-FROM-BIUJS.md` 与 `docs/GC-DESIGN.md`
> 规则：每项勾选前必须跑通过相关测试；Phase 结束需全量绿

---

## Phase 1：值表示与 GC 重构 (核心) ✅ 完成

> 实现位置注：GC 核心放在 `src/runtime/vm/gc.rs`（非原计划 `src/vm/gc.rs`），
> `NativeSpec` 在 `src/runtime/vm/native.rs`；其余按计划。

### 1.1 类型系统重写 ✅
- [x] `src/runtime/value.rs`：`Value` 改枚举，`Object(Gc<Object>)`，移除 `ValueRef`
- [x] `src/runtime/object.rs`：`Object` 改具体枚举 (`Ordinary`/`Array`/`Function`/`NativeFunction`/...)，移除 `dyn Object` trait
- [x] `src/runtime/vm/gc.rs`：`Slot`/`SlotState`/`Gc<T>`/`Heap`/`Worklist`/`Trace` 完整实现
- [x] `src/runtime/vm.rs`：`State.data_stack: Box<[Value]>` (堆上，tokio 栈约束)，`registers: [Value; 16]`
- [x] `src/runtime/environment.rs`：`EnvVariable` 存 `Value` 而非 `ValueRef`
- [x] `src/bytecode.rs`：`Constant` 适配新 `Value`
- [x] `src/compiler/codegen.rs`：`Operand` 适配新 `Value`，`LoadConst` 处理对象常量
- [x] `src/compiler/regalloc.rs`：栈槽类型 `ValueRef` → `Value`
- [x] `src/lib.rs`：导出调整，移除 `ValueRef`/`Object` trait 导出

### 1.2 GC 集成 ✅
- [x] `VM::new` 初始化 `Heap`
- [x] `VM::run` 循环开头加入 `gc_safepoint()`
- [x] `VM` 实现 `Trace`：枚举 `data_stack[0..rsp]`、`registers`、全局对象、Realm
- [x] 工厂方法：`vm.new_object()`、`vm.new_array_object()` 等委托 `heap.alloc()`
- [x] `Value` 实现 `Trace` (仅 `Object` 变体递归)

### 1.3 验收测试 ✅
- [x] `cargo test --lib` 全绿
- [x] `cargo test --test test_smoke` 全绿
- [x] `cargo test --test test_system` 全绿
- [x] `cargo test --test test_correctness` 全绿
- [x] `EVALIT_UPDATE_GOLDEN=1 cargo test --test test_bytecode_golden` 重生成无语义差异
- [x] `EVALIT_GC_STRESS=1 cargo test` 全绿

---

## Phase 2：NativeSpec 零名字分派 + 字节码验证器

### 2.1 NativeSpec 实现
- [x] `src/vm/native.rs` (新建)：`NativeSpec`/`NativeFunctionObject`/注册宏
- [x] 内建函数迁移：`Environment::define_function` 存 `NativeFunctionObject { spec: &SPEC }`
- [x] `VM::run` `CallNative`/`CallMethod` 从 `spec.call`/`spec.construct` 取入口
- [x] 删除所有名字匹配：`StringOp::from_name`/`set_like_method`/arity 表等
- [x] `src/compiler/codegen.rs`：内建注册适配 `NativeSpec`

### 2.2 字节码验证器
- [x] `src/compiler/verifier.rs` (新建)：栈模拟/寄存器活跃/跳转目标/phi 参数/函数边界
- [x] `src/compiler.rs::compile_inner` 末尾集成 `verifier::verify(&module)?`
- [x] CLI 增加 `verify` 子命令 (`examples/verify.rs`)
- [x] 构造坏字节码单测验证拦截：栈不平衡、跳转越界、phi 参数错位、Ret 栈不平

### 2.3 验收测试
- [x] `grep -r "call_native_by_name\|StringOp::from_name\|set_like_method" src/` = 0
- [x] `cargo test --lib` 全绿
- [x] `cargo test --test test_bytecode_golden` 无回退
- [x] 手动验证：`evalit verify bad_bytecode.bin` 非零退出

### 2.4 验证器抓出并修复的真实缺陷
- [x] **幽灵 CFG 边**：`Block::emit` 会丢弃已 seal 块里的指令，但 `ControlFlowGraph::emit`
      仍然记录了前驱边，导致同一前驱在表里出现两次，SSA 阶段给同一条跳转边
      追加了两份 phi 实参（`zip` 静默截断，运行期表现为「值偶尔是错的」）。
- [x] **多余的 phi**：`for` 循环里嵌 `while` 时，`while` 的循环变量在支配边界闭包
      传播下被放到 `for` 头块，但该变量在头块里是死的（每轮都会重新赋值），
      预前驱提供不出实参。改用经典 pruned SSA（按 live-in 剪枝）后消失。

### 2.5 零名字分派的落地方式
- [x] 方法名在**语义分析**阶段解析成 `BuiltinMethod` id；解析不到就是编译错误
      （`ErrKind::UnknownMethod`），运行期不再有名字匹配。
- [x] IR 指令 `Instruction::PropertyCall` → `Instruction::MethodCall`，方法名不再
      进入 IR（也不必进常量池）。
- [x] 字节码 `call_method` 的操作数携带**方法 id**，VM 按 id 取静态 `NativeSpec`。
- [x] 宿主注册的 native 函数此前是占位实现（调用必然报 `Internal`），现在真正
      可用：`NativeFunctionObject::Host` 承载闭包，`Callable` 的 `&mut self` 改为
      `&self` 以便用 `Rc` 共享。
- [x] 顺带修好字符串方法：旧实现只处理 `Object::String`，而字面量实际是
      `Value::String` 直存，因此字符串方法此前根本调不到。

---

## Phase 3：验证基建与工程质量

### 3.1 三档护栏
- [x] `VM::run` 循环：step/timeout/memory 检查 (间隔 `GUARD_CHECK_INTERVAL=1024`)
- [ ] ~~`BudgetAllocator` 全局分配器~~（**按需延期**：当前 `heap.bytes_allocated()` 已覆盖
      运行期主要内存消耗——用户脚本创建的 GC 对象。宿主侧 Rust Vec/String 分配是
      编译期常量，运行期不涨。真正需要完整全局分配器时（如 test262 runner）再做。）
- [x] 环境变量：`EVALIT_STEP_LIMIT`/`EVALIT_TIMEOUT_MS`/`EVALIT_MEMORY_MB`
- [ ] 单测/集成测默认开启护栏（当前通过环境变量显式开启）

### 3.2 逐 test ID 基线 + 比较器
- [x] 测试框架产出 `artifact.jsonl` (test_id, status, error)
      - `tools/run-tests.ps1` / `run-tests.sh` 已内置解析 `cargo test` 输出 → artifact.jsonl
      - test_id 格式 `<组件>::<用例路径>`，status ∈ {passed, failed, skipped}
- [x] `tools/compare_artifacts.py`：对比 baseline/current，检测状态互换
- [x] CI 集成：`.github/workflows/rust.yml` 现在用 `EVALIT_ARTIFACT=1 bash tools/run-tests.sh all,lib`
      一次性跑完全部组件（含单元测试），产出 artifact.jsonl，然后 compare_artifacts.py
      非零退出码让 CI 失败
- [x] `docs/test-baseline.jsonl` 作为基线快照（2026-12-15，309 条全通过）

### 3.3 文档数字自动生成
- [x] `tools/gen_doc_numbers.sh` + `gen_doc_numbers.ps1`：从 artifact 汇总通过率
- [x] `README.md` 已有 `<!-- doc-numbers -->` 标记，已更新为 **100.00%**（309/309，2026-12-15）
- [x] CI 里自动执行（先保证不回退，doc-numbers 刷新作为附带收益）

### 3.4 确定性编译补全 ✅
- [x] 审计所有 `HashMap`/`HashSet` → `BTreeMap`/`BTreeSet` (迭代顺序)
      - 编译器侧：`codegen.rs` block_map、`symbol.rs` variables、`typing.rs` type_defs/name_to_id、
        `ssabuilder.rs` VersionStack/BlockVarVersions、`cfg.rs` SCC HashSet、
        `bytecode.rs` symtab（顺便去掉 Display 里的手动 sort）、`compiler.rs` symtab
      - 运行时侧：`object.rs` OrdinaryObject.properties、`structobject.rs` fields
      - 测试侧：`verifier.rs` / `tests/correctness/verifier.rs` Module 构造代码
      - 保持不变（纯 lookup / 宿主 trait）：`convert.rs` HashMap serde impl、
        `compiler/ast/interpreter.rs` 旧解释器（已废弃）、`unit_tests.rs` 测试辅助
- [x] `codegen.rs` `block_map`/`insts` 确认有序（block_map 已改 BTreeMap，insts 本来就是 BTreeMap）
- [x] 连续 3 次 `cargo build` 产出字节码完全一致 (diff 为空) ✅ golden 未回退

---

## Phase 4：按需语义模块 (后续)

- [ ] `IndexedElements` 数组单一所有者 (加数组 splice/accessor 时)
- [ ] `FrameCompletion` + `EhRegion` + `SehStack` (实现 try/catch/finally 时)
- [ ] 生成器快照仅存帧几何 (实现生成器/async 时)
- [ ] WTF-8 字符串 (需正确处理孤立代理位时)
- [ ] RegExp 翻译层 (加正则支持时)

---

## 进行中 / 待办 (实时更新)

### 当前焦点
- [ ] **Phase 3.2**：让测试框架产出 `artifact.jsonl` + 生成 `docs/test-baseline.jsonl` 基线
- [ ] **Phase 3.1 BudgetAllocator**：全局分配器 + 原子计数（当前 VM 用存活字节估算）

### 已完成（本轮改造，2026-12-15）
- [x] **TODO.md**：Phase 1 子项全部补勾，Phase 3.1/3.3 已落地项补勾
- [x] **Phase 3.4 确定性编译**：编译器侧 + 运行时侧 HashMap/HashSet → BTreeMap/BTreeSet 全量改造，
      涉及 9 个文件；`bytecode.rs` symtab 改 BTreeMap 后去掉了 Display 里的手动 sort；
      golden 未回退，clippy 0 warning
- [x] **Phase 6 dead code 清理**：删除 `NaturalLoop`、`DomExt` trait、
      `Instructions` + `InstructionsIterator` 三处无外部引用的结构体

### 阻塞项
- 无

### 已完成（历史）
- [x] **Phase 1**：值表示与 GC 重构（`Value` 枚举 / `Object` 具体枚举 / `Gc<T>` 精确 GC /
      单数据栈 + 显式帧）
- [x] **Phase 2**：NativeSpec 零名字分派 + 字节码验证器
- [x] **异步与 Rust 集成**：VM::run/run_async、tokio 可 Send、Promise(TaskId)、
      serde 桥接、HostObject 双向同步、网关示例
- [x] **Phase 5 正确性修复**（WP-A ~ WP-G）
- [x] **Phase 3.1 护栏接入**：step/timeout/memory 检查 + 环境变量

---

## 追加轮次：异步与 Rust 集成（2026-12-15）

### A1 异步模型
- [x] 删掉 `async` cargo feature：`VM::run`（同步）与 `VM::run_async`（异步）始终都在
- [x] `VM` 是 `Send`：`Gc<T>` 实现 `Send`/`Sync`、字符串改 `Arc<str>`、迭代器 `+ Send`
- [x] promise 改为 `Value::Promise(TaskId)`；任务表由 VM 独占、不参与 GC
- [x] 宿主异步函数：`Environment::define_async_function`
- [x] 根守卫 `VM::root(&value)`：future 捕获的 `Value` 必须钉住
- [x] `State.data_stack` 改 `Box<[Value]>`：VM 移动不再在栈上拷 ~100KB
      （tokio 工作线程只有 2MB 栈，否则网关示例直接栈溢出）
- [x] 栈预算钉死在 128KB（`tests/system/stack_usage.rs`，CI 也跑）
- [x] `Script`：编译与执行分离，可挂护栏，`run` / `run_blocking` 两个入口

### A2 Rust 集成
- [x] `ToValue` / `FromValue` 公开且统一（原先有两份同名私有 trait）
- [x] serde 桥接（`serde` feature）：`Value: Serialize`、`to_value` / `from_value` /
      `value_to_json` / `json_to_value`
- [x] 宿主对象 `HostObject`：字段读写直接落到宿主数据（双向），方法可注册
- [x] 宿主方法名在编译期校验；运行期按接收者分派
- [x] 需要堆的宿主值延迟物化（`Environment::insert_host` / `insert_host_object`）
- [x] HTTP 网关示例（`examples/gateway.rs`）：tokio + hyper，四种用法实测通过

---

## 追加轮次：代码审查修复（2026-12-15）

依据 `docs/CODE-REVIEW.md` 的 R-01～R-09 逐项落地，已按工作包独立提交：

### Phase 5：正确性与语义修复
- [x] WP-A GC：迭代标记（不再递归展开对象图）、槽位复用保留并递增 generation、
       统一存活字节统计、去掉不安全的 `Gc: Sync`；补环引用/自引用/槽位复用 UAF/字节统计测试
- [x] WP-B 确定性：函数表与结构体字段改有序容器，结构体字面量按源码顺序求值/发射；
       补多函数+结构体确定性用例，跨进程 `verify --dump` 哈希连续一致
- [x] WP-C panic 边界：`switch` 返回编译错误；函数/闭包边界重置 `loop_depth`；
       lowering 支持任意可调用表达式；补 `switch`、闭包内 `break`、立即调用闭包用例
- [x] WP-D 闭包：新增 `MakeFuncObj`/`LoadCapture` 与 `Frame.closure`，创建时按值捕获；
       `FunctionObject.closure` 参与 GC trace；补基本捕获、按值快照、捕获对象、函数返回闭包测试
- [x] WP-E 求值顺序：统一 object/index/receiver 先于 value/args，切片先 object 后 range；
       补带宿主函数记录顺序的回归测试
- [x] WP-F 验证器：`CallMethod` 写 `R0`、重复入口检查改在 dedup 前、常量/symtab/跳转区间/
       函数终止符检查；补对应坏字节码单测
- [x] WP-G 运行时：`Not`/`Neg` 分离；字符串索引/切片/迭代/长度统一按字符；
       `split` 返回数组；Map 迭代键且顺序确定；`RangeFrom` 无上界；接入
       `EVALIT_GC_STRESS`/`EVALIT_STEP_LIMIT`/`EVALIT_TIMEOUT_MS`/`EVALIT_MEMORY_MB`

### Phase 6：工程质量
- [x] 清理未使用 import 与 GC 中的死代码
- [x] 同步 `docs/GC-DESIGN.md` 与当前 GC 状态机/generation/追踪协议
- [x] `EVALIT_GC_STRESS=1 cargo test --all-targets --no-fail-fast` 全绿
- [x] 剩余 dead code 清理：`NaturalLoop`（cfg.rs）、`DomExt` trait（cfg.rs）、
      `Instructions` + `InstructionsIterator`（instruction.rs）——三处均无外部引用，已删除。
- [x] `cargo clippy --lib` 0 条 warning

---

## 提交规范

| 阶段 | 提交粒度 | 验收命令 |
|------|----------|----------|
| Phase 1 | 3-4 次 (类型定义 → GC 核心 → VM 集成 → 编译器适配) | 每次 `cargo test --lib` + 相关集成测 |
| Phase 2 | 2 次 (NativeSpec → 验证器) | `cargo test` 全绿 + 手工验证 |
| Phase 3 | 3 次 (护栏 → 基线 → 文档/确定性) | CI 绿、README 数字自动更新 |

---

*更新频率：每完成一项即时勾选；Phase 结束同步更新 `docs/ARCH-REFACTOR-FROM-BIUJS.md` 状态*