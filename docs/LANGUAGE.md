# evalit 语言参考：语法与语义

本文是 evalit 脚本语言的**语法与语义单一事实来源**。编译流水线、类型规则与运行期行为的权威契约见仓库根目录 `AGENTS.md`；本文侧重面向脚本作者的可读描述。

## 1. 词法

- **注释**：`//` 单行注释、`/* ... */` 块注释（可嵌套）。
- **标识符**：以 `_` 或 ASCII 字母开头，后续可含字母、数字、`_`；关键字不能作标识符。
- **字面量**：

| 类别 | 写法 | 说明 |
|---|---|---|
| 空值 | `null` | 独立类型，见「类型规则」 |
| 布尔 | `true` / `false` | |
| 整数 | `0`、`42` | `i64`，编译期检查溢出 |
| 浮点 | `3.14`、`0.0` | `f64`，IEEE 754 |
| 字符串 | `"hello"` | 支持 `\" \\ \r \n \t \0 \' \xHH \u{HHHHHH}` |
| 字符 | `'A'` | 单个 Unicode 标量，单引号**不是**字符串 |
| 数组 | `[1, 2, 3]` | 允许尾随逗号 |
| 表/映射 | `{ x = 1, ["k"] = 2, "m": 3 }` | 具名字段、索引键、冒号键三种条目 |
| 环境变量 | `$VAR` / `${VAR}` | 读取按名字解析的环境变量槽 |

## 2. 类型系统

类型标注写在 `let`、函数参数与返回值之后，例如 `let x: int = 1;`、`fn f(a: float) -> bool { ... }`。

- 基本类型：`any`、`null`、`bool`、`byte`、`int`、`float`、`char`、`string`。
- 复合类型：`[]T`（数组元素）、`(T, U)`（tuple 类型）、自定义 `struct` / `enum` 名。
- 未标注的 `let x = ...`、闭包参数与未标注函数参数推断为动态 `Any`；`let x = null` 同样推断为 `Any`。

### 类型规则

- 算术 `+ - * / %` 仅允许同型数值（`byte`/`int`/`float`）；`+` 另允许 `String + String`。`1 + 2.0`、`"n: " + 42`、`true + false` 均在编译期拒绝。
- 比较 `< <= > >=` 要求同型数值或同型 `Char`（按 Unicode 标量值排序）；`== !=` 允许跨类型，类型不同返回 `false`。`NaN` 参与大小比较报运行期错误。
- `null` 不参与算术和字符串拼接；`null == null` 为 `true`，`null` 与任意类型 `==/!=` 返回布尔值。
- 具体类型的 `let` / 函数参数 / 返回值 / struct 字段只接受精确同型；`any` 接受任意值，结构体/枚举引用字段额外接受 `null`。`-> any` 接受任意返回值。
- 赋值 `x: T; x = anyValue` 保留为动态容器/宿主值写入具体类型变量的逃生口，但运行期不做 `int ↔ float` 或 `string + int/float` 隐式转换（通过 `Any` 走运行期同样报 `InvalidOperation`）。
- 方法名在编译期校验（内建方法解析为静态 id），接收者类型错误在运行期报 `MissingMethod` / `InvalidOperation`。

## 3. 表达式与运算符

按优先级**从低到高**（同一格左结合，赋值右结合）：

| 优先级 | 运算符 | 说明 |
|---|---|---|
| 1 | `= += -= *= /= %=` | 赋值与复合赋值（右结合） |
| 2 | `.. ..=` | 范围（半开 / 闭区间） |
| 3 | `\|\|` | 逻辑或（短路） |
| 4 | `&&` | 逻辑与（短路） |
| 5 | `== != < <= > >=` | 相等与大小比较 |
| 6 | `+ -` | 加减 / 字符串拼接 |
| 7 | `* / %` | 乘除 / 取余 |
| 8 | 一元 `-` `!` `#` | 取负、逻辑非、求长度 |
| 9 | `.await` | 等待宿主 awaitable |
| 10 | `.` `()` `[]` `[a..b]` | 成员、调用、索引、切片 |

`&&` / `||` 短路：右侧仅在需要时求值。

### 赋值

- 普通 `=` 支持标识符、属性（`obj.x = v`）与索引（`arr[i] = v`）。
- 复合赋值 `+= -= *= /= %=` 支持上述三种目标；目标对象与索引**只求值一次**（`a[f()] += 1` 中 `f()` 只调用一次），先读旧值、求右值、计算后写回，表达式结果为新值。
- 对环境变量的赋值会写回环境槽，`Session::get_global` 可见新值。

### 索引、切片与调用

- `a[i]` 越界返回 `IndexOutOfBounds`；字符串按 Unicode 标量索引。
- 切片形式：`s[start..end]`、`s[start..=end]`、`s[start..]`、`s[..]`。字符串返回子串；数组返回**独立的新数组**（修改切片不影响原数组）。`start > end` 返回 `InvalidOperation(MakeSlice)`。
- `#x` 求长度；`f(args...)` 调用函数值或具名函数；`obj.method(args...)` 调用内建或宿主方法。
- 闭包写作 `|x, y| { return x + y; }`，按值捕获外层变量（创建时快照；容器/堆对象共享同一对象身份）。

## 4. 语句与控制流

- `let x: T = expr;` 或 `let x;`（未初始化为 `null`；`let` 只接受标识符，不支持模式解构）。
- `if cond { ... } else if cond { ... } else { ... }`；`cond` 为表达式。
- `loop { ... }`、`while cond { ... }`、`repeat { ... } until cond;`、`for pat in iterable { ... }`。
- `for` 的模式只支持 `_`、标识符与 tuple 解构（如 `for (k, v) in pairs(t) { ... }`）；字面量/struct/enum/or 模式在 `for` 中明确拒绝。
- `break;`、`continue;`、`return expr;` / `return;`；`break`/`continue` 只能出现在循环内。
- 空语句 `;`；块 `{ ... }` 引入新作用域；顶层与块内编程顺序执行。

## 5. 声明项（item）

- **函数**：`fn name(a: int, b) -> int { ... }`；仅支持顶层声明，块内嵌套 `fn` 被语义层拒绝。同名函数重复定义报错，前向引用带捕获的具名函数需先定义。
- **结构体**：`struct Point { x: int, y: int }`，字段按名称排序为固定槽位（封闭字段模型，不能动态增删字段）。构造 `Point { x: 1, y: 2 }`（支持字段简写 `Point { x, y: 2 }`）；未提供初值的字段填 `null`。已声明字段始终存在，未知字段静态报错；`Any` 接收者读未知字段报 `MissingProperty`、写未知字段报 `MissingPropertySetter`。
- **枚举**：`enum Shape { Circle(int), Rect { width: int, height: int }, Empty }`，支持单元、元组、具名字段三种变体。构造 `Shape::Circle(2)`、`Shape::Rect { width: 2, height: 5 }`、`Shape::Empty`；枚举值按结构相等比较。

## 6. 模式匹配

`match` 既是表达式也是语句，臂体可为表达式或块，支持 `return` / `break` / `continue` 提前退出：

```text
enum Tree { Leaf(int), Node(Tree, Tree) }
struct Point { x: int, y: int }

fn describe(t: Tree, p: Point) -> int {
    return match t {
        Tree::Leaf(0) => p.x,
        Tree::Leaf(n) if n > 0 => n,
        Tree::Leaf(_) => -1,
        Tree::Node(Tree::Leaf(1), _) | Tree::Node(_, Tree::Leaf(1)) => 10,
        Tree::Node(a, b) => { return describe(a, p) + describe(b, p); }
    };
}
```

可用模式：

- 通配符 `_`、绑定名 `x`。
- 字面量（含负数、布尔、字符、字符串、浮点、`null`）。
- or-pattern `P | Q`（各分支绑定的变量集合必须一致）。
- tuple 模式 `(a, b)`、struct 模式 `Point { x, .. }`（支持 `..` 省略与字段简写）。
- enum 变体模式 `E::V`、`E::V(a, b)`、`E::V { field }`，可任意嵌套。
- guard：`pattern if condition => body`（带 guard 的臂不计入穷尽性）。

**穷尽性检查**：在编译期按构造器矩阵检查 `bool` / `enum` / `struct` 覆盖情况，未覆盖报错；整数、浮点、字符串等无限值域需要 `_` 兜底。未标注类型（`Any`）的参数若所有模式都指向同一 ADT，会反推其类型再做穷尽性检查。or-pattern 展开上限 1024 项。

## 7. 运行期语义

- **求值顺序**：左到右；复合赋值目标只求值一次；`&&` / `||` 短路。
- **整数算术**：`+ - * / %`、一元 `-`、`abs` 全部 checked；溢出、除零、取余零及 `i64::MIN / -1` 返回 `RuntimeError::Overflow`。
- **浮点**：遵循 IEEE 754，除零产生 `inf` / `NaN`；`NaN` 的大小比较报 `InvalidOperation`。
- **闭包捕获**：按值捕获（创建时快照），外层标量重新赋值不影响已创建闭包；堆对象/容器按引用共享同一对象。
- **环境变量**：`LoadEnv` / `StoreEnv` 走编译期槽位，宿主注入的值在 VM 启动时物化。
- **await**：只接受宿主提供的 `HostAwaitable`；普通值、已消费或已取消的 awaitable 分别返回 `InvalidAwaitable` / `AwaitableConsumed` / `AwaitableCancelled`。脚本没有自己的 Promise、spawn 或任务调度器；内建回调中 `await` 未就绪 awaitable 返回 `CannotSuspend`。

## 8. 错误与资源上限

- 错误分两层：`Error::Compile(CompileError)`（带行/列/片段与 `kind()`）与 `Error::Runtime(RuntimeError)`（携带源码位置与调用栈 `RuntimeTrace`）。
- 编译期资源上限：源码 ≤ 1MB、括号嵌套 ≤ 128、AST 深度 ≤ 256；超限返回 `ErrorKind::Limit`。
- 运行期护栏需宿主显式配置（`Limits`，见 `AGENTS.md`）：`step_limit`、`timeout`、`memory_limit_bytes`（另可配 `gc_threshold_bytes`、`gc_stress`）；耗尽返回 `RuntimeError::LimitExceeded { resource, message }`。

## 9. 语法中保留但尚未实现的特性

`grammar.pest` 中以下写法有词法/语法占位，但编译期会明确报错，不应在脚本中使用：

- `try/catch/finally/throw`：仅保留字，无语法与实现。
- `switch` / `case`：解析层报不支持。
- `?` try 运算符、`as` 转型、中缀 `::` 路径运算符：语义层拒绝（`::` 仅用于枚举变体路径）。
- 幂运算 `^`：解析层报不支持的二元运算符。
- tuple 表达式 `(1, 2)`：语义层拒绝（tuple 类型与 tuple 模式可用）。
- 块内嵌套 `fn`：语义层拒绝。
- `const`、`static`、`mut`、`use`、`impl`、`trait`、`mod`、`async`、`gen`、`yield` 等：仅为保留字。
