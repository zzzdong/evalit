//! `Session`：宿主驱动的 VM 会话（P1-D）。
//!
//! 一个 `Session` 拥有一个 `VM`，宿主可以：
//! - 用 [`Session::poll`] 推进脚本（只在等待 host awaitable 时返回 `Pending`）；
//! - 用 [`Session::call_function`] 按名字调用脚本函数（返回 owned 结果）；
//! - 用 [`Session::get_global`] / [`Session::set_global`] 读写宿主全局；
//! - 用 [`Session::run_blocking`] / [`Session::run`] 一次性跑完。
//!
//! 单活动约束：同一时刻只有一个脚本执行上下文。`poll` 返回 `Pending` 期间
//! （脚本在等待 host awaitable），`call_function` 会拒绝重入；必须先把会话
//! 驱动到 `Ready`（或完成/出错）再调用脚本函数。`Session` 不拥有任务表、
//! 不做调度，也不提供 CPU 时间片：`await` 是唯一让出点，唤醒与取消由 host 的
//! `Resolver` / executor 负责。

use std::{
    sync::Arc,
    task::{Context, Poll},
};

use crate::{
    Environment, OwnedValue, RuntimeError, Script, VM, VerifyError,
    bytecode::{Module, OperateKind},
};

pub struct Session {
    vm: VM,
    module: Arc<Module>,
    /// 最近一次 poll 是否返回 `Pending`（脚本挂起中）。
    pending: bool,
}

impl std::fmt::Debug for Session {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Session")
            .field("pending", &self.pending)
            .field("module", &self.module.name)
            .finish()
    }
}

impl Session {
    /// 用编译好的 `Module` 与宿主环境创建会话；`Module` 会先被验证。
    pub fn new(module: Arc<Module>, env: Environment) -> Result<Self, VerifyError> {
        let vm = VM::try_new(module.clone(), env)?;
        Ok(Self {
            vm,
            module,
            pending: false,
        })
    }

    /// 从 `Script` 接管模块、环境与护栏配置（`Script` 本身仍是一次性执行入口）。
    pub fn from_script(script: Script) -> Result<Self, VerifyError> {
        let (module, env, limits) = script.into_parts();
        let vm = VM::try_new(module.clone(), env)?.with_limits(limits);
        Ok(Self {
            vm,
            module,
            pending: false,
        })
    }

    /// 宿主调度入口：推进脚本，语义与 [`VM::poll_run`] 一致。
    ///
    /// 只在等待未完成 host awaitable 时返回 `Pending`；无 await 的 CPU 执行
    /// 会一次执行到完成/错误（不提供 CPU 时间片）。返回 `Pending` 后可以继续
    /// poll；`Ready` 之后会话完成（再 poll 报错，但仍可调用脚本函数 / 读写全局）。
    pub fn poll(&mut self, cx: &mut Context<'_>) -> Poll<Result<Option<OwnedValue>, RuntimeError>> {
        let result = self.vm.poll_run(cx);
        self.pending = matches!(result, Poll::Pending);
        result
    }

    /// 在宿主 executor 上把会话跑到完成；仅在等待 host awaitable 时挂起。
    pub async fn run(&mut self) -> Result<Option<OwnedValue>, RuntimeError> {
        std::future::poll_fn(|cx| self.poll(cx)).await
    }

    /// 同步跑完；等待未完成的 host awaitable 时返回 `CannotSuspend`（带位置/栈）。
    pub fn run_blocking(&mut self) -> Result<Option<OwnedValue>, RuntimeError> {
        let result = self.vm.run_blocking();
        // `CannotSuspend` 说明脚本仍挂起在未完成的 awaitable 上，单活动约束
        // 仍然成立；不能把它当成"已结束"而放开 call_function 重入。
        self.pending = matches!(
            &result,
            Err(error) if matches!(error.inner(), RuntimeError::CannotSuspend { .. })
        );
        result
    }

    /// 会话当前是否挂起在 `Pending`（仅等待 host awaitable）。
    pub fn is_pending(&self) -> bool {
        self.pending
    }

    /// 调用脚本中声明的具名函数（`fn name(...)`），实参与返回值都走 owned 数据。
    ///
    /// - 函数名来自 `Module.function_names`；闭包/匿名函数没有名字，不能按名调用。
    /// - 参数个数严格检查（与 `CallEx` / `call_value` 一致）。
    /// - `poll` 挂起期间不允许重入（单活动执行上下文），返回 `InvalidOperation`。
    /// - 脚本函数里 await pending host awaitable 会返回 `CannotSuspend`。
    pub fn call_function(
        &mut self,
        name: &str,
        args: &[OwnedValue],
    ) -> Result<OwnedValue, RuntimeError> {
        if self.pending {
            return Err(RuntimeError::invalid_operation(
                OperateKind::Call,
                format!(
                    "cannot call script function `{name}` while a poll is pending; drive the session to Ready first"
                ),
            ));
        }
        let func_id =
            self.module
                .function_id(name)
                .ok_or_else(|| RuntimeError::SymbolNotFound {
                    name: format!("function `{name}`"),
                })?;
        if let Some(expected) = self.module.param_counts.get(&func_id)
            && *expected != args.len()
        {
            return Err(RuntimeError::invalid_argument_count(*expected, args.len()));
        }
        let func = self.vm.function_value(func_id)?;
        let mut values = Vec::with_capacity(args.len());
        for arg in args {
            values.push(arg.to_value(&mut self.vm)?);
        }
        let result = self.vm.call_value(func, &values)?;
        result.to_owned_value()
    }

    /// 读取宿主全局（`Environment` 变量）的当前值；不存在返回 `Ok(None)`。
    pub fn get_global(&mut self, name: &str) -> Result<Option<OwnedValue>, RuntimeError> {
        self.vm.get_global_owned(name)
    }

    /// 写入宿主全局；脚本里对它的 `load_env` 读取会看到新值。
    ///
    /// 变量名必须在编译期已存在于 `Environment`（否则脚本不会通过名字解析）。
    pub fn set_global(
        &mut self,
        name: &str,
        value: impl Into<OwnedValue>,
    ) -> Result<(), RuntimeError> {
        self.vm.set_global_owned(name, value.into())
    }

    /// 会话持有的（已验证）模块。
    pub fn module(&self) -> &Arc<Module> {
        &self.module
    }
}
