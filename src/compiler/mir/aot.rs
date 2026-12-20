//! MIR → Cranelift AOT 预留路线。
//!
//! 这一层只定义**后端契约与能力校验**，不引入 `cranelift-*` 依赖，也不改变
//! MIR 的类型：`MirModule` 仍然不包含任何 CLIF/bytecode 概念。未来接入时：
//!
//! ```text
//! MirModule
//!   ├─ mir::codegen (bytecode backend) → bytecode::Module → VM
//!   └─ mir::aot::AotBackend (Cranelift) → native object / JIT
//! ```
//!
//! Cranelift lowering 计划直接消费 MIR：
//! - `MirBlock::params` + `Jump/BrIf args` → CLIF block params / jump args；
//! - 标量 `MirBinaryOp`/`MirUnaryOp` → CLIF 指令（可先保守全部走 runtime helper）；
//! - `MirOperand::Value/Constant/Function` → CLIF SSA 值 / 常量 / 函数表；
//! - `Effects { may_gc, may_throw, may_suspend }` → frame root slots、错误返回、
//!   能力检查；
//! - `MirFunctionFlags` → v0 同步子集能力判定（await/spawn/host 可逐项开放）。
//!
#![allow(dead_code)]
//!
//! 目前 `CraneliftBackend` 只是占位：`compile` 先做能力校验，随后返回
//! `BackendUnavailable`，但 trait 与错误类型已经稳定，后续只需替换实现。

use std::fmt;

use super::ids::MirFunctionId;
use super::module::MirModule;

/// AOT 后端版本能力集。默认仅支持同步、无 spawn/挂起的最小子集。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AotCapabilities {
    /// 是否允许 `await` / 挂起。
    pub allow_await: bool,
    /// 是否允许任务 spawn / 潜在挂起调用。
    pub allow_spawn_or_suspend: bool,
    /// 是否允许宿主对象 / 原生调用。
    pub allow_host_calls: bool,
}

impl Default for AotCapabilities {
    fn default() -> Self {
        Self {
            allow_await: false,
            allow_spawn_or_suspend: false,
            allow_host_calls: true,
        }
    }
}

/// AOT 编译错误。
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AotError {
    /// MIR 使用了当前能力集不支持的特性。
    UnsupportedFeature {
        function: MirFunctionId,
        feature: &'static str,
        reason: String,
    },
    /// Cranelift 后端尚未实现 / 未启用。
    BackendUnavailable,
}

impl fmt::Display for AotError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            AotError::UnsupportedFeature {
                function,
                feature,
                reason,
            } => write!(
                f,
                "AOT unsupported feature `{feature}` in function {function}: {reason}"
            ),
            AotError::BackendUnavailable => {
                write!(
                    f,
                    "Cranelift AOT backend is reserved but not implemented yet"
                )
            }
        }
    }
}

impl std::error::Error for AotError {}

/// AOT 编译产物（占位）。
#[derive(Debug, Clone)]
pub struct AotArtifact {
    /// 目标 object / JIT 代码字节，具体格式由后端决定。
    pub bytes: Vec<u8>,
    /// 入口符号名（例如脚本 main 对应的 native 函数）。
    pub entry_symbol: String,
}

/// 预留后端接口：所有 AOT 后端（Cranelift 等）只需实现这一入口。
pub trait AotBackend {
    fn name(&self) -> &'static str;
    fn compile(&self, module: &MirModule) -> Result<AotArtifact, AotError>;
}

/// 校验 MIR 是否落在当前 AOT 能力子集内。
///
/// v0 只依赖 MIR 语义标记（不窥探 bytecode/CLIF 细节）：
/// - 函数带 `has_await` 或函数体含 `Await` → 需要 `allow_await`；
/// - 函数带 `has_spawn_or_suspend` → 需要 `allow_spawn_or_suspend`；
/// - 函数带 `uses_host` → 需要 `allow_host_calls`。
pub fn validate_aot_subset(module: &MirModule, caps: AotCapabilities) -> Result<(), AotError> {
    for function in &module.functions {
        if !caps.allow_await && function.flags.has_await {
            return Err(AotError::UnsupportedFeature {
                function: function.id,
                feature: "await",
                reason: "async suspension is not enabled in this AOT capability set".into(),
            });
        }
        if !caps.allow_spawn_or_suspend && function.flags.has_spawn_or_suspend {
            return Err(AotError::UnsupportedFeature {
                function: function.id,
                feature: "spawn/suspend",
                reason: "task spawn or potential suspension requires native scheduler support"
                    .into(),
            });
        }
        if !caps.allow_host_calls && function.flags.uses_host {
            return Err(AotError::UnsupportedFeature {
                function: function.id,
                feature: "host-calls",
                reason: "host objects/native calls are not enabled in this AOT capability set"
                    .into(),
            });
        }
    }
    Ok(())
}

/// Cranelift 后端占位实现。
///
/// 后续接入 `cranelift-codegen` / `cranelift-frontend` / `cranelift-object` 时，
/// 实现 `compile`：`MirModule → CLIF → object`，复用 `validate_aot_subset` 做
/// 能力门槛；GC root slots、错误返回 ABI 与 `tick` 护栏按 `docs/AOT-CRANELIFT-DRAFT.md`
/// 设计接入。
pub struct CraneliftBackend {
    pub capabilities: AotCapabilities,
}

impl Default for CraneliftBackend {
    fn default() -> Self {
        Self {
            capabilities: AotCapabilities::default(),
        }
    }
}

impl AotBackend for CraneliftBackend {
    fn name(&self) -> &'static str {
        "cranelift"
    }

    fn compile(&self, module: &MirModule) -> Result<AotArtifact, AotError> {
        validate_aot_subset(module, self.capabilities)?;
        Err(AotError::BackendUnavailable)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::compiler::mir::builder::{InstBuilder, MirBuilder};
    use crate::compiler::mir::ids::MirFunctionId;
    use crate::compiler::mir::inst::{Effects, MirInst, MirInstKind, MirTerminator};
    use crate::compiler::mir::module::{MirFunction, MirFunctionFlags, MirModule};

    fn simple_module() -> MirModule {
        let mut module = MirModule::new();
        let mut func = MirFunction::new(MirFunctionId::new(0), Some("main".into()), 0);
        {
            let mut builder = MirBuilder::new(&mut module, &mut func);
            let entry = builder.create_block("entry");
            builder.switch_to_block(entry);
            builder.set_entry(entry);
            builder.make_halt();
        }
        module.main = MirFunctionId::new(0);
        module.functions.push(func);
        module
    }

    #[test]
    fn sync_subset_passes_eligibility() {
        let module = simple_module();
        assert_eq!(
            validate_aot_subset(&module, AotCapabilities::default()),
            Ok(())
        );
    }

    #[test]
    fn await_function_is_rejected_by_default() {
        let mut module = simple_module();
        module.functions[0].flags.has_await = true;
        module.functions[0].flags.has_spawn_or_suspend = true;
        module.functions[0].blocks[0].insts.push(MirInst {
            kind: MirInstKind::Await {
                promise: crate::compiler::mir::inst::MirOperand::Constant(
                    crate::compiler::mir::ids::MirConstantId::new(0),
                ),
                dst: crate::compiler::mir::ids::MirValueId::new(0),
            },
            effects: Effects::SUSPEND,
            span: None,
        });
        module.functions[0].blocks[0].terminator = MirTerminator::Halt;
        match validate_aot_subset(&module, AotCapabilities::default()).unwrap_err() {
            AotError::UnsupportedFeature { feature, .. } => assert_eq!(feature, "await"),
            other => panic!("expected UnsupportedFeature, got {other:?}"),
        }
        let caps = AotCapabilities {
            allow_await: true,
            allow_spawn_or_suspend: true,
            allow_host_calls: true,
        };
        assert_eq!(validate_aot_subset(&module, caps), Ok(()));
    }

    #[test]
    fn cranelift_backend_is_reserved_placeholder() {
        let module = simple_module();
        let backend = CraneliftBackend::default();
        assert_eq!(backend.name(), "cranelift");
        assert_eq!(
            backend.compile(&module).unwrap_err(),
            AotError::BackendUnavailable
        );
    }

    #[test]
    fn default_flags_are_empty() {
        let flags = MirFunctionFlags::default();
        assert!(!flags.has_await && !flags.has_spawn_or_suspend && !flags.uses_host);
    }
}
