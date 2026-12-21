//! MIR 优化管线：pass manager 与首批 pass。
//!
//! 设计要求（见 `docs/MIR-REFACTOR-DESIGN.md` 第 6 节）：
//! - 显式固定顺序；
//! - 每个 pass 只修改函数/模块，返回 `Changed(bool)`；
//! - 每轮 pass 后可选运行 MIR verifier（debug/测试模式全开）；
//! - 固定点 pass（DCE/CFG simplify）设置最大迭代次数，避免 bug 死循环；
//! - 所有遍历/集合使用确定性顺序（`BTreeMap`/`BTreeSet`/Vec 索引）。
//!
//! 首版顺序：
//!   normalize/copy cleanup → constant folding → CFG simplify → DCE
//!   → repeat 2–4 to fixed point (bounded)

use super::module::{MirConstant, MirFunction, MirModule};

mod cfg_simplify;
mod const_fold;
mod copy_prop;
mod dce;

/// 单个 pass 的运行结果。
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PassResult {
    /// 没有做任何修改。
    Unchanged,
    /// 做了修改，可能需要重新运行本 pass 或后续 pass。
    Changed,
}

impl PassResult {
    pub fn changed(self) -> bool {
        matches!(self, PassResult::Changed)
    }
}

/// 单函数优化 pass 的 trait。
pub trait MirPass {
    /// pass 名称，用于日志与调试。
    #[allow(dead_code)]
    fn name(&self) -> &'static str;

    /// 对单个函数执行优化。返回是否做了修改。
    ///
    /// `func` 是当前函数的可变引用；`constants` 是模块常量池的可变引用，
    /// 供常量折叠等 pass 插入新常量。两者分别来自 `module` 的不同字段，
    /// 因此 PassManager 可通过字段级借用同时传入，避免借用冲突。
    fn run_fn(
        &mut self,
        func_index: usize,
        func: &mut MirFunction,
        constants: &mut Vec<MirConstant>,
    ) -> PassResult;

    /// 可选：在函数级 pass 全部完成后，对整个模块做一次性优化。
    fn run_module(&mut self, _module: &mut MirModule) -> PassResult {
        PassResult::Unchanged
    }
}

/// Pass 管理器：按固定顺序运行 pass，支持固定点迭代。
pub struct PassManager {
    passes: Vec<Box<dyn MirPass>>,
    /// 固定点最大迭代次数（避免 pass 间反复触发导致死循环）。
    max_fixed_point_iterations: usize,
    /// 每个 pass 运行后是否立即运行 verifier。
    verify_after_each: bool,
}

impl PassManager {
    pub fn new() -> Self {
        Self {
            passes: Vec::new(),
            max_fixed_point_iterations: 10,
            verify_after_each: true,
        }
    }

    #[allow(dead_code)]
    pub fn with_max_fixed_point_iterations(mut self, n: usize) -> Self {
        self.max_fixed_point_iterations = n;
        self
    }

    #[allow(dead_code)]
    pub fn with_verify_after_each(mut self, enable: bool) -> Self {
        self.verify_after_each = enable;
        self
    }

    pub fn add_pass(&mut self, pass: Box<dyn MirPass>) {
        self.passes.push(pass);
    }

    /// 对模块的每个函数运行全部 pass。
    ///
    /// 对固定点 pass（DCE/CFG simplify 等），在内部实现反复迭代直到不再
    /// 变化或达到最大次数。这里按函数逐一处理，保证确定性。
    pub fn run(
        &mut self,
        module: &mut MirModule,
    ) -> Result<PassResult, super::verify::MirVerifyError> {
        let mut overall = PassResult::Unchanged;

        for pass in self.passes.iter_mut() {
            let mut pass_changed = PassResult::Unchanged;

            // 函数级 pass：按函数顺序（确定性）逐一运行。
            // 使用索引访问，使 `module.functions[i]` 与 `module.constants`
            // 可作为不同字段被分离借用，避免借用冲突。
            for i in 0..module.functions.len() {
                let func = &mut module.functions[i];
                let constants = &mut module.constants;
                let result = pass.run_fn(i, func, constants);
                if result.changed() {
                    pass_changed = PassResult::Changed;
                }

                if self.verify_after_each {
                    super::verify::verify_mir(module)?;
                }
            }

            // 模块级 pass。
            let module_result = pass.run_module(module);
            if module_result.changed() {
                pass_changed = PassResult::Changed;
            }

            if self.verify_after_each && module_result.changed() {
                super::verify::verify_mir(module)?;
            }

            if pass_changed.changed() {
                overall = PassResult::Changed;
            }
        }

        Ok(overall)
    }

    /// 以固定点方式运行全部 pass：重复直到没有任何 pass 做出修改，
    /// 或达到最大迭代次数。
    pub fn run_to_fixed_point(
        &mut self,
        module: &mut MirModule,
    ) -> Result<PassResult, super::verify::MirVerifyError> {
        let mut overall = PassResult::Unchanged;

        for _ in 0..self.max_fixed_point_iterations {
            let round = self.run(module)?;
            if !round.changed() {
                break;
            }
            overall = PassResult::Changed;
        }

        Ok(overall)
    }
}

impl Default for PassManager {
    fn default() -> Self {
        Self::new()
    }
}

/// 构建推荐的优化管线：
///   copy_prop → const_fold → cfg_simplify → dce
/// 并在内部以固定点方式反复，直到不再变化。
pub fn build_default_pipeline() -> PassManager {
    let mut pm = PassManager::new();
    pm.add_pass(Box::new(copy_prop::CopyProp));
    pm.add_pass(Box::new(const_fold::ConstFold));
    pm.add_pass(Box::new(cfg_simplify::CfgSimplify));
    pm.add_pass(Box::new(dce::Dce));
    pm
}

/// 对 MIR 模块运行默认优化管线并迭代到固定点。
pub fn optimize_mir(module: &mut MirModule) -> Result<PassResult, super::verify::MirVerifyError> {
    build_default_pipeline().run_to_fixed_point(module)
}

#[cfg(test)]
mod tests {
    use super::super::ids::*;
    use super::super::inst::*;
    use super::super::module::*;
    use super::*;

    fn value(id: u32) -> MirValueId {
        MirValueId::new(id)
    }

    fn block(id: u32) -> MirBlockId {
        MirBlockId::new(id)
    }

    fn func(id: u32) -> MirFunctionId {
        MirFunctionId::new(id)
    }

    fn make_module(functions: Vec<MirFunction>) -> MirModule {
        let mut module = MirModule::new();
        module.functions = functions;
        if let Some(f) = module.functions.first() {
            module.main = f.id;
        }
        module
    }

    #[test]
    fn pass_manager_runs_without_changes() {
        let mut module = make_module(vec![MirFunction {
            id: func(0),
            name: Some("main".into()),
            signature: MirSignature {
                name: Some("main".into()),
                param_count: 0,
            },
            params: vec![],
            blocks: vec![MirBlock {
                id: block(0),
                params: vec![],
                insts: vec![MirInst {
                    kind: MirInstKind::LoadConst {
                        dst: value(0),
                        constant: MirConstantId::new(0),
                    },
                    effects: Effects::PURE,
                    span: None,
                }],
                terminator: MirTerminator::Return {
                    value: Some(MirOperand::Value(value(0))),
                },
            }],
            entry: block(0),
            flags: MirFunctionFlags::default(),
        }]);
        module.constants.push(MirConstant::Int(42));

        let mut pm = build_default_pipeline();
        let result = pm.run(&mut module).unwrap();
        assert!(!result.changed());
    }
}
