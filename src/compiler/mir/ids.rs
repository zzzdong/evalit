//! MIR 层的 ID 类型。所有 ID 都基于 u32，并派生 `Ord` 以便在确定性
//! 容器（BTreeMap / BTreeSet）中使用，避免 HashMap 迭代序带来的非确定性。

use std::fmt;

macro_rules! mir_id {
    ($name:ident) => {
        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
        pub struct $name(pub u32);

        impl $name {
            pub fn new(id: u32) -> Self {
                Self(id)
            }

            pub fn as_u32(self) -> u32 {
                self.0
            }

            #[allow(dead_code)]
            pub fn as_usize(self) -> usize {
                self.0 as usize
            }
        }

        impl fmt::Display for $name {
            fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                write!(f, "{}", self.0)
            }
        }

        impl From<u32> for $name {
            fn from(id: u32) -> Self {
                Self::new(id)
            }
        }
    };
}

mir_id!(MirFunctionId);
mir_id!(MirBlockId);
mir_id!(MirValueId);
mir_id!(MirConstantId);
