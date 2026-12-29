use crate::runtime::Object;
use crate::runtime::gc::Trace;
use crate::{RuntimeError, Value};

/// Range
#[derive(Debug)]
pub enum Range {
    Normal { begin: i64, end: i64 },
    Inclusive { begin: i64, end: i64 },
    From { begin: i64 },
    To { end: i64 },
    ToInclusive { end: i64 },
    Full,
}

impl Range {
    pub(crate) fn payload_bytes(&self) -> usize {
        std::mem::size_of::<Self>()
    }

    pub fn new(begin: Value, end: Value) -> Result<Self, RuntimeError> {
        let begin = begin
            .as_int()
            .ok_or_else(|| RuntimeError::invalid_type::<i64>(&begin))?;
        let end = end
            .as_int()
            .ok_or_else(|| RuntimeError::invalid_type::<i64>(&end))?;
        Ok(Range::Normal { begin, end })
    }

    pub fn inclusive(begin: Value, end: Value) -> Result<Self, RuntimeError> {
        let begin = begin
            .as_int()
            .ok_or_else(|| RuntimeError::invalid_type::<i64>(&begin))?;
        let end = end
            .as_int()
            .ok_or_else(|| RuntimeError::invalid_type::<i64>(&end))?;
        Ok(Range::Inclusive { begin, end })
    }

    pub fn range_full() -> Self {
        Range::Full
    }

    pub fn range_from(begin: Value) -> Result<Self, RuntimeError> {
        let begin = begin
            .as_int()
            .ok_or_else(|| RuntimeError::invalid_type::<i64>(&begin))?;
        Ok(Range::From { begin })
    }

    pub fn range_to(end: Value) -> Result<Self, RuntimeError> {
        let end = end
            .as_int()
            .ok_or_else(|| RuntimeError::invalid_type::<i64>(&end))?;
        Ok(Range::To { end })
    }

    pub fn range_to_inclusive(end: Value) -> Result<Self, RuntimeError> {
        let end = end
            .as_int()
            .ok_or_else(|| RuntimeError::invalid_type::<i64>(&end))?;
        Ok(Range::ToInclusive { end })
    }

    pub fn get_range(&self, len: usize) -> Result<(usize, usize), RuntimeError> {
        let len = len as i64;
        let (start, end) = match *self {
            Range::Normal { begin, end } => {
                check_index(begin, len)?;
                check_index(end, len)?;
                (begin, end)
            }
            Range::Inclusive { begin, end } => {
                check_index(begin, len)?;
                let end = inclusive_end(end, len)?;
                (begin, end)
            }
            Range::From { begin } => {
                check_index(begin, len)?;
                (begin, len)
            }
            Range::To { end } => {
                check_index(end, len)?;
                (0, end)
            }
            Range::ToInclusive { end } => {
                let end = inclusive_end(end, len)?;
                (0, end)
            }
            Range::Full => (0, len),
        };

        if start > end {
            return Err(RuntimeError::invalid_operation(
                crate::bytecode::OperateKind::IndexGet,
                format!("invalid slice range: {start}..{end}"),
            ));
        }

        Ok((start as usize, end as usize))
    }
}

fn check_index(index: i64, len: i64) -> Result<(), RuntimeError> {
    if index < 0 || index > len {
        return Err(RuntimeError::IndexOutOfBounds { index, length: len });
    }
    Ok(())
}

/// 包含式范围的排他上界：`end` 必须是 `0..len` 内的实际元素下标；
/// `end + 1` 溢出或超过 `len` 都按越界处理（否则 `chars[start..end]` 会 panic）。
fn inclusive_end(end: i64, len: i64) -> Result<i64, RuntimeError> {
    if end < 0 || end >= len {
        return Err(RuntimeError::IndexOutOfBounds {
            index: end,
            length: len,
        });
    }
    end.checked_add(1).ok_or(RuntimeError::IndexOutOfBounds {
        index: end,
        length: len,
    })
}

impl Trace for Range {
    fn trace(&self, _worklist: &mut Vec<crate::runtime::gc::Gc<Object>>) {
        // Range doesn't contain any Gc values
    }
}
