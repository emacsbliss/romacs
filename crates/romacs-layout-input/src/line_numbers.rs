//! How a window numbers its rows.
use crate::FaceHandle;

/// The line numbers beside a window's text, right-aligned to end BESIDE
/// pixels left of it, in FACE (CURRENT for point's), on a ground WIDTH wide,
/// none where that is 0.
#[derive(Clone, Debug, PartialEq, Eq, romacs_snapshot::Snapshot)]
pub struct LineNumbers {
    pub beside: u32,
    pub width: u32,
    pub face: FaceHandle,
    pub current: FaceHandle,
    pub count: Count,
}

/// What the numbers count.
#[derive(Clone, Debug, PartialEq, Eq, romacs_snapshot::Snapshot)]
pub enum Count {
    /// Each line's own number, at the byte of the text it STARTS at; or how
    /// many of them it is FROM point's, which shows this.
    Lines { starts: Vec<(usize, i64)>, from: Option<i64> },
    /// How many rows each row is from point's, which shows this.
    Rows(i64),
}

impl Count {
    /// What point's own line shows where the others are counted from it.
    pub fn from_mut(&mut self) -> Option<&mut i64> {
        match self { Self::Rows(from) => Some(from), Self::Lines { from, .. } => from.as_mut() }
    }
}
