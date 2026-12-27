//! How a window numbers its rows.
use crate::FaceHandle;

/// The line numbers beside a window's text, right-aligned to end BESIDE
/// pixels left of it, in FACE (CURRENT for point's), in a strip WIDTH wide
/// including the gap. Pages leave its GROUND clear.
#[derive(Clone, Debug, PartialEq, Eq, romacs_snapshot::Snapshot)]
pub struct LineNumbers {
    pub beside: u32,
    pub width: u32,
    pub ground: bool,
    pub face: FaceHandle,
    pub current: FaceHandle,
    pub count: Count,
}

/// What the numbers count.
#[derive(Clone, Debug, PartialEq, Eq, romacs_snapshot::Snapshot)]
pub enum Count {
    /// Each line's own number, at the byte of the text it STARTS at; or how
    /// many of them it is FROM point's, which shows this. POINT indexes
    /// the line in STARTS that the VM places point on.
    Lines { starts: Vec<(usize, i64)>, point: usize, from: Option<i64> },
    /// How many rows each row is from point's, which shows this.
    Rows(i64),
}
