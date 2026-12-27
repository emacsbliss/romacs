//! One hard display line made from adjacent source lines.
use crate::Sides;
use std::ops::Range;
use std::sync::Arc;

#[derive(Clone, Debug, PartialEq, Eq, romacs_snapshot::Snapshot)]
pub struct Strip {
    pub start: usize,
    pub shape: Arc<StripShape>,
}

/// Each tile lists the byte ranges of its inner rows, relative to the
/// display line. Separators belong to the preceding row. Empty bands take
/// a default line of height. Only strips followed by another have a gap below.
#[derive(Clone, Debug, PartialEq, Eq, Hash, romacs_snapshot::Snapshot)]
pub struct StripShape {
    pub columns: u16,
    pub rows: u16,
    pub gap: u16,
    pub below: u16,
    pub pad: Sides,
    pub tiles: Vec<Vec<Range<usize>>>,
}

impl StripShape {
    /// Count slots before replacing the separators between source lines.
    /// The slots share all the space inside the enclosing boxes.
    #[must_use]
    pub fn capacity(body: u32, sides: Sides, cell: u32, min: u16, max: u16, gap: u16) -> u16 {
        let width = body.saturating_sub(u32::from(sides.left) + u32::from(sides.right));
        let step = u64::from(min) * u64::from(cell) + u64::from(gap);
        let count = (u64::from(width) + u64::from(gap)) / step.max(1);
        u16::try_from(count).unwrap_or(u16::MAX).min(max).max(1)
    }

    #[must_use]
    pub fn fits(&self, line: &str) -> bool {
        if self.tiles.is_empty() || self.tiles.len() > usize::from(self.columns) { return false; }
        let mut next = 0;
        for tile in &self.tiles {
            if tile.is_empty() || tile.len() > usize::from(self.rows) { return false; }
            for row in tile {
                if row.start < next || next == 0 && row.start != 0 || line.get(row.clone()).is_none() { return false; }
                next = row.end + 1;
            }
        }
        next == line.len() + 1
    }
}

#[must_use]
pub fn strip_at(strips: &[Strip], start: usize) -> Option<&Arc<StripShape>> {
    if strips.is_empty() { return None; }
    let index = strips.binary_search_by_key(&start, |strip| strip.start).ok()?;
    Some(&strips[index].shape)
}
