//! Grid identity and image invalidation between PTY tap boundaries.

use std::collections::HashSet;
use std::ops::Range;

use super::{Cell, Grid, Line, Term, TermMode};

/// None invalidates the entire grid. Only a tap with placements tracks clears.
#[derive(Default)]
pub(super) struct Clears {
    tracked: bool,
    rows: [Option<HashSet<u64>>; 2],
}

impl<T> Term<T> {
    /// Read either grid regardless of which one is active.
    pub fn grid_for(&self, alternate: bool) -> &Grid<Cell> {
        if self.mode.contains(TermMode::ALT_SCREEN) == alternate { &self.grid } else { &self.inactive_grid }
    }

    /// Borrow both grids in primary, alternate order.
    pub fn grids_mut(&mut self) -> (&mut Grid<Cell>, &mut Grid<Cell>) {
        if self.mode.contains(TermMode::ALT_SCREEN) {
            (&mut self.inactive_grid, &mut self.grid)
        } else {
            (&mut self.grid, &mut self.inactive_grid)
        }
    }

    pub fn track_image_clears(&mut self) {
        if !self.clears.tracked {
            self.clears.tracked = true;
            self.clears.rows = [Some(HashSet::new()), Some(HashSet::new())];
        }
    }

    pub fn take_image_clears(&mut self) -> Option<[Option<HashSet<u64>>; 2]> {
        if !self.clears.tracked || self.clears.rows.iter().all(|rows| rows.as_ref().is_some_and(HashSet::is_empty)) {
            return None;
        }
        Some(std::mem::replace(&mut self.clears.rows, [Some(HashSet::new()), Some(HashSet::new())]))
    }

    pub(super) fn clear_image_rows(&mut self, lines: Range<i32>) {
        let grid = usize::from(self.mode.contains(TermMode::ALT_SCREEN));
        if let Some(rows) = &mut self.clears.rows[grid] {
            rows.extend(lines.map(|line| self.grid[Line(line)].row_stamp().0));
        }
    }

    pub(super) fn clear_images(&mut self, alternate: bool) {
        self.clears.rows[usize::from(alternate)] = None;
    }
}
