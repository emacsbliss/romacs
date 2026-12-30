//! Grid identity and image invalidation between PTY tap boundaries.

use std::collections::HashSet;
use std::ops::Range;

use super::{Cell, Grid, Line, Term, TermMode};

/// None invalidates the entire grid. Each grid tracks clears only up to the
/// newest row with a placement. Newly scrolled rows cannot have images yet.
#[derive(Default)]
pub(super) struct Clears {
    through: [u64; 2],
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

    pub fn track_image_clears(&mut self, through: [u64; 2]) {
        if self.clears.through == [0, 0] && through != [0, 0] {
            self.clears.rows = [Some(HashSet::new()), Some(HashSet::new())];
        }
        self.clears.through = through;
    }

    pub fn take_image_clears(&mut self) -> Option<[Option<HashSet<u64>>; 2]> {
        if self.clears.through == [0, 0]
            || self.clears.rows.iter().all(|rows| rows.as_ref().is_some_and(HashSet::is_empty))
        {
            return None;
        }
        Some(std::mem::replace(&mut self.clears.rows, [Some(HashSet::new()), Some(HashSet::new())]))
    }

    pub(super) fn clear_image_rows(&mut self, lines: Range<i32>) {
        let grid = usize::from(self.mode.contains(TermMode::ALT_SCREEN));
        let through = self.clears.through[grid];
        if through != 0
            && let Some(rows) = &mut self.clears.rows[grid]
        {
            rows.extend(lines.map(|line| self.grid[Line(line)].row_stamp().0).filter(|&id| id <= through));
        }
    }

    pub(super) fn clear_images(&mut self, alternate: bool) {
        let index = usize::from(alternate);
        if self.clears.through[index] != 0 {
            self.clears.rows[index] = None;
        }
    }
}
