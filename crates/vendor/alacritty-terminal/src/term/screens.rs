//! Grid identity and image invalidation between PTY tap boundaries.

use std::collections::HashSet;
use std::ops::Range;

use super::cell::IMAGE_PLACEHOLDER;
use super::{Cell, Column, Dimensions, EventListener, Grid, Line, Term, TermMode};

/// None invalidates the entire grid. Each grid tracks clears only up to the
/// newest row with a placement. Newly scrolled rows cannot have images yet.
#[derive(Default)]
pub(super) struct Clears {
    resets: u64,
    through: [u64; 2],
    rows: [Option<HashSet<u64>>; 2],
    /// Text written since the last reset may name images.
    placeholders: bool,
}

impl Clears {
    /// Note the character C, about to be written.
    #[inline(always)]
    pub(super) fn watch(&mut self, c: char) -> char {
        if c == IMAGE_PLACEHOLDER {
            self.placeholders = true;
        }
        c
    }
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

    /// How often the terminal was reset, whether or not it had images.
    pub fn resets(&self) -> u64 {
        self.clears.resets
    }

    /// Whether a cell may hold an `IMAGE_PLACEHOLDER`. False only when none does.
    pub fn has_placeholders(&self) -> bool {
        self.clears.placeholders
    }

    /// Put the cursor in COLUMN of its row, whatever the modes are.
    pub fn set_cursor_column(&mut self, column: usize) {
        self.damage_cursor();
        self.grid.cursor.point.column = Column(column).min(self.last_column());
        self.grid.cursor.input_needs_wrap = false;
        self.damage_cursor();
    }

    pub(super) fn reset_images(&mut self) {
        self.clears.resets += 1;
        self.clears.placeholders = false;
        self.clear_images(false);
        self.clear_images(true);
    }

    pub(super) fn clear_images(&mut self, alternate: bool) {
        let index = usize::from(alternate);
        if self.clears.through[index] != 0 {
            self.clears.rows[index] = None;
        }
    }
}

impl<T: EventListener> Term<T> {
    /// Whether the next character would start a new line.
    pub fn wraps_next(&self) -> bool {
        self.grid.cursor.input_needs_wrap && self.mode.contains(TermMode::LINE_WRAP)
    }

    /// Start that line now.
    pub fn wrap_next(&mut self) {
        if self.wraps_next() {
            self.wrapline();
        }
    }
}
