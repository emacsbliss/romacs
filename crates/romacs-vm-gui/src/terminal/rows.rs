//! Identify changed grid rows without reading the contents of retained history.

use std::collections::{HashMap, HashSet, VecDeque};

use alacritty_terminal::grid::{Dimensions, Grid};
use alacritty_terminal::index::Line;
use alacritty_terminal::term::cell::Cell;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct ChangedRow {
    pub(crate) id: u64,
    pub(crate) line: Line,
}

#[derive(Debug, PartialEq, Eq)]
pub(crate) struct GridDamage {
    pub(crate) drop_history: usize,
    pub(crate) keep_history: usize,
    pub(crate) history: Vec<u64>,
    pub(crate) screen: Vec<u64>,
    pub(crate) rows: Vec<ChangedRow>,
    pub(crate) order_changed: bool,
    pub(crate) prune: bool,
    pub(crate) cleared: bool,
    pub(crate) reflowed: bool,
}

#[derive(Clone, Copy, PartialEq, Eq)]
struct ScreenRow {
    revision: u64,
    cursor: Option<(usize, bool)>,
    bottom: bool,
}

impl ScreenRow {
    fn of(grid: &Grid<Cell>, line: Line) -> (u64, Self) {
        let (id, revision) = grid[line].row_stamp();
        let cursor = &grid.cursor;
        let cursor = (cursor.point.line == line).then_some((cursor.point.column.0, cursor.input_needs_wrap));
        (id, Self { revision, cursor, bottom: line + 1 == grid.screen_lines() })
    }
}

/// The history rows a capture finds.
struct Retained {
    size: usize,
    cleared: bool,
    /// Known rows that are gone from the front, and those after them that stay.
    drop: usize,
    keep: usize,
}

#[derive(Default)]
pub(crate) struct KnownRows {
    history: VecDeque<u64>,
    /// Ranks start at FIRST and advancing the head does not reindex survivors.
    ranks: HashMap<u64, usize>,
    first: usize,
    screen: HashMap<u64, (Line, ScreenRow)>,
    has_history: bool,
    exposed_history: Option<usize>,
    width_revision: u64,
    cleared_at: u64,
}

impl KnownRows {
    fn retained(&self, grid: &Grid<Cell>, with_history: bool) -> Retained {
        let size = if with_history { grid.history_size() } else { 0 };
        let cleared = self.cleared_at != grid.history_clear_revision();
        let (drop, keep) = self.overlap(grid, size, cleared);
        Retained { size, cleared, drop, keep }
    }

    fn overlap(&self, grid: &Grid<Cell>, history: usize, cleared: bool) -> (usize, usize) {
        if history != 0 && !cleared && self.width_revision == grid.width_revision() {
            let oldest = grid[grid.topmost_line()].row_stamp().0;
            if let Some(&rank) = self.ranks.get(&oldest) {
                let drop = rank - self.first;
                let end = self.exposed_history.unwrap_or(self.first + self.history.len());
                let keep = end.saturating_sub(rank).min(history);
                return (drop, keep);
            }
        }
        (self.history.len(), 0)
    }

    pub(crate) fn note_resize(&mut self, grid: &Grid<Cell>) {
        if self.width_revision != grid.width_revision() {
            return;
        }
        let first_exposed = (0..grid.screen_lines())
            .filter_map(|row| self.ranks.get(&grid[Line::from(row)].row_stamp().0).copied())
            .min();
        if let Some(first) = first_exposed {
            self.exposed_history = Some(self.exposed_history.map_or(first, |earlier| first.min(earlier)));
        }
    }

    fn trim(&mut self, drop: usize, keep: usize) {
        for id in self.history.drain(..drop) {
            self.ranks.remove(&id);
        }
        self.first += drop;
        while self.history.len() > keep {
            if let Some(id) = self.history.pop_back() {
                self.ranks.remove(&id);
            }
        }
    }

    fn screen(&mut self, grid: &Grid<Cell>, damage: &mut GridDamage, dirty: Option<&HashSet<u64>>) {
        let previous = std::mem::take(&mut self.screen);
        damage.order_changed = previous.len() != grid.screen_lines();
        for row in 0..grid.screen_lines() {
            let line = Line::from(row);
            let (id, state) = ScreenRow::of(grid, line);
            let old = previous.get(&id);
            damage.order_changed |= old.is_none_or(|(was, _)| *was != line);
            if damage.reflowed || old.is_none_or(|(_, prior)| *prior != state) || dirty.is_none_or(|rows| rows.contains(&id)) {
                damage.rows.push(ChangedRow { id, line });
            }
            self.screen.insert(id, (line, state));
            damage.screen.push(id);
        }
        if damage.order_changed {
            damage.prune |= previous.keys().any(|&id| !self.contains(id));
        }
    }

    pub(crate) fn contains(&self, id: u64) -> bool {
        self.ranks.contains_key(&id) || self.screen.contains_key(&id)
    }

    /// The rows with text a capture has not seen, and those of ALSO that GRID
    /// still has, oldest first. None is every row. A new width edits them all.
    pub(crate) fn changed(
        &self,
        grid: &Grid<Cell>,
        with_history: bool,
        also: Option<&HashSet<u64>>,
    ) -> Vec<ChangedRow> {
        let Retained { size, drop, keep, .. } = self.retained(grid, with_history);
        let place = |id| self.ranks.get(id)?.checked_sub(self.first + drop).filter(|&at| at < keep);
        let mut kept: Vec<_> =
            also.map_or_else(|| (0..keep).collect(), |ids| ids.iter().filter_map(place).collect());
        kept.sort_unstable();
        let history = kept.into_iter().chain(keep..size).map(|at| grid.topmost_line() + at);
        let screen = (0..grid.screen_lines()).map(Line::from).filter(|&line| {
            let (id, state) = ScreenRow::of(grid, line);
            let same = self.screen.get(&id).is_some_and(|(_, prior)| *prior == state);
            !same || also.is_none_or(|ids| ids.contains(&id))
        });
        history.chain(screen).map(|line| ChangedRow { id: grid[line].row_stamp().0, line }).collect()
    }

    pub(crate) fn capture(&mut self, grid: &Grid<Cell>, with_history: bool, dirty: Option<&HashSet<u64>>) -> GridDamage {
        let Retained { size: history, cleared, drop, keep } = self.retained(grid, with_history);
        // A retained prefix cannot contain any changed rows.
        let keep = dirty.map_or(0, |rows| {
            rows.iter().filter_map(|id| self.ranks.get(id)?.checked_sub(self.first + drop)).min().map_or(keep, |rank| rank.min(keep))
        });
        self.exposed_history = None;
        let prune = !self.has_history || drop != 0 || keep < self.history.len();
        self.has_history = with_history;
        self.trim(drop, keep);

        let mut damage = GridDamage {
            order_changed: false,
            prune,
            drop_history: drop,
            keep_history: keep,
            history: Vec::with_capacity(history - keep),
            screen: Vec::with_capacity(grid.screen_lines()),
            rows: Vec::new(),
            cleared,
            reflowed: self.width_revision != grid.width_revision(),
        };
        for row in keep..history {
            let line = grid.topmost_line() + row;
            let id = grid[line].row_stamp().0;
            self.ranks.insert(id, self.first + self.history.len());
            self.history.push_back(id);
            damage.history.push(id);
            damage.rows.push(ChangedRow { id, line });
        }
        self.screen(grid, &mut damage, dirty);
        self.width_revision = grid.width_revision();
        self.cleared_at = grid.history_clear_revision();
        damage
    }
}
