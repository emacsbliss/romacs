//! Named, single-cell placements on one screen. The grid owns text.

use std::collections::{BTreeMap, HashSet};

use alacritty_terminal::grid::ReflowedRow;

use super::kitty::{LIMIT, MAX_CELLS, Result};

pub(super) type Location = (u64, usize);

#[derive(Clone, Copy, Debug)]
pub(super) struct Tile {
    pub id: u32,
    pub placement: u32,
    pub source: [u32; 4],
}

#[derive(Default, Debug)]
pub(super) struct Screen {
    pub cells: BTreeMap<Location, Tile>,
    pub names: BTreeMap<(u32, u32), Location>,
    pub dirty: HashSet<u64>,
}

impl Screen {
    pub(super) fn mark(&mut self, row: u64) {
        if self.dirty.len() < MAX_CELLS {
            self.dirty.insert(row);
        }
    }

    pub(super) fn remove(&mut self, at: Location) {
        if let Some(old) = self.cells.remove(&at) {
            self.names.remove(&(old.id, old.placement));
            self.mark(at.0);
        }
    }

    pub(super) fn place(&mut self, at: Location, cell: Tile) -> Result<()> {
        let name = (cell.id, cell.placement);
        if let Some(&old) = self.names.get(&name) {
            self.remove(old);
        }
        self.remove(at);
        if self.cells.len() >= MAX_CELLS {
            return Err(LIMIT);
        }
        self.mark(at.0);
        self.cells.insert(at, cell);
        self.names.insert(name, at);
        Ok(())
    }

    pub(super) fn image(&self, id: u32) -> impl Iterator<Item = Location> + '_ {
        self.names.range((id, 0)..=(id, u32::MAX)).map(|(_, &at)| at)
    }

    pub(super) fn placed_ids(&self) -> impl Iterator<Item = u32> + '_ {
        let mut next = Some(0u32);
        std::iter::from_fn(move || {
            let (&(id, _), _) = self.names.range((next?, 0)..).next()?;
            next = id.checked_add(1);
            Some(id)
        })
    }

    pub(super) fn remove_image(&mut self, id: u32, placement: u32) -> bool {
        if placement == 0 {
            for at in self.image(id).collect::<Vec<_>>() {
                self.remove(at);
            }
        } else if let Some(&at) = self.names.get(&(id, placement)) {
            self.remove(at);
        } else {
            return false;
        }
        true
    }

    pub(super) fn remove_rows(&mut self, rows: impl Iterator<Item = u64>, mut removed: impl FnMut(u32)) {
        for row in rows {
            while let Some((&at, placement)) = self.cells.range((row, 0)..=(row, usize::MAX)).next() {
                removed(placement.id);
                self.remove(at);
            }
        }
    }

    pub(super) fn reflow(&mut self, rows: &[ReflowedRow]) {
        if self.cells.is_empty() || rows.is_empty() {
            return;
        }
        let old = std::mem::take(&mut self.cells);
        self.names.clear();
        // Width changes already invalidate every projected row.
        for row in rows {
            for span in &row.sources {
                let left = span.old_column;
                let range = (span.old_row, left)..(span.old_row, left + span.columns);
                for (&(_, col), &cell) in old.range(range) {
                    let at = (row.id, span.new_column + col - left);
                    self.names.insert((cell.id, cell.placement), at);
                    self.cells.insert(at, cell);
                }
            }
        }
    }
}
