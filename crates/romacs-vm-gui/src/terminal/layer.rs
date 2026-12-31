//! The placements of one kind on one screen, by age, and their cells, both by
//! where they are and by placement.

use std::collections::{BTreeMap, BTreeSet};

use romacs_vm::TerminalImageKey;

use super::geometry::Fit;

/// A row's identity and a column.
pub(super) type Location = (u64, usize);

const FIRST: Location = (0, 0);
const LAST: Location = (u64::MAX, usize::MAX);

#[derive(Clone, Copy, Debug)]
pub(super) struct Tile {
    pub serial: u64,
    pub key: TerminalImageKey,
    pub source: [u32; 4],
}

/// What the program called an image and its placement, zero for no id.
#[derive(Clone, Copy, Debug)]
pub(super) struct Name {
    pub image: u32,
    pub name: u32,
}

/// One showing of a raster.
#[derive(Debug)]
pub(super) struct Placed {
    pub key: TerminalImageKey,
    pub name: Name,
    /// The cells that text can name. The cursor said where any other is.
    pub text: Option<Box<Fit>>,
    /// It has had a cell.
    pub used: bool,
}

#[derive(Default, Debug)]
pub(super) struct Layer {
    placed: BTreeMap<u64, Placed>,
    cells: BTreeMap<Location, Tile>,
    owned: BTreeSet<(u64, Location)>,
}

impl Layer {
    pub(super) fn len(&self) -> usize {
        self.cells.len()
    }

    /// Whether both orders have the same cells, all of live placements.
    #[cfg(test)]
    pub(super) fn agrees(&self) -> bool {
        let cells: BTreeSet<_> = self.cells.iter().map(|(&at, tile)| (tile.serial, at)).collect();
        cells == self.owned && cells.iter().all(|(serial, _)| self.placed.contains_key(serial))
    }

    /// The newest row with a cell, zero for none.
    pub(super) fn newest_row(&self) -> u64 {
        self.cells.last_key_value().map_or(0, |(at, _)| at.0)
    }

    /// The placements by age.
    pub(super) fn placed(&self) -> &BTreeMap<u64, Placed> {
        &self.placed
    }

    pub(super) fn begin(&mut self, serial: u64, placed: Placed) {
        self.placed.insert(serial, placed);
    }

    /// End the placement SERIAL. Return it and the cells it had.
    pub(super) fn end(&mut self, serial: u64) -> Option<(Placed, Vec<Location>)> {
        let placed = self.placed.remove(&serial)?;
        let cells: Vec<_> = self.owned.extract_if((serial, FIRST)..=(serial, LAST), |_| true).map(|(_, at)| at).collect();
        for at in &cells {
            self.cells.remove(at);
        }
        Some((placed, cells))
    }

    /// Give the cell AT to the placement SERIAL. Return the one that lost it.
    pub(super) fn cover(&mut self, at: Location, serial: u64, source: [u32; 4]) -> Option<u64> {
        let placed = self.placed.get_mut(&serial)?;
        placed.used = true;
        let old = self.cells.insert(at, Tile { serial, key: placed.key, source });
        self.owned.insert((serial, at));
        let lost = old.map(|old| old.serial).filter(|&old| old != serial)?;
        self.owned.remove(&(lost, at));
        Some(lost)
    }

    pub(super) fn uncover(&mut self, at: Location) {
        if let Some(old) = self.cells.remove(&at) {
            self.owned.remove(&(old.serial, at));
        }
    }

    /// Take the cells of ROW. Return the placements that lost some.
    pub(super) fn clear_row(&mut self, row: u64) -> BTreeSet<u64> {
        let cells = self.cells.extract_if((row, 0)..=(row, usize::MAX), |_, _| true);
        let lost = cells.map(|(at, tile)| (tile.serial, at));
        lost.inspect(|cell| {
            self.owned.remove(cell);
        })
        .map(|(serial, _)| serial)
        .collect()
    }

    /// Take all cells. The placements stay.
    pub(super) fn take_cells(&mut self) -> BTreeMap<Location, Tile> {
        self.owned.clear();
        std::mem::take(&mut self.cells)
    }

    /// Have CELLS and no other, the last of those at one place.
    pub(super) fn set_cells(&mut self, cells: Vec<(Location, Tile)>) {
        self.cells = cells.into_iter().collect();
        self.owned = self.cells.iter().map(|(&at, tile)| (tile.serial, at)).collect();
    }

    /// The cells of the placement SERIAL.
    pub(super) fn cells_of(&self, serial: u64) -> impl Iterator<Item = Location> + '_ {
        self.owned.range((serial, FIRST)..=(serial, LAST)).map(|&(_, at)| at)
    }

    pub(super) fn row(&self, row: u64) -> impl Iterator<Item = (usize, &Tile)> {
        self.cells.range((row, 0)..=(row, usize::MAX)).map(|(at, tile)| (at.1, tile))
    }

    /// The rows with a cell.
    pub(super) fn rows(&self) -> impl Iterator<Item = u64> + '_ {
        let mut next = Some(0);
        std::iter::from_fn(move || {
            let (&(row, _), _) = self.cells.range((next?, 0)..).next()?;
            next = row.checked_add(1);
            Some(row)
        })
    }

    /// Whether the placement SERIAL has a cell in the first COLUMNS columns of
    /// a VISIBLE row. The first cell of each row tells.
    pub(super) fn shows(&self, serial: u64, columns: usize, visible: impl Fn(u64) -> bool) -> bool {
        let mut next = Some(0);
        std::iter::from_fn(|| {
            let &(_, (row, column)) = self.owned.range((serial, (next?, 0))..=(serial, LAST)).next()?;
            next = row.checked_add(1);
            Some((row, column))
        })
        .any(|(row, column)| column < columns && visible(row))
    }
}
