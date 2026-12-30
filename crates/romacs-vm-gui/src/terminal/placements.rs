//! Whole placements and the cells they cover on one screen. The grid owns text.

use std::collections::{BTreeMap, BTreeSet, HashSet};

use alacritty_terminal::grid::ReflowedRow;
use romacs_vm::TerminalImageKey;

use super::kitty::MAX_CELLS;
use super::store::Rasters;
use super::wire_images::Slice;

/// A row's identity and a column.
pub(super) type Location = (u64, usize);

#[derive(Clone, Copy, Debug)]
struct Tile {
    serial: u64,
    key: TerminalImageKey,
    source: [u32; 4],
}

/// What the program called an image and its placement, zero for no id.
#[derive(Clone, Copy, Debug)]
pub(super) struct Name {
    pub image: u32,
    pub name: u32,
}

/// One showing of a raster.
#[derive(Clone, Copy, Debug)]
pub(super) struct Placed {
    pub key: TerminalImageKey,
    pub name: Name,
}

#[derive(Default, Debug)]
pub(super) struct Screen {
    cells: BTreeMap<Location, Tile>,
    /// By serial, so by age.
    placements: BTreeMap<u64, Placed>,
    /// The cells of each placement, under its serial.
    owned: BTreeSet<(u64, Location)>,
    /// (image, name, serial) of the placements of images with an id.
    names: BTreeSet<(u32, u32, u64)>,
    /// (key, serial): which placements show a raster.
    shown: BTreeSet<(u64, u64)>,
    dirty: HashSet<u64>,
}

impl Screen {
    fn mark(&mut self, row: u64) {
        if self.dirty.len() < MAX_CELLS {
            self.dirty.insert(row);
        }
    }

    pub(super) fn len(&self) -> usize {
        self.cells.len()
    }

    pub(super) fn is_empty(&self) -> bool {
        self.cells.is_empty()
    }

    pub(super) fn newest_row(&self) -> u64 {
        self.cells.last_key_value().map_or(0, |(&(row, _), _)| row)
    }

    pub(super) fn oldest(&self) -> Option<u64> {
        self.placements.first_key_value().map(|(&serial, _)| serial)
    }

    /// Start a placement that covers no cell yet.
    pub(super) fn begin(&mut self, serial: u64, placed: Placed, rasters: &mut Rasters) {
        let Placed { key, name: Name { image, name } } = placed;
        rasters.hold(key);
        self.shown.insert((key.0, serial));
        if image != 0 {
            self.names.insert((image, name, serial));
        }
        self.placements.insert(serial, placed);
    }

    /// Give the cell AT to the placement SERIAL, whatever showed there.
    pub(super) fn cover(&mut self, at: Location, serial: u64, source: [u32; 4], rasters: &mut Rasters) {
        let Some(&Placed { key, .. }) = self.placements.get(&serial) else { return };
        self.uncover(at, rasters);
        self.cells.insert(at, Tile { serial, key, source });
        self.owned.insert((serial, at));
        self.mark(at.0);
    }

    fn uncover(&mut self, at: Location, rasters: &mut Rasters) {
        if let Some(old) = self.cells.remove(&at) {
            self.disown(old.serial, at, rasters);
            self.mark(at.0);
        }
    }

    fn disown(&mut self, serial: u64, at: Location, rasters: &mut Rasters) {
        self.owned.remove(&(serial, at));
        self.end_if_empty(serial, rasters);
    }

    fn first_cell(&self, serial: u64) -> Option<Location> {
        self.owned.range((serial, (0, 0))..).next().filter(|owned| owned.0 == serial).map(|owned| owned.1)
    }

    /// A placement that covers no cell shows nothing and cannot come back.
    pub(super) fn end_if_empty(&mut self, serial: u64, rasters: &mut Rasters) {
        if self.first_cell(serial).is_none() {
            self.end(serial, rasters);
        }
    }

    pub(super) fn end(&mut self, serial: u64, rasters: &mut Rasters) {
        let Some(Placed { key, name: Name { image, name } }) = self.placements.remove(&serial) else { return };
        while let Some(at) = self.first_cell(serial) {
            self.owned.remove(&(serial, at));
            self.cells.remove(&at);
            self.mark(at.0);
        }
        self.names.remove(&(image, name, serial));
        self.shown.remove(&(key.0, serial));
        rasters.release(key);
    }

    /// The placements of an image, only the one of that name unless it is zero.
    pub(super) fn of_image(&self, Name { image, name }: Name) -> impl Iterator<Item = u64> + '_ {
        let last = if name == 0 { u32::MAX } else { name };
        self.names.range((image, name, 0)..=(image, last, u64::MAX)).map(|named| named.2)
    }

    pub(super) fn image_of(&self, serial: u64) -> u32 {
        self.placements.get(&serial).map_or(0, |placed| placed.name.image)
    }

    /// The placements with a cell in one of ROWS.
    pub(super) fn in_rows(&self, rows: impl Iterator<Item = u64>) -> BTreeSet<u64> {
        rows.flat_map(|row| self.cells.range((row, 0)..=(row, usize::MAX))).map(|(_, tile)| tile.serial).collect()
    }

    /// Drop the cells of ROWS, or every placement.
    pub(super) fn clear(&mut self, rows: Option<HashSet<u64>>, rasters: &mut Rasters) {
        match rows {
            Some(rows) => rows.into_iter().for_each(|row| self.clear_row(row, rasters)),
            None => {
                while let Some(serial) = self.oldest() {
                    self.end(serial, rasters);
                }
            }
        }
    }

    pub(super) fn clear_row(&mut self, row: u64, rasters: &mut Rasters) {
        while let Some((&at, _)) = self.cells.range((row, 0)..=(row, usize::MAX)).next() {
            self.uncover(at, rasters);
        }
    }

    pub(super) fn prune(&mut self, keep: impl Fn(u64) -> bool, rasters: &mut Rasters) {
        let mut next = 0;
        while let Some((&(row, _), _)) = self.cells.range((next, 0)..).next() {
            if !keep(row) {
                self.clear_row(row, rasters);
            }
            next = row + 1;
        }
    }

    /// Follow a width change that kept KEPT columns of each row that did not
    /// wrap. Tiles past them stay with such a row, for when it is wide again.
    pub(super) fn reflow(&mut self, rows: &[ReflowedRow], kept: usize, rasters: &mut Rasters) {
        if self.cells.is_empty() || rows.is_empty() {
            return;
        }
        let old = std::mem::take(&mut self.cells);
        self.owned.clear();
        // Width changes already invalidate every projected row.
        for row in rows {
            for span in &row.sources {
                let left = span.old_column;
                for (&(_, column), &tile) in old.range((span.old_row, left)..(span.old_row, left + span.columns)) {
                    self.restore((row.id, span.new_column + column - left), tile);
                }
            }
            if is_whole(row, kept) {
                for (&at, &tile) in old.range((row.id, kept)..=(row.id, usize::MAX)) {
                    self.restore(at, tile);
                }
            }
        }
        for serial in self.placements.keys().copied().collect::<Vec<_>>() {
            self.end_if_empty(serial, rasters);
        }
    }

    fn restore(&mut self, at: Location, tile: Tile) {
        self.cells.insert(at, tile);
        self.owned.insert((tile.serial, at));
    }

    pub(super) fn take_dirty(&mut self) -> Option<HashSet<u64>> {
        let dirty = std::mem::take(&mut self.dirty);
        (dirty.len() < MAX_CELLS).then_some(dirty)
    }

    /// What ROW shows in its first COLUMNS columns.
    pub(super) fn row(&self, row: u64, columns: usize) -> Vec<Slice> {
        let cells = self.cells.range((row, 0)..(row, columns));
        cells.map(|(&(_, column), tile)| Slice { column, key: tile.key, source: tile.source }).collect()
    }

    /// The rasters with a cell in the first COLUMNS columns of a VISIBLE row.
    pub(super) fn rasters(&self, columns: usize, visible: impl Fn(u64) -> bool) -> impl Iterator<Item = TerminalImageKey> {
        let mut next = Some(0u64);
        std::iter::from_fn(move || {
            let &(key, _) = self.shown.range((next?, 0)..).next()?;
            next = key.checked_add(1);
            Some(key)
        })
        .filter(move |&key| {
            let serials = self.shown.range((key, 0)..=(key, u64::MAX)).map(|shown| shown.1);
            serials
                .flat_map(|serial| self.owned.range((serial, (0, 0))..=(serial, (u64::MAX, usize::MAX))))
                .any(|&(_, (row, column))| column < columns && visible(row))
        })
        .map(TerminalImageKey)
    }
}

/// Whether ROW is one old row, its first KEPT cells where they were, that
/// neither wrapped nor joined another.
fn is_whole(row: &ReflowedRow, kept: usize) -> bool {
    row.hard_break == Some(row.id)
        && matches!(row.sources.as_slice(), [span]
            if (span.old_row, span.old_column, span.new_column, span.columns) == (row.id, 0, 0, kept))
}
