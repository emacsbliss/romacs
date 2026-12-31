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

/// How many cells a placement covers, and between which corners. The corners
/// may enclose cells of other placements and some it has lost.
#[derive(Clone, Copy, Debug, Default)]
struct Area {
    count: usize,
    rows: [u64; 2],
    columns: [usize; 2],
}

impl Area {
    fn add(&mut self, (row, column): Location) {
        if self.count == 0 {
            (self.rows, self.columns) = ([row; 2], [column; 2]);
        }
        self.count += 1;
        self.rows = [self.rows[0].min(row), self.rows[1].max(row)];
        self.columns = [self.columns[0].min(column), self.columns[1].max(column)];
    }

    /// The part in the first COLUMNS columns, if it reaches into them.
    fn within(self, columns: usize) -> Option<Self> {
        let [left, right] = self.columns;
        (left < columns).then(|| Self { columns: [left, right.min(columns - 1)], ..self })
    }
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
    placements: BTreeMap<u64, (Placed, Area)>,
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

    #[cfg(all(test, target_os = "linux"))]
    pub(super) fn placed(&self) -> usize {
        self.placements.len()
    }

    /// The next younger placement than SERIAL.
    pub(super) fn after(&self, serial: u64) -> Option<u64> {
        self.placements.range(serial + 1..).next().map(|(&serial, _)| serial)
    }

    /// Start a placement that covers no cell yet.
    pub(super) fn begin(&mut self, serial: u64, placed: Placed, rasters: &mut Rasters) {
        let Placed { key, name: Name { image, name } } = placed;
        rasters.hold(key);
        self.shown.insert((key.0, serial));
        if image != 0 {
            self.names.insert((image, name, serial));
        }
        self.placements.insert(serial, (placed, Area::default()));
    }

    /// Give the cell AT to the placement SERIAL, whatever showed there.
    pub(super) fn cover(&mut self, at: Location, serial: u64, source: [u32; 4], rasters: &mut Rasters) {
        let Some((placed, area)) = self.placements.get_mut(&serial) else { return };
        area.add(at);
        if let Some(old) = self.cells.insert(at, Tile { serial, key: placed.key, source }) {
            self.disown(old.serial, rasters);
        }
        self.mark(at.0);
    }

    fn uncover(&mut self, at: Location, rasters: &mut Rasters) {
        if let Some(old) = self.cells.remove(&at) {
            self.disown(old.serial, rasters);
            self.mark(at.0);
        }
    }

    fn disown(&mut self, serial: u64, rasters: &mut Rasters) {
        if let Some((_, area)) = self.placements.get_mut(&serial) {
            area.count -= 1;
        }
        self.end_if_empty(serial, rasters);
    }

    /// The cells of the placement SERIAL, all within AREA.
    fn covered(&self, serial: u64, area: Area) -> impl Iterator<Item = Location> + '_ {
        let ([first, last], [left, right]) = (area.rows, area.columns);
        let mut next = first;
        let rows = std::iter::from_fn(move || {
            // Row ids have gaps, so find each in the table.
            let (&(row, _), _) = (next <= last).then(|| self.cells.range((next, 0)..=(last, right)).next())??;
            next = row + 1;
            Some(row)
        });
        rows.flat_map(move |row| self.cells.range((row, left)..=(row, right)))
            .filter(move |(_, tile)| tile.serial == serial)
            .map(|(&at, _)| at)
            .take(area.count)
    }

    /// A placement that covers no cell shows nothing and cannot come back.
    pub(super) fn end_if_empty(&mut self, serial: u64, rasters: &mut Rasters) {
        if self.placements.get(&serial).is_some_and(|(_, area)| area.count == 0) {
            self.end(serial, rasters);
        }
    }

    pub(super) fn end(&mut self, serial: u64, rasters: &mut Rasters) {
        let Some((Placed { key, name: Name { image, name } }, area)) = self.placements.remove(&serial) else { return };
        for at in self.covered(serial, area).collect::<Vec<_>>() {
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
        self.placements.get(&serial).map_or(0, |(placed, _)| placed.name.image)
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
                while let Some(serial) = self.after(0) {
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
        self.placements.values_mut().for_each(|(_, area)| *area = Area::default());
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
        if let Some((_, area)) = self.placements.get_mut(&tile.serial) {
            area.add(at);
            self.cells.insert(at, tile);
        }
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
                .filter_map(|serial| Some((serial, self.placements.get(&serial)?.1.within(columns)?)))
                .flat_map(|(serial, area)| self.covered(serial, area))
                .any(|(row, _)| visible(row))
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
