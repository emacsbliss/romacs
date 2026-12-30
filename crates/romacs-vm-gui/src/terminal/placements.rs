//! Whole placements and the cells they cover on one screen. The grid owns text.

use std::collections::{BTreeMap, BTreeSet, HashSet};

use alacritty_terminal::grid::ReflowedRow;
use romacs_vm::TerminalImageKey;

use super::geometry::Fit;
use super::kitty::{MAX_CELLS, MAX_IMAGES};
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
    /// No row has the identity 0, so this one never covered a cell.
    fn is_unused(self) -> bool {
        self.rows == [0; 2]
    }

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

/// How a placement gets its cells.
#[derive(Debug)]
pub(super) enum Kind {
    /// The cursor said where. It ends with its last cell.
    Direct,
    /// Text names it, whenever that is written, so it stays without cells.
    Virtual(Box<Fit>),
}

/// One showing of a raster.
#[derive(Debug)]
pub(super) struct Placed {
    pub key: TerminalImageKey,
    pub name: Name,
    pub kind: Kind,
}

impl Placed {
    fn is_direct(&self) -> bool {
        matches!(self.kind, Kind::Direct)
    }
}

/// A cell of a row that text gives to a virtual placement.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct Named {
    pub column: usize,
    pub serial: u64,
    pub source: [u32; 4],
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
    /// (image, serial) of the virtual placements.
    virtuals: BTreeSet<(u32, u64)>,
    /// How many are direct, and no older row than any they cover.
    direct: usize,
    newest_direct: u64,
    /// Counts the changes of cells and of the width.
    revision: u64,
    dirty: HashSet<u64>,
    /// Images whose text is to be read again. It is sent only if that
    /// changes what it shows.
    changed: HashSet<u32>,
    /// The images that the text of a row names in vain.
    waiting: BTreeMap<u64, Vec<u32>>,
}

impl Screen {
    fn mark(&mut self, row: u64) {
        self.revision += 1;
        if self.dirty.len() < MAX_CELLS {
            self.dirty.insert(row);
        }
    }

    pub(super) fn len(&self) -> usize {
        self.cells.len()
    }

    pub(super) fn revision(&self) -> u64 {
        self.revision
    }

    pub(super) fn is_empty(&self) -> bool {
        self.cells.is_empty()
    }

    /// No direct placement covers a newer row. Zero when there is none.
    pub(super) fn newest_row(&self) -> u64 {
        if self.direct == 0 { 0 } else { self.newest_direct }
    }

    #[cfg(test)]
    pub(super) fn placed(&self) -> usize {
        self.placements.len()
    }

    #[cfg(test)]
    pub(super) fn waiting(&self) -> usize {
        self.waiting.len()
    }

    /// The next younger placement than SERIAL.
    pub(super) fn after(&self, serial: u64) -> Option<u64> {
        self.placements.range(serial + 1..).next().map(|(&serial, _)| serial)
    }

    /// Start a placement that covers no cell yet.
    pub(super) fn begin(&mut self, serial: u64, placed: Placed, rasters: &mut Rasters) {
        let Placed { key, name: Name { image, name }, .. } = placed;
        rasters.hold(key);
        self.shown.insert((key.0, serial));
        if placed.is_direct() {
            self.direct += 1;
        } else {
            self.expect_text(image);
            self.virtuals.insert((image, serial));
        }
        if image != 0 {
            self.names.insert((image, name, serial));
        }
        self.placements.insert(serial, (placed, Area::default()));
        // No cell or pixel counts a placement that no text shows.
        if self.virtuals.len() > MAX_IMAGES
            && let Some(oldest) = self.virtuals().min()
        {
            self.end(oldest, rasters);
        }
    }

    /// Give the cell AT to the placement SERIAL, whatever showed there.
    pub(super) fn cover(&mut self, at: Location, serial: u64, source: [u32; 4], rasters: &mut Rasters) {
        let Some((placed, area)) = self.placements.get_mut(&serial) else { return };
        area.add(at);
        if placed.is_direct() {
            self.newest_direct = self.newest_direct.max(at.0);
        }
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

    /// A direct placement that covers no cell cannot come back.
    pub(super) fn end_if_empty(&mut self, serial: u64, rasters: &mut Rasters) {
        if self.placements.get(&serial).is_some_and(|(placed, area)| area.count == 0 && placed.is_direct()) {
            self.end(serial, rasters);
        }
    }

    pub(super) fn end(&mut self, serial: u64, rasters: &mut Rasters) {
        let Some((placed, area)) = self.placements.remove(&serial) else { return };
        let Placed { key, name: Name { image, name }, .. } = placed;
        if placed.is_direct() {
            self.direct -= 1;
        } else {
            self.virtuals.remove(&(image, serial));
            let next = self.virtuals.range((image, 0)..=(image, u64::MAX)).next_back();
            if next.is_some_and(|&(_, next)| next < serial) {
                // Text that took the newest takes that one, which may be larger.
                self.expect_text(image);
            }
        }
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

    /// Drop the cells of ROWS, or every direct placement. The rows are read
    /// again, so text that is still there shows its images.
    pub(super) fn clear(&mut self, rows: Option<HashSet<u64>>, rasters: &mut Rasters) {
        if let Some(rows) = rows {
            for row in rows {
                self.clear_row(row, rasters);
            }
            return;
        }
        let direct = self.placements.iter().filter(|(_, (placed, _))| placed.is_direct());
        for serial in direct.map(|(&serial, _)| serial).collect::<Vec<_>>() {
            self.end(serial, rasters);
        }
    }

    /// End every placement.
    pub(super) fn reset(&mut self, rasters: &mut Rasters) {
        while let Some(serial) = self.after(0) {
            self.end(serial, rasters);
        }
        self.waiting.clear();
        self.changed.clear();
    }

    pub(super) fn clear_row(&mut self, row: u64, rasters: &mut Rasters) {
        let cells = self.cells.range((row, 0)..=(row, usize::MAX));
        for at in cells.map(|(&at, _)| at).collect::<Vec<_>>() {
            self.uncover(at, rasters);
        }
    }

    /// Leave ROW without the images its text shows.
    pub(super) fn blank_row(&mut self, row: u64, rasters: &mut Rasters) {
        let cells = self.cells.range((row, 0)..=(row, usize::MAX));
        for at in cells.filter(|(_, tile)| !self.is_direct(tile.serial)).map(|(&at, _)| at).collect::<Vec<_>>() {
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
        self.waiting.retain(|&row, _| keep(row));
    }

    /// Follow a width change that kept KEPT columns of each row that did not
    /// wrap. Tiles past them stay with such a row, for when it is wide again.
    /// All text is read again, and until then it takes no room.
    pub(super) fn reflow(&mut self, rows: &[ReflowedRow], kept: usize, rasters: &mut Rasters) {
        self.revision += 1;
        self.waiting.clear();
        if self.cells.is_empty() || rows.is_empty() {
            return;
        }
        let old = std::mem::take(&mut self.cells);
        self.placements.values_mut().for_each(|(_, area)| area.count = 0);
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
        if let Some((_, area)) = self.placements.get_mut(&tile.serial).filter(|(placed, _)| placed.is_direct()) {
            area.add(at);
            self.newest_direct = self.newest_direct.max(at.0);
            self.cells.insert(at, tile);
        }
    }

    /// The rows to read again beside those with new text. None is every row.
    pub(super) fn take_unread(&mut self) -> Option<HashSet<u64>> {
        let changed = std::mem::take(&mut self.changed);
        (self.dirty.len() < MAX_CELLS && changed.len() < MAX_IMAGES).then(|| {
            let mut rows = if changed.is_empty() { HashSet::new() } else { self.naming(&changed) };
            rows.extend(&self.dirty);
            rows
        })
    }

    /// The placement of IMAGE that text with this NAME shows, the newest one
    /// for zero.
    pub(super) fn named(&self, Name { image, name }: Name) -> Option<(u64, &Fit)> {
        let serial = if name == 0 {
            self.virtuals.range((image, 0)..=(image, u64::MAX)).next_back()?.1
        } else {
            self.names.range((image, name, 0)..=(image, name, u64::MAX)).next_back()?.2
        };
        match &self.placements.get(&serial)?.0.kind {
            Kind::Virtual(fit) => Some((serial, fit)),
            Kind::Direct => None,
        }
    }

    /// The virtual placement of IMAGE without a name. There is only one.
    pub(super) fn unnamed(&self, image: u32) -> Option<u64> {
        let serials = self.virtuals.range((image, 0)..=(image, u64::MAX)).map(|&(_, serial)| serial);
        serials.rev().find(|serial| self.names.contains(&(image, 0, *serial)))
    }

    pub(super) fn is_direct(&self, serial: u64) -> bool {
        self.placements.get(&serial).is_some_and(|(placed, _)| placed.is_direct())
    }

    pub(super) fn virtuals(&self) -> impl Iterator<Item = u64> + '_ {
        self.virtuals.iter().map(|&(_, serial)| serial)
    }

    /// The virtual placements whose text may still be on its way.
    pub(super) fn unused(&self) -> impl Iterator<Item = u64> + '_ {
        self.virtuals().filter(|serial| self.placements.get(serial).is_some_and(|(_, area)| area.is_unused()))
    }

    /// The placements of IMAGE changed, so what its text shows may.
    fn expect_text(&mut self, image: u32) {
        if self.changed.len() < MAX_IMAGES {
            self.changed.insert(image);
        }
    }

    /// The rows whose text shows one of IMAGES or waits for it.
    fn naming(&self, images: &HashSet<u32>) -> HashSet<u64> {
        let waiting = self.waiting.iter().filter(|(_, missing)| missing.iter().any(|image| images.contains(image)));
        let mut rows: HashSet<_> = waiting.map(|(&row, _)| row).collect();
        let serials = images.iter().flat_map(|&image| self.virtuals.range((image, 0)..=(image, u64::MAX)));
        let covering = |serial: &u64| self.placements.get(serial).is_some_and(|(_, area)| area.count != 0);
        let serials: HashSet<_> = serials.map(|&(_, serial)| serial).filter(covering).collect();
        let mut next = if serials.is_empty() { None } else { Some(0) };
        while let Some(from) = next {
            let found = self.cells.range((from, 0)..).find(|(_, tile)| serials.contains(&tile.serial));
            next = found.map(|(&(row, _), _)| row + 1);
            rows.extend(found.map(|(&(row, _), _)| row));
        }
        rows
    }

    /// The text of ROW shows CELLS and names images that are MISSING. What
    /// the cursor placed keeps its cells. Return whether anything changed.
    pub(super) fn show_text(
        &mut self,
        row: u64,
        mut cells: Vec<Named>,
        missing: Vec<u32>,
        rasters: &mut Rasters,
    ) -> bool {
        if missing.is_empty() {
            self.waiting.remove(&row);
        } else {
            self.waiting.insert(row, missing);
        }
        let (mut direct, mut last) = (Vec::new(), Vec::new());
        for (&(_, column), tile) in self.cells.range((row, 0)..=(row, usize::MAX)) {
            if self.is_direct(tile.serial) {
                direct.push(column);
            } else {
                last.push(Named { column, serial: tile.serial, source: tile.source });
            }
        }
        cells.retain(|cell| direct.binary_search(&cell.column).is_err());
        if cells == last {
            return false;
        }
        self.blank_row(row, rasters);
        for Named { column, serial, source } in cells {
            self.cover((row, column), serial, source, rasters);
        }
        true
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
