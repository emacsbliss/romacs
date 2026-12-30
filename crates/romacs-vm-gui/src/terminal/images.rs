//! Pixel generations and named, single-cell placements. The grid owns text.

use std::collections::{BTreeMap, HashMap, HashSet};
use std::sync::{Arc, Weak};
use std::time::{Duration, Instant};

use alacritty_terminal::grid::{Dimensions, Grid, ReflowedRow};
use alacritty_terminal::index::Line;
use alacritty_terminal::term::cell::Cell;
use romacs_vm::{TerminalImageKey, TerminalRaster};

use super::kitty::{
    self, Action, Address, Encoding, INVALID, LIMIT, MAX_CELLS, MAX_IMAGES, MAX_TERMINAL_IMAGE_BYTES, Placement, Result,
    UNSUPPORTED,
};
use super::wire_images::Slice;

const LIFETIME: Duration = Duration::from_secs(30);
const MAX_CHUNKS: usize = 131_072;

/// Uncompressed pixels, the only encoding stored so far.
#[derive(Debug)]
struct Format {
    width: u32,
    height: u32,
    rgb: bool,
}

impl Format {
    fn of(encoding: Encoding) -> Result<Self> {
        match encoding {
            Encoding::Raw { width, height, rgb, zlib: false } => Ok(Self { width, height, rgb }),
            _ => Err(UNSUPPORTED),
        }
    }

    fn raw_bytes(&self) -> Result<usize> {
        let len = kitty::raster_bytes(self.width, self.height)?;
        Ok(if self.rgb { len / 4 * 3 } else { len })
    }
}

#[derive(Debug)]
struct Draft {
    address: Address,
    format: Format,
    ended: bool,
    expires: Instant,
    chunks: usize,
    raw: Vec<u8>,
}

impl Draft {
    fn finish(mut self, key: TerminalImageKey) -> TerminalRaster {
        let Format { width, height, rgb } = self.format;
        if rgb {
            let pixels = self.raw.len() / 3;
            self.raw.resize(4 * pixels, 255);
            for i in (0..pixels).rev() {
                self.raw.copy_within(3 * i..3 * i + 3, 4 * i);
                self.raw[4 * i + 3] = 255;
            }
        }
        TerminalRaster { key, width, height, rgba: self.raw }
    }
}

type Location = (u64, usize);

#[derive(Clone, Copy, Debug)]
struct Tile {
    id: u32,
    placement: u32,
    source: [u32; 4],
}

#[derive(Default, Debug)]
struct Screen {
    cells: BTreeMap<Location, Tile>,
    names: BTreeMap<(u32, u32), Location>,
    dirty: HashSet<u64>,
}

impl Screen {
    fn mark(&mut self, row: u64) {
        if self.dirty.len() < MAX_CELLS {
            self.dirty.insert(row);
        }
    }

    fn remove(&mut self, at: Location) {
        if let Some(old) = self.cells.remove(&at) {
            self.names.remove(&(old.id, old.placement));
            self.mark(at.0);
        }
    }

    fn place(&mut self, at: Location, cell: Tile) -> Result<()> {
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

    fn image(&self, id: u32) -> impl Iterator<Item = Location> + '_ {
        self.names.range((id, 0)..=(id, u32::MAX)).map(|(_, &at)| at)
    }

    fn placed_ids(&self) -> impl Iterator<Item = u32> + '_ {
        let mut next = Some(0u32);
        std::iter::from_fn(move || {
            let (&(id, _), _) = self.names.range((next?, 0)..).next()?;
            next = id.checked_add(1);
            Some(id)
        })
    }

    fn remove_image(&mut self, id: u32, placement: u32) -> bool {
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

    fn remove_rows(&mut self, rows: impl Iterator<Item = u64>, mut removed: impl FnMut(u32)) {
        for row in rows {
            while let Some((&at, placement)) = self.cells.range((row, 0)..=(row, usize::MAX)).next() {
                removed(placement.id);
                self.remove(at);
            }
        }
    }

    fn reflow(&mut self, rows: &[ReflowedRow]) {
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

#[derive(Debug, Default)]
pub(super) struct Images {
    screens: [Screen; 2],
    rasters: HashMap<u32, Arc<TerminalRaster>>,
    bytes: usize,
    writing: Vec<(Weak<TerminalRaster>, usize)>,
    serial: u64,
    draft: Option<Draft>,
    #[cfg(test)]
    place_prunes: usize,
}

impl Images {
    #[cfg(test)]
    pub(super) fn place_prunes(&self) -> usize {
        self.place_prunes
    }
    pub(super) fn newest_rows(&self) -> [u64; 2] {
        self.screens.each_ref().map(|screen| screen.cells.last_key_value().map_or(0, |(&(id, _), _)| id))
    }

    pub(super) fn deadline(&self) -> Option<Instant> {
        self.draft.as_ref().map(|d| d.expires)
    }

    pub(super) fn expire(&mut self, now: Instant, exiting: bool) {
        if exiting || self.deadline().is_some_and(|deadline| deadline <= now) {
            self.draft = None;
        }
    }

    pub(super) fn execute(
        &mut self,
        bytes: &[u8],
        grid: &Grid<Cell>,
        alternate: bool,
        now: Instant,
        allow_prune: &mut bool,
    ) -> Option<String> {
        self.expire(now, false);
        let command = kitty::parse(bytes);
        let mut address = command.address;
        let result = match command.action {
            Ok(Action::Query(encoding)) => Self::query(encoding, command.payload),
            Ok(Action::Animate) => Err(UNSUPPORTED),
            Ok(Action::Transmit { encoding, place: None }) => {
                self.draft = None;
                match Format::of(encoding) {
                    Ok(format) => {
                        let draft = Draft { address, format, ended: false, expires: now + LIFETIME, chunks: 0, raw: Vec::new() };
                        return self.upload(draft, command.payload, command.more);
                    }
                    Err(error) => Err(error),
                }
            }
            Ok(Action::Transmit { place: Some(_), .. }) => {
                self.draft = None;
                Err(UNSUPPORTED)
            }
            Ok(Action::Continue) => {
                let mut draft = self.draft.take()?;
                if !command.payload.is_empty() {
                    draft.expires = now + LIFETIME;
                }
                return self.upload(draft, command.payload, command.more);
            }
            Ok(Action::Place(place)) => self.place(address, place, grid, alternate, allow_prune),
            Ok(Action::Delete { visible, free }) => {
                self.draft = None;
                self.delete(address, visible, free, grid, alternate);
                return None;
            }
            Err(error) => {
                if let Some(draft) = self.draft.take()
                    && address.id == 0
                {
                    address = draft.address;
                }
                Err(error)
            }
        };
        address.reply(result)
    }

    fn query(encoding: Encoding, payload: &[u8]) -> Result<()> {
        let expected = Format::of(encoding)?.raw_bytes()?;
        (kitty::decode(payload)?.len() == expected).then_some(()).ok_or(INVALID)
    }

    fn append(&mut self, draft: &mut Draft, payload: &[u8], more: bool) -> Result<()> {
        draft.chunks += 1;
        if draft.chunks > MAX_CHUNKS || (draft.ended && !payload.is_empty()) {
            return Err(INVALID);
        }
        draft.ended |= !kitty::whole_groups(payload);
        let limit = draft.format.raw_bytes()?;
        let bytes = kitty::decode(payload)?;
        let len = draft.raw.len().checked_add(bytes.len()).ok_or(LIMIT)?;
        if len > limit || (!more && len != limit) {
            return Err(INVALID);
        }
        if draft.chunks == 1 {
            // One allocation, including space for expanding RGB in place.
            let size = kitty::raster_bytes(draft.format.width, draft.format.height)?;
            self.reserve(draft.address.id, size)?;
            draft.raw.try_reserve_exact(size).map_err(|_| LIMIT)?;
        }
        draft.raw.extend(bytes);
        Ok(())
    }

    fn upload(&mut self, mut draft: Draft, payload: &[u8], more: bool) -> Option<String> {
        let address = draft.address;
        if let Err(error) = self.append(&mut draft, payload, more) {
            return address.reply(Err(error));
        }
        if more {
            self.draft = Some(draft);
            return None;
        }
        address.reply(self.store(draft))
    }

    fn placed(&self, id: u32) -> bool {
        self.screens.iter().any(|screen| screen.image(id).next().is_some())
    }

    fn forget(&mut self, id: u32) {
        if let Some(old) = self.rasters.remove(&id) {
            self.bytes -= old.rgba.len();
            if Arc::strong_count(&old) > 1 {
                self.writing.push((Arc::downgrade(&old), old.rgba.len()));
            }
            for screen in &mut self.screens {
                screen.remove_image(id, 0);
            }
        }
    }

    pub(super) fn accounted(&mut self) -> usize {
        self.writing.retain(|(weak, _)| weak.strong_count() > 0);
        let writing: usize = self.writing.iter().map(|(_, bytes)| bytes).sum();
        self.bytes + writing + self.draft.as_ref().map_or(0, |draft| draft.raw.capacity())
    }

    fn reserve(&mut self, id: u32, need: usize) -> Result<()> {
        let mut used = self.accounted();
        let limit = MAX_TERMINAL_IMAGE_BYTES - need;
        let replacing = self.rasters.contains_key(&id);
        if used <= limit && (replacing || self.rasters.len() < MAX_IMAGES) {
            return Ok(());
        }
        let mut victims: Vec<_> = self.rasters.iter().map(|(&id, r)| (self.placed(id), r.key.0, id)).collect();
        victims.sort_unstable();
        // A writer may still hold too much to fit this draft even after eviction.
        let last = victims
            .iter()
            .position(|&(_, _, victim)| {
                let raster = &self.rasters[&victim];
                if Arc::strong_count(raster) == 1 {
                    used -= raster.rgba.len();
                }
                used <= limit
            })
            .ok_or(LIMIT)?;
        for &(_, _, victim) in &victims[..=last] {
            self.forget(victim);
        }
        Ok(())
    }

    fn store(&mut self, draft: Draft) -> Result<()> {
        let id = draft.address.id;
        self.serial = self.serial.checked_add(1).ok_or(LIMIT)?;
        let raster = draft.finish(TerminalImageKey(self.serial));
        self.forget(id);
        self.bytes += raster.rgba.len();
        self.rasters.insert(id, Arc::new(raster));
        Ok(())
    }

    fn place(
        &mut self,
        address: Address,
        place: Placement,
        grid: &Grid<Cell>,
        alternate: bool,
        allow_prune: &mut bool,
    ) -> Result<()> {
        let Address { id, placement, .. } = address;
        if placement == 0 || place != (Placement { source: place.source, columns: 1, rows: 1, offset: [0, 0], still: true }) {
            return Err(UNSUPPORTED);
        }
        let raster = self.rasters.get(&id).ok_or("ENOENT:unknown image")?;
        let [x, y, width, height] = place.source;
        let source = [
            x,
            y,
            if width == 0 { raster.width.saturating_sub(x) } else { width },
            if height == 0 { raster.height.saturating_sub(y) } else { height },
        ];
        if !kitty::inside(source, raster.width, raster.height) {
            return Err(INVALID);
        }
        let point = grid.cursor.point;
        let at = (grid[point.line].row_stamp().0, point.column.0);
        let tile = Tile { id, placement, source };
        let screen = &mut self.screens[usize::from(alternate)];
        if screen.place(at, tile).is_ok() {
            return Ok(());
        }
        if !std::mem::replace(allow_prune, false) {
            return Err(LIMIT);
        }
        // Detached helpers have no publication pass to prune evicted rows.
        #[cfg(test)]
        {
            self.place_prunes += 1;
        }
        let rows = grid.topmost_line().0..=grid.bottommost_line().0;
        let live: HashSet<_> = rows.map(|line| grid[Line(line)].row_stamp().0).collect();
        self.prune(alternate, |id| live.contains(&id));
        self.screens[usize::from(alternate)].place(at, tile)
    }

    fn delete(&mut self, address: Address, visible: bool, free: bool, grid: &Grid<Cell>, alternate: bool) {
        let screen = &mut self.screens[usize::from(alternate)];
        let mut selected = HashSet::new();
        if visible {
            let rows = (0..grid.screen_lines()).map(|i| grid[Line::from(i)].row_stamp().0);
            screen.remove_rows(rows, |id| {
                if free {
                    selected.insert(id);
                }
            });
        } else if screen.remove_image(address.id, address.placement) && free {
            selected.insert(address.id);
        }
        for id in selected {
            if !self.placed(id) {
                self.forget(id);
            }
        }
    }

    pub(super) fn clear(&mut self, alternate: bool, rows: Option<HashSet<u64>>) {
        let screen = &mut self.screens[usize::from(alternate)];
        if let Some(rows) = rows {
            screen.remove_rows(rows.into_iter(), |_| ());
        } else {
            for (id, _) in std::mem::take(&mut screen.cells).into_keys() {
                screen.mark(id);
            }
            screen.names.clear();
        }
    }

    pub(super) fn before_resize(&mut self, alternate: bool, grid: &Grid<Cell>) {
        let screen = &mut self.screens[usize::from(alternate)];
        if !screen.cells.is_empty() {
            // Pending ICH/DCH provenance may be older than a placement.
            let rows = (grid.topmost_line().0..=grid.bottommost_line().0).map(|i| &grid[Line(i)]);
            screen.remove_rows(rows.filter(|r| r.has_column_moves()).map(|r| r.row_stamp().0), |_| ());
        }
    }

    pub(super) fn reflow(&mut self, alternate: bool, rows: &[ReflowedRow]) {
        self.screens[usize::from(alternate)].reflow(rows);
    }

    pub(super) fn take_dirty(&mut self, alternate: bool) -> Option<HashSet<u64>> {
        let dirty = std::mem::take(&mut self.screens[usize::from(alternate)].dirty);
        (dirty.len() < MAX_CELLS).then_some(dirty)
    }

    pub(super) fn row(&self, alternate: bool, id: u64) -> Vec<Slice> {
        self.screens[usize::from(alternate)]
            .cells
            .range((id, 0)..=(id, usize::MAX))
            .map(|(&(_, column), cell)| Slice { column, key: self.rasters[&cell.id].key, source: cell.source })
            .collect()
    }

    pub(super) fn prune(&mut self, alternate: bool, keep: impl Fn(u64) -> bool) {
        let screen = &mut self.screens[usize::from(alternate)];
        screen.cells.retain(|&(id, _), p| {
            if keep(id) {
                return true;
            }
            screen.names.remove(&(p.id, p.placement));
            false
        });
    }

    pub(super) fn has_placements(&self) -> bool {
        self.screens.iter().any(|screen| !screen.names.is_empty())
    }

    pub(super) fn placed_rasters(
        &self,
        visible: impl Copy + Fn(bool, u64) -> bool,
    ) -> impl Iterator<Item = &Arc<TerminalRaster>> {
        self.screens.iter().enumerate().flat_map(move |(i, screen)| {
            screen
                .placed_ids()
                .filter(move |&id| screen.image(id).any(|at| visible(i == 1, at.0)))
                .filter_map(|id| self.rasters.get(&id))
        })
    }
}
