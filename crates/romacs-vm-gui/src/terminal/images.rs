//! What the graphics commands of one terminal do to its images.

use std::collections::HashSet;
use std::sync::Arc;
use std::time::{Duration, Instant};

use alacritty_terminal::grid::{Dimensions, Grid, ReflowedRow};
use alacritty_terminal::index::Line;
use alacritty_terminal::term::cell::Cell;
use romacs_vm::{TerminalImageKey, TerminalRaster};

use super::kitty::{
    self, Action, Address, Encoding, INVALID, LIMIT, MAX_CELLS, Placement, Result, UNSUPPORTED,
};
use super::placements::{Screen, Tile};
use super::store::Rasters;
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

#[derive(Debug, Default)]
pub(super) struct Images {
    screens: [Screen; 2],
    rasters: Rasters,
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
        if self.rasters.remove(id) {
            for screen in &mut self.screens {
                screen.remove_image(id, 0);
            }
        }
    }

    #[cfg(test)]
    pub(super) fn accounted(&mut self) -> usize {
        self.rasters.accounted() + self.draft_bytes()
    }

    fn draft_bytes(&self) -> usize {
        self.draft.as_ref().map_or(0, |draft| draft.raw.capacity())
    }

    fn reserve(&mut self, id: u32, need: usize) -> Result<()> {
        let screens = &self.screens;
        let placed = |id| screens.iter().any(|screen| screen.image(id).next().is_some());
        for victim in self.rasters.victims(id, need + self.draft_bytes(), placed)? {
            self.forget(victim);
        }
        Ok(())
    }

    fn store(&mut self, draft: Draft) -> Result<()> {
        let id = draft.address.id;
        let raster = draft.finish(self.rasters.next_key()?);
        self.forget(id);
        self.rasters.insert(id, raster);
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
        let raster = self.rasters.get(id).ok_or("ENOENT:unknown image")?;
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
            .map(|(&(_, column), cell)| Slice { column, key: self.rasters.key(cell.id), source: cell.source })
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
                .filter_map(|id| self.rasters.get(id))
        })
    }
}
