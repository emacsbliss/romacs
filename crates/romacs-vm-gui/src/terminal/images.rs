//! What the graphics commands of one terminal do to its images. Images only
//! record; the tap moves the terminal under them.

use std::collections::{BTreeSet, HashSet};
use std::sync::Arc;
use std::time::Instant;

use alacritty_terminal::grid::{Dimensions, Grid, ReflowedRow};
use alacritty_terminal::index::Line;
use alacritty_terminal::term::cell::Cell;
use romacs_vm::{TerminalImageKey, TerminalRaster};

use super::decode::Image;
use super::draft::{self, Draft, Epoch};
use super::geometry::{self, Fit, Mode, Raster, Request};
use super::kitty::{self, Action, Address, Command, INVALID, LIMIT, MAX_CELLS, Placement, Result, UNSUPPORTED};
use super::placements::{Name, Placed, Screen};
use super::scale;
use super::store::{Origin, Rasters};
use super::wire_images::Slice;

/// Where a command finds the terminal.
#[derive(Clone, Copy)]
pub(super) struct View<'a> {
    pub grid: &'a Grid<Cell>,
    pub alternate: bool,
    pub epoch: Epoch,
    /// Pixels of a cell.
    pub cell: [u32; 2],
    /// The next character would start a new line.
    pub wraps: bool,
}

impl View<'_> {
    fn column(&self, still: bool) -> usize {
        if self.wraps && !still { 0 } else { self.grid.cursor.point.column.0 }
    }

    /// The part of RASTER that PLACING asks for, and how it lands here.
    fn fit(&self, place: &Placement, raster: &Raster) -> Result<(Request, Fit)> {
        let request = Request {
            source: crop(place.source, raster.size)?,
            columns: place.columns,
            rows: place.rows,
            offset: place.offset,
            mode: Mode::Normal,
        };
        let columns_left = self.grid.columns() - self.column(place.still);
        let line = usize::try_from(self.grid.cursor.point.line.0).unwrap_or(0);
        let rows_left = place.still.then(|| count(self.grid.screen_lines() - line));
        let fit = geometry::fit(&request, raster, self.cell.map(|side| side.max(1)), count(columns_left), rows_left)?;
        Ok((request, fit))
    }
}

fn count(n: usize) -> u32 {
    u32::try_from(n).unwrap_or(u32::MAX)
}

fn crop([x, y, width, height]: [u32; 4], [across, down]: [u32; 2]) -> Result<[u32; 4]> {
    let rest = |given: u32, all: u32, from: u32| if given == 0 { all.saturating_sub(from) } else { given };
    let source = [x, y, rest(width, across, x), rest(height, down, y)];
    kitty::inside(source, across, down).then_some(source).ok_or(INVALID)
}

/// An admitted placement for the tap to lay out, row by row.
#[derive(Clone, Copy, Debug)]
pub(super) struct Showing {
    pub fit: Fit,
    pub still: bool,
    pub column: usize,
    alternate: bool,
    serial: u64,
}

#[derive(Default)]
pub(super) struct Outcome {
    pub reply: Option<String>,
    pub showing: Option<Showing>,
}

enum Step {
    /// More chunks have to come.
    Open,
    Done(Option<Showing>),
}

/// What a request needs, and what it takes the place of.
#[derive(Default)]
struct Need<'a> {
    bytes: usize,
    rasters: usize,
    cells: usize,
    pinned: &'a [TerminalImageKey],
    replaces: Old,
}

#[derive(Default)]
enum Old {
    #[default]
    Nothing,
    Image(u32),
    Placement(Name),
}

#[derive(Debug, Default)]
pub(super) struct Images {
    screens: [Screen; 2],
    rasters: Rasters,
    last: u64,
    draft: Option<Draft>,
    #[cfg(test)]
    place_prunes: usize,
}

impl Images {
    #[cfg(test)]
    pub(super) fn place_prunes(&self) -> usize {
        self.place_prunes
    }

    #[cfg(test)]
    pub(super) fn used(&mut self) -> (usize, usize) {
        self.rasters.used()
    }

    #[cfg(all(test, target_os = "linux"))]
    pub(super) fn cells(&self) -> usize {
        self.screens.iter().map(Screen::len).sum()
    }

    pub(super) fn newest_rows(&self) -> [u64; 2] {
        self.screens.each_ref().map(Screen::newest_row)
    }

    pub(super) fn deadline(&self) -> Option<Instant> {
        self.draft.as_ref().map(|d| d.expires)
    }

    pub(super) fn expire(&mut self, now: Instant, exiting: bool) {
        if exiting || self.deadline().is_some_and(|deadline| deadline <= now) {
            self.draft = None;
        }
    }

    /// Obey one command. PRUNE says whether this pass may still compare a full
    /// table with the grid, and the first comparison clears it.
    pub(super) fn execute(&mut self, bytes: &[u8], view: View<'_>, now: Instant, prune: &mut bool) -> Outcome {
        self.expire(now, false);
        self.draft.take_if(|draft| draft.epoch != view.epoch);
        let command = kitty::parse(bytes);
        let mut address = command.address;
        let result = match command.action {
            Ok(Action::Query(encoding)) => draft::probe(&encoding, command.payload).map(|()| Step::Done(None)),
            Ok(Action::Transmit { encoding, place }) => {
                self.draft = None;
                Draft::open(address, encoding, place, view.epoch, now)
                    .and_then(|draft| self.receive(draft, &command, &view, now, prune))
            }
            Ok(Action::Continue) => {
                let Some(draft) = self.draft.take() else { return Outcome::default() };
                address = draft.address;
                self.receive(draft, &command, &view, now, prune)
            }
            Ok(Action::Animate) => Err(UNSUPPORTED),
            Ok(Action::Place(place)) => self.place(address, &place, &view, prune).map(|showing| Step::Done(Some(showing))),
            Ok(Action::Delete { visible, free }) => {
                self.draft = None;
                self.delete(address, visible, free, &view);
                return Outcome::default();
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
        match result {
            Ok(Step::Open) => Outcome::default(),
            Ok(Step::Done(showing)) => Outcome { reply: address.reply(Ok(())), showing },
            Err(error) => Outcome { reply: address.reply(Err(error)), showing: None },
        }
    }

    fn receive(&mut self, mut draft: Draft, command: &Command<'_>, view: &View<'_>, now: Instant, prune: &mut bool) -> Result<Step> {
        if !draft.append(command.payload, command.more, now)? {
            self.draft = Some(draft);
            return Ok(Step::Open);
        }
        let (id, name, place) = (draft.address.id, draft.address.placement, draft.place);
        let image = draft.decode()?;
        let showing = match place {
            None => self.store(id, image, view, prune).map(|()| None),
            Some(place) => self.show(Name { image: id, name }, image, &place, view, prune).map(Some),
        };
        showing.map(Step::Done)
    }

    fn store(&mut self, id: u32, image: Image, view: &View<'_>, prune: &mut bool) -> Result<()> {
        let bytes = geometry::stored_bytes(image.width, image.height)?;
        let need = Need { bytes, rasters: 1, replaces: Old::Image(id), ..Need::default() };
        self.admit(&need, view, prune)?;
        self.rasters.add(image, id);
        Ok(())
    }

    /// Show an image just sent. Only what is drawn is sure to stay.
    fn show(&mut self, name: Name, image: Image, place: &Placement, view: &View<'_>, prune: &mut bool) -> Result<Showing> {
        let (request, fit) = view.fit(place, &Raster { size: [image.width, image.height], opaque: image.opaque })?;
        let (pixels, original) = if fit.direct { (image, None) } else { (draw(&image.rgba, image.width, &request, &fit), Some(image)) };
        let need = Need { bytes: pixels.rgba.len(), rasters: 1, cells: cells(&fit), replaces: Old::Image(name.image), ..Need::default() };
        self.admit(&need, view, prune)?;
        let key = self.rasters.add(pixels, if fit.direct { name.image } else { 0 });
        let showing = self.begin(key, name, fit, place.still, view);
        if let Some(original) = original.filter(|_| name.image != 0)
            && geometry::stored_bytes(original.width, original.height).is_ok_and(|bytes| self.rasters.make_room(bytes))
        {
            let original = self.rasters.add(original, name.image);
            self.rasters.drawn_from(key, Origin { original: original.0, source: request.source, fit });
        }
        Ok(showing)
    }

    fn place(&mut self, address: Address, place: &Placement, view: &View<'_>, prune: &mut bool) -> Result<Showing> {
        let name = Name { image: address.id, name: address.placement };
        let source = self.rasters.named(name.image).ok_or("ENOENT:unknown image")?;
        let (raster, opaque) = self.rasters.get(source).ok_or("ENOENT:unknown image")?;
        let (request, fit) = view.fit(place, &Raster { size: [raster.width, raster.height], opaque })?;
        let origin = Origin { original: source.0, source: request.source, fit };
        let (live, canvas) = if fit.direct {
            (source, None)
        } else if let Some(live) = self.rasters.canvas(&origin) {
            (live, None)
        } else {
            (source, Some(draw(&raster.rgba, raster.width, &request, &fit)))
        };
        let need = Need {
            bytes: canvas.as_ref().map_or(0, |canvas| canvas.rgba.len()),
            rasters: usize::from(canvas.is_some()),
            cells: cells(&fit),
            pinned: &[source, live],
            replaces: Old::Placement(name),
        };
        for key in need.pinned {
            self.rasters.hold(*key);
        }
        let admitted = self.admit(&need, view, prune);
        let showing = admitted.map(|()| {
            let key = canvas.map_or(live, |canvas| {
                let key = self.rasters.add(canvas, 0);
                self.rasters.drawn_from(key, origin);
                key
            });
            self.begin(key, name, fit, place.still, view)
        });
        for key in need.pinned {
            self.rasters.release(*key);
        }
        showing
    }

    fn begin(&mut self, key: TerminalImageKey, name: Name, fit: Fit, still: bool, view: &View<'_>) -> Showing {
        self.last += 1;
        self.screens[usize::from(view.alternate)].begin(self.last, Placed { key, name }, &mut self.rasters);
        Showing { fit, still, column: view.column(still), alternate: view.alternate, serial: self.last }
    }

    /// Give SHOWING the cells of its logical row ROW, on the grid's row ID.
    pub(super) fn cover(&mut self, showing: &Showing, row: u32, id: u64) {
        let Showing { fit, column, alternate, serial, .. } = showing;
        for across in 0..fit.shown {
            let at = (id, column + across as usize);
            self.screens[usize::from(*alternate)].cover(at, *serial, fit.tile(across, row), &mut self.rasters);
        }
    }

    pub(super) fn covered(&mut self, showing: &Showing) {
        self.screens[usize::from(showing.alternate)].end_if_empty(showing.serial, &mut self.rasters);
    }

    /// Make room for NEED or change nothing. The newest picture wins: spare
    /// rasters go first, then rows the grid no longer has, then whole
    /// placements by age.
    fn admit(&mut self, need: &Need<'_>, view: &View<'_>, prune: &mut bool) -> Result<()> {
        let target = usize::from(view.alternate);
        if need.cells > MAX_CELLS || !self.rasters.could_fit(need.bytes, need.rasters, need.pinned) {
            return Err(LIMIT);
        }
        self.replace(&need.replaces, target);
        loop {
            let short = !self.rasters.fits(need.bytes, need.rasters);
            if !short && self.screens[target].len() + need.cells <= MAX_CELLS {
                return Ok(());
            }
            if short && self.rasters.drop_spare() {
                continue;
            }
            if std::mem::replace(prune, false) {
                self.prune_lost_rows(view);
                continue;
            }
            // Bytes are shared. Cells are counted for each screen.
            let oldest = |i: usize| self.screens[i].oldest().map(|serial| (serial, i));
            let candidates = [oldest(target), if short { oldest(1 - target) } else { None }];
            let (serial, screen) = candidates.into_iter().flatten().min().ok_or(LIMIT)?;
            self.screens[screen].end(serial, &mut self.rasters);
        }
    }

    fn replace(&mut self, old: &Old, target: usize) {
        match *old {
            Old::Image(id) if id != 0 => {
                for screen in 0..2 {
                    self.end_image(screen, Name { image: id, name: 0 });
                }
                self.rasters.unname(id);
            }
            Old::Placement(name) if name.name != 0 => {
                self.end_image(target, name);
            }
            _ => {}
        }
    }

    /// End the placements of an image, or the one of that name.
    fn end_image(&mut self, screen: usize, name: Name) -> bool {
        let placed: Vec<_> = self.screens[screen].of_image(name).collect();
        for &serial in &placed {
            self.screens[screen].end(serial, &mut self.rasters);
        }
        !placed.is_empty()
    }

    /// Detached helpers have no publication pass to prune evicted rows.
    fn prune_lost_rows(&mut self, view: &View<'_>) {
        #[cfg(test)]
        {
            self.place_prunes += 1;
        }
        let rows = view.grid.topmost_line().0..=view.grid.bottommost_line().0;
        let live: HashSet<_> = rows.map(|line| view.grid[Line(line)].row_stamp().0).collect();
        self.prune(view.alternate, |id| live.contains(&id));
    }

    fn delete(&mut self, address: Address, visible: bool, free: bool, view: &View<'_>) {
        let target = usize::from(view.alternate);
        let mut images = BTreeSet::new();
        if visible {
            let rows = (0..view.grid.screen_lines()).map(|i| view.grid[Line::from(i)].row_stamp().0);
            for serial in self.screens[target].in_rows(rows) {
                images.insert(self.screens[target].image_of(serial));
                self.screens[target].end(serial, &mut self.rasters);
            }
        } else {
            let name = Name { image: address.id, name: address.placement };
            if self.end_image(target, name) || name.name == 0 {
                images.insert(name.image);
            }
        }
        for image in images.into_iter().filter(|_| free) {
            if self.screens.iter().all(|screen| screen.of_image(Name { image, name: 0 }).next().is_none()) {
                self.rasters.unname(image);
            }
        }
    }

    pub(super) fn clear(&mut self, alternate: bool, rows: Option<HashSet<u64>>) {
        self.screens[usize::from(alternate)].clear(rows, &mut self.rasters);
    }

    pub(super) fn before_resize(&mut self, alternate: bool, grid: &Grid<Cell>) {
        let screen = &mut self.screens[usize::from(alternate)];
        if !screen.is_empty() {
            // Pending ICH/DCH provenance may be older than a placement.
            let rows = (grid.topmost_line().0..=grid.bottommost_line().0).map(|i| &grid[Line(i)]);
            for row in rows.filter(|row| row.has_column_moves()) {
                screen.clear_row(row.row_stamp().0, &mut self.rasters);
            }
        }
    }

    pub(super) fn reflow(&mut self, alternate: bool, rows: &[ReflowedRow], kept: usize) {
        self.screens[usize::from(alternate)].reflow(rows, kept, &mut self.rasters);
    }

    pub(super) fn take_dirty(&mut self, alternate: bool) -> Option<HashSet<u64>> {
        self.screens[usize::from(alternate)].take_dirty()
    }

    pub(super) fn row(&self, alternate: bool, id: u64, columns: usize) -> Vec<Slice> {
        self.screens[usize::from(alternate)].row(id, columns)
    }

    pub(super) fn prune(&mut self, alternate: bool, keep: impl Fn(u64) -> bool) {
        self.screens[usize::from(alternate)].prune(keep, &mut self.rasters);
    }

    pub(super) fn has_placements(&self) -> bool {
        self.screens.iter().any(|screen| !screen.is_empty())
    }

    /// The rasters with a visible cell on a screen COLUMNS wide.
    pub(super) fn placed_rasters(
        &self,
        columns: usize,
        visible: impl Copy + Fn(bool, u64) -> bool,
    ) -> impl Iterator<Item = &Arc<TerminalRaster>> {
        self.screens
            .iter()
            .enumerate()
            .flat_map(move |(i, screen)| screen.rasters(columns, move |row| visible(i == 1, row)))
            .filter_map(|key| self.rasters.get(key).map(|(raster, _)| raster))
    }
}

/// The canvas of a placement. FIT says where the source rectangle lands on it.
fn draw(rgba: &[u8], width: u32, request: &Request, fit: &Fit) -> Image {
    let (width, height, rgba) = scale::canvas(rgba, width, request, fit);
    Image { width, height, rgba, opaque: false }
}

fn cells(fit: &Fit) -> usize {
    fit.shown as usize * fit.shown_rows as usize
}
