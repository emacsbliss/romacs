//! What a session shows of a terminal's images, through the real reader and
//! projection: a publication either refuses freezes a terminal for good.

use std::collections::HashMap;

use super::*;
use crate::terminal::proto::Slice;
use romacs_vm::{TerminalImageKey, TerminalRaster};

pub(super) const CELL: [usize; 2] = [10, 20];

#[derive(Default)]
struct Shown {
    rows: HashMap<u64, Vec<Slice>>,
    history: Vec<u64>,
    screen: Vec<u64>,
}

#[derive(Default)]
pub(super) struct Seen {
    projection: Projection,
    pub rasters: HashMap<TerminalImageKey, TerminalRaster>,
    grids: [Shown; 2],
    alternate: bool,
}

impl Seen {
    pub(super) fn of(h: &mut Harness) -> Self {
        let mut seen = Self::default();
        seen.update(h);
        seen
    }

    pub(super) fn update(&mut self, h: &mut Harness) {
        if let Some(damage) = h.capture() {
            self.apply(h, damage);
        }
    }

    pub(super) fn apply(&mut self, h: &Harness, damage: Damage) {
        let damage = roundtrip(damage);
        self.alternate = h.term.mode().contains(TermMode::ALT_SCREEN);
        for grid in &damage.grids {
            let shown = &mut self.grids[usize::from(grid.alternate)];
            for (id, _) in &grid.rows {
                shown.rows.insert(*id, grid.images.get(id).cloned().unwrap_or_default());
            }
            shown.history.drain(..grid.drop_history as usize);
            shown.history.truncate(grid.keep_history as usize);
            shown.history.extend(&grid.history);
            shown.screen.clone_from(&grid.screen);
        }
        let (_, pixels) = self.projection.apply(damage).expect("the session refuses this publication");
        self.rasters.extend(pixels.uploads.into_iter().map(|raster| (raster.key, raster)));
        self.rasters.retain(|key, _| !pixels.retired.contains(key));
    }

    fn grid(&self) -> &Shown {
        &self.grids[usize::from(self.alternate)]
    }

    pub(super) fn history(&self) -> &[u64] {
        &self.grid().history
    }

    /// The slices of LINE, negative in the history.
    pub(super) fn line(&self, line: isize) -> &[Slice] {
        let Shown { rows, history, screen } = self.grid();
        let at = history.len().checked_add_signed(line).unwrap();
        let id = history.get(at).unwrap_or_else(|| &screen[at - history.len()]);
        rows.get(id).map_or(&[], Vec::as_slice)
    }

    /// The pixel at X, Y of the screen, or None where no image shows.
    pub(super) fn pixel(&self, x: usize, y: usize) -> Option<[u8; 4]> {
        let (column, line) = (x / CELL[0], isize::try_from(y / CELL[1]).unwrap());
        let slice = self.line(line).iter().find(|slice| slice.column == column)?;
        let raster = &self.rasters[&slice.key];
        let [left, top, width, height] = slice.source.map(|n| n as usize);
        let across = left + x % CELL[0] * width / CELL[0];
        let down = top + y % CELL[1] * height / CELL[1];
        let at = 4 * (down * raster.width as usize + across);
        Some(raster.rgba[at..at + 4].try_into().unwrap())
    }

    /// Left, top, columns and rows of the image cells on screen, which have to
    /// be a whole rectangle.
    pub(super) fn extent(&self) -> Option<[usize; 4]> {
        let lines = 0..isize::try_from(self.grid().screen.len()).unwrap();
        let covered: Vec<_> = lines.filter(|&line| !self.line(line).is_empty()).collect();
        let columns: Vec<_> = self.line(*covered.first()?).iter().map(|slice| slice.column).collect();
        for (i, &line) in covered.iter().enumerate() {
            assert_eq!(line, covered[0] + isize::try_from(i).unwrap(), "a gap between image rows");
            assert!(self.line(line).iter().map(|slice| slice.column).eq(columns.iter().copied()), "ragged at {line}");
        }
        assert!(columns.windows(2).all(|pair| pair[0] + 1 == pair[1]), "a gap between image columns");
        Some([columns[0], usize::try_from(covered[0]).unwrap(), columns.len(), covered.len()])
    }

    /// The text of a screen line.
    pub(super) fn text(&self, line: usize) -> String {
        let text = self.projection.text(self.alternate);
        text.lines().nth(self.history().len() + line).unwrap_or_default().trim_end().to_owned()
    }
}

/// A terminal like the one the programs were recorded in.
pub(super) fn terminal() -> Harness {
    let mut h = Harness::new();
    h.dimensions(80, 24);
    h
}

pub(super) fn cursor_of(h: &Harness) -> (i32, usize) {
    let point = h.term.grid().cursor.point;
    (point.line.0, point.column.0)
}

/// A colour that tells every pixel from its neighbours.
pub(super) fn paint(x: usize, y: usize) -> [u8; 4] {
    let byte = |n: usize| u8::try_from(n % 256).unwrap();
    [byte(x), byte(y), byte(x * 7 + y * 13), 255]
}

/// A picture of CHANNELS bytes a pixel.
pub(super) fn picture(width: usize, height: usize, channels: usize, color: impl Fn(usize, usize) -> [u8; 4]) -> Vec<u8> {
    let pixels = (0..height).flat_map(|y| (0..width).map(move |x| (x, y)));
    pixels.flat_map(|(x, y)| color(x, y).into_iter().take(channels)).collect()
}

pub(super) fn plain(width: usize, height: usize, value: u8) -> Vec<u8> {
    picture(width, height, 4, |_, _| [value, value, value, 255])
}
