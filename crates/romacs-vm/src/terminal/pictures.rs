//! A session owns rasters. Each grid indexes its cells by transcript byte.
//! The origin moves on history drops so surviving cells never need rewriting.

use std::collections::VecDeque;
use std::ops::Range;

use romacs_layout_input::InlineImage;
use super::{TerminalBatch, TerminalImageCell, TerminalImageKey, TerminalImages, TerminalRaster};
use crate::{HashMap, ui::Ui};

#[derive(romacs_snapshot::Snapshot)]
struct Raster {
    size: (u32, u32),
    id: Option<u32>,
    references: usize,
}

#[derive(Default, romacs_snapshot::Snapshot)]
struct Cells {
    origin: usize,
    cells: VecDeque<TerminalImageCell>,
}

#[derive(Default, romacs_snapshot::Snapshot)]
pub(crate) struct Pictures {
    rasters: HashMap<TerminalImageKey, Raster>,
    grids: [Cells; 2],
}

impl Cells {
    fn bounds(&self, bytes: Range<usize>) -> Range<usize> {
        let rank = |byte| self.cells.partition_point(|c| c.byte < self.origin + byte);
        rank(bytes.start)..rank(bytes.end)
    }
}

impl Pictures {
    pub(crate) fn showing(&self, alternate: bool) -> bool {
        !self.grids[usize::from(alternate)].cells.is_empty()
    }

    pub(crate) fn visible(&self, alternate: bool, bytes: Range<usize>) -> impl Iterator<Item = InlineImage> + '_ {
        let grid = &self.grids[usize::from(alternate)];
        grid.cells.range(grid.bounds(bytes)).filter_map(|cell| {
            let raster = self.rasters.get(&cell.key)?;
            let [x, y, width, height] = cell.source.map(i64::from);
            Some(InlineImage {
                byte: cell.byte - grid.origin, image: raster.id?, surface: 0, presentation: romacs_display_protocol::SurfacePresentation::default(),
                width: 0, ascent: 0, descent: 0, body_x: 0, body_y: 0, fit_cell: true,
                source: (x, y, width, height), full: (raster.size.0.into(), raster.size.1.into()),
                relief: 0, relief_background: None,
            })
        })
    }

    /// Check only changed cells. A retirement must account for every old
    /// reference in the two discarded ends, including the dormant grid's.
    pub(super) fn accepts(&self, batch: &TerminalBatch) -> bool {
        let TerminalImages { uploads, retired } = &batch.images;
        if uploads.is_empty() && retired.is_empty() && batch.grids.iter().all(|grid| grid.images.is_empty()) {
            return true;
        }
        let mut retiring = HashMap::default();
        for key in retired {
            let Some(raster) = self.rasters.get(key) else { return false };
            if batch.base == 0 || retiring.insert(*key, raster.references).is_some() { return false; }
        }
        let previous = |key| if batch.base == 0 { None } else { self.rasters.get(key) };
        let mut incoming = HashMap::default();
        for raster in uploads {
            if !valid_pixels(raster) || previous(&raster.key).is_some()
                || incoming.insert(raster.key, (raster.width, raster.height)).is_some() { return false; }
        }
        for grid in &batch.grids {
            if !retiring.is_empty() {
                let old = &self.grids[usize::from(grid.alternate_screen)];
                let keep = old.bounds(grid.keep_styles.clone());
                for cell in old.cells.range(..keep.start).chain(old.cells.range(keep.end..)) {
                    if let Some(count) = retiring.get_mut(&cell.key) { *count -= 1; }
                }
            }
            for cell in &grid.images {
                let size = incoming.get(&cell.key).copied().or_else(|| previous(&cell.key).map(|r| r.size));
                if retiring.contains_key(&cell.key) || !size.is_some_and(|size| inside(cell.source, size)) { return false; }
            }
        }
        retiring.values().all(|&count| count == 0)
    }

    pub(super) fn clear(&mut self, ui: &mut Ui) {
        self.grids = Default::default();
        for (_, raster) in self.rasters.drain() { release(ui, raster.id); }
    }

    pub(super) fn apply_rasters(&mut self, base: u64, images: TerminalImages, ui: &mut Ui) {
        if base != 0 && self.rasters.is_empty() && images.uploads.is_empty() { return; }
        if base == 0 { self.clear(ui); }
        for key in &images.retired {
            if let Some(raster) = self.rasters.remove(key) { release(ui, raster.id); }
        }
        for TerminalRaster { key, width, height, rgba } in images.uploads {
            let id = ui.with_window_system(|host| {
                let id = host.register_rgba(width, height, rgba).ok()?;
                if let Ok(value @ 1..) = u32::try_from(id) { return Some(value); }
                host.release_image(id);
                None
            }).flatten();
            self.rasters.insert(key, Raster { size: (width, height), id, references: 0 });
        }
    }

    pub(super) fn replace(&mut self, alternate: bool, bytes: Range<usize>, cells: Vec<TerminalImageCell>) {
        let grid = &mut self.grids[usize::from(alternate)];
        if grid.cells.is_empty() && cells.is_empty() { return; }
        let keep = grid.bounds(bytes.clone());
        for discarded in [keep.end..grid.cells.len(), 0..keep.start] {
            for cell in grid.cells.drain(discarded) {
                if let Some(raster) = self.rasters.get_mut(&cell.key) { raster.references -= 1; }
            }
        }
        grid.origin = if grid.cells.is_empty() { 0 } else { grid.origin + bytes.start };
        for mut cell in cells {
            cell.byte += grid.origin;
            if let Some(raster) = self.rasters.get_mut(&cell.key) { raster.references += 1; }
            grid.cells.push_back(cell);
        }
    }
}

fn release(ui: &mut Ui, image: Option<u32>) {
    if let Some(id) = image { ui.with_display(|display| display.host.release_image(u64::from(id))); }
}

fn valid_pixels(raster: &TerminalRaster) -> bool {
    raster.width > 0 && raster.height > 0 &&
        (raster.width as usize).checked_mul(raster.height as usize).and_then(|n| n.checked_mul(4)) == Some(raster.rgba.len())
}

fn inside([x, y, w, h]: [u32; 4], (width, height): (u32, u32)) -> bool {
    w > 0 && h > 0 && w <= width.saturating_sub(x) && h <= height.saturating_sub(y)
}

#[test]
fn a_full_refresh_forgets_dormant_cells_after_an_interrupted_retirement() {
    let mut pictures = Pictures::default();
    let mut ui = Ui::default();
    let key = TerminalImageKey(1);
    let upload = TerminalImages {
        uploads: vec![TerminalRaster { key, width: 1, height: 1, rgba: vec![255; 4] }],
        retired: vec![],
    };
    let cell = TerminalImageCell { byte: 0, key, source: [0, 0, 1, 1] };
    pictures.apply_rasters(0, upload.clone(), &mut ui);
    pictures.replace(true, 0..0, vec![cell]);

    // The grid edit failed after the last raster retired. Only the main grid is refreshed.
    pictures.apply_rasters(1, TerminalImages { uploads: vec![], retired: vec![key] }, &mut ui);
    pictures.apply_rasters(0, TerminalImages::default(), &mut ui);
    pictures.replace(false, 0..0, vec![]);

    pictures.apply_rasters(3, upload, &mut ui);
    pictures.replace(true, 0..0, vec![cell]);
    assert_eq!(pictures.rasters[&key].references, 1);
}
