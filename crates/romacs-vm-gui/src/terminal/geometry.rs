//! Where an image lands: how many cells, which of them are recorded, and which
//! pixels each one shows. Numbers in, numbers out; no grid and no terminal.

use super::kitty::{LIMIT, MAX_CELLS, MAX_TERMINAL_IMAGE_BYTES, Result};

/// Columns or rows of one image.
const MAX_EXTENT: u64 = 4096;
/// Pixels on a side of a stored raster, which every GPU takes.
const MAX_SIDE: u32 = 8192;
/// A canvas may have this many pixels even when its source has fewer.
const SMALL_CANVAS: u64 = 1_000_000;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(super) enum Mode {
    #[default]
    Normal,
    /// Shown by placeholder text: the aspect is kept, centred in its cells.
    Virtual,
}

/// What the program asked for. Zero columns or rows were not given. The
/// source rectangle `[x, y, width, height]` already lies inside its raster.
#[derive(Clone, Copy, Debug)]
pub(super) struct Request {
    pub source: [u32; 4],
    pub columns: u32,
    pub rows: u32,
    pub offset: [u32; 2],
    pub mode: Mode,
}

/// The raster the source rectangle is part of.
#[derive(Clone, Copy, Debug)]
pub(super) struct Raster {
    pub size: [u32; 2],
    pub opaque: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(super) struct Fit {
    /// Logical extent: it moves the cursor and scrolls, recorded or not.
    pub columns: u32,
    pub rows: u32,
    /// Columns left of the right edge. Only these are recorded.
    pub shown: u32,
    /// The logical rows recorded: `shown_rows` of them from `first_row`.
    pub first_row: u32,
    pub shown_rows: u32,
    /// Pixels of one cell, in the canvas or, when direct, in the source raster.
    pub slice: [u32; 2],
    /// Where the source rectangle lands, in pixels of the whole logical extent.
    /// When direct, the source rectangle itself.
    pub drawn: [u32; 4],
    /// The cells show the source raster itself and no canvas is needed.
    pub direct: bool,
}

/// `cell` is the size of a cell in pixels. `columns_left` and `rows_left` count
/// from the cursor's cell, so they are at least 1. `rows_left` is given when the
/// image may not scroll the screen. The callers ensure that a cell's sides are
/// 1 to 65,535 and that the source is not empty.
pub(super) fn fit(
    request: &Request,
    raster: &Raster,
    cell: [u32; 2],
    columns_left: u32,
    rows_left: Option<u32>,
) -> Result<Fit> {
    let cell = cell.map(u64::from);
    let landing = match request.mode {
        Mode::Normal => normal(request, cell)?,
        Mode::Virtual => centred(request, cell)?,
    };
    let [columns, rows] = small(landing.cells)?;
    let (shown, below) = match request.mode {
        Mode::Normal => (columns.min(columns_left), rows.min(rows_left.unwrap_or(rows))),
        Mode::Virtual => (columns, rows),
    };
    // Of too many rows the bottom ones stay, as the prompt follows there. An
    // image that may not scroll keeps its top.
    let shown_rows = below.min(u32::try_from(MAX_CELLS / shown as usize).unwrap_or(below));
    let direct = direct(request, raster, cell, &landing);
    let (slice, drawn) = if let Some(part) = direct {
        (part, request.source)
    } else {
        let slice = slice(request, cell, [shown, shown_rows].map(u64::from));
        (narrow(slice)?, landing.drawn(cell, slice)?)
    };
    let first_row = if rows_left.is_some() { 0 } else { below - shown_rows };
    Ok(Fit { columns, rows, shown, first_row, shown_rows, slice, drawn, direct: direct.is_some() })
}

/// Bytes of a raster this large, when the store and the GPU take it.
pub(super) fn stored_bytes(width: u32, height: u32) -> Result<usize> {
    let sides = 1..=MAX_SIDE;
    if !sides.contains(&width) || !sides.contains(&height) {
        return Err(LIMIT);
    }
    let bytes = 4 * width as usize * height as usize;
    if bytes <= MAX_TERMINAL_IMAGE_BYTES { Ok(bytes) } else { Err(LIMIT) }
}

fn narrow(pair: [u64; 2]) -> Result<[u32; 2]> {
    let [Ok(a), Ok(b)] = pair.map(u32::try_from) else { return Err(LIMIT) };
    Ok([a, b])
}

fn small(cells: [u64; 2]) -> Result<[u32; 2]> {
    if cells.iter().any(|&n| n > MAX_EXTENT) { Err(LIMIT) } else { narrow(cells) }
}

/// The cells an image needs, and the rectangle it fills in them in screen pixels.
struct Landing {
    cells: [u64; 2],
    at: [u64; 2],
    size: [u64; 2],
}

impl Landing {
    /// The rectangle in pixels of `slice` per cell, rounded outwards so that
    /// nothing becomes thinner than a pixel.
    fn drawn(&self, cell: [u64; 2], slice: [u64; 2]) -> Result<[u32; 4]> {
        let edges = |axis: usize| {
            let start = self.at[axis] * slice[axis] / cell[axis];
            [start, ((self.at[axis] + self.size[axis]) * slice[axis]).div_ceil(cell[axis]) - start]
        };
        let ([x, width], [y, height]) = (narrow(edges(0))?, narrow(edges(1))?);
        Ok([x, y, width, height])
    }
}

/// The other side of an `a` by `b` rectangle once `a` is drawn `length` long.
fn in_proportion(length: u64, a: u64, b: u64) -> u64 {
    (length * b).div_ceil(a)
}

fn normal(request: &Request, cell: [u64; 2]) -> Result<Landing> {
    let [.., w, h] = request.source.map(u64::from);
    let at = [0, 1].map(|axis| u64::from(request.offset[axis]).min(cell[axis] - 1));
    let [columns, rows] = small([request.columns, request.rows].map(u64::from))?.map(u64::from);
    let across = (columns * cell[0]).saturating_sub(at[0]);
    let down = (rows * cell[1]).saturating_sub(at[1]);
    let size = match (columns, rows) {
        (0, 0) => [w, h],
        (_, 0) => [across, in_proportion(across, w, h)],
        (0, _) => [in_proportion(down, h, w), down],
        _ => [across, down],
    };
    let cells = [0, 1].map(|axis| (at[axis] + size[axis]).div_ceil(cell[axis]));
    Ok(Landing { cells, at, size })
}

/// Placeholder text may name any of its cells, so all of them are recorded.
fn centred(request: &Request, cell: [u64; 2]) -> Result<Landing> {
    let [.., w, h] = request.source.map(u64::from);
    let [columns, rows] = small([request.columns, request.rows].map(u64::from))?.map(u64::from);
    let columns = if columns == 0 { w.div_ceil(cell[0]) } else { columns };
    let rows = if rows == 0 { h.div_ceil(cell[1]) } else { rows };
    if columns * rows > MAX_CELLS as u64 {
        return Err(LIMIT);
    }
    let (across, down) = (columns * cell[0], rows * cell[1]);
    let wide = w * down > h * across;
    let size = if wide { [across, in_proportion(across, w, h)] } else { [in_proportion(down, h, w), down] };
    Ok(Landing { cells: [columns, rows], at: [(across - size[0]) / 2, (down - size[1]) / 2], size })
}

/// Source pixels per cell when the renderer can show the source raster as it is.
fn direct(request: &Request, raster: &Raster, cell: [u64; 2], landing: &Landing) -> Option<[u32; 2]> {
    let [.., w, h] = request.source;
    if stored_bytes(raster.size[0], raster.size[1]).is_err() || landing.at != [0, 0] {
        return None;
    }
    if request.mode == Mode::Normal && [request.columns, request.rows] == [1, 1] {
        return Some([w, h]);
    }
    let [columns, rows] = narrow(landing.cells).ok()?;
    let filled = landing.size == [landing.cells[0] * cell[0], landing.cells[1] * cell[1]];
    if !filled || w % columns != 0 || h % rows != 0 {
        return None;
    }
    let part = [w / columns, h / rows];
    let [across, down] = part.map(u64::from);
    let enlarged = across < cell[0] || down < cell[1];
    (across <= cell[0] && down <= cell[1] && (raster.opaque || !enlarged)).then_some(part)
}

/// Canvas pixels per cell for `cells`: those of the screen, or fewer where the
/// source has no more to show. The renderer enlarges the rest.
fn slice(request: &Request, cell: [u64; 2], cells: [u64; 2]) -> [u64; 2] {
    let [.., w, h] = request.source.map(u64::from);
    let stored = MAX_TERMINAL_IMAGE_BYTES as u64 / 4;
    let natural = request.columns == 0 && request.rows == 0;
    let pixels = if natural { stored } else { (w * h).clamp(SMALL_CANVAS, stored) };
    let [width, height] = [0, 1].map(|axis| cell[axis].min(u64::from(MAX_SIDE) / cells[axis]));
    let most = pixels / (cells[0] * cells[1]);
    let across = (most * width / height).isqrt().clamp(1, width.min(most));
    [across, height.min(most / across)]
}

impl Fit {
    /// Sides of the canvas of the recorded cells, when not direct.
    pub(super) fn canvas(&self) -> [u32; 2] {
        [self.shown * self.slice[0], self.shown_rows * self.slice[1]]
    }

    /// Source rectangle of the cell at a logical column and row, both recorded:
    /// in the source raster when direct, else in the canvas of recorded cells.
    pub(super) fn tile(&self, column: u32, row: u32) -> [u32; 4] {
        let [width, height] = self.slice;
        let [x, y, ..] = self.drawn;
        let ([x, y], row) = if self.direct { ([x, y], row) } else { ([0, 0], row - self.first_row) };
        [x + column * width, y + row * height, width, height]
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Case {
        name: &'static str,
        request: Request,
        raster: Raster,
        cell: [u32; 2],
        columns_left: u32,
        rows_left: Option<u32>,
        fit: Result<Fit>,
        /// Of the last recorded cell.
        tile: [u32; 4],
    }

    /// A whole image `size` pixels large in a wide terminal.
    fn case(name: &'static str, size: [u32; 2], cells: [u32; 2]) -> Case {
        let request = Request {
            source: [0, 0, size[0], size[1]],
            columns: cells[0],
            rows: cells[1],
            offset: [0, 0],
            mode: Mode::Normal,
        };
        let raster = Raster { size, opaque: false };
        let (fit, tile) = (Err(LIMIT), [0; 4]);
        Case { name, request, raster, cell: [10, 20], columns_left: 200, rows_left: None, fit, tile }
    }

    impl Case {
        fn offset(mut self, offset: [u32; 2]) -> Self {
            self.request.offset = offset;
            self
        }

        fn part_of(mut self, size: [u32; 2], at: [u32; 2]) -> Self {
            self.raster.size = size;
            self.request.source[..2].copy_from_slice(&at);
            self
        }

        fn opaque(mut self) -> Self {
            self.raster.opaque = true;
            self
        }

        fn placeholder(mut self) -> Self {
            self.request.mode = Mode::Virtual;
            self
        }

        fn cell(mut self, cell: [u32; 2]) -> Self {
            self.cell = cell;
            self
        }

        fn left(mut self, columns: u32, rows: Option<u32>) -> Self {
            (self.columns_left, self.rows_left) = (columns, rows);
            self
        }

        /// All of `extent` recorded in a canvas, unless changed below.
        fn canvas(mut self, extent: [u32; 2], slice: [u32; 2], drawn: [u32; 4], tile: [u32; 2]) -> Self {
            let [columns, rows] = extent;
            let shown = columns;
            self.fit = Ok(Fit { columns, rows, shown, first_row: 0, shown_rows: rows, slice, drawn, direct: false });
            self.tile = [tile[0], tile[1], slice[0], slice[1]];
            self
        }

        fn direct(self, extent: [u32; 2], slice: [u32; 2], tile: [u32; 2]) -> Self {
            let source = self.request.source;
            let mut case = self.canvas(extent, slice, source, tile);
            case.fit = case.fit.map(|fit| Fit { direct: true, ..fit });
            case
        }

        fn recorded(mut self, shown: u32, first_row: u32, shown_rows: u32) -> Self {
            self.fit = self.fit.map(|fit| Fit { shown, first_row, shown_rows, ..fit });
            self
        }
    }

    /// Sizes recorded programs send, and the ones that would exhaust something.
    fn natural() -> Vec<Case> {
        vec![
            case("fills its cells", [300, 200], [0, 0]).direct([30, 10], [10, 20], [290, 180]),
            case("icat, odd size", [303, 201], [0, 0])
                .offset([3, 0])
                .canvas([31, 11], [10, 20], [3, 0, 303, 201], [300, 200]),
            case("copied, not resampled", [1903, 1001], [0, 0])
                .canvas([191, 51], [10, 20], [0, 0, 1903, 1001], [1900, 1000]),
            case("part of a row, not stretched", [30, 10], [0, 0])
                .opaque()
                .canvas([3, 1], [10, 20], [0, 0, 30, 10], [20, 0]),
            case("offsets stay in the first cell", [300, 200], [0, 0])
                .offset([100_000, 100_000])
                .canvas([31, 11], [10, 20], [9, 19, 300, 200], [300, 200]),
            case("one pixel high", [10_000, 1], [0, 0])
                .left(80, None)
                .canvas([1000, 1], [10, 20], [0, 0, 10_000, 1], [790, 0])
                .recorded(80, 0, 1),
            case("more cells than a screen may hold", [1600, 9000], [0, 0])
                .canvas([160, 450], [10, 20], [0, 0, 1600, 9000], [1590, 8160])
                .recorded(160, 41, 409),
            case("the same without scrolling", [1600, 9000], [0, 0])
                .left(200, Some(24))
                .canvas([160, 450], [10, 20], [0, 0, 1600, 9000], [1590, 460])
                .recorded(160, 0, 24),
            case("a screen of more cells, without scrolling", [4000, 5000], [0, 0])
                .left(400, Some(200))
                .direct([400, 250], [10, 20], [3990, 3240])
                .recorded(400, 0, 163),
            case("a canvas over the stored bytes", [8000, 6000], [0, 0])
                .cell([20, 40])
                .left(400, None)
                .canvas([400, 150], [18, 37], [0, 0, 7200, 5550], [7182, 5513]),
            case("a canvas side over the GPU's", [1600, 9000], [0, 0])
                .left(80, None)
                .canvas([160, 450], [10, 18], [0, 0, 1600, 8100], [790, 8082])
                .recorded(80, 0, 450),
        ]
    }

    fn sized() -> Vec<Case> {
        vec![
            case("viu", [300, 200], [72, 23]).canvas([72, 23], [10, 20], [0, 0, 720, 460], [710, 440]),
            case("viu, large", [2400, 1600], [40, 13]).canvas([40, 13], [10, 20], [0, 0, 400, 260], [390, 240]),
            case("chafa", [400, 280], [40, 14]).direct([40, 14], [10, 20], [390, 260]),
            case("columns only", [300, 200], [40, 0]).canvas([40, 14], [10, 20], [0, 0, 400, 267], [390, 260]),
            case("columns only, offset", [300, 200], [40, 0])
                .offset([3, 19])
                .canvas([40, 15], [10, 20], [3, 19, 397, 265], [390, 280]),
            case("rows only", [300, 200], [0, 5]).canvas([15, 5], [10, 20], [0, 0, 150, 100], [140, 80]),
            case("cut at the right edge", [300, 200], [4000, 2])
                .left(80, None)
                .canvas([4000, 2], [10, 20], [0, 0, 40_000, 40], [790, 20])
                .recorded(80, 0, 2),
            case("cut at both limits", [300, 200], [4000, 0])
                .left(80, None)
                .canvas([4000, 1334], [3, 5], [0, 0, 12_000, 6667], [237, 4090])
                .recorded(80, 515, 819),
            case("small source, many cells", [300, 200], [200, 100])
                .canvas([200, 100], [5, 10], [0, 0, 1000, 1000], [995, 990]),
            case("canvas no larger than the source", [2400, 1600], [200, 100])
                .canvas([200, 100], [9, 20], [0, 0, 1800, 2000], [1791, 1980]),
            case("enlarged by the GPU", [100, 100], [20, 10]).opaque().direct([20, 10], [5, 10], [95, 90]),
            case("columns of uneven width", [100, 100], [15, 10])
                .opaque()
                .canvas([15, 10], [10, 20], [0, 0, 150, 200], [140, 180]),
            case("rows of uneven height", [100, 100], [20, 15])
                .opaque()
                .canvas([20, 15], [10, 20], [0, 0, 200, 300], [190, 280]),
            case("transparency is enlarged here", [100, 100], [20, 10])
                .canvas([20, 10], [10, 20], [0, 0, 200, 200], [190, 180]),
            case("most columns", [300, 200], [u32::MAX, 0]),
            case("most rows", [300, 200], [1, u32::MAX]),
            case("one column too many", [300, 200], [4097, 1]),
            case("too many from the aspect", [10_000, 1], [0, 1]),
        ]
    }

    fn one_cell() -> Vec<Case> {
        let tile = |name| case(name, [300, 200], [1, 1]).part_of([600, 400], [300, 200]);
        vec![
            tile("yazi").direct([1, 1], [300, 200], [300, 200]),
            tile("one cell, offset").offset([3, 0]).canvas([1, 1], [10, 20], [3, 0, 7, 20], [0, 0]),
            tile("one cell of a raster too large to keep")
                .part_of([9000, 9000], [300, 200])
                .canvas([1, 1], [10, 20], [0, 0, 10, 20], [0, 0]),
            tile("one placeholder").placeholder().canvas([1, 1], [10, 20], [0, 6, 10, 7], [0, 0]),
            case("one placeholder, as slim as its cell", [400, 800], [1, 1])
                .placeholder()
                .canvas([1, 1], [10, 20], [0, 0, 10, 20], [0, 0]),
        ]
    }

    fn placeholders() -> Vec<Case> {
        let virt = |name, size, cells| case(name, size, cells).placeholder();
        vec![
            virt("ratatui-image", [300, 200], [30, 20])
                .left(5, Some(2))
                .canvas([30, 20], [10, 20], [0, 100, 300, 200], [290, 380]),
            virt("a line in many cells", [1000, 1], [800, 80])
                .canvas([800, 80], [2, 7], [0, 278, 1600, 4], [1598, 553]),
            virt("natural cells", [303, 201], [0, 0]).canvas([31, 11], [10, 20], [0, 7, 310, 206], [300, 200]),
            virt("natural rows", [303, 201], [10, 0]).canvas([10, 11], [10, 20], [0, 76, 100, 67], [90, 200]),
            virt("tall", [100, 400], [30, 10]).canvas([30, 10], [10, 20], [125, 0, 50, 200], [290, 180]),
            virt("too many cells", [300, 200], [800, 90]),
        ]
    }

    /// Each row was worked out by hand from the size of a cell, mostly 10x20.
    #[test]
    fn terminal_images_cover_the_cells_and_pixels_programs_expect() {
        for case in [natural(), sized(), one_cell(), placeholders()].into_iter().flatten() {
            let fit = fit(&case.request, &case.raster, case.cell, case.columns_left, case.rows_left);
            assert_eq!(fit, case.fit, "{}", case.name);
            if let Ok(fit) = fit {
                let last = fit.tile(fit.shown - 1, fit.first_row + fit.shown_rows - 1);
                assert_eq!(last, case.tile, "{}", case.name);
            }
        }
    }

    #[test]
    fn stored_terminal_images_have_bounded_sides_and_bytes() {
        assert_eq!(stored_bytes(8192, 4882), Ok(159_973_376));
        for (width, height) in [(8192, 4883), (8193, 1), (1, 8193), (0, 1), (u32::MAX, u32::MAX)] {
            assert_eq!(stored_bytes(width, height), Err(LIMIT), "{width}x{height}");
        }
    }
}
