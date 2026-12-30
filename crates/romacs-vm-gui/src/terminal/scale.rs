//! Draws a source rectangle at the size its cells need, one row at a time.
//! Shrinking averages all the pixels a target pixel covers, so thin lines
//! stay. Enlarging blends neighbours. Colours count by their opacity.

use std::ops::Range;

use super::geometry::{Fit, Request};

/// The recorded cells of `fit` as one RGBA raster: width, height, pixels.
/// `rgba` is the source raster, `width` pixels wide. `fit` is not direct.
pub(super) fn canvas(rgba: &[u8], width: u32, request: &Request, fit: &Fit) -> (u32, u32, Vec<u8>) {
    let size = [fit.shown * fit.slice[0], fit.shown_rows * fit.slice[1]];
    let source = Source { rgba, width: width as usize, rect: request.source.map(|n| n as usize) };
    let view = View::new(fit, size);
    let mut pixels = vec![0; view.width * size[1] as usize * 4];
    if fit.drawn[2..] == request.source[2..] {
        for (row, line) in view.lines(&mut pixels) {
            line.copy_from_slice(&source.row(row)[..line.len()]);
        }
    } else {
        let mut scaler = Scaler::new(source, fit, view.columns);
        for (row, line) in view.lines(&mut pixels) {
            scaler.paint(row, line);
        }
    }
    (size[0], size[1], pixels)
}

#[derive(Clone, Copy)]
struct Source<'a> {
    rgba: &'a [u8],
    width: usize,
    rect: [usize; 4],
}

impl<'a> Source<'a> {
    fn row(&self, row: usize) -> &'a [[u8; 4]] {
        let [x, y, width, _] = self.rect;
        &self.rgba.as_chunks().0[(y + row) * self.width + x..][..width]
    }
}

/// The part of the drawn rectangle that lies in the canvas.
struct View {
    width: usize,
    /// Its first pixel in the canvas.
    at: [usize; 2],
    columns: usize,
    /// Rows of the drawn rectangle.
    rows: Range<usize>,
}

impl View {
    fn new(fit: &Fit, [width, height]: [u32; 2]) -> Self {
        let [x, y, across, down] = fit.drawn;
        let top = fit.first_row * fit.slice[1];
        let first = top.saturating_sub(y);
        let end = (top + height).saturating_sub(y).min(down);
        Self {
            width: width as usize,
            at: [x as usize, y.saturating_sub(top) as usize],
            columns: across.min(width - x) as usize,
            rows: first as usize..end as usize,
        }
    }

    /// Each drawn row with the canvas pixels it goes to.
    fn lines<'a>(&self, pixels: &'a mut [u8]) -> impl Iterator<Item = (usize, &'a mut [[u8; 4]])> {
        let line = self.at[0]..self.at[0] + self.columns;
        let below = pixels.as_chunks_mut().0.chunks_exact_mut(self.width).skip(self.at[1]);
        self.rows.clone().zip(below.map(move |row| &mut row[line.clone()]))
    }
}

/// Colour times opacity, and opacity. What runs for every pixel is written out
/// by channel: the compiler does not inline a closure given to `array::map`.
type Pixel = [f32; 4];

fn premultiplied([r, g, b, a]: [u8; 4]) -> Pixel {
    let opacity = f32::from(a);
    [f32::from(r) * opacity, f32::from(g) * opacity, f32::from(b) * opacity, opacity]
}

fn straight([r, g, b, a]: Pixel) -> [u8; 4] {
    if a > 0.0 { [byte(r / a), byte(g / a), byte(b / a), byte(a)] } else { [0; 4] }
}

#[expect(clippy::cast_possible_truncation, clippy::cast_sign_loss, reason = "a float cast saturates")]
fn byte(value: f32) -> u8 {
    (value + 0.5) as u8
}

fn add(sum: Pixel, pixel: Pixel, weight: f32) -> Pixel {
    [
        sum[0] + pixel[0] * weight,
        sum[1] + pixel[1] * weight,
        sum[2] + pixel[2] * weight,
        sum[3] + pixel[3] * weight,
    ]
}

/// The source pixels behind one target pixel. The weights add up to 1.
#[derive(Clone, Copy)]
struct Tap {
    first: usize,
    last: usize,
    head: f32,
    body: f32,
    tail: f32,
}

impl Tap {
    fn weight(&self, at: usize) -> f32 {
        if at == self.first {
            self.head
        } else if at == self.last {
            self.tail
        } else {
            self.body
        }
    }

    fn average<T: Copy>(&self, row: &[T], pixel: impl Fn(T) -> Pixel) -> Pixel {
        let [first, rest @ ..] = &row[self.first..=self.last] else { return [0.0; 4] };
        let sum = add([0.0; 4], pixel(*first), self.head);
        let [body @ .., last] = rest else { return sum };
        let sum = body.iter().fold(sum, |sum, &at| add(sum, pixel(at), self.body));
        add(sum, pixel(*last), self.tail)
    }
}

/// One direction: `from` source pixels are drawn as `to`.
#[derive(Clone, Copy)]
struct Axis {
    from: usize,
    to: usize,
}

impl Axis {
    fn tap(self, at: usize) -> Tap {
        if self.from > self.to { self.covered(at) } else { self.nearest(at) }
    }

    /// Counted in parts of a source pixel, `to` of them each.
    fn covered(self, at: usize) -> Tap {
        let Self { from, to } = self;
        let (start, end) = (at * from, (at + 1) * from);
        let (first, last) = (start / to, (end - 1) / to);
        let share = |parts: usize| parts as f32 / from as f32;
        Tap { first, last, head: share((first + 1) * to - start), body: share(to), tail: share(end - last * to) }
    }

    /// The two source pixels whose centres are around the target's, counted in
    /// parts of a source pixel, `2 * to` of them each.
    fn nearest(self, at: usize) -> Tap {
        let Self { from, to } = self;
        let centre = ((2 * at + 1) * from).saturating_sub(to).min(2 * to * (from - 1));
        let first = centre / (2 * to);
        let tail = (centre % (2 * to)) as f32 / (2 * to) as f32;
        Tap { first, last: (first + 1).min(from - 1), head: 1.0 - tail, body: 0.0, tail }
    }
}

/// Holds three rows, none longer than the canvas is wide, however large the
/// source: a source row is made narrower before rows are added up, and the sum
/// is made wider after.
struct Scaler<'a> {
    source: Source<'a>,
    down: Axis,
    across: Vec<Tap>,
    narrows: bool,
    /// Source rows in use, a row in the place its number modulo 2 says.
    rows: [(Option<usize>, Vec<Pixel>); 2],
    sum: Vec<Pixel>,
}

impl<'a> Scaler<'a> {
    fn new(source: Source<'a>, fit: &Fit, columns: usize) -> Self {
        let [.., from_width, from_height] = source.rect;
        let [.., width, height] = fit.drawn.map(|n| n as usize);
        let narrows = from_width > width;
        let across: Vec<Tap> = (0..columns).map(|x| Axis { from: from_width, to: width }.tap(x)).collect();
        let used = across.last().map_or(0, |tap| tap.last + 1);
        let blank = vec![[0.0; 4]; if narrows { columns } else { used }];
        let rows = [(None, blank.clone()), (None, blank.clone())];
        Self { source, down: Axis { from: from_height, to: height }, across, narrows, rows, sum: blank }
    }

    fn paint(&mut self, row: usize, line: &mut [[u8; 4]]) {
        let tap = self.down.tap(row);
        self.sum.fill([0.0; 4]);
        for at in tap.first..=tap.last {
            self.load(at);
            let weight = tap.weight(at);
            let values = self.rows[at % 2].1.as_flattened();
            for (sum, value) in self.sum.as_flattened_mut().iter_mut().zip(values) {
                *sum += value * weight;
            }
        }
        if self.narrows {
            for (pixel, &sum) in line.iter_mut().zip(&self.sum) {
                *pixel = straight(sum);
            }
        } else {
            for (pixel, tap) in line.iter_mut().zip(&self.across) {
                *pixel = straight(tap.average(&self.sum, |sum| sum));
            }
        }
    }

    fn load(&mut self, row: usize) {
        let (loaded, pixels) = &mut self.rows[row % 2];
        if loaded.replace(row) == Some(row) {
            return;
        }
        let source = self.source.row(row);
        if self.narrows {
            for (pixel, tap) in pixels.iter_mut().zip(&self.across) {
                *pixel = tap.average(source, premultiplied);
            }
        } else {
            for (pixel, &from) in pixels.iter_mut().zip(source) {
                *pixel = premultiplied(from);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::super::geometry::{Mode, Raster, fit};
    use super::*;

    const CELL: [u32; 2] = [5, 4];

    fn request(source: [u32; 4], columns: u32, rows: u32, offset: [u32; 2]) -> Request {
        Request { source, columns, rows, offset, mode: Mode::Normal }
    }

    fn placed(request: &Request, size: [u32; 2]) -> Fit {
        let fit = fit(request, &Raster { size, opaque: false }, CELL, 80, None).unwrap();
        assert!(!fit.direct);
        fit
    }

    /// Pixels without a pattern, each `alpha` opaque.
    fn noise([width, height]: [u32; 2], alpha: u8) -> Vec<u8> {
        let mut state = 7u32;
        (0..width * height)
            .flat_map(|_| {
                state = state.wrapping_mul(1_664_525).wrapping_add(1_013_904_223);
                let [_, r, g, b] = state.to_be_bytes();
                [r, g, b, alpha]
            })
            .collect()
    }

    fn pixel(rgba: &[u8], width: u32, x: u32, y: u32) -> [u8; 4] {
        let at = 4 * (y * width + x) as usize;
        rgba[at..at + 4].try_into().unwrap()
    }

    /// How much of source pixel `source` shows in drawn pixel `at` when `from`
    /// pixels are drawn as `to`: its share of the area, or the nearer the more.
    fn share(from: u32, to: u32, at: u32, source: u32) -> f64 {
        let [from, to, at, source] = [from, to, at, source].map(f64::from);
        let step = from / to;
        if step > 1.0 {
            let overlap = ((at + 1.0) * step).min(source + 1.0) - (at * step).max(source);
            overlap.max(0.0) / step
        } else {
            let position = ((at + 0.5) * step - 0.5).clamp(0.0, from - 1.0);
            (1.0 - (position - source).abs()).max(0.0)
        }
    }

    /// What a canvas pixel should be, from all source pixels at once.
    fn reference(rgba: &[u8], width: u32, request: &Request, fit: &Fit, [x, y]: [u32; 2]) -> [f64; 4] {
        let [sx, sy, sw, sh] = request.source;
        let [dx, dy, dw, dh] = fit.drawn;
        let y = y + fit.first_row * fit.slice[1];
        let mut sum = [0.0; 4];
        if x < dx || y < dy || x >= dx + dw || y >= dy + dh {
            return sum;
        }
        for v in 0..sh {
            let down = share(sh, dh, y - dy, v);
            for u in 0..sw {
                let weight = down * share(sw, dw, x - dx, u);
                let from = pixel(rgba, width, sx + u, sy + v);
                for (sum, from) in sum.iter_mut().zip(from) {
                    *sum += weight * f64::from(from);
                }
            }
        }
        sum
    }

    #[test]
    fn terminal_images_are_drawn_as_the_plain_average_of_their_source() {
        let size = [60, 50];
        let rgba = noise(size, 255);
        let requests = [
            ("smaller", request([0, 0, 60, 50], 4, 3, [0, 0])),
            ("much smaller", request([0, 0, 60, 50], 1, 1, [1, 1])),
            ("larger, with offsets", request([20, 10, 7, 5], 4, 4, [3, 2])),
            ("wider and lower", request([5, 0, 3, 50], 4, 3, [0, 0])),
            ("narrower and higher", request([0, 5, 60, 3], 4, 3, [0, 0])),
            ("one pixel", request([59, 49, 1, 1], 3, 2, [0, 0])),
        ];
        for (name, request) in requests {
            let whole = placed(&request, size);
            let cut = Fit { shown: 1, first_row: whole.rows - 1, shown_rows: 1, ..whole };
            for fit in [whole, cut] {
                let (width, height, drawn) = canvas(&rgba, size[0], &request, &fit);
                assert_eq!([width, height], [fit.shown * CELL[0], fit.shown_rows * CELL[1]], "{name}");
                assert_eq!(drawn.len(), (width * height * 4) as usize, "{name}");
                for (x, y) in (0..height).flat_map(|y| (0..width).map(move |x| (x, y))) {
                    let expected = reference(&rgba, size[0], &request, &fit, [x, y]);
                    for (got, expected) in pixel(&drawn, width, x, y).into_iter().zip(expected) {
                        assert!((f64::from(got) - expected).abs() < 0.6, "{name} {fit:?} {x},{y}: {got} {expected}");
                    }
                }
            }
        }
    }

    /// Colour hidden under full transparency must not leak into the edge.
    #[test]
    fn transparent_edges_of_terminal_images_get_no_rim() {
        let red = [255, 0, 0, 255];
        for hidden in [[0, 0, 0, 0], [255, 255, 255, 0]] {
            for (name, size, cells) in [("larger", 2, 4), ("smaller", 40, 2)] {
                let rgba = [red, hidden].concat().repeat((size * size / 2) as usize);
                let request = request([0, 0, size, size], cells, cells, [0, 0]);
                let (.., drawn) = canvas(&rgba, size, &request, &placed(&request, [size; 2]));
                let mut edge = 0;
                for pixel in drawn.chunks_exact(4).filter(|pixel| pixel[3] > 0) {
                    assert_eq!(pixel[..3], red[..3], "{name}");
                    edge += usize::from(pixel[3] < 255);
                }
                assert!(edge > 0, "{name}: the edge is not smooth");
            }
        }
    }

    /// Even the colour of invisible pixels, which averaging would lose.
    #[test]
    fn terminal_images_at_natural_size_are_copied() {
        let size = [23, 11];
        let rgba = noise(size, 0);
        let request = request([2, 1, 19, 9], 0, 0, [3, 0]);
        let whole = placed(&request, size);
        for fit in [whole, Fit { shown: 2, first_row: 1, shown_rows: 1, ..whole }] {
            let (width, height, drawn) = canvas(&rgba, size[0], &request, &fit);
            for (x, y) in (0..height).flat_map(|y| (0..width).map(move |x| (x, y))) {
                let from = [x.wrapping_sub(3), y + fit.first_row * CELL[1]];
                let inside = from[0] < 19 && from[1] < 9;
                let expected = if inside { pixel(&rgba, size[0], from[0] + 2, from[1] + 1) } else { [0; 4] };
                assert_eq!(pixel(&drawn, width, x, y), expected, "{x},{y}");
            }
        }
    }

    /// Bytes `paint` holds beside the source and the canvas, after all its rows.
    fn scratch(source: Source<'_>, fit: &Fit, columns: usize) -> usize {
        let mut scaler = Scaler::new(source, fit, columns);
        let mut line = vec![[0; 4]; columns];
        for row in 0..fit.drawn[3] as usize {
            scaler.paint(row, &mut line);
        }
        let Scaler { source: _, down: _, narrows: _, across, rows, sum } = scaler;
        let pixels = sum.capacity() + rows.iter().map(|(_, row)| row.capacity()).sum::<usize>();
        across.capacity() * size_of::<Tap>() + pixels * size_of::<Pixel>()
    }

    #[test]
    fn scaling_a_terminal_image_holds_a_few_rows_of_the_canvas() {
        let requests = [
            ("high source", request([0, 0, 40, 4000], 4, 4, [0, 0]), 80),
            ("wide source", request([0, 0, 4000, 40], 4, 4, [0, 0]), 80),
            ("mostly cut", request([0, 0, 4000, 40], 4000, 4, [0, 0]), 4),
        ];
        for (name, request, columns_left) in requests {
            let size = [request.source[2], request.source[3]];
            let rgba = noise(size, 255);
            let fit = fit(&request, &Raster { size, opaque: false }, CELL, columns_left, None).unwrap();
            let source = Source { rgba: &rgba, width: size[0] as usize, rect: request.source.map(|n| n as usize) };
            let columns = (fit.shown * fit.slice[0]) as usize;
            assert_eq!(columns, 20, "{name}");
            let scratch = scratch(source, &fit, columns);
            assert!(scratch <= 6 * columns * size_of::<Pixel>(), "{name}: {scratch}");
        }
    }
}
