//! Test oracle. Lay each cell out as a standalone window, first to
//! determine band heights, then again at its final frame coordinates.
use super::{Chrome, CursorRect, FrameGlyphBuilder, PointPlace, Rect, Walk, layout, px};
use romacs_display_protocol::{FrameGlyph, frame_glyphs::GlyphRowRole};
use romacs_font::FontResolver;
use romacs_layout_input::{BidiPolicy, FaceRun, Hscroll, InlineImage, LineWrap, NO_ROOMS, NoFont, RowCoverage,
                         Stretch, StripShape, TextSlice, WindowChrome, WindowSnapshot};
use std::ops::Range;

struct Cell {
    band: usize,
    start: usize,
    left: f32,
    width: f32,
    inset: f32,
    window: WindowSnapshot,
}

fn subwindow(source: &WindowSnapshot, bytes: Range<usize>, width: u32) -> WindowSnapshot {
    let extract = |span: &Range<usize>| {
        let start = span.start.max(bytes.start);
        let end = span.end.min(bytes.end);
        (start < end).then(|| start - bytes.start..end - bytes.start)
    };
    let local = |byte: usize| bytes.contains(&byte).then(|| byte - bytes.start);
    let text = &source.text;
    let bidi = if source.bidi.enabled() { BidiPolicy::default() } else { BidiPolicy::disabled() };
    WindowSnapshot {
        text: TextSlice {
            utf8: text.utf8[bytes.clone()].into(), extends: vec![],
            face_runs: text.face_runs.iter().filter_map(|r| Some(FaceRun { bytes: extract(&r.bytes)?, face: r.face })).collect(),
            raw: text.raw.iter().copied().filter_map(local).collect(),
        }.into(),
        width, height: 100_000, start_byte: 0, point_byte: source.point_byte.clamp(bytes.start, bytes.end) - bytes.start,
        bidi: bidi.with_inhibit_bpa(source.bidi.inhibit_bpa()).with_objects(source.bidi.objects().iter().filter_map(extract)),
        chrome: WindowChrome { left_fringe: 1, right_fringe: 1, line_glyphs: [Some('…'), None], ..WindowChrome::default() },
        wrap: LineWrap::Truncate, hscroll: Hscroll::default(), vscroll_px: 0,
        images: source.images.iter().filter_map(|i| Some(InlineImage { byte: local(i.byte)?, ..*i })).collect(),
        stretches: source.stretches.iter().filter_map(|s| Some(Stretch { byte: local(s.byte)?, ..*s })).collect(),
        strips: vec![], prefixes: vec![], films: vec![], blocks: vec![], wrap_flips: vec![], line_numbers: None,
        ..source.clone()
    }
}

impl Walk<'_> {
    /// Distribute the remainder one pixel at a time.
    fn cells(&self, start: usize, shape: &StripShape) -> Vec<Cell> {
        let gap = u32::from(shape.gap);
        let total = px::extent(self.ends.inner - self.pen.x0) + gap;
        let count = u32::from(shape.columns);
        let mut left = self.pen.x0;
        let mut remainder = 0;
        let mut cells = vec![];
        for tile in &shape.tiles {
            remainder += total % count;
            let step = total / count + remainder / count;
            remainder %= count;
            let width = step.saturating_sub(gap);
            let spare = px::extent(px::of(width) - self.metrics[0].2);
            let inset = spare.min(shape.pad.left.into());
            let right = (spare - inset).min(shape.pad.right.into());
            for (band, row) in tile.iter().enumerate() {
                let window = subwindow(self.chrome.snapshot, start + row.start..start + row.end, width - inset - right);
                cells.push(Cell { band, start: row.start, left, width: px::of(width), inset: px::of(inset), window });
            }
            left += px::of(step);
        }
        cells
    }

    pub(super) fn strip(&mut self, frame: &mut FrameGlyphBuilder<'_>, resolver: &mut FontResolver, no_font: &NoFont,
                        line: Range<usize>, shape: &StripShape) -> Result<(), String> {
        self.direct(frame, None);
        self.pen.shift = 0.0;
        let mut cells = self.cells(line.start, shape);
        let mut heights = vec![self.metrics[0].1; usize::from(shape.rows)];
        let mut scratch = (**frame).clone();
        for cell in &mut cells {
            // A window with fringes can use every pixel for text. Only
            // if it truncated do we need an in-text mark and a new height.
            let mut probe = FrameGlyphBuilder::new(&mut scratch);
            let (mut height, cut, _) = cell.draw(self.chrome, &mut probe, resolver, no_font, 0.0)?;
            if cut {
                cell.window.chrome.left_fringe = 0;
                cell.window.chrome.right_fringe = 0;
                height = cell.draw(self.chrome, &mut probe, resolver, no_font, 0.0)?.0;
            }
            heights[cell.band] = heights[cell.band].max(height);
        }
        let point = self.chrome.snapshot.point_byte;
        for cell in &cells {
            let y = self.pen.y + f32::from(shape.pad.top) + heights[..cell.band].iter().sum::<f32>();
            let (_, _, cursor) = cell.draw(self.chrome, frame, resolver, no_font, y)?;
            if (line.start + cell.start..=line.end).contains(&point) && let Some(rect) = cursor {
                self.tile_cursor(cell, y, rect, point == line.end);
            }
        }
        self.end.end = line.end;
        self.pen.height = heights.iter().sum::<f32>() + f32::from(shape.pad.top) + f32::from(shape.pad.bottom) + f32::from(shape.below);
        self.ink.first = frame.rows.len();
        frame.set_draw_context(self.chrome.window, GlyphRowRole::Text, Some(self.chrome.area));
        Ok(())
    }

    fn tile_cursor(&mut self, cell: &Cell, y: f32, rect: CursorRect, at_eol: bool) {
        let (x, dy, width, height, ascent, mut glyph, rtl) = rect;
        let origin = cell.left + cell.inset;
        let mut width = width.min(cell.width);
        if glyph.is_none() { width = width.min((cell.left + cell.width - origin - x).max(1.0)); }
        let x = (origin + x).clamp(cell.left, cell.left + cell.width - width);
        if let Some(glyph) = &mut glyph {
            glyph.x += origin;
            glyph.byte = glyph.byte.and_then(|b| b.checked_add(u32::try_from(cell.start).ok()?));
        }
        self.cursor.own = true;
        self.cursor.rect = Some((x, y + dy, width, height, ascent, glyph, rtl));
        self.end.point = Some(PointPlace {
            x, line_x: x, left: self.pen.x0, right: self.sides.right.into(), at_eol,
            coverage: RowCoverage::Sides, rtl_width: None, truncated_left: false, truncated_right: false,
        });
    }
}

impl Cell {
    fn draw(&self, outer: &Chrome<'_>, frame: &mut FrameGlyphBuilder<'_>, resolver: &mut FontResolver, no_font: &NoFont, y: f32)
        -> Result<(f32, bool, Option<CursorRect>), String> {
        let left = outer.area.x + self.left;
        let clip = Rect::new(left, outer.area.y, self.width, outer.area.height);
        frame.set_draw_context(outer.window, GlyphRowRole::Text, Some(clip));
        let area = Rect::new(left + self.inset, outer.area.y + y, px::of(self.window.width), px::of(self.window.height));
        let chrome = Chrome { snapshot: &self.window, area, rooms: &NO_ROOMS, ..*outer };
        let begin = frame.rows.len();
        let (end, _, cursor) = layout(&chrome, frame, resolver, crate::ink::Room::default(), no_font)?;
        let offset = u32::try_from(self.start).map_err(|e| e.to_string())?;
        frame.rows.update(begin..usize::MAX, |_, glyph| match glyph {
            FrameGlyph::Char { byte: Some(b), .. } | FrameGlyph::Shaped { byte: Some(b), .. } => *b += offset,
            _ => {}
        });
        let cut = end.point.is_some_and(|p| p.truncated_left || p.truncated_right);
        Ok((end.rows[0].height, cut, cursor))
    }
}
