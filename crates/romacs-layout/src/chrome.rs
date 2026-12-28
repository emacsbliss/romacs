//! Painting around the rows of a window once layout has placed them.
//! Both layout passes supply their own geometry and realised faces.

use crate::fringe::{self, RowMarks};
use crate::window::spaced;
use crate::{CursorRect, Glyphless, Metrics, add_cursor, advance, bars, box_step, color, edges,
            glyph_of, pane_headers, px, set_glyph_box_edges, settle_row};
use romacs_display_protocol::frame_glyphs::{GlyphRowRole, StretchLook};
use romacs_display_protocol::{BoxVerticalEdges as Edges, Color, DisplayWindowId, FaceId, FrameGlyph,
                              FrameGlyphBuilder, Rect};
use romacs_layout_input::{Count, Decor, FaceHandle, Rooms, Row, Sides, Stretch, StretchWidth, TextSlice, WindowSnapshot, stretch_advance};

pub(crate) struct Chrome<'a> {
    pub snapshot: &'a WindowSnapshot,
    pub rooms: &'a Rooms,
    pub window: DisplayWindowId,
    pub area: Rect,
    pub face_base: u32,
    pub metrics: &'a [Metrics],
    pub glyphless: &'a Glyphless,
}

impl Chrome<'_> {
    /// Fringes and line numbers precede the cursor. The header and mode
    /// line then span the window including its margins and fringes.
    /// Return the first id after the faces added above the window's table.
    pub(crate) fn paint(&self, frame: &mut FrameGlyphBuilder<'_>, end: &romacs_layout_input::WindowEnd, marks: &[RowMarks], reached_end: bool,
                        (cursor, rect): (Option<(bool, Color)>, Option<CursorRect>), (top, header): (f32, f32)) -> Result<u32, String> {
        let (ox, oy, body_height) = (self.area.x, self.area.y, self.area.height);
        let snapshot = self.snapshot;
        let rows = &end.rows;
        let limit = end.end.saturating_add(usize::from(reached_end));
        fringe::paint(frame, snapshot, rows, marks, &fringe::Area {
            ox, oy, body_height, limit, line: spaced(snapshot.spacing, self.metrics[0]).1, text_len: snapshot.text.utf8.len(), reached_end, face_base: self.face_base,
        })?;
        self.margins(frame, rows, limit);
        self.line_numbers(frame, rows);
        add_cursor(frame, snapshot, (ox, oy, body_height), cursor, rect);
        let (left, right) = snapshot.chrome.insets();
        let width = px::of(left + snapshot.width + right);
        let left = px::of(left);
        let stretches = &snapshot.band_stretches;
        // Each band's faces are the next table after the previous one.
        let len = u32::try_from(snapshot.faces.len()).map_err(|e| e.to_string())?;
        let (mut base, mut next) = (self.face_base, self.face_base);
        if let Some(text) = &snapshot.header_line {
            let bounds = Rect::new(ox - left, top, width, header);
            base = base.checked_add(len).ok_or("too many faces")?;
            next = self.band(frame, (text, snapshot.header_line_face), bounds, (&stretches.header_line, left), GlyphRowRole::HeaderLine, base)?;
        }
        if let Some(text) = &snapshot.mode_line {
            let bounds = Rect::new(ox - left, oy + body_height, width, px::of(snapshot.height) - header - body_height);
            base = base.checked_add(len).ok_or("too many faces")?;
            next = self.band(frame, (text, snapshot.mode_line_face), bounds, (&stretches.mode_line, left), GlyphRowRole::ModeLine, base)?;
        }
        Ok(next.max(self.glyphless.published_end()))
    }

    /// The room around BYTE's line, as far as it fits.
    pub(crate) fn sides(&self, byte: usize) -> Sides { self.rooms.at(byte).within(self.area.width - self.metrics[0].2) }

    /// Where the text of a row of BYTE's line starts.
    pub(crate) fn text_left(&self, byte: usize) -> f32 { f32::from(self.sides(byte).left) }

    /// Clip margin strings to their own column, outside the line numbers.
    fn margins(&self, frame: &mut FrameGlyphBuilder<'_>, rows: &[Row], limit: usize) {
        let chrome = &self.snapshot.chrome;
        if chrome.indicators.rows.is_empty() { return; }
        let numbers = self.snapshot.line_numbers.as_ref().map_or(0, |n| n.width);
        let widths = [chrome.left_margin.saturating_sub(numbers), chrome.right_margin];
        let (left, right) = if chrome.outside_margins { (0, 0) } else { (chrome.left_fringe, chrome.right_fringe) };
        let xs = [self.area.x - px::of(chrome.left_margin + left), self.area.x + self.area.width + px::of(right)];
        for (i, row) in rows.iter().enumerate() {
            if row.y >= self.area.height || row.y + row.height <= 0.0 { continue; }
            let mut used = [false; 2];
            for entry in fringe::row_indicators(&chrome.indicators, rows, i, limit) {
                let romacs_layout_input::Indicator::Margin(text) = &entry.indicator else { continue };
                let side = usize::from(entry.right);
                if used[side] || widths[side] == 0 { continue; }
                used[side] = true;
                let mut x = xs[side];
                let bounds = Rect { x, width: px::of(widths[side]), ..self.area };
                frame.set_draw_context(self.window, GlyphRowRole::Text, Some(bounds));
                for &(ch, face) in text {
                    if x >= bounds.x + bounds.width { break; }
                    let id = FaceId::new(self.face_base + face.0);
                    let (ascent, height, cell, _) = spaced(self.snapshot.spacing, self.metrics[face.0 as usize]);
                    let width = advance(frame, id, ch, cell);
                    let y = self.area.y + row.y + (row.height - height) * ascent / height;
                    glyph_of(frame, ch, x, y, width, (ascent, height), id);
                    x += width;
                }
            }
        }
        frame.set_draw_context(self.window, GlyphRowRole::Text, Some(self.area));
    }

    /// Each row's number, right-aligned beside the text.
    fn line_numbers(&self, frame: &mut FrameGlyphBuilder<'_>, rows: &[Row]) {
        let Some(numbers) = &self.snapshot.line_numbers else { return };
        let beside = px::of(numbers.beside);
        let area = Rect { x: self.area.x - px::of(numbers.width), width: px::of(numbers.width) - beside, ..self.area };
        frame.set_draw_context(self.window, GlyphRowRole::LineNumber, Some(area));
        let base = self.snapshot.faces[numbers.face.0 as usize].background;
        if numbers.ground && base != self.snapshot.faces[0].background
            && let (Some(first), Some(last)) = (rows.first(), rows.last()) {
            strip(frame, area, first, last, color(base));
        }
        let own = match &numbers.count {
            Count::Lines { point, .. } => *point,
            Count::Rows(_) => rows.partition_point(|row| row.start <= self.snapshot.point_byte).saturating_sub(1),
        };
        for (at, row) in rows.iter().enumerate() {
            if row.y >= area.height || row.y + row.height <= 0.0 { continue; }
            let (current, number) = match &numbers.count {
                Count::Lines { starts, from, .. } => {
                    let Ok(i) = starts.binary_search_by_key(&row.start, |line| line.0) else { continue };
                    (i == own, from.map_or(starts[i].1, |n| relative(i, own, n)))
                }
                Count::Rows(from) => (at == own, relative(at, own, *from)),
            };
            let index = if current { numbers.current.0 } else { numbers.face.0 };
            let ground = self.snapshot.faces[index as usize].background;
            if numbers.ground && current && ground != base { strip(frame, area, row, row, color(ground)); }
            self.label(frame, rows, at, index, number, self.area.x - beside);
        }
    }

    fn label(&self, frame: &mut FrameGlyphBuilder<'_>, rows: &[Row], at: usize, index: u32, number: i64, right: f32) {
        let id = FaceId::new(self.face_base + index);
        let row = &rows[at];
        let starts = |row: &Row| row.start == 0 || self.snapshot.text.utf8.as_bytes()[row.start - 1] == b'\n';
        let (ascent, height, cell, _) = spaced(self.snapshot.spacing, self.metrics[index as usize]);
        let label = number.to_string();
        let width: f32 = label.chars().map(|ch| advance(frame, id, ch, cell)).sum();
        // A label stands on the baseline of its row's text, whose font
        // is taken to be as deep for its height as the label's.
        let first = starts(row);
        let (over, under) = self.sides(row.start).ends(first, rows.get(at + 1).is_none_or(starts));
        let (above, below) = self.rooms.inline(row.start).map_or((0.0, 0.0), |line| line.boxes.ends(first));
        let top = row.y + over + above + (row.height - over - above - under - below - height) * ascent / height;
        let mut x = right - width;
        for ch in label.chars() {
            let width = advance(frame, id, ch, cell);
            glyph_of(frame, ch, x, self.area.y + top, width, (ascent, height), id);
            x += width;
        }
    }

    /// Publish copies of the faces used by this band on its background.
    fn band(&self, frame: &mut FrameGlyphBuilder<'_>, (text, face): (&TextSlice, FaceHandle), bounds: Rect,
            stretches: (&[Stretch], f32), role: GlyphRowRole, base: u32) -> Result<u32, String> {
        let background = color(self.snapshot.faces[face.0 as usize].background);
        frame.add_background(bounds.x, bounds.y, bounds.width, bounds.height, background);
        frame.set_draw_context(self.window, role, Some(pane_headers::above_rule(self.snapshot, role, bounds)));
        let next = bars::clone_band_faces(frame, text, face.0, (self.face_base, base), background)?;
        self.band_text(frame, (text, face), bounds, stretches, (base, background));
        pane_headers::column_header_rule(frame, self.snapshot, role, bounds);
        Ok(next)
    }

    /// The band's face fills its rest (`display_mode_line`). A boxed run
    /// continues into the fill if the band itself is boxed.
    fn band_text(&self, frame: &mut FrameGlyphBuilder<'_>, (text, face): (&TextSlice, FaceHandle), bounds: Rect,
                 (stretches, text_left): (&[Stretch], f32), (base, background): (u32, Color)) {
        let default = &self.snapshot.faces[face.0 as usize];
        let fill_boxed = default.decor.boxed.is_some();
        let first = frame.rows.len();
        let row = frame.slot_row(bounds.y);
        let (mut x, mut box_open, mut boxed_top) = (0.0, false, false);
        let mut open_glyph = None;
        let mut stretches = stretches.iter().peekable();
        for (byte, ch, handle) in bars::characters(text, face.0) {
            let id = FaceId::new(base + handle);
            let index = handle as usize;
            while stretches.peek().is_some_and(|s| s.byte < byte) { stretches.next(); }
            let stretch = stretches.next_if(|s| s.byte == byte);
            let step = box_step(&self.snapshot.faces, text, (face.0, index), (byte, ch), stretch.is_none(), box_open, fill_boxed);
            let opening = !box_open;
            box_open = step.open;
            let at = (bounds.x + x, bounds.y, row);
            if let Some(stretch) = stretch {
                let advance = band_advance(stretch.width, x, text_left);
                if x < bounds.width && advance > 0.0 && self.snapshot.faces[index].decor != Decor::default() {
                    let sides = if step.boxed { edges(opening, step.ends) } else { Edges::Both };
                    frame.add_stretch(at, (advance.min(bounds.width - x), bounds.height), background, id, StretchLook { edges: sides, ..StretchLook::default() });
                    boxed_top |= step.boxed && step.top > 0.0;
                    open_glyph = step.open.then_some(frame.rows.len() - 1);
                }
                x += advance;
            } else {
                let width = advance(frame, id, ch, self.metrics[index].2);
                if x < bounds.width {
                    let cell = self.character(frame, (index, id), (ch, width), at, background, (&step, opening));
                    boxed_top |= step.top > 0.0;
                    open_glyph = step.open.then_some(cell);
                }
                x += width + step.lead + step.trail;
            }
        }
        if x < bounds.width && default.decor != Decor::default() {
            let edges = if fill_boxed && box_open { Edges::Right } else { Edges::Both };
            frame.add_stretch((bounds.x + x, bounds.y, row), (bounds.width - x, bounds.height), background,
                              FaceId::new(base + face.0), StretchLook { edges, ..StretchLook::default() });
        } else if let Some(at) = open_glyph { close_box(frame, at, bounds); }
        if boxed_top { settle_row(frame, first, (bounds.y, bounds.height), true, &[], (self.metrics, base), (&mut None, 0.0)); }
    }

    /// A box's left side is a spacer. Its right side belongs to the
    /// character's cell, the background for a glyphless character.
    fn character(&self, frame: &mut FrameGlyphBuilder<'_>, (index, id): (usize, FaceId), (ch, width): (char, f32),
                 (x, y, row): (f32, f32, u32), background: Color, (step, opening): (&crate::BoxStep, bool)) -> usize {
        let (ascent, height, ..) = self.metrics[index];
        if step.lead > 0.0 {
            frame.add_stretch((x, y, row), (step.lead, height), background, id, StretchLook { edges: Edges::Left, ..StretchLook::default() });
        }
        let sides = if step.boxed { edges(step.side == 0.0 && opening, step.ends) } else { Edges::Both };
        if let Some(shown) = self.glyphless.get(index, ch) {
            let cell = self.glyphless.paint(frame, (index, id), shown, (x + step.lead, y), (ascent, height), crate::glyphless::Cell::Text { trail: step.trail });
            if step.boxed { set_glyph_box_edges(frame, cell, sides); }
            cell
        } else {
            frame.add_char(ch, (x + step.lead, y, row), (width + step.trail, height, ascent), id, sides);
            frame.rows.len() - 1
        }
    }
}

/// Distance in the units being counted, or the label for point itself.
fn relative(at: usize, own: usize, current: i64) -> i64 {
    if at == own { current } else { i64::try_from(at.abs_diff(own)).unwrap_or(i64::MAX) }
}

fn strip(frame: &mut FrameGlyphBuilder<'_>, area: Rect, first: &Row, last: &Row, ground: Color) {
    let top = first.y.max(0.0);
    let bottom = (last.y + last.height).min(area.height);
    if bottom > top { frame.add_background(area.x, area.y + top, area.width, bottom - top, ground); }
}

/// A band's :align-to is measured from the left edge of the text area.
fn band_advance(width: StretchWidth, x: f32, text_left: f32) -> f32 {
    let width = match width {
        StretchWidth::AlignTo(target, edge) => StretchWidth::AlignTo(target.saturating_add(px::truncate(text_left)), edge),
        StretchWidth::Width { .. } | StretchWidth::Sized { .. } => width,
    };
    px::narrow(stretch_advance(width, f64::from(x), f64::from(x), None))
}

/// Close a box run cut off at the band's edge, clipping its final cell
/// so the right edge shows (pgtkterm.c).
fn close_box(frame: &mut FrameGlyphBuilder<'_>, at: usize, bounds: Rect) {
    let closed = match frame.rows.get(at).and_then(|glyph| glyph.box_vertical_edges()) {
        Some(Edges::Left | Edges::Both) => Edges::Both,
        _ => Edges::Right,
    };
    set_glyph_box_edges(frame, at, closed);
    frame.rows.update(at..at + 1, |_, glyph| if let FrameGlyph::Char { x, width, .. } | FrameGlyph::Stretch { x, width, .. } = glyph {
        *width = width.min(bounds.x + bounds.width - *x).max(0.0);
    });
}

#[cfg(test)]
mod tests {
    use super::*;
    use romacs_display_protocol::{FrameGlyphBuffer, Px};
    use romacs_layout_input::LineNumbers;

    /// A wrapped line's rows count where keys move by rows, and its first
    /// row alone counts where they move by lines.
    #[test]
    fn numbers_say_how_far_a_key_goes() {
        let mut snapshot = crate::metrics_snapshot(&crate::test_fonts::face("monospace", 16.0));
        snapshot.text.utf8 = "a\nbb bb bb\nc\nd".into();
        snapshot.point_byte = 9;
        snapshot.chrome.left_margin = 40;
        let rows: Vec<Row> = [0, 2, 5, 8, 11, 13].into_iter().zip(0u8..).map(|(start, n)| Row { start, y: f32::from(n) * 10.0, height: 10.0 }).collect();
        let mut shown = |count| {
            snapshot.line_numbers = Some(LineNumbers { beside: 4, width: 36, ground: true, face: FaceHandle(0), current: FaceHandle(0), count });
            let chrome = Chrome {
                snapshot: &snapshot, rooms: &romacs_layout_input::NO_ROOMS, window: DisplayWindowId::new(1), area: Rect::new(40.0, 0.0, 60.0, 60.0), face_base: 4,
                metrics: &[(8.0, 10.0, 10.0, 10.0)], glyphless: &Glyphless::default(),
            };
            let mut frame = FrameGlyphBuffer::with_size(100.0, 60.0);
            chrome.line_numbers(&mut FrameGlyphBuilder::new(&mut frame), &rows);
            let mut labels = vec![String::new(); rows.len()];
            for glyph in frame.glyphs() {
                if let FrameGlyph::Char { char, x, y, .. } = glyph {
                    assert!(x < 36.0, "beside the text");
                    labels[rows.iter().position(|row| Px(row.y) == Px(y)).unwrap()].push(char);
                }
            }
            labels.join(",")
        };
        let starts = vec![(0, 1), (2, 2), (11, 3), (13, 4)];
        assert_eq!(shown(Count::Lines { point: 1, starts: starts.clone(), from: None }), "1,2,,,3,4");
        assert_eq!(shown(Count::Rows(2)), "3,2,1,2,1,2");
        assert_eq!(shown(Count::Lines { point: 1, starts, from: Some(2) }), "1,2,,,1,2");
    }

    #[test]
    fn band_alignment_keeps_integer_precision_and_saturates_at_the_limit() {
        let width = |target, x| Px(band_advance(StretchWidth::AlignTo(target, romacs_layout_input::AlignEdge::Left), x, 2.0));
        assert_eq!(width(16_777_217, 16_777_216.0), Px(3.0));
        assert_eq!(width(i64::MAX, 0.0), Px(px::signed(i64::MAX)));
    }
}
