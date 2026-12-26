//! Where a window's lights show: a light has no shape of its own, but that of
//! the box its text has in this window.
use super::{Edge, Line, fitted, grown, holds, runs, tall};
use crate::color;
use romacs_display_protocol::frame_glyphs::BoxLight;
use romacs_display_protocol::{Rect, RoundBox, TextBlock};
use romacs_layout_input::{Block, Extent, Sides, WindowSnapshot};
use romacs_motion::Lit;
use std::ops::Range;

/// The box SHAPE that BLOCK made on the lines ROWS: one on each line it is
/// on, for an inline block.
pub(super) struct Made<'a> {
    pub(super) block: &'a Block,
    pub(super) shape: TextBlock,
    pub(super) rows: Range<usize>,
}

impl Made<'_> {
    /// The round box that what is on it keeps to: its own, or the one it is in.
    pub(super) fn round(&self) -> Option<RoundBox> {
        let TextBlock { bounds, radius, edge, within, .. } = self.shape;
        within.or((radius > 0.0).then_some(RoundBox { bounds, radius, edge: edge.is_some() }))
    }

    /// It from the top of the first line of ROWS to the bottom of the last.
    fn part(&self, rows: &Range<usize>, lines: &[Line]) -> Rect {
        let Rect { x, y, width, .. } = self.shape.bounds;
        let top = if rows.start == self.rows.start { y } else { lines[rows.start].top };
        let bottom = if rows.end == self.rows.end { self.shape.bounds.bottom() } else { lines[rows.end - 1].bottom };
        Rect::new(x, top, width, bottom - top)
    }
}

/// The light LIT of BLOCK, on the lines COVERED of LINES, by what the boxes
/// FOUND there are: the shape of a box on its very text, whole lines of the
/// innermost box that holds it, or its text alone, cut to the box it is in.
pub(super) fn on((block, lit): (&Block, &Lit), found: &[Made<'_>], (snapshot, area, gutter): (&WindowSnapshot, Rect, f32), (lines, covered): (&[Line], Range<usize>), edge: &mut Edge<'_>) -> Result<Vec<BoxLight>, String> {
    let Some(face) = block.face else { return Ok(vec![]) };
    let colour = color(snapshot.faces[face.0 as usize].foreground);
    let light = |bounds: Rect, radius: f32, within| BoxLight { bounds, clip: area, radius: radius.min(bounds.width / 2.0).min(bounds.height / 2.0), within, colour, lit: lit.clone() };
    let own: Vec<_> = found.iter().filter(|made| made.block.extent == Extent::Inline && made.block.bytes == block.bytes).collect();
    if !own.is_empty() { return Ok(own.into_iter().map(|made| light(made.shape.bounds, made.shape.radius, None)).collect()); }
    // One that keeps room alone has no shape, and one that has may leave out
    // the newline a light takes.
    let holds = |made: &&Made<'_>| {
        let Range { start, end } = made.block.bytes;
        made.block.extent != Extent::Inline && (made.block.face.is_some() || made.block.rail.is_some()) && holds(&(start..end + 1), &block.bytes)
    };
    let outer = found.iter().filter(holds).max_by_key(|made| made.block.depth);
    let within = outer.and_then(Made::round);
    let ends = outer.map_or(0..usize::MAX, |outer| outer.block.bytes.clone());
    let (first, last) = (&lines[covered.start], &lines[covered.end - 1]);
    let whole = block.bytes.start <= first.bytes.start.max(ends.start) && block.bytes.end >= last.text_end.min(ends.end);
    if let Some(outer) = outer.filter(|_| whole) { return Ok(vec![light(outer.part(&covered, lines), 0.0, within)]); }
    if whole {
        let own = (block, Sides::default());
        let width = fitted(own, area, (gutter, covered.clone()), lines, edge)?;
        let shown = (width.0 < width.1).then(|| light(grown((0.0, [0.0; 2]), width, tall(own, lines, covered)), block.radius, None));
        return Ok(shown.into_iter().collect());
    }
    let mut out = vec![];
    for (at, line) in lines.iter().enumerate().take(covered.end).skip(covered.start) {
        for across in runs(line, at, &block.bytes, edge)? {
            out.push(light(grown((0.0, [0.0; 2]), across, (line.top + line.room.over, line.bottom - line.room.under)), block.radius, within));
        }
    }
    Ok(out)
}
