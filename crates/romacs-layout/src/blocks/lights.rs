//! Where a window's lights show: a light has no shape of its own, but that of
//! the box its text has in this window.
use super::{Edge, Line, covered, grown, holds, runs};
use crate::color;
use romacs_display_protocol::frame_glyphs::BoxLight;
use romacs_display_protocol::{Rect, RoundBox, TextBlock};
use romacs_layout_input::{Block, Extent, WindowSnapshot};
use romacs_motion::Lit;
use rustc_hash::FxHashMap;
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

/// The boxes a light can take its shape from, by where they are: a window of
/// many lights must not look through all its boxes for each.
struct Index<'a> {
    /// The inline ones, by their text.
    chips: FxHashMap<&'a Range<usize>, Vec<&'a Made<'a>>>,
    /// The others on each line, the outer ones first. One that keeps room
    /// alone has no shape.
    over: Vec<Vec<&'a Made<'a>>>,
}

impl<'a> Index<'a> {
    fn new(found: &'a [Made<'a>], lines: usize) -> Self {
        let mut index = Self { chips: FxHashMap::default(), over: vec![vec![]; lines] };
        for made in found {
            if matches!(made.block.extent, Extent::Inline | Extent::Tile) {
                index.chips.entry(&made.block.bytes).or_default().push(made);
            } else if made.block.face.is_some() || made.block.rail.is_some() {
                for on in &mut index.over[made.rows.clone()] { on.push(made); }
            }
        }
        index
    }

    /// The innermost box that holds BYTES, which start on line AT. It may
    /// leave out the newline a light takes.
    fn outer(&self, at: usize, bytes: &Range<usize>) -> Option<&'a Made<'a>> {
        self.over[at].iter().copied().filter(|made| holds(&(made.block.bytes.start..made.block.bytes.end + 1), bytes)).max_by_key(|made| made.block.depth)
    }
}

/// The lights of SNAPSHOT, on its LINES in AREA, by the boxes FOUND there.
pub(super) fn all(snapshot: &WindowSnapshot, found: &[Made<'_>], area: Rect, lines: &[Line], edge: &mut Edge<'_>) -> Result<Vec<BoxLight>, String> {
    let mut lit = snapshot.blocks.iter().filter_map(|block| Some((block, block.lit()?, covered(lines, &block.bytes)?))).peekable();
    if lit.peek().is_none() { return Ok(vec![]); }
    let index = Index::new(found, lines.len());
    let mut out = vec![];
    for (block, lit, rows) in lit { out.extend(on((block, lit), &index, (snapshot, area), (lines, rows), edge)?); }
    Ok(out)
}

/// The light LIT of BLOCK, on the lines COVERED of LINES: the shape of a box
/// on its very text, whole lines of the innermost box that holds it, or its
/// text alone, line by line, cut to the box it is in. A character in no box
/// has a disc around it, unless it stands for something wide, a rule.
fn on((block, lit): (&Block, &Lit), index: &Index<'_>, (snapshot, area): (&WindowSnapshot, Rect), (lines, covered): (&[Line], Range<usize>), edge: &mut Edge<'_>) -> Result<Vec<BoxLight>, String> {
    let Some(face) = block.face else { return Ok(vec![]) };
    let colour = color(snapshot.faces[face.0 as usize].foreground);
    let light = |bounds: Rect, radius: f32, within| BoxLight { bounds, clip: area, radius: radius.min(bounds.width / 2.0).min(bounds.height / 2.0), within, colour, lit: lit.clone() };
    if let Some(chips) = index.chips.get(&block.bytes) {
        // Where a row breaks a chip it goes on past what is shown of it.
        return Ok(chips.iter().map(|made| BoxLight { clip: made.shape.clip, ..light(made.shape.bounds, made.shape.radius, None) }).collect());
    }
    let outer = index.outer(covered.start, &block.bytes);
    let within = outer.and_then(Made::round);
    if let Some(outer) = outer {
        let (first, last, ends) = (&lines[covered.start], &lines[covered.end - 1], &outer.block.bytes);
        let whole = block.bytes.start <= first.bytes.start.max(ends.start) && block.bytes.end >= last.text_end.min(ends.end);
        if whole { return Ok(vec![light(outer.part(&covered, lines), 0.0, within)]); }
    }
    let dot = outer.is_none() && snapshot.text.utf8.get(block.bytes.clone()).is_some_and(|text| text.chars().nth(1).is_none());
    let mut out = vec![];
    for (at, line) in lines.iter().enumerate().take(covered.end).skip(covered.start) {
        for across in runs(line, at, &block.bytes, edge)? {
            let bounds = grown((0.0, [0.0; 2]), across, (line.top + line.room.over, line.bottom - line.room.under));
            out.push(if dot && bounds.width <= bounds.height { light(disc(bounds), f32::MAX, None) } else { light(bounds, block.radius, within) });
        }
    }
    Ok(out)
}

/// The disc around the middle of CELL that a dot in it glows with.
fn disc(cell: Rect) -> Rect {
    let across = cell.width.max(0.75 * cell.height);
    Rect::new(cell.x + (cell.width - across) / 2.0, cell.y + (cell.height - across) / 2.0, across, across)
}
