//! Where a window's blocks (`romacs_layout_input::Block`) show, worked out
//! from the rows it placed: a box takes its rows' tops and bottoms, and as
//! much of their width as its extent says. The rows know nothing of it.
use crate::color;
use lights::Made;
use romacs_display_protocol::display_rows::{DisplayRow, RowGlyph};
use romacs_display_protocol::frame_glyphs::{BoxLight, Selected};
use romacs_display_protocol::{DisplayWindowId, Rect, RoundBox, TextBlock};
use crate::wrap::{Lie, inline::Covered};
use romacs_layout_input::{Block, BoxRoom, Extent, Inline, Inlined, Sides, WindowSnapshot};
use std::ops::Range;
use std::sync::Arc;

mod lights;

/// A placed row as a box needs it, in the frame's pixels.
pub(crate) struct Line {
    /// Its display bytes, its newline's too.
    pub(crate) bytes: Range<usize>,
    /// Its text's end, before a newline.
    pub(crate) text_end: usize,
    pub(crate) top: f32,
    pub(crate) bottom: f32,
    /// What of the row its boxes keep free around its glyphs.
    pub(crate) room: Around,
    /// Its pixel zero, its text's left edge unless a prefix comes first,
    /// and where its last character ends, each scrolled as it is.
    pub(crate) origin: f32,
    pub(crate) left: Option<f32>,
    pub(crate) right: f32,
    pub(crate) rtl: bool,
    /// Its glyphs, and whether they are not in the order of their bytes.
    pub(crate) row: Option<Arc<DisplayRow>>,
    pub(crate) reordered: bool,
    /// The boxes that keep room on parts of its line, as they lie on it.
    pub(crate) parts: Option<Parts>,
    pub(crate) tiles: Option<std::rc::Rc<Lie>>,
}

/// The boxes on parts of a line, and those of them on one row, each with the
/// block it is of and in the order of those.
pub(crate) struct Parts { line: Arc<Inline>, on: Vec<(usize, Covered)> }

impl Parts {
    pub(crate) fn new(line: &Inlined, row: &Lie) -> Self {
        let mut on: Vec<_> = row.boxes.iter().map(|&on| (line.blocks[on.at], on)).collect();
        on.sort_by_key(|on| on.0);
        Self { line: line.boxes.clone(), on }
    }
}

/// Where the part of a block is on a line, from its left to its right and its
/// top to its bottom, and at which sides it goes on.
struct Part { across: (f32, f32), down: (f32, f32), open: [bool; 2] }

impl Line {
    fn is_tiled(&self) -> bool { self.tiles.as_ref().is_some_and(|lie| !lie.tiles.is_empty()) }

    fn slots(&self, bytes: &Range<usize>) -> impl Iterator<Item = Part> {
        self.tiles.iter().flat_map(|lie| &lie.tiles).filter_map(move |tile| {
            let from = self.bytes.start + tile.bytes.start;
            let to = self.bytes.start + tile.bytes.end;
            let left = self.origin + tile.x;
            (from < bytes.end && bytes.start < to).then_some(Part {
                across: (left, left + tile.width), open: [false; 2],
                down: (self.top + self.room.over, self.bottom - self.room.under - tile.below),
            })
        })
    }

    /// The parts of block AT on it, when they are known from the row.
    fn part(&self, at: usize) -> Option<impl Iterator<Item = Part>> {
        let parts = self.parts.as_ref()?;
        let (top, bottom) = (self.top + self.room.over, self.bottom - self.room.under);
        let from = parts.on.partition_point(|on| on.0 < at);
        Some(parts.on[from..].iter().take_while(move |on| on.0 == at).map(move |(_, on)| {
            let [over, under] = parts.line.boxes()[on.at].reach.map(f32::from);
            Part { across: (self.origin + on.left, self.origin + on.right), down: (top - over, bottom + under), open: on.open }
        }))
    }
}

/// Pixels free beside a row's glyphs, over them and under them.
#[derive(Clone, Copy)]
pub(crate) struct Around { pub(crate) sides: Sides, pub(crate) over: f32, pub(crate) under: f32 }

impl Line {
    /// How far a box that stands OUTSIDE inside its rows is from the sides of
    /// this one, whose room may have had to give way to its text.
    fn outside(&self, outside: Sides) -> Sides {
        let Sides { left, right, .. } = self.room.sides;
        Sides { left: outside.left.min(left), right: outside.right.min(right), ..outside }
    }

    /// Where the glyph that starts at BYTE is; none when no glyph does.
    fn glyph_at(&self, byte: usize) -> Option<f32> {
        let at = u32::try_from(byte.checked_sub(self.bytes.start)?).ok()?;
        let glyphs = &self.row.as_ref()?.glyphs;
        let glyph = if self.reordered || at == RowGlyph::NO_BYTE {
            glyphs.iter().find(|glyph| glyph.byte == at)
        } else {
            find_glyph_byte(glyphs, at)
        };
        glyph.map(|glyph| self.origin + glyph.x)
    }
}

/// First glyph in GLYPHS with `byte == AT`, assuming non-`NO_BYTE` glyphs
/// are in non-decreasing byte order (interspersed `NO_BYTE` glyphs skipped).
fn find_glyph_byte(glyphs: &[RowGlyph], at: u32) -> Option<&RowGlyph> {
    let (mut lo, mut hi, mut best) = (0, glyphs.len(), None);
    while lo < hi {
        let mid = lo + (hi - lo) / 2;
        match (mid..hi).find(|&i| glyphs[i].byte != RowGlyph::NO_BYTE) {
            Some(r) if glyphs[r].byte < at => lo = r + 1,
            Some(r) if glyphs[r].byte == at => { best = Some(r); hi = mid; }
            _ => hi = mid,
        }
    }
    best.map(|i| &glyphs[i])
}

/// Boxes placed so far in a window, indexed by covered row range over
/// rounded non-inline entries so ancestor lookups run in O(log L) instead
/// of scanning every earlier box.
struct Found<'a> {
    made: Vec<Made<'a>>,
    cap: usize,
    nodes: Vec<Vec<usize>>,
}

impl<'a> Found<'a> {
    fn new(lines: usize) -> Self {
        Self { made: vec![], cap: lines.next_power_of_two(), nodes: vec![] }
    }

    fn push(&mut self, made: Made<'a>, span: &Range<usize>) {
        let idx = self.made.len();
        let index = made.shape.radius > 0.0 && made.block.extent != Extent::Inline;
        self.made.push(made);
        if !index || span.is_empty() { return; }
        if self.nodes.is_empty() { self.nodes = vec![vec![]; 2 * self.cap]; }
        let (mut l, mut r) = (span.start + self.cap, span.end + self.cap);
        while l < r {
            if l & 1 == 1 { self.nodes[l].push(idx); l += 1; }
            if r & 1 == 1 { r -= 1; self.nodes[r].push(idx); }
            l >>= 1;
            r >>= 1;
        }
    }

    /// The last rounded non-inline box covering ROW that satisfies KEEP.
    fn last_at(&self, row: usize, mut keep: impl FnMut(&Made<'a>) -> bool) -> Option<&Made<'a>> {
        if self.nodes.is_empty() || row >= self.cap { return None; }
        let mut best: Option<usize> = None;
        let mut p = row + self.cap;
        while p > 0 {
            for &idx in self.nodes[p].iter().rev() {
                if best.is_some_and(|b| idx <= b) { break; }
                if keep(&self.made[idx]) {
                    best = Some(idx);
                    break;
                }
            }
            p >>= 1;
        }
        best.map(|idx| &self.made[idx])
    }
}

/// Less than a device pixel at any scale: a box is drawn one wide at least.
const HAIRLINE: f32 = 0.01;
/// Lower-edge progress bar thickness, matching `RAIL` in `renderer/blocks.rs`.
const LIGHT: f32 = 3.0;

/// Where a line's byte starts, from the line's number and the byte.
type Edge<'a> = dyn FnMut(usize, usize) -> Result<f32, String> + 'a;

/// The boxes SNAPSHOT's blocks make in WINDOW, whose LINES show in AREA
/// each inside its rows by its OUTSIDE, and the light on them.
/// EDGE says where a byte inside a line is.
pub(crate) fn boxes(snapshot: &WindowSnapshot, outside: &[Sides], (window, area): (DisplayWindowId, Rect), lines: &[Line], edge: &mut Edge<'_>) -> Result<(Vec<TextBlock>, Vec<BoxLight>), String> {
    let mut out = vec![];
    let mut found = Found::new(lines.len());
    for (number, (block, &outside)) in snapshot.blocks.iter().zip(outside).enumerate().filter(|(_, (block, _))| block.lit().is_none()) {
        let Some(Range { start: first, end }) = covered(lines, &block.bytes) else { continue };
        if block.extent == Extent::Tile {
            tile_boxes(snapshot, block, (window, area), (lines, first..end), edge, (&mut found, &mut out))?;
            continue;
        }
        let mut add = |bounds: Rect, open: [bool; 2], railed: bool| {
            let (bounds, clip) = cut(bounds, open, block.radius, area);
            let mut made = text_block(snapshot, block, window, bounds, clip);
            if !railed { made.rail = None; }
            found.push(Made { block, shape: made, rows: first..end }, &(first..end));
            if made.shown().is_some() && (paints(&made) || made.selected.is_some()) { out.push(made); }
        };
        if block.extent == Extent::Inline {
            for (at, line) in lines.iter().enumerate().take(end).skip(first) {
                pieces((block, number), (line, at), edge, &mut add)?;
            }
            continue;
        }
        // An unpainted zero-room boundary has no shape to clip a child or a light.
        if !block.paints() && block.room == BoxRoom::default() { continue; }
        let outside = lines[first].outside(outside);
        let (rows, below) = tall((block, outside), lines, first..end);
        let width = match block.extent {
            Extent::Fit => fitted((block, outside), area, first..end, lines, edge)?,
            Extent::Full | Extent::Inline | Extent::Tile => (area.x + f32::from(outside.left) + block.left, area.right() - f32::from(outside.right) - block.inset_right),
        };
        if width.0 >= width.1 { continue; }
        let mut whole = text_block(snapshot, block, window, grown((block.bleed.0, reach(block, lines, first..end)), width, rows), area);
        if whole.radius <= 0.0 {
            whole.within = found.last_at(first, |made| {
                made.block.depth < block.depth && holds(&made.block.bytes, &block.bytes)
            }).and_then(Made::round);
        }
        found.push(Made { block, shape: whole, rows: first..end }, &(first..end));
        // A row's line alone paints no box.
        if whole.shown().is_some() && paints(&whole) { out.push(whole); }
        let start = if block.extent == Extent::Fit { lines[first].origin } else { area.x };
        out.extend(columns(snapshot, block, start + f32::from(lines[first].room.sides.left), &whole));
        if !below && let Some(rule) = rule_block(snapshot, block, &whole) { out.push(rule); }
    }
    let lights = lights::all(snapshot, &found.made, area, lines, edge)?;
    join_tiles(&mut out);
    Ok((out, lights))
}

/// Emit boxes for an `Extent::Tile` block: slot boxes on tiled rows, and an
/// ordinary fallback box (full-width when the block owns its rows, or per text
/// run when sharing a row) over each contiguous untiled run.
fn tile_boxes<'a>(
    snapshot: &WindowSnapshot,
    block: &'a Block,
    (window, area): (DisplayWindowId, Rect),
    (lines, covered): (&[Line], Range<usize>),
    edge: &mut Edge<'_>,
    (found, out): (&mut Found<'a>, &mut Vec<TextBlock>),
) -> Result<(), String> {
    let mut at = covered.start;
    while at < covered.end {
        if lines[at].is_tiled() {
            for part in lines[at].slots(&block.bytes) {
                let made = text_block(snapshot, block, window, grown(block.bleed, part.across, part.down), area);
                found.push(Made { block, shape: made, rows: at..at + 1 }, &covered);
                if made.shown().is_some() && (paints(&made) || made.selected.is_some()) { out.push(made); }
                if let Some(rule) = rule_block(snapshot, block, &made) { out.push(rule); }
            }
            at += 1;
        } else {
            let start = at;
            while at < covered.end && !lines[at].is_tiled() { at += 1; }
            tile_fallback(snapshot, block, (window, area), (lines, &covered, start..at), edge, (found, out))?;
        }
    }
    Ok(())
}

/// Ordinary-text fallback for an `Extent::Tile` block over a contiguous
/// untiled RUN inside COVERED: one full-width box when the block owns its
/// rows, or per-row text-run boxes when sharing a row with other text.
fn tile_fallback<'a>(
    snapshot: &WindowSnapshot,
    block: &'a Block,
    (window, area): (DisplayWindowId, Rect),
    (lines, covered, run): (&[Line], &Range<usize>, Range<usize>),
    edge: &mut Edge<'_>,
    (found, out): (&mut Found<'a>, &mut Vec<TextBlock>),
) -> Result<(), String> {
    let owns_rows = block.bytes.start <= lines[run.start].bytes.start && block.bytes.end >= lines[run.end - 1].text_end;
    if !owns_rows { return tile_runs(snapshot, block, (window, area), (lines, covered, run), edge, (found, out)); }
    let outside = tile_outside(lines, &run);
    let (rows, below) = tile_tall((block, outside), lines, covered, &run);
    let width = (area.x + f32::from(outside.left) + block.left, area.right() - f32::from(outside.right) - block.inset_right);
    if width.0 >= width.1 { return Ok(()); }
    let mut whole = text_block(snapshot, block, window, grown((block.bleed.0, reach(block, lines, run.clone())), width, rows), area);
    if whole.radius <= 0.0 { whole.within = tile_within(snapshot, found, block, &run, width); }
    found.push(Made { block, shape: whole, rows: run }, covered);
    if whole.shown().is_some() && (paints(&whole) || whole.selected.is_some()) { out.push(whole); }
    if !below && let Some(rule) = rule_block(snapshot, block, &whole) { out.push(rule); }
    Ok(())
}

/// Text-run fallback boxes for an `Extent::Tile` block sharing one or more
/// untiled rows with other text or tiles (e.g. a replaced separator).
fn tile_runs<'a>(
    snapshot: &WindowSnapshot,
    block: &'a Block,
    (window, area): (DisplayWindowId, Rect),
    (lines, covered, run): (&[Line], &Range<usize>, Range<usize>),
    edge: &mut Edge<'_>,
    (found, out): (&mut Found<'a>, &mut Vec<TextBlock>),
) -> Result<(), String> {
    let cut_below = run.end == covered.end
        && (block.bytes.end > lines[run.end - 1].bytes.end || (block.open[1] && run.end == lines.len()));
    for at in run.clone() {
        let line = &lines[at];
        let down = (line.top + line.room.over, line.bottom - line.room.under);
        let bleed = (block.bleed.0, reach(block, lines, at..at + 1));
        for across in runs(line, at, &block.bytes, edge)? {
            let mut made = text_block(snapshot, block, window, grown(bleed, across, down), area);
            if made.radius <= 0.0 { made.within = tile_within(snapshot, found, block, &(at..at + 1), across); }
            found.push(Made { block, shape: made, rows: at..at + 1 }, covered);
            if made.shown().is_some() && (paints(&made) || made.selected.is_some()) { out.push(made); }
            if at + 1 == run.end && !cut_below && let Some(rule) = rule_block(snapshot, block, &made) { out.push(rule); }
        }
    }
    Ok(())
}

/// Enclosing rounded ancestor (or equal-depth card for a selection overlay)
/// covering ROWS, overlapping un-grown horizontal span (LEFT, RIGHT), and
/// holding BLOCK's bytes.
fn tile_within(snapshot: &WindowSnapshot, found: &Found<'_>, block: &Block, rows: &Range<usize>, (left, right): (f32, f32)) -> Option<RoundBox> {
    let text = snapshot.text.utf8.as_bytes();
    found.last_at(rows.start, |made| {
        let (ml, mr) = (made.shape.bounds.x + made.block.bleed.0, made.shape.bounds.right() - made.block.bleed.0);
        let covers = made.rows.start <= rows.start && rows.end <= made.rows.end && ml < right && left < mr;
        let same_card = block.selected().is_some() && made.block.depth == block.depth && made.block.selected().is_none();
        let holds_bytes = holds(&made.block.bytes, &block.bytes)
            || (same_card && made.block.bytes.start <= block.bytes.start
                && block.bytes.end == made.block.bytes.end + 1 && text.get(made.block.bytes.end) == Some(&b'\n'));
        covers && (made.block.depth < block.depth || same_card) && holds_bytes
    }).and_then(Made::round)
}

/// Enclosing room outside a fallback `Extent::Tile` box over RUN: `Rooms::of`
/// excludes tiles, so every side kept on the rows belongs to enclosing boxes.
fn tile_outside(lines: &[Line], run: &Range<usize>) -> Sides {
    let (first, last) = (&lines[run.start], &lines[run.end - 1]);
    let same_above = run.start > 0
        && lines[run.start - 1].bytes.end == first.bytes.start
        && lines[run.start - 1].text_end == lines[run.start - 1].bytes.end;
    let same_below = last.bytes.end == last.text_end
        && lines.get(run.end).is_some_and(|next| next.bytes.start == last.bytes.end);
    Sides {
        left: first.room.sides.left,
        right: first.room.sides.right,
        top: if same_above || first.room.over == 0.0 { 0 } else { first.room.sides.top },
        bottom: if same_below || last.room.under == 0.0 { 0 } else { last.room.sides.bottom },
    }
}

/// Vertical bounds of an untiled fallback RUN within COVERED, plus whether
/// the block is cut below the viewport at the end of RUN.
fn tile_tall((block, outside): (&Block, Sides), lines: &[Line], covered: &Range<usize>, run: &Range<usize>) -> ((f32, f32), bool) {
    if run == covered { return tall((block, outside), lines, run.clone()); }
    let (first, last) = (&lines[run.start], &lines[run.end - 1]);
    let [above_by, below_by] = block.bleed.1.map(|reach| block.radius + 2.0 + (-reach).max(0.0));
    let above = run.start == covered.start && (block.bytes.start < first.bytes.start || (block.open[0] && run.start == 0));
    let cut_below = run.end == covered.end && (block.bytes.end > last.bytes.end || (block.open[1] && run.end == lines.len()));
    let top = first.top + if above { -above_by } else { outside.top.into() };
    let bottom = last.bottom + if cut_below { below_by } else { -f32::from(outside.bottom) };
    ((top, bottom), cut_below)
}

/// Inline boxes with room follow their row parts; without room they follow the
/// painted runs.
fn pieces((block, number): (&Block, usize), (line, at): (&Line, usize), edge: &mut Edge<'_>, add: &mut impl FnMut(Rect, [bool; 2], bool)) -> Result<(), String> {
    if let Some(parts) = line.part(number) {
        let has_room = block.room != BoxRoom::default();
        for Part { across, down, open } in parts {
            add(grown(block.bleed, across, down), open.map(|open| open && has_room), !has_room || !open[0] && line.bytes.start <= block.bytes.start);
        }
    } else {
        for across in runs(line, at, &block.bytes, edge)? {
            add(grown(block.bleed, across, (line.top + line.room.over, line.bottom - line.room.under)), [false; 2], true);
        }
    }
    Ok(())
}

/// Which of LINES show some of BYTES, if any do.
fn covered(lines: &[Line], bytes: &Range<usize>) -> Option<Range<usize>> {
    let first = lines.partition_point(|line| line.bytes.end <= bytes.start);
    let end = lines.partition_point(|line| line.bytes.start < bytes.end);
    (first < end).then_some(first..end)
}

fn paints(block: &TextBlock) -> bool { block.fill.is_some() || block.edge.is_some() || block.rail.is_some() }

/// Make one box of the pieces of each selected tile among BLOCKS, where its
/// first is: text of many tiles has a stretch of each on every line, as wide
/// on each, and so a box of each. Pieces that make no rectangle, as of text
/// that wraps or is read both ways, stay as they are, over none but their own.
fn join_tiles(blocks: &mut Vec<TextBlock>) {
    let mut tiles: Vec<TextBlock> = vec![];
    // Of a tile its first piece stays, and becomes the whole.
    blocks.retain(|block| {
        if block.selected.is_none() { return true; }
        let above = tiles.iter_mut().find(|tile| tile.selected == block.selected && tile.within == block.within && stands_on(tile.bounds, block.bounds));
        let Some(tile) = above else { tiles.push(*block); return true };
        tile.bounds.height = block.bounds.bottom() - tile.bounds.y;
        tile.radius = tile.radius.max(block.radius);
        false
    });
    for (block, tile) in blocks.iter_mut().filter(|block| block.selected.is_some()).zip(tiles) { *block = tile; }
}

/// Whether A stands on B, as wide, with nothing between: the two are one
/// rectangle.
fn stands_on(a: Rect, b: Rect) -> bool {
    let near = |a: f32, b: f32| (a - b).abs() < 0.5;
    near(a.x, b.x) && near(a.right(), b.right()) && a.y < b.y && b.y < a.bottom() + 0.5
}

fn holds(outer: &Range<usize>, inner: &Range<usize>) -> bool { outer.start <= inner.start && inner.end <= outer.end }

/// The rule along BLOCK's bottom edge, where its box is WHOLE: a full-width
/// hairline when `share` is none, or a lower-edge progress bar across `share`
/// of the box's width, clipped to its rounded corners or outline.
fn rule_block(snapshot: &WindowSnapshot, block: &Block, whole: &TextBlock) -> Option<TextBlock> {
    let rule = block.rule?;
    let round = whole.within.or((whole.radius > 0.0 || whole.edge.is_some())
        .then_some(RoundBox { bounds: whole.bounds, radius: whole.radius, edge: whole.edge.is_some() }));
    let bounds = match rule.share {
        None => {
            let base = round.map_or(whole.bounds, |round| round.bounds);
            let inset = if whole.edge.is_some() && whole.within.is_none() { 2.0 } else { 1.0 };
            Rect { y: whole.bounds.bottom() - inset, height: HAIRLINE, ..base }
        }
        Some(share) => {
            let width = whole.bounds.width * share;
            if share <= 0.0 || width <= 0.0 { return None; }
            let height = LIGHT.min(whole.bounds.height);
            Rect { x: whole.bounds.x, y: whole.bounds.bottom() - height, width, height }
        }
    };
    let fill = Some(color(snapshot.faces[rule.face.0 as usize].foreground));
    let made = TextBlock { depth: TextBlock::RULE_DEPTH, bounds, radius: 0.0, fill, edge: None, rail: None, within: round, selected: None, ..*whole };
    made.shown().is_some().then_some(made)
}

/// The lines between the columns of BLOCK, where its box is WHOLE and its text
/// area's left edge is LEFT.
fn columns(snapshot: &WindowSnapshot, block: &Block, left: f32, whole: &TextBlock) -> Vec<TextBlock> {
    block.columns.iter().map(|column| Rect { x: left + column, width: HAIRLINE, ..whole.bounds })
        .filter(|line| line.x > whole.bounds.x && line.right() < whole.bounds.right())
        .filter_map(|bounds| {
            let fill = Some(color(snapshot.faces[block.face?.0 as usize].foreground));
            let made = TextBlock { depth: TextBlock::RULE_DEPTH, bounds, radius: 0.0, fill, edge: None, rail: None, within: None, selected: None, ..*whole };
            made.shown().is_some().then_some(made)
        }).collect()
}

/// The top and bottom of BLOCK over the lines COVERED of LINES, past them
/// where it goes on beyond what the window shows, by more than its corners
/// and what it stands inside them; else inside them by its OUTSIDE. Also
/// returns whether the block continues below the last shown line.
fn tall((block, outside): (&Block, Sides), lines: &[Line], covered: Range<usize>) -> ((f32, f32), bool) {
    let (first, last) = (&lines[covered.start], &lines[covered.end - 1]);
    let [above_by, below_by] = block.bleed.1.map(|reach| block.radius + 2.0 + (-reach).max(0.0));
    let above = block.bytes.start < first.bytes.start || (block.open[0] && covered.start == 0);
    let below = block.bytes.end > last.bytes.end || (block.open[1] && covered.end == lines.len());
    ((first.top + if above { -above_by } else { outside.top.into() }, last.bottom + if below { below_by } else { -f32::from(outside.bottom) }), below)
}

/// The width of BLOCK as its widest line of COVERED has it: from its left,
/// or from its right where its text reads from there. The room beside a
/// line's text is in the box, but for what is OUTSIDE it.
fn fitted((block, outside): (&Block, Sides), area: Rect, covered: Range<usize>, lines: &[Line], edge: &mut Edge<'_>) -> Result<(f32, f32), String> {
    let mut reach: Option<(f32, f32)> = None;
    let (left_of, right_of) = (f32::from(outside.left), f32::from(outside.right));
    for at in covered.clone() {
        let room = lines[at].room.sides;
        // Where its text starts is no matter to a line read from the left.
        if let Some(right) = reading_end(&lines[at], at, &block.bytes, edge)? {
            let right = right + f32::from(room.right) - right_of;
            reach = Some(reach.map_or((right, right), |(l, r)| (l.min(right), r.max(right))));
            continue;
        }
        for (left, right) in runs(&lines[at], at, &block.bytes, edge)? {
            let (left, right) = (left - f32::from(room.left) + left_of, right + f32::from(room.right) - right_of);
            reach = Some(reach.map_or((left, right), |(l, r)| (l.min(left), r.max(right))));
        }
    }
    let line = &lines[covered.start];
    let Some((left, right)) = reach else { return Ok((0.0, 0.0)) };
    Ok(if line.rtl {
        (left, area.right() + (line.origin - area.x) - right_of - block.left)
    } else { (line.origin + left_of + block.left, right) })
}

/// Where the text of BYTES ends on LINE, number AT, which is read from the
/// left; none for another line, or with none of the text on it.
fn reading_end(line: &Line, at: usize, bytes: &Range<usize>, edge: &mut Edge<'_>) -> Result<Option<f32>, String> {
    let (from, to) = (bytes.start.max(line.bytes.start), bytes.end.min(line.text_end));
    if from >= to || line.reordered || line.rtl { return Ok(None); }
    ending(line, at, to, edge).map(Some)
}

/// Where what comes before byte TO of LINE, number AT, ends.
fn ending(line: &Line, at: usize, to: usize, edge: &mut Edge<'_>) -> Result<f32, String> {
    if to == line.text_end { Ok(line.right) } else { starting(line, at, to, edge) }
}

/// Where byte BYTE of LINE, number AT, starts: its glyph says, else EDGE.
fn starting(line: &Line, at: usize, byte: usize, edge: &mut Edge<'_>) -> Result<f32, String> {
    line.glyph_at(byte).map_or_else(|| edge(at, byte), Ok)
}

/// The stretches of LINE, number AT, the text of BYTES takes, left to
/// right: one, unless the line is reordered.
fn runs(line: &Line, at: usize, bytes: &Range<usize>, edge: &mut Edge<'_>) -> Result<Vec<(f32, f32)>, String> {
    let (from, to) = (bytes.start.max(line.bytes.start), bytes.end.min(line.text_end));
    if from >= to { return Ok(vec![]); }
    if line.reordered && let Some(row) = &line.row { return Ok(reordered(line, row, &(from..to))); }
    let left = match line.left.filter(|_| from == line.bytes.start) { Some(left) => left, None => starting(line, at, from, edge)? };
    let right = ending(line, at, to, edge)?;
    Ok(if left < right { vec![(left, right)] } else { vec![] })
}

/// Each unbroken stretch of ROW's glyphs that show BYTES. A glyph of no
/// byte (a space, a side of a box) goes with the ones on both sides of it.
fn reordered(line: &Line, row: &DisplayRow, bytes: &Range<usize>) -> Vec<(f32, f32)> {
    let mut out: Vec<(f32, f32)> = vec![];
    let mut joined = false;
    for glyph in &*row.glyphs {
        if glyph.byte == RowGlyph::NO_BYTE { continue; }
        let inside = usize::try_from(glyph.byte).is_ok_and(|byte| bytes.contains(&(line.bytes.start + byte)));
        let (left, right) = (line.origin + glyph.x, line.origin + glyph.x + glyph.width);
        match out.last_mut() {
            Some(last) if inside && joined => last.1 = right,
            _ if inside => out.push((left, right)),
            _ => {}
        }
        joined = inside;
    }
    out
}

/// How far up and down BLOCK grows past the lines COVERED of LINES: over a
/// blank one alone.  Past the first or last one shown it would lose its edge.
/// One that paints a row's line alone covers no letter, and grows over text.
fn reach(block: &Block, lines: &[Line], covered: Range<usize>) -> [f32; 2] {
    let [up, down] = block.bleed.1;
    if block.face.is_none() && !block.edge && block.rail.is_none() { return [up, down]; }
    let least = |by: f32, line: Option<&Line>| if line.is_some_and(|line| line.text_end == line.bytes.start) { by } else { by.min(0.0) };
    [least(up, covered.start.checked_sub(1).map(|above| &lines[above])), least(down, lines.get(covered.end))]
}

/// The box on what a block covers, grown by its bleed, H on each side.
fn grown((h, [up, down]): (f32, [f32; 2]), (left, right): (f32, f32), (top, bottom): (f32, f32)) -> Rect {
    Rect::new(left - h, top - up, right - left + 2.0 * h, bottom - top + up + down)
}

/// BOUNDS, a box in AREA with corners of RADIUS, and what cuts it: at a side
/// where it is OPEN it goes on past the cut, and so shows no edge or corner.
fn cut(bounds: Rect, [left, right]: [bool; 2], radius: f32, area: Rect) -> (Rect, Rect) {
    let by = |open| if open { radius + 2.0 } else { 0.0 };
    let from = if left { bounds.x.max(area.x) } else { area.x };
    let to = if right { bounds.right().min(area.right()) } else { area.right() };
    let whole = Rect { x: bounds.x - by(left), width: bounds.width + by(left) + by(right), ..bounds };
    (whole, Rect { x: from, width: (to - from).max(0.0), ..area })
}

/// BLOCK as BOUNDS paints it in WINDOW's text, inside CLIP. A face with the
/// default background fills nothing, as one that names none.
fn text_block(snapshot: &WindowSnapshot, block: &Block, window: DisplayWindowId, bounds: Rect, clip: Rect) -> TextBlock {
    let faces = &snapshot.faces;
    let base = faces[0].background;
    let face = block.face.map(|face| &faces[face.0 as usize]);
    TextBlock {
        window, depth: block.depth, bounds, clip,
        radius: block.radius.min(bounds.width / 2.0).min(bounds.height / 2.0).max(0.0),
        fill: face.map(|face| face.background).filter(|&fill| fill != base).map(color),
        edge: face.filter(|_| block.edge).map(|face| color(face.foreground)),
        rail: block.rail.map(|rail| color(faces[rail.0 as usize].foreground)),
        base: color(base),
        within: None,
        selected: block.selected().map(|row| Selected { row, buffer: None }),
    }
}

#[cfg(test)]
mod tests {
    use std::ops::Range;
    use std::sync::Arc;
    use std::time::Instant;

    use romacs_display_protocol::display_rows::{DisplayRow, Look, RowGlyph, RowInk, RowKind};
    use romacs_display_protocol::{BoxVerticalEdges, DisplayWindowId, Rect, RoundBox, TextBlock};
    use romacs_layout_input::{Block, BoxRoom, Extent, FaceHandle, Moves, Sides, TextSlice, WindowSnapshot};

    use super::{Around, Found, Line, Made, boxes, holds, tile_within};

    fn make_block(bytes: Range<usize>, depth: u8, extent: Extent, radius: f32, moves: Option<Moves>) -> Block {
        Block {
            bytes, depth, face: Some(FaceHandle(1)), edge: radius > 0.0, rail: None, extent,
            radius, left: 0.0, inset_right: 0.0, bleed: (0.0, [0.0; 2]), room: BoxRoom::default(),
            columns: vec![], rule: None, open: [false; 2], paint_only: false, moves,
        }
    }

    fn make_line(bytes: Range<usize>, text_end: usize, row: usize) -> Line {
        let top = (row as f32) * 20.0;
        Line {
            bytes, text_end, top, bottom: top + 20.0,
            room: Around { sides: Sides::default(), over: 0.0, under: 0.0 },
            origin: 0.0, left: Some(0.0), right: 200.0, rtl: false,
            row: None, reordered: false, parts: None, tiles: None,
        }
    }

    fn make_snapshot(text: String, blocks: Vec<Block>) -> WindowSnapshot {
        let mut snap = crate::differential_tests::snapshot(&mut crate::differential_tests::Rng(7), 1);
        snap.text = TextSlice { utf8: text, face_runs: vec![], raw: vec![], extends: vec![] }.into();
        snap.blocks = blocks;
        snap
    }

    fn brute_within_box(found: &[Made<'_>], block: &Block) -> Option<RoundBox> {
        found.iter().rev()
            .filter(|made| made.shape.radius > 0.0 && made.block.extent != Extent::Inline)
            .find(|made| made.block.depth < block.depth && holds(&made.block.bytes, &block.bytes))
            .and_then(Made::round)
    }

    fn brute_tile_within(snap: &WindowSnapshot, found: &[Made<'_>], block: &Block, rows: &Range<usize>, (left, right): (f32, f32)) -> Option<RoundBox> {
        let text = snap.text.utf8.as_bytes();
        found.iter().rev()
            .filter(|made| made.shape.radius > 0.0 && made.block.extent != Extent::Inline)
            .find(|made| {
                let (ml, mr) = (made.shape.bounds.x + made.block.bleed.0, made.shape.bounds.right() - made.block.bleed.0);
                let covers = made.rows.start <= rows.start && rows.end <= made.rows.end && ml < right && left < mr;
                let same_card = block.selected().is_some() && made.block.depth == block.depth && made.block.selected().is_none();
                let holds_bytes = holds(&made.block.bytes, &block.bytes)
                    || (same_card && made.block.bytes.start <= block.bytes.start
                        && block.bytes.end == made.block.bytes.end + 1 && text.get(made.block.bytes.end) == Some(&b'\n'));
                covers && (made.block.depth < block.depth || same_card) && holds_bytes
            })
            .and_then(Made::round)
    }

    #[test]
    fn found_matches_brute_force_for_boxes_and_tile_within() {
        let text = "line0\nline1\nline2\nline3\n".to_string();
        let lines = vec![
            make_line(0..6, 5, 0), make_line(6..12, 11, 1),
            make_line(12..18, 17, 2), make_line(18..24, 23, 3),
        ];
        let snap = make_snapshot(text, vec![
            make_block(0..24, 0, Extent::Full, 8.0, None),
            make_block(0..12, 1, Extent::Inline, 6.0, None),
            make_block(0..5, 2, Extent::Full, 0.0, None),
            make_block(6..11, 1, Extent::Full, 4.0, None),
            make_block(12..23, 1, Extent::Tile, 5.0, None),
            make_block(6..12, 1, Extent::Tile, 0.0, Some(Moves::Selected(1))),
            make_block(6..11, 2, Extent::Full, 0.0, None),
            make_block(12..17, 2, Extent::Tile, 0.0, Some(Moves::Selected(2))),
        ]);
        let mut found = Found::new(lines.len());
        let area = Rect::new(0.0, 0.0, 300.0, 100.0);
        let win = DisplayWindowId::new(1);
        for (i, block) in snap.blocks.iter().enumerate() {
            let cov = super::covered(&lines, &block.bytes).expect("covered");
            let shape = TextBlock {
                window: win, depth: block.depth,
                bounds: Rect::new(if i == 3 { 150.0 } else { 0.0 }, (cov.start as f32) * 20.0, 140.0, ((cov.end - cov.start) as f32) * 20.0),
                clip: area, radius: block.radius, fill: None, edge: None, rail: None,
                base: romacs_display_protocol::Color::BLACK, within: None,
                selected: block.selected().map(|row| romacs_display_protocol::frame_glyphs::Selected { row, buffer: None }),
            };
            assert_eq!(
                found.last_at(cov.start, |m| m.block.depth < block.depth && holds(&m.block.bytes, &block.bytes)).and_then(Made::round),
                brute_within_box(&found.made, block),
            );
            for span in [(0.0, 100.0), (160.0, 250.0)] {
                assert_eq!(
                    tile_within(&snap, &found, block, &cov, span),
                    brute_tile_within(&snap, &found.made, block, &cov, span),
                );
            }
            found.push(Made { block, shape, rows: cov.clone() }, &cov);
        }
    }

    #[test]
    fn glyph_at_binary_search_matches_linear_scan() {
        let make_glyph = |byte: u32, x: f32| RowGlyph {
            x, y: 0.0, dy: 0.0, width: 8.0, height: 16.0, ascent: 12.0, ch: u32::from('a'), byte,
            slot: 0, kind: RowKind::Char, look: Look::new(BoxVerticalEdges::Both, RowInk::Face),
        };
        let nb = RowGlyph::NO_BYTE;
        let cases: &[(&[(u32, f32)], bool)] = &[
            (&[], false),
            (&[(nb, 0.0), (nb, 8.0)], false),
            (&[(nb, 0.0), (0, 8.0), (0, 16.0), (nb, 24.0), (3, 32.0), (nb, 40.0), (7, 48.0), (nb, 56.0)], false),
            (&[(5, 0.0), (nb, 8.0), (2, 16.0), (0, 24.0)], true),
        ];
        for &(items, reordered) in cases {
            let glyphs: Vec<_> = items.iter().map(|&(b, x)| make_glyph(b, x)).collect();
            let mut line = make_line(10..20, 19, 0);
            line.origin = 100.0;
            line.reordered = reordered;
            line.row = Some(Arc::new(DisplayRow::new(glyphs.clone(), vec![])));
            for byte in 8_usize..22 {
                let expected = byte.checked_sub(10)
                    .and_then(|at| u32::try_from(at).ok())
                    .and_then(|at| glyphs.iter().find(|g| g.byte == at))
                    .map(|g| 100.0 + g.x);
                assert_eq!(line.glyph_at(byte), expected, "byte={byte} reordered={reordered}");
            }
        }
    }

    fn bench_boxes(n: usize) -> (usize, std::time::Duration) {
        let mut text = String::with_capacity(n * 8);
        let mut lines = Vec::with_capacity(n);
        let mut blocks = Vec::with_capacity(3 * n + 1);
        for i in 0..n {
            let start = text.len();
            text.push_str("abcdef\n");
            lines.push(make_line(start..start + 7, start + 6, i));
        }
        blocks.push(make_block(0..text.len(), 0, Extent::Full, 8.0, None));
        for i in 0..n {
            let start = i * 7;
            blocks.push(make_block(start..start + 6, 1, Extent::Full, 4.0, None));
        }
        for i in 0..n {
            let start = i * 7;
            blocks.push(make_block(start..start + 6, 2, Extent::Full, 0.0, None));
        }
        let selected = n.min(4);
        for i in 0..selected {
            let start = i * 7;
            blocks.push(make_block(start..start + 7, 1, Extent::Tile, 0.0, Some(Moves::Selected(i as u64))));
        }
        let outside = vec![Sides::default(); blocks.len()];
        let snap = make_snapshot(text, blocks);
        let area = Rect::new(0.0, 0.0, 300.0, (n as f32) * 20.0);
        let start = Instant::now();
        let (made, _) = boxes(&snap, &outside, (DisplayWindowId::new(1), area), &lines, &mut |_, _| Ok(0.0)).expect("boxes");
        let elapsed = start.elapsed();
        let withins = made.iter().filter(|b| b.within.is_some()).count();
        assert_eq!(withins, n + selected, "every child and trailing-newline selection must resolve its rounded card");
        (withins, elapsed)
    }

    #[test]
    fn boxes_and_tile_within_scale_sub_quadratically() {
        let (_, t_small) = bench_boxes(200);
        let (_, t_large) = bench_boxes(4_000);
        let ratio = t_large.as_secs_f64() / t_small.as_secs_f64().max(1e-6);
        assert!(ratio < 120.0, "expected sub-quadratic scaling for 20x blocks (400x would be O(N^2)), got ratio={ratio:.1}x ({t_small:?} vs {t_large:?})");
    }
}
