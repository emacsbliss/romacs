//! The room boxes keep free around their text (`:pad` and `:gap` of the
//! `romacs-block` property), as the lines of a text have it.
use crate::{Block, Extent, Inline, InlineBox, Spacing};
use std::ops::Range;
use std::sync::Arc;

/// Pixels at the four sides of a box or a line.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, romacs_snapshot::Snapshot)]
pub struct Sides {
    pub left: u16,
    pub top: u16,
    pub right: u16,
    pub bottom: u16,
}

impl Sides {
    #[must_use]
    #[inline]
    pub const fn is_none(self) -> bool { self.left | self.top | self.right | self.bottom == 0 }

    /// What a row of a line with these sides has over its glyphs and under
    /// them: the line's FIRST has the top, and its LAST the bottom.
    #[must_use]
    pub fn ends(self, first: bool, last: bool) -> (f32, f32) {
        (if first { f32::from(self.top) } else { 0.0 }, if last { f32::from(self.bottom) } else { 0.0 })
    }

    /// These sides in a row FREE pixels wide but for a cell of its text, so
    /// that the cell is left: the left side has its part first. Every line laid
    /// out asks, and most have none.
    #[must_use]
    #[inline]
    pub fn within(self, free: f32) -> Self {
        if self.left | self.right == 0 { self } else { self.cut(free) }
    }

    #[expect(clippy::cast_possible_truncation, clippy::cast_sign_loss, reason = "a float is cut to a side's range, as a side is to what is free")]
    fn cut(self, free: f32) -> Self {
        let left = self.left.min(free as u16);
        Self { left, right: self.right.min((free - f32::from(left)) as u16), ..self }
    }

    fn with(self, other: Self, join: impl Fn(u16, u16) -> u16) -> Self {
        Self {
            left: join(self.left, other.left), top: join(self.top, other.top),
            right: join(self.right, other.right), bottom: join(self.bottom, other.bottom),
        }
    }

    fn and(self, other: Self) -> Self { self.with(other, u16::saturating_add) }
}

/// The room a box has: PAD inside its edge, GAP outside it.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, romacs_snapshot::Snapshot)]
pub struct BoxRoom { pub pad: Sides, pub gap: Sides }

/// The room of a line: what each of its glyphs has, and what the line has
/// beside its rows, over its first and under its last.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Room { pub spacing: Spacing, pub sides: Sides }

/// The room a text's lines have for the boxes on them. Boxes nested in one
/// another add theirs up; of two that meet, the larger gap counts.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Rooms {
    /// Lines by their first bytes, each with the sides it and the lines up to
    /// the next have.
    lines: Vec<(usize, Sides)>,
    /// How far each block's box stands inside its rows.
    outside: Vec<Sides>,
    /// The lines with a box on a part of them that keeps room, in order.
    inline: Vec<Inlined>,
}

/// No line has room.
pub static NO_ROOMS: Rooms = Rooms { lines: vec![], outside: vec![], inline: vec![] };

/// A line of BYTES, less its newline, the boxes on parts of it and the block
/// that each of them is of.
#[derive(Clone, Debug, PartialEq)]
pub struct Inlined { pub bytes: Range<usize>, pub boxes: Arc<Inline>, pub blocks: Arc<[usize]> }

/// A block of whole lines: its number, and the first bytes of its first line,
/// of the one after that, of its last line, and of the one after that.
struct Lined<'a> { at: usize, block: &'a Block, first: usize, second: usize, last: usize, after: usize }

impl Lined<'_> {
    fn opens(&self, line: usize) -> bool { self.first == line && !self.block.open[0] }
    fn closes(&self, line: usize) -> bool { self.last == line && !self.block.open[1] }

    /// The room it adds to LINE, one of its own.
    fn adds(&self, line: usize) -> Sides {
        let both = self.block.room.pad.and(self.block.room.gap);
        self.at_line(line, both)
    }

    /// SIDES, less the top and the bottom that LINE does not have.
    fn at_line(&self, line: usize, sides: Sides) -> Sides {
        Sides { top: if self.opens(line) { sides.top } else { 0 }, bottom: if self.closes(line) { sides.bottom } else { 0 }, ..sides }
    }
}

impl Rooms {
    /// Sides of a stack of boxes enclosing the same source position,
    /// before the display lines for `Rooms::of` have been assembled.
    #[must_use]
    pub fn enclosing(blocks: &[Block]) -> Sides {
        boxes(blocks, false).fold(Sides::default(), |sides, (_, block)| sides.and(block.room.pad).and(block.room.gap))
    }

    /// The room BLOCKS keep in the lines of TEXT.
    #[must_use]
    pub fn of(blocks: &[Block], text: &str) -> Self {
        let has_room = |inline: bool| boxes(blocks, inline).any(|(_, block)| block.room != BoxRoom::default());
        let inline = if has_room(true) { inlined(blocks, text) } else { vec![] };
        if !has_room(false) { return Self { inline, ..Self::default() }; }
        let mut lined: Vec<_> = boxes(blocks, false).map(|(at, block)| lined(at, block, text)).collect();
        lined.sort_by_key(|block| block.first);
        let mut starts: Vec<_> = lined.iter().flat_map(|block| [block.first, block.second, block.last, block.after]).collect();
        starts.sort_unstable();
        starts.dedup();
        let mut rooms = Self { lines: Vec::with_capacity(starts.len()), outside: vec![Sides::default(); blocks.len()], inline };
        let (mut to_come, mut on) = (lined.iter().peekable(), Vec::<&Lined>::new());
        for line in starts {
            let (ended, mut here): (Vec<_>, Vec<_>) = on.drain(..).partition(|block| block.after <= line);
            while let Some(block) = to_come.next_if(|block| block.first <= line) { here.push(block); }
            let shared = shared_gap(&ended, &here, line);
            let less = |mut sides: Sides| { sides.top = sides.top.saturating_sub(shared); sides };
            rooms.lines.push((line, less(added(&here, line, u8::MAX))));
            for block in here.iter().filter(|block| block.first == line || block.last == line) {
                let outside = less(added(&here, line, block.block.depth).and(own_gap(&here, line, block.block.depth)));
                let kept = &mut rooms.outside[block.at];
                *kept = kept.with(block.at_line(line, outside), u16::max);
            }
            on = here;
        }
        rooms
    }

    /// The room beside, over and under the line that holds BYTE.
    #[must_use]
    #[inline]
    pub fn at(&self, byte: usize) -> Sides { if self.is_empty() { Sides::default() } else { self.found(byte) } }

    fn found(&self, byte: usize) -> Sides {
        let at = self.lines.partition_point(|&(line, _)| line <= byte);
        at.checked_sub(1).map_or_else(Sides::default, |at| self.lines[at].1)
    }

    /// How far block AT's box stands inside its rows, for the gaps around it
    /// and the room of the boxes it is in.
    #[must_use]
    pub fn outside(&self, at: usize) -> Sides { self.outside.get(at).copied().unwrap_or_default() }

    /// The boxes on parts of the line that holds BYTE, when one keeps room.
    #[must_use]
    #[inline]
    pub fn inline(&self, byte: usize) -> Option<&Inlined> { if self.inline.is_empty() { None } else { self.found_inline(byte) } }

    fn found_inline(&self, byte: usize) -> Option<&Inlined> {
        let at = self.inline.partition_point(|line| line.bytes.start <= byte).checked_sub(1)?;
        Some(&self.inline[at]).filter(|line| byte <= line.bytes.end)
    }

    /// Whether the line that holds BYTE has no room for any box.
    #[must_use]
    #[inline]
    pub fn none_at(&self, byte: usize) -> bool { self.at(byte).is_none() && self.inline(byte).is_none() }

    #[must_use]
    #[inline]
    pub fn is_empty(&self) -> bool { self.lines.is_empty() && self.inline.is_empty() }
}

/// Those of BLOCKS on parts of lines (INLINE) or on whole ones, by number. A
/// light is no box: it neither nests nor parts the gaps of those it is on.
fn boxes(blocks: &[Block], inline: bool) -> impl Iterator<Item = (usize, &Block)> {
    blocks.iter().enumerate().filter(move |(_, block)| block.extent != Extent::Tile && (block.extent == Extent::Inline) == inline && block.lit().is_none())
}

/// The lines of TEXT with one of BLOCKS on a part of them that keeps room, and
/// all the blocks on parts of those.
fn inlined(blocks: &[Block], text: &str) -> Vec<Inlined> {
    let bytes = text.as_bytes();
    let mut roomy: Vec<_> = boxes(blocks, true).map(|(_, block)| block).filter(|block| block.room != BoxRoom::default()).collect();
    roomy.sort_by_key(|block| block.bytes.start);
    let mut lines: Vec<(Range<usize>, Vec<usize>)> = vec![];
    for block in roomy {
        // The first byte of no line yet: many boxes may be on one.
        let mut next = lines.last().map_or(0, |(line, _)| line.end + 1);
        if block.bytes.start > next { next += memchr::memrchr(b'\n', &bytes[next..block.bytes.start]).map_or(0, |newline| newline + 1); }
        while next < block.bytes.end {
            let line = next..memchr::memchr(b'\n', &bytes[next..]).map_or(bytes.len(), |newline| next + newline);
            next = line.end + 1;
            lines.push((line, vec![]));
        }
    }
    for (at, block) in boxes(blocks, true) {
        let first = lines.partition_point(|(line, _)| line.end <= block.bytes.start);
        for (_, on) in lines[first..].iter_mut().take_while(|(line, _)| line.start < block.bytes.end) { on.push(at); }
    }
    lines.into_iter().map(|(line, on)| {
        let (boxes, order) = Inline::new(&on.iter().map(|&at| part(&blocks[at], &line)).collect::<Vec<_>>());
        Inlined { bytes: line, boxes: Arc::new(boxes), blocks: order.into_iter().map(|at| on[at]).collect() }
    }).collect()
}

/// The part of BLOCK that is on LINE, which ends before its newline.
fn part(block: &Block, line: &Range<usize>) -> InlineBox {
    let ends = [block.bytes.start >= line.start && !block.open[0], block.bytes.end <= line.end + 1 && !block.open[1]];
    InlineBox::new(block.bytes.start.max(line.start) - line.start..block.bytes.end.min(line.end) - line.start, ends, block.room)
}

fn lined<'a>(at: usize, block: &'a Block, text: &str) -> Lined<'a> {
    let bytes = text.as_bytes();
    let line_start = |at: usize| memchr::memrchr(b'\n', &bytes[..at]).map_or(0, |newline| newline + 1);
    let next_line = |at: usize| memchr::memchr(b'\n', &bytes[at..]).map_or(bytes.len() + 1, |newline| at + newline + 1);
    let end = block.bytes.end - 1;
    Lined { at, block, first: line_start(block.bytes.start), second: next_line(block.bytes.start), last: line_start(end), after: next_line(end) }
}

/// The room those of BLOCKS that nest less than DEPTH add to LINE: the most
/// of any at each depth, as two may share a line.
fn added(blocks: &[&Lined], line: usize, depth: u8) -> Sides {
    let mut nested: Vec<(u8, Sides)> = vec![];
    for block in blocks.iter().filter(|block| block.block.depth < depth) {
        let adds = block.adds(line);
        match nested.iter_mut().find(|(depth, _)| *depth == block.block.depth) {
            Some((_, most)) => *most = most.with(adds, u16::max),
            None => nested.push((block.block.depth, adds)),
        }
    }
    nested.into_iter().fold(Sides::default(), |all, (_, sides)| all.and(sides))
}

/// The gap that a box of BLOCKS at DEPTH has at LINE, the most of any there: one
/// that only paints, over the text of one that keeps room, has the gap of that.
fn own_gap(blocks: &[&Lined], line: usize, depth: u8) -> Sides {
    blocks.iter().filter(|block| block.block.depth == depth).fold(Sides::default(), |most, block| most.with(block.at_line(line, block.block.room.gap), u16::max))
}

/// What the gap under the ENDED blocks and the one over those of HERE that
/// open at LINE have in common, side by side in one block or in none.
fn shared_gap(ended: &[&Lined], here: &[&Lined], line: usize) -> u16 {
    let outermost = |blocks: &mut dyn Iterator<Item = (u8, u16)>| blocks.min_by_key(|&(depth, gap)| (depth, std::cmp::Reverse(gap)));
    let under = outermost(&mut ended.iter().filter(|block| !block.block.paint_only && !block.block.open[1]).map(|block| (block.block.depth, block.block.room.gap.bottom)));
    let over = outermost(&mut here.iter().filter(|block| !block.block.paint_only && block.opens(line)).map(|block| (block.block.depth, block.block.room.gap.top)));
    match (under, over) {
        (Some((a, under)), Some((b, over))) if a == b => under.min(over),
        _ => 0,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn block(bytes: std::ops::Range<usize>, depth: u8, room: BoxRoom) -> Block {
        Block { bytes, depth, room, face: None, edge: false, rail: None, extent: Extent::Full, radius: 0.0, left: 0.0, inset_right: 0.0,
            bleed: (0.0, [0.0; 2]), columns: vec![], rule: None, open: [false; 2], paint_only: false, moves: None }
    }

    fn pad(side: u16) -> BoxRoom { BoxRoom { pad: Sides { left: side, top: side, right: side, bottom: side }, ..BoxRoom::default() } }

    #[test]
    fn a_line_has_the_room_of_every_box_on_it() {
        let text = "a\nbb\nbb\nbb\nc\nd";
        // Lines b in one box, the middle of them in one inside it.
        let blocks = [block(2..11, 0, pad(8)), block(5..8, 1, pad(3))];
        let rooms = Rooms::of(&blocks, text);
        let sides = |left, top, right, bottom| Sides { left, top, right, bottom };
        let expected = [(0, sides(0, 0, 0, 0)), (2, sides(8, 8, 8, 0)), (5, sides(11, 3, 11, 3)), (8, sides(8, 0, 8, 8)), (11, sides(0, 0, 0, 0)), (13, sides(0, 0, 0, 0))];
        for (line, sides) in expected { assert_eq!((rooms.at(line), rooms.at(line + 1)), (sides, sides), "line at {line}"); }
        assert_eq!((rooms.outside(0), rooms.outside(1)), (sides(0, 0, 0, 0), sides(8, 0, 8, 0)));
    }

    #[test]
    fn a_box_spanning_two_others_takes_each_inset_at_its_own_end() {
        let outer = |bytes, pad| block(bytes, 0, BoxRoom { pad, ..BoxRoom::default() });
        let blocks = [
            outer(0..2, Sides { left: 6, top: 2, right: 1, bottom: 8 }),
            outer(2..4, Sides { left: 3, top: 9, right: 4, bottom: 3 }),
            block(0..4, 1, pad(5)),
        ];
        let rooms = Rooms::of(&blocks, "a\nb\n");
        // Two 25 px lines take 40 and 42 px. The inner box runs from y=2 to y=79.
        assert_eq!(rooms.outside(2), Sides { left: 6, top: 2, right: 4, bottom: 3 });
        let mut clipped = blocks;
        for (open, top, bottom) in [([true, false], 0, 3), ([false, true], 2, 0)] {
            clipped[2].open = open;
            assert_eq!(Rooms::of(&clipped, "a\nb\n").outside(2), Sides { left: 6, top, right: 4, bottom });
        }
    }

    /// Defect: a flash on the second of two cards in one was the outermost
    /// block there, so their gaps no longer met and the card moved down.
    #[test]
    fn a_light_keeps_no_room_and_parts_no_gaps() {
        let glow = romacs_motion::Glow::new(std::time::Duration::from_millis(300), &[(0.0, 1.0)]).unwrap();
        let lit = |bytes, extent| Block { extent, moves: Some(crate::Moves::Lit(romacs_motion::Lit { glow: Arc::new(glow.clone()), once: None })), ..block(bytes, 0, BoxRoom::default()) };
        let gap = BoxRoom { gap: Sides { top: 6, bottom: 6, ..Sides::default() }, ..pad(2) };
        let chip = |bytes| Block { extent: Extent::Inline, ..block(bytes, 2, pad(1)) };
        let cards = vec![block(0..12, 0, pad(8)), block(0..6, 1, gap), block(6..12, 1, gap), chip(6..8), chip(9..11)];
        let (text, plain) = ("aa\naa\nbb bb\n", Rooms::of(&cards, "aa\naa\nbb bb\n"));
        assert_eq!(plain.at(6).top, 2, "the gap between the cards is over the second once");
        for light in [lit(6..12, Extent::Full), lit(6..11, Extent::Inline)] {
            let rooms = Rooms::of(&[&cards[..], &[light]].concat(), text);
            assert_eq!((&rooms.lines, &rooms.outside[..5], &rooms.inline), (&plain.lines, &plain.outside[..], &plain.inline));
        }
    }

    #[test]
    fn a_box_cut_by_the_window_has_no_room_where_it_goes_on() {
        let blocks = [Block { open: [true, false], ..block(0..4, 0, pad(8)) }];
        assert_eq!(Rooms::of(&blocks, "a\nb\n").at(0), Sides { left: 8, top: 0, right: 8, bottom: 0 });
        assert_eq!(Rooms::of(&blocks, "a\nb\n").at(2), Sides { left: 8, top: 0, right: 8, bottom: 8 });
        assert_eq!(Rooms::of(&blocks, "a\nb\n").at(4), Sides::default());
    }
}
