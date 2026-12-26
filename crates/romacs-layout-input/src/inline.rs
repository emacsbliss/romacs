//! The room that boxes on parts of a line (`Extent::Inline`) keep free in it:
//! beside the text of each, over and under the line's rows, and between them.
use crate::{BoxRoom, Sides};
use std::ops::Range;

/// A box on part of a line, by the bytes of the line.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct InlineBox {
    pub bytes: Range<usize>,
    /// Whether it starts on the line, and whether it ends there.
    pub ends: [bool; 2],
    pub room: BoxRoom,
    /// Whether it starts where a box around it that keeps room does, and
    /// whether it ends with one: its gap is then inside that.
    within: [bool; 2],
    /// The last box before it that goes on where it starts.
    around: Option<usize>,
    /// How far it reaches over the glyphs of its rows, and under them, for its
    /// pad and those of the boxes in it.
    pub reach: [u16; 2],
}

/// The first or the last end of a box, as its text is read.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum End { Start, Stop }

impl InlineBox {
    #[must_use]
    pub fn new(bytes: Range<usize>, ends: [bool; 2], room: BoxRoom) -> Self { Self { bytes, ends, room, within: [false; 2], around: None, reach: [0; 2] } }

    /// Whether it moves the text, which one that only paints does not. A row is
    /// not broken inside it.
    #[must_use]
    pub fn keeps_room(&self) -> bool { self.room != BoxRoom::default() }

    fn side(sides: Sides, end: End, rtl: bool) -> u16 { if (end == End::Start) == rtl { sides.right } else { sides.left } }

    /// The pad at END of it in a line read from the right when RTL, and the
    /// gap there that is inside another box. None where it goes on.
    #[must_use]
    pub fn own(&self, end: End, rtl: bool) -> (f32, f32) {
        if !self.ends[end as usize] { return (0.0, 0.0); }
        let gap = if self.within[end as usize] { Self::side(self.room.gap, end, rtl) } else { 0 };
        (Self::side(self.room.pad, end, rtl).into(), gap.into())
    }

    /// The gap at END of it that no box is around.
    fn free(&self, end: End, rtl: bool) -> u16 {
        if self.ends[end as usize] && !self.within[end as usize] { Self::side(self.room.gap, end, rtl) } else { 0 }
    }
}

/// What a place between two characters has for the boxes that stop and start
/// there, in a line read from the left and in one read from the right.
#[derive(Clone, Copy, Debug, Default, PartialEq)]
struct Mark {
    byte: usize,
    /// Beside the character before it.
    stops: [f32; 2],
    /// Between the two, unless a row starts with the second.
    gap: [f32; 2],
    /// The box that the gap is outside of, and at which end.
    outside: Option<(usize, End)>,
    /// Beside the character after it.
    starts: [f32; 2],
    /// Whether boxes that no row breaks in stop here, and start here.
    whole: [bool; 2],
}

/// The boxes on the parts of a line, when one keeps room.
#[derive(Clone, Debug, PartialEq)]
pub struct Inline {
    /// Each before the ones in it.
    boxes: Vec<InlineBox>,
    marks: Vec<Mark>,
    /// Pixels over the glyphs of every row, under them, and more over those of
    /// each row after the first.
    over: u16,
    under: u16,
    between: u16,
}

impl Inline {
    /// The line that has BOXES, and the order they are in there.
    #[must_use]
    pub fn new(boxes: &[InlineBox]) -> (Self, Vec<usize>) {
        let mut order: Vec<_> = (0..boxes.len()).collect();
        order.sort_by_key(|&at| (boxes[at].bytes.start, std::cmp::Reverse(boxes[at].bytes.end)));
        let mut boxes: Vec<_> = order.iter().map(|&at| boxes[at].clone()).collect();
        nest(&mut boxes);
        let most = |of: &dyn Fn(&InlineBox) -> u16| boxes.iter().map(of).max().unwrap_or_default();
        let (over, under) = (most(&|one| one.reach[0]), most(&|one| one.reach[1]));
        let between = most(&|one| one.room.gap.top.max(one.room.gap.bottom));
        (Self { marks: marks(&boxes), over, under, between, boxes }, order)
    }

    #[must_use]
    pub fn boxes(&self) -> &[InlineBox] { &self.boxes }

    /// What a row has over its glyphs and under them, the line's FIRST or not.
    #[must_use]
    pub fn ends(&self, first: bool) -> (f32, f32) {
        (f32::from(self.over) + if first { 0.0 } else { f32::from(self.between) }, self.under.into())
    }

    /// The room before and after the glyph of BYTES, as the line is read, from
    /// the right when RTL. The FIRST glyph of a row has no gap before it, and no
    /// more room than there is on the row, as `left_beside` has it.
    #[must_use]
    pub fn beside(&self, bytes: &Range<usize>, rtl: bool, first: Option<f32>) -> (f32, f32) {
        let (mut before, mut after) = (0.0, 0.0);
        let from = self.marks.partition_point(|mark| mark.byte < bytes.start);
        for mark in self.marks[from..].iter().take_while(|mark| mark.byte <= bytes.end) {
            if mark.byte > bytes.start { after += mark.stops[usize::from(rtl)]; }
            if mark.byte == bytes.end { break; }
            before += mark.starts[usize::from(rtl)];
            if first.is_none() || mark.byte > bytes.start { before += mark.gap[usize::from(rtl)]; }
        }
        left_beside((before, after), first)
    }

    /// The gaps in a row of BYTES but for one at its start or at its end: the
    /// byte of each, the box it is outside of, and at which end of that.
    pub fn gaps(&self, bytes: Range<usize>, rtl: bool) -> impl Iterator<Item = (usize, f32, (usize, End))> {
        let from = self.marks.partition_point(|mark| mark.byte <= bytes.start);
        self.marks[from..].iter().take_while(move |mark| mark.byte < bytes.end)
            .filter_map(move |mark| Some((mark.byte, mark.gap[usize::from(rtl)], mark.outside?))).filter(|gap| gap.1 > 0.0)
    }

    /// The boxes with text on both sides of BYTE, each before the ones it is in.
    pub fn across(&self, byte: usize) -> impl Iterator<Item = usize> {
        let last = self.boxes.partition_point(|one| one.bytes.start < byte).checked_sub(1);
        std::iter::successors(last, |&at| self.boxes[at].around).filter(move |&at| byte < self.boxes[at].bytes.end)
    }

    /// Those with some of the text of BYTES, in the same order.
    pub fn on(&self, bytes: &Range<usize>) -> impl Iterator<Item = usize> {
        let start = |byte| self.boxes.partition_point(|one| one.bytes.start < byte);
        (start(bytes.start)..start(bytes.end)).rev().chain(self.across(bytes.start))
    }

    /// Where the box starts that a row from ROW on may not end in at BYTE. One
    /// that starts the row, or started before it, is wider than a row.
    #[must_use]
    pub fn held(&self, row: usize, byte: usize) -> Option<usize> {
        self.across(byte).map(|at| &self.boxes[at]).filter(|one| one.keeps_room() && one.bytes.start > row).last().map(|one| one.bytes.start)
    }

    fn whole_at(&self, byte: usize) -> [bool; 2] {
        self.marks.binary_search_by_key(&byte, |mark| mark.byte).map_or([false; 2], |at| self.marks[at].whole)
    }

    /// Whether a row from ROW on may well end at BYTE, where text without boxes
    /// would when ORDINARY, and after a space when SPACED.
    #[must_use]
    pub fn parts(&self, row: usize, byte: usize, ordinary: bool, spaced: bool) -> bool {
        let [stops, starts] = self.whole_at(byte);
        byte > row && (ordinary || starts && (spaced || stops)) && self.held(row, byte).is_none()
    }

    /// Whether the box that starts the row at ROW stops at BYTE, and so fits:
    /// the row ends nowhere in it.
    #[must_use]
    pub fn fits(&self, row: usize, byte: usize) -> bool {
        let first = self.boxes.partition_point(|one| one.bytes.start < row);
        self.whole_at(byte)[0] && self.boxes[first..].iter().take_while(|one| one.bytes.start == row).any(|one| one.keeps_room() && one.bytes.end == byte)
    }
}

/// What there is of the room BEFORE and AFTER a glyph. The FIRST of a row has as
/// much as leaves a cell of the row for its text, what is before it first: so
/// many pixels.
#[must_use]
pub fn left_beside((before, after): (f32, f32), first: Option<f32>) -> (f32, f32) {
    let Some(free) = first.map(|free| free.max(0.0)) else { return (before, after) };
    (before.min(free), after.min(free - before.min(free)))
}

/// Fill in what each of BOXES, in order, has for those around it and in it.
fn nest(boxes: &mut [InlineBox]) {
    let mut open: Vec<usize> = vec![];
    for at in 0..boxes.len() {
        let Range { start, end } = boxes[at].bytes;
        open.retain(|&one| boxes[one].bytes.end > start);
        let around = open.iter().map(|&one| &boxes[one]).filter(|one| one.keeps_room());
        let within = around.fold([false; 2], |[starts, stops], one| [starts || one.ends[0] && one.bytes.start == start, stops || one.ends[1] && one.bytes.end == end]);
        (boxes[at].within, boxes[at].around) = (within, open.last().copied());
        open.push(at);
    }
    for at in (0..boxes.len()).rev() {
        let (pad, [over, under]) = (boxes[at].room.pad, boxes[at].reach);
        let reach = [over.saturating_add(pad.top), under.saturating_add(pad.bottom)];
        boxes[at].reach = reach;
        // To each box around it, up to the first that keeps room.
        let mut around = boxes[at].around;
        while let Some(on) = around {
            around = boxes[on].around;
            if boxes[on].bytes.end < boxes[at].bytes.end { continue; }
            boxes[on].reach = std::array::from_fn(|side| boxes[on].reach[side].max(reach[side]));
            if boxes[on].keeps_room() { break; }
        }
    }
}

/// The marks of BOXES, by byte.
fn marks(boxes: &[InlineBox]) -> Vec<Mark> {
    let mut marks: std::collections::BTreeMap<usize, Mark> = std::collections::BTreeMap::new();
    for (at, one) in boxes.iter().enumerate() {
        for (byte, end) in [(one.bytes.start, End::Start), (one.bytes.end, End::Stop)] {
            let mark = marks.entry(byte).or_insert(Mark { byte, ..Mark::default() });
            mark.whole[usize::from(end == End::Start)] |= one.keeps_room();
            // The outermost one that starts there, else the outermost that stops.
            if one.keeps_room() && one.ends[end as usize] && !one.within[end as usize] && mark.outside.is_none_or(|(_, there)| there != end && end == End::Start) {
                mark.outside = Some((at, end));
            }
            for rtl in [false, true] {
                let (pad, gap) = one.own(end, rtl);
                let beside = if end == End::Start { &mut mark.starts } else { &mut mark.stops };
                beside[usize::from(rtl)] += pad + gap;
                let gap = &mut mark.gap[usize::from(rtl)];
                *gap = gap.max(one.free(end, rtl).into());
            }
        }
    }
    marks.into_values().collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn one(bytes: Range<usize>, pad: u16, gap: u16) -> InlineBox {
        let sides = |by| Sides { left: by, top: by, right: by, bottom: by };
        InlineBox::new(bytes, [true; 2], BoxRoom { pad: sides(pad), gap: sides(gap) })
    }

    #[test]
    fn the_larger_of_two_gaps_counts_and_the_gap_of_a_box_in_another_is_inside_it() {
        // "ab" and "cd" side by side, then "ef" in a box around "ef gh".
        let (line, order) = Inline::new(&[one(0..2, 3, 8), one(2..4, 3, 5), one(5..7, 2, 4), one(5..10, 6, 1)]);
        assert_eq!(order, [0, 1, 3, 2]);
        assert_eq!(line.beside(&(0..1), false, Some(99.0)), (3.0, 0.0));
        assert_eq!(line.beside(&(1..2), false, None), (0.0, 3.0));
        assert_eq!(line.beside(&(2..3), false, None), (8.0 + 3.0, 0.0));
        assert_eq!(line.beside(&(2..3), false, Some(99.0)), (3.0, 0.0));
        assert_eq!(line.beside(&(4..5), false, None), (5.0, 0.0));
        assert_eq!(line.beside(&(5..6), false, Some(99.0)), (6.0 + 4.0 + 2.0, 0.0));
        // The glyph of the last letter and its accent.
        assert_eq!(line.beside(&(8..10), false, None), (0.0, 6.0));
        assert_eq!((line.ends(true), line.ends(false)), ((8.0, 8.0), (16.0, 8.0)));
        assert_eq!((line.boxes()[2].reach, line.boxes()[3].reach), ([8, 8], [2, 2]));
    }

    /// Defect: a box that only paints, from one box into the next, adding the
    /// height of the two up.
    #[test]
    fn a_box_that_only_paints_joins_none() {
        let boxes = [one(0..3, 2, 0), one(3..6, 2, 0), one(0..9, 1, 0), one(4..5, 3, 0)];
        let (line, _) = Inline::new(&boxes);
        for painted in [1..4, 2..9, 3..6] {
            let (with, _) = Inline::new(&[&boxes[..], &[one(painted.clone(), 0, 0)]].concat());
            assert_eq!(with.ends(true), line.ends(true), "{painted:?}");
        }
        assert_eq!(line.ends(true), (6.0, 6.0));
    }

    #[test]
    fn a_row_ends_between_boxes_and_in_none_that_fits() {
        // "x [ab cd][ef]g"
        let (line, _) = Inline::new(&[one(2..7, 3, 0), one(7..9, 3, 0)]);
        assert!(line.parts(0, 2, false, true) && line.parts(0, 7, false, false) && line.parts(2, 5, true, true));
        // A row that starts with a box does not end there.
        assert!(!line.parts(7, 7, false, false));
        assert!(!line.parts(0, 5, true, true) && !line.parts(0, 9, false, false));
        assert_eq!((line.held(0, 5), line.held(0, 2), line.held(2, 5), line.held(3, 5)), (Some(2), None, None, None));
        assert!(line.fits(2, 7) && !line.fits(0, 7) && !line.fits(3, 7));
    }
}
