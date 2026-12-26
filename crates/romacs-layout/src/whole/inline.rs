//! The boxes on parts of a line as the whole layout has them: each question
//! is answered by reading every box of the line, with nothing kept.
use super::Chrome;
use romacs_layout_input::{BoxRoom, End, InlineBox};
use std::ops::Range;

pub(super) struct Parts<'a> { start: usize, boxes: &'a [InlineBox], over: [(f32, f32); 2] }

impl<'a> Parts<'a> {
    /// Those of the line that holds BYTE.
    pub(super) fn of(chrome: &Chrome<'a>, byte: usize) -> Option<Self> {
        let line = chrome.rooms.inline(byte)?;
        Some(Self { start: line.bytes.start, boxes: line.boxes.boxes(), over: [line.boxes.ends(true), line.boxes.ends(false)] })
    }

    /// What is free over the glyphs of the line's FIRST row, or of another, and
    /// under them.
    pub(super) fn ends(&self, first: bool) -> (f32, f32) { self.over[usize::from(!first)] }

    fn whole(&self) -> impl Iterator<Item = Range<usize>> {
        self.boxes.iter().filter(|one| one.room != BoxRoom::default()).map(|one| self.start + one.bytes.start..self.start + one.bytes.end)
    }

    /// Where the first box after ROW starts that has BYTE inside it.
    pub(super) fn around(&self, row: usize, byte: usize) -> Option<usize> {
        self.whole().filter(|one| row < one.start && one.start < byte && byte < one.end).map(|one| one.start).min()
    }

    /// Whether the row from ROW may end at BYTE as well as text could that says
    /// ORDINARY, a space before it when SPACED.
    pub(super) fn may_end(&self, row: usize, byte: usize, ordinary: bool, spaced: bool) -> bool {
        let starts = self.whole().any(|one| one.start == byte);
        let stops = self.whole().any(|one| one.end == byte);
        byte > row && self.around(row, byte).is_none() && (ordinary || starts && (spaced || stops))
    }

    /// Whether a box from ROW to BYTE leaves the row no end before BYTE.
    pub(super) fn filled(&self, row: usize, byte: usize) -> bool { self.whole().any(|one| one == (row..byte)) }

    /// The room before and after the glyph of BYTES, the FIRST of a row or not.
    pub(super) fn beside(&self, bytes: Range<usize>, rtl: bool, first: bool) -> (f32, f32) {
        let (start, end) = (bytes.start - self.start, bytes.end - self.start);
        let own = |one: &InlineBox, end| { let (pad, gap) = one.own(end, rtl); pad + gap };
        let before: f32 = self.boxes.iter().filter(|one| (start..end).contains(&one.bytes.start)).map(|one| own(one, End::Start)).sum();
        let after: f32 = self.boxes.iter().filter(|one| start < one.bytes.end && one.bytes.end <= end).map(|one| own(one, End::Stop)).sum();
        let gaps: f32 = (start..end).filter(|&at| !first || at != start).map(|at| self.gap(at, rtl)).sum();
        (before + gaps, after)
    }

    /// The gap at AT of the line: the larger one of the outermost box that stops
    /// there and of the one that starts there.
    fn gap(&self, at: usize, rtl: bool) -> f32 {
        let starts = self.boxes.iter().find(|one| one.ends[0] && one.bytes.start == at).map_or(0, |one| if rtl { one.room.gap.right } else { one.room.gap.left });
        let stops = self.boxes.iter().find(|one| one.ends[1] && one.bytes.end == at).map_or(0, |one| if rtl { one.room.gap.left } else { one.room.gap.right });
        starts.max(stops).into()
    }

    /// What of the room of a row's cells, each of whose bytes PLACES has from
    /// left to right, is on the left of each and on its right.
    pub(super) fn seen(&self, places: &[Range<usize>], row: Range<usize>, rtl: bool) -> Vec<(f32, f32)> {
        let mut out = vec![(0.0, 0.0); places.len()];
        let at = |one: &InlineBox, on_right: bool| {
            let on = |place: &Range<usize>| place.start < self.start + one.bytes.end && self.start + one.bytes.start < place.end;
            if on_right { places.iter().rposition(on) } else { places.iter().position(on) }
        };
        let mut give = |place: Option<usize>, on_right: bool, room: f32| {
            let Some(place) = place else { return };
            if on_right { out[place].1 += room; } else { out[place].0 += room; }
        };
        for one in self.boxes {
            for (end, byte, on_right) in [(End::Start, one.bytes.start, rtl), (End::Stop, one.bytes.end, !rtl)] {
                let here = if end == End::Start { self.start + byte >= row.start && self.start + byte < row.end } else { self.start + byte > row.start && self.start + byte <= row.end };
                if here { let (pad, gap) = one.own(end, rtl); give(at(one, on_right), on_right, pad + gap); }
            }
        }
        for byte in row.start + 1..row.end {
            let gap = self.gap(byte - self.start, rtl);
            if gap <= 0.0 { continue; }
            let starts = self.boxes.iter().find(|one| one.ends[0] && self.start + one.bytes.start == byte);
            let stops = self.boxes.iter().find(|one| one.ends[1] && self.start + one.bytes.end == byte);
            match (starts, stops) {
                (Some(one), _) => give(at(one, rtl), rtl, gap),
                (None, Some(one)) => give(at(one, !rtl), !rtl, gap),
                (None, None) => {}
            }
        }
        out
    }
}
