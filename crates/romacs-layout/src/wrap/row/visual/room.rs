//! Boxes on parts of a reordered line: the row is fitted as it is read, and
//! then the room of each box goes to the ends it has on the row as it is seen.
use super::{Cell, Covered};
use romacs_layout_input::{End, Inline};
use std::ops::Range;

/// The room beside each place of a row, from the glyph out.
struct Sides(Vec<(f32, f32)>);

impl Sides {
    /// Add ROOM on the RIGHT of the place AT or on its left, past what is there.
    fn add(&mut self, at: usize, right: bool, room: f32) {
        let side = if right { &mut self.0[at].1 } else { &mut self.0[at].0 };
        *side += room;
    }
}

/// The places FIRST to LAST that box AT is on, what it has BESIDE them on the
/// left and on the right, and at which side it goes on.
struct On { at: usize, first: usize, last: usize, beside: [f32; 2], open: [bool; 2] }

/// Give CELLS of a row of BYTES, seen in ORDER from X on and read from the
/// right when RTL, the room of INLINE's boxes at their left and right, and
/// answer where the boxes are.
pub(super) fn arrange(inline: &Inline, cells: &mut [Cell], order: &[usize], (bytes, rtl): (Range<usize>, bool), x: f32) -> Vec<Covered> {
    let mut seen_at = vec![0; cells.len()];
    for (seen, &cell) in order.iter().enumerate() { seen_at[cell] = seen; }
    // The places of the cells with a byte of a box, from the left.
    let places = |on: &Range<usize>| {
        let first = cells.partition_point(|cell| cell.at <= on.start).saturating_sub(1);
        let end = cells.partition_point(|cell| cell.at < on.end);
        let mut places = seen_at[first.min(end)..end].to_vec();
        places.sort_unstable();
        places
    };
    let mut sides = Sides(vec![(0.0, 0.0); cells.len()]);
    let mut covered: Vec<On> = vec![];
    let boxes = inline.boxes();
    let on = boxes.partition_point(|one| one.bytes.start < bytes.end);
    // Each after the ones in it.
    for (at, one) in boxes[..on].iter().enumerate().rev().filter(|(_, one)| one.bytes.end > bytes.start) {
        let places = places(&one.bytes);
        let (Some(&left), Some(&right)) = (places.first(), places.last()) else { continue };
        let ends = [(End::Start, one.bytes.start >= bytes.start), (End::Stop, one.bytes.end <= bytes.end)];
        let goes_on = |end: End| !(ends[end as usize].1 && one.ends[end as usize]);
        let open = if rtl { [goes_on(End::Stop), goes_on(End::Start)] } else { [goes_on(End::Start), goes_on(End::Stop)] };
        let ends = ends.map(|(end, here)| (if here { one.own(end, rtl) } else { (0.0, 0.0) }, (end == End::Start) == rtl));
        let place = |on_right| if on_right { right } else { left };
        for ((pad, _), on_right) in ends { sides.add(place(on_right), on_right, pad); }
        for run in places.chunk_by(|a, b| a + 1 == *b) {
            let (first, last) = (run[0], run[run.len() - 1]);
            covered.push(On { at, first, last, beside: [sides.0[first].0, sides.0[last].1], open: [open[0] && first == left, open[1] && last == right] });
        }
        for ((_, gap), on_right) in ends { sides.add(place(on_right), on_right, gap); }
    }
    for (byte, gap) in inline.gaps(bytes, rtl) {
        // Outside the box that starts there, else outside the one that stops.
        let starts = cells.binary_search_by_key(&byte, |cell| cell.at);
        let outer = boxes[boxes.partition_point(|one| one.bytes.start < byte)..].iter().take_while(|one| one.bytes.start == byte).find(|one| one.ends[0]).map(|one| (one, rtl))
            .or_else(|| boxes.iter().find(|one| one.bytes.end == byte && one.ends[1]).map(|one| (one, !rtl)));
        let place = outer.and_then(|(one, on_right)| {
            let places = places(&one.bytes);
            Some((if on_right { *places.last()? } else { *places.first()? }, on_right))
        });
        if let Some((place, on_right)) = place.or_else(|| Some((seen_at[starts.ok()?], rtl))) { sides.add(place, on_right, gap); }
    }
    let mut lefts = Vec::with_capacity(cells.len());
    let mut x = x;
    for (&cell, &beside) in order.iter().zip(&sides.0) {
        cells[cell].beside = beside;
        lefts.push(x + beside.0);
        x += cells[cell].total();
    }
    let right_of = |place: usize| lefts[place] + cells[order[place]].width;
    covered.into_iter().map(|On { at, first, last, beside: [before, after], open }| Covered { at, left: lefts[first] - before, right: right_of(last) + after, open }).collect()
}
