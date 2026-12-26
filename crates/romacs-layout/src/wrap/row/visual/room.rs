//! Boxes on parts of a reordered line: the row is fitted as it is read, and
//! then the room of each box goes to the ends it has on the row as it is seen.
use super::{Cell, Covered};
use romacs_layout_input::{End, Inline};
use std::ops::Range;

/// The room beside each place of a row, from the glyph out.
struct Sides {
    beside: Vec<(f32, f32)>,
    /// Where the row's first glyph ends, and what of the room before it and after
    /// it, all it has on the row, no box has yet.
    first: (usize, [f32; 2]),
}

impl Sides {
    /// What there is of ROOM for the END of a box at BYTE.
    fn left(&mut self, end: End, byte: usize, room: f32) -> f32 {
        let (first, left) = &mut self.first;
        if byte > *first || byte == *first && end == End::Start { return room; }
        let given = room.min(left[end as usize]);
        left[end as usize] -= given;
        given
    }

    /// Add ROOM on the RIGHT of the place AT or on its left, past what is there.
    fn add(&mut self, at: usize, right: bool, room: f32) {
        let side = if right { &mut self.beside[at].1 } else { &mut self.beside[at].0 };
        *side += room;
    }

    /// Add ROOM there that is outside every box, and so the next glyph's when that
    /// is on the right.
    fn add_outside(&mut self, at: usize, right: bool, room: f32) {
        if right && at + 1 < self.beside.len() { self.add(at + 1, false, room); } else { self.add(at, right, room); }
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
    let first = (cells.get(1).map_or(bytes.end, |cell| cell.at), cells.first().map_or([0.0; 2], |cell| cell.beside.into()));
    let mut sides = Sides { beside: vec![(0.0, 0.0); cells.len()], first };
    let mut covered: Vec<On> = vec![];
    let boxes = inline.boxes();
    // Each after the ones in it.
    for at in inline.on(&bytes) {
        let one = &boxes[at];
        let places = places(&one.bytes);
        let (Some(&left), Some(&right)) = (places.first(), places.last()) else { continue };
        let ends = [(End::Start, one.bytes.start, one.bytes.start >= bytes.start), (End::Stop, one.bytes.end, one.bytes.end <= bytes.end)];
        let goes_on = |end: End| !(ends[end as usize].2 && one.ends[end as usize]);
        let open = if rtl { [goes_on(End::Stop), goes_on(End::Start)] } else { [goes_on(End::Start), goes_on(End::Stop)] };
        let ends = ends.map(|(end, byte, here)| {
            let (pad, gap) = if here { one.own(end, rtl) } else { (0.0, 0.0) };
            let on_right = (end == End::Start) == rtl;
            ((sides.left(end, byte, pad), sides.left(end, byte, gap)), if on_right { right } else { left }, on_right)
        });
        for ((pad, _), place, on_right) in ends { sides.add(place, on_right, pad); }
        for run in places.chunk_by(|a, b| a + 1 == *b) {
            let (first, last) = (run[0], run[run.len() - 1]);
            covered.push(On { at, first, last, beside: [sides.beside[first].0, sides.beside[last].1], open: [open[0] && first == left, open[1] && last == right] });
        }
        for ((_, gap), place, on_right) in ends { sides.add(place, on_right, gap); }
    }
    for (byte, gap, (at, end)) in inline.gaps(bytes, rtl) {
        let places = places(&boxes[at].bytes);
        let on_right = (end == End::Start) == rtl;
        let Some(&place) = (if on_right { places.last() } else { places.first() }) else { continue };
        let gap = sides.left(End::Start, byte, gap);
        sides.add_outside(place, on_right, gap);
    }
    let mut lefts = Vec::with_capacity(cells.len());
    let mut x = x;
    for (&cell, &beside) in order.iter().zip(&sides.beside) {
        cells[cell].beside = beside;
        lefts.push(x + beside.0);
        x += cells[cell].total();
    }
    let right_of = |place: usize| lefts[place] + cells[order[place]].width;
    covered.into_iter().map(|On { at, first, last, beside: [before, after], open }| Covered { at, left: lefts[first] - before, right: right_of(last) + after, open }).collect()
}
