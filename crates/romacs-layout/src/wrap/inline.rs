//! The room of boxes on parts of a line, as a row's glyphs meet it, and where
//! on the row each of those boxes then is.
use super::{Shown, Walk};
use romacs_layout_input::{End, Inline};
use std::ops::Range;

/// A stretch of a row that a box on a part of its line covers: the box's
/// number in the line, from where to where, unscrolled, and whether it goes on
/// past its left and past its right, on another row.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct Covered { pub(crate) at: usize, pub(crate) left: f32, pub(crate) right: f32, pub(crate) open: [bool; 2] }

/// A glyph's own width, and what is free before it and after it as the pen
/// goes.
#[derive(Clone, Copy, Debug)]
pub(super) struct Advance { pub(super) before: f32, pub(super) own: f32, pub(super) after: f32 }

impl Advance {
    pub(super) fn total(self) -> f32 { self.before + self.own + self.after }
}

impl Walk<'_> {
    /// The room before and after the glyph SHOWN of BYTES, from where the pen is
    /// at X when it is the FIRST of its row.
    pub(super) fn beside(&self, shown: &Shown, bytes: &Range<usize>, (x, first): (f32, bool)) -> (f32, f32) {
        let Some(inline) = self.context.inline().filter(|_| !matches!(shown, Shown::Inside)) else { return (0.0, 0.0) };
        inline.beside(bytes, self.line.rtl(), first.then(|| self.context.last_x - x - self.line.faces[0].metrics.2))
    }
}

/// The boxes of a row read from the left, as its glyphs come.
#[derive(Default)]
pub(super) struct Boxes {
    /// The first box in the line after those met.
    next: Option<usize>,
    /// Those that go on, each before the ones it is in, and those that stopped.
    open: Vec<Covered>,
    done: Vec<Covered>,
}

impl Boxes {
    /// Meet the glyph of BYTES, from LEFT to RIGHT, whose room reaches from FREE
    /// to END.
    pub(super) fn meet(&mut self, inline: &Inline, bytes: &Range<usize>, (free, left): (f32, f32), (right, end): (f32, f32)) {
        let boxes = inline.boxes();
        let next = *self.next.get_or_insert_with(|| {
            self.open.extend(inline.across(bytes.start).map(|at| Covered { at, left: free, right: f32::INFINITY, open: [true; 2] }));
            boxes.partition_point(|one| one.bytes.start < bytes.start)
        });
        let starts = next..next + boxes[next..].iter().take_while(|one| one.bytes.start < bytes.end).count();
        self.next = Some(starts.end);
        let mut x = left;
        self.open.splice(..0, starts.rev().map(|at| {
            let (pad, gap) = boxes[at].own(End::Start, false);
            let left = (x - pad).max(free);
            x = left - gap;
            Covered { at, left, right: f32::INFINITY, open: [!boxes[at].ends[0], true] }
        }));
        let mut x = right;
        self.open.retain(|on| {
            let one = &boxes[on.at];
            if one.bytes.end > bytes.end { return true; }
            let (pad, gap) = one.own(End::Stop, false);
            let right = (x + pad).min(end);
            x = right + gap;
            self.done.push(Covered { right, open: [on.open[0], !one.ends[1]], ..*on });
            false
        });
    }

    pub(super) fn clear(&mut self) { *self = Self::default(); }

    /// The boxes of the row, whose text ends at END.
    pub(super) fn covered(&self, end: f32) -> impl Iterator<Item = Covered> {
        self.done.iter().copied().chain(self.open.iter().map(move |on| Covered { right: end, ..*on }))
    }
}
