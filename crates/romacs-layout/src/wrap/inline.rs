//! The room of boxes on parts of a line, as a row's glyphs meet it, and where
//! on the row each of those boxes then is.
use super::{Context, Shown};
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

impl Context {
    /// The room before and after the glyph SHOWN of BYTES, the FIRST of its row
    /// or not, in a line read from the right when RTL.
    pub(super) fn beside(&self, shown: &Shown, bytes: &Range<usize>, rtl: bool, first: bool) -> (f32, f32) {
        let Some(inline) = self.inline().filter(|_| !matches!(shown, Shown::Inside)) else { return (0.0, 0.0) };
        inline.beside(bytes, rtl, first)
    }
}

/// The boxes of a row read from the left, as its glyphs come. One that has not
/// stopped yet goes on past the row, and its right is where the row's text ends.
#[derive(Default)]
pub(super) struct Boxes(Vec<Covered>);

impl Boxes {
    /// Meet the glyph of BYTES, from LEFT to RIGHT, on a row whose text goes on
    /// from FREE.
    pub(super) fn meet(&mut self, inline: &Inline, bytes: &Range<usize>, free: f32, (left, right): (f32, f32)) {
        let boxes = inline.boxes();
        let starts = boxes.partition_point(|one| one.bytes.start < bytes.start)..boxes.partition_point(|one| one.bytes.start < bytes.end);
        if self.0.is_empty() {
            self.0.extend(boxes[..starts.start].iter().enumerate().filter(|(_, one)| one.bytes.end > bytes.start).map(|(at, _)| Covered { at, left: free, right: f32::INFINITY, open: [true; 2] }));
        }
        let mut x = left;
        for at in starts.rev() {
            let (pad, gap) = boxes[at].own(End::Start, false);
            x -= pad;
            self.0.push(Covered { at, left: x, right: f32::INFINITY, open: [!boxes[at].ends[0], true] });
            x -= gap;
        }
        let mut stops: Vec<_> = self.0.iter_mut().filter(|on| on.right.is_infinite() && boxes[on.at].bytes.end <= bytes.end).collect();
        stops.sort_unstable_by_key(|on| std::cmp::Reverse(on.at));
        let mut x = right;
        for on in stops {
            let (pad, gap) = boxes[on.at].own(End::Stop, false);
            x += pad;
            (on.right, on.open[1]) = (x, !boxes[on.at].ends[1]);
            x += gap;
        }
    }

    pub(super) fn clear(&mut self) { self.0.clear(); }

    /// The boxes of the row, whose text ends at END.
    pub(super) fn covered(&self, end: f32) -> impl Iterator<Item = Covered> {
        self.0.iter().map(move |on| Covered { right: if on.right.is_finite() { on.right } else { end }, ..*on })
    }
}
