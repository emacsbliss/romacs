//! Placement shared by header and mode line paint and pointer lookup.
use crate::{Face, FaceHandle, Stretch, StretchWidth, TextSlice, stretch_advance};
use romacs_display_protocol::px;

/// The face table index painting SLICE's character at BYTE.
#[must_use]
pub fn face_at(slice: &TextSlice, byte: usize, default: u32) -> u32 {
    // Runs are ordered and disjoint (`validate_runs`).
    let at = slice.face_runs.partition_point(|run| run.bytes.end <= byte);
    slice.face_runs.get(at).filter(|run| run.bytes.contains(&byte)).map_or(default, |run| run.face.0)
}

/// A box run at one character (xdisp.c `start_of_box_run_p`,
/// `end_of_box_run_p`), a TAB's or a stretch's too: whether its face (DEFAULT
/// where TEXT names none; INDEX, the character's) has a box; for a character PADS (text, not a TAB
/// or a stretch, whose widths GNU keeps: `IT_APPLY_FACE_BOX`), the side spacers before it (a run
/// starts where the glyph before, OPEN or not, was not in one) and after
/// it (the run ends where the next character's face has none, at a
/// newline, or at the text's end unless TAIL continues it); the side and
/// top widths outside the text; whether the run goes on past it.
pub struct BoxStep {
    pub boxed: bool, pub lead: f32, pub trail: f32, pub side: f32, pub top: f32, pub ends: bool, pub open: bool,
}

impl BoxStep {
    /// A boxed cell, with spacers only on glyphs at exposed edges.
    #[must_use]
    pub fn new(boxed: crate::BoxLine, pads: bool, open: bool, ends: bool) -> Self {
        let side = f32::from(boxed.vertical.max(0));
        BoxStep {
            boxed: true,
            lead: if open || !pads { 0.0 } else { side },
            trail: if ends && pads { side } else { 0.0 },
            side,
            top: f32::from(boxed.horizontal.max(0)),
            ends,
            open: !ends,
        }
    }

    /// A character outside any box run.
    pub const NONE: BoxStep = BoxStep { boxed: false, lead: 0.0, trail: 0.0, side: 0.0, top: 0.0, ends: false, open: false };
}

/// Resolve this character and the following edge in a validated text slice.
#[must_use]
pub fn box_step(faces: &[Face], text: &TextSlice, (default, index): (u32, usize), (byte, ch): (usize, char), pads: bool, open: bool, tail: bool) -> BoxStep {
    let Some(boxed) = faces[index].decor.boxed else { return BoxStep::NONE };
    let next = byte + ch.len_utf8();
    let utf8 = &text.utf8;
    let ends = if next >= utf8.len() { !tail } else {
        utf8[next..].starts_with('\n') || faces[face_at(text, next, default) as usize].decor.boxed.is_none()
    };
    BoxStep::new(boxed, pads, open, ends)
}

/// Walk a band's characters and ordered face runs together.
pub fn characters(text: &TextSlice, default: u32) -> impl Iterator<Item = (usize, char, u32)> + '_ {
    let mut runs = text.face_runs.iter().peekable();
    text.utf8.char_indices().map(move |(byte, ch)| {
        while runs.next_if(|run| run.bytes.end <= byte).is_some() {}
        let index = runs.peek().filter(|run| run.bytes.contains(&byte)).map_or(default, |run| run.face.0);
        (byte, ch, index)
    })
}

/// A band's :align-to is measured from the left edge of the text area.
fn band_advance(width: StretchWidth, x: f32, text_left: f32) -> f32 {
    let width = match width {
        StretchWidth::AlignTo(target, edge) => StretchWidth::AlignTo(target.saturating_add(px::truncate(text_left)), edge),
        StretchWidth::Width { .. } | StretchWidth::Sized { .. } => width,
    };
    px::narrow(stretch_advance(width, f64::from(x), f64::from(x), None))
}

/// One displayed character or replacement space, in paint order.
pub struct Cell {
    pub byte: usize,
    pub ch: char,
    pub handle: u32,
    pub step: BoxStep,
    pub opening: bool,
    pub stretch: Option<StretchWidth>,
}

impl Cell {
    /// Pixels consumed from X, given the unboxed glyph advance.
    #[must_use]
    pub fn advance(&self, x: f32, text_left: f32, glyph: f32) -> f32 {
        match self.stretch {
            Some(width) => band_advance(width, x, text_left),
            None => glyph + self.step.lead + self.step.trail,
        }
    }
}

/// Walk the face and stretch runs together, continuing a box into the
/// fill when the base face is boxed.
pub fn cells<'a>(faces: &'a [Face], text: &'a TextSlice, face: FaceHandle, stretches: &'a [Stretch]) -> impl Iterator<Item = Cell> + 'a {
    let fill = faces[face.0 as usize].decor.boxed.is_some();
    let mut open = false;
    let mut stretches = stretches.iter().peekable();
    characters(text, face.0).map(move |(byte, ch, handle)| {
        while stretches.next_if(|s| s.byte < byte).is_some() {}
        let stretch = stretches.next_if(|s| s.byte == byte).map(|s| s.width);
        let step = box_step(faces, text, (face.0, handle as usize), (byte, ch), stretch.is_none(), open, fill);
        let opening = !open;
        open = step.open;
        Cell { byte, ch, handle, step, opening, stretch }
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use romacs_display_protocol::Px;

    #[test]
    fn band_alignment_keeps_integer_precision_and_saturates_at_the_limit() {
        let width = |target, x| Px(band_advance(StretchWidth::AlignTo(target, crate::AlignEdge::Left), x, 2.0));
        assert_eq!(width(16_777_217, 16_777_216.0), Px(3.0));
        assert_eq!(width(i64::MAX, 0.0), Px(px::signed(i64::MAX)));
    }
}
