//! How the landing's wordmark comes in, a pure function of its seconds of
//! motion, and what a frame draws of it.

use crate::px;
use crate::types::Rect;

/// T (0 to 1) eased in and out.
#[must_use]
pub fn ease_in_out(t: f64) -> f64 {
    let t = t.clamp(0.0, 1.0);
    if t < 0.5 { 4.0 * t * t * t } else { 1.0 - (-2.0 * t + 2.0).powi(3) / 2.0 }
}

/// How far below its place a letter of the landing's wordmark comes in, in
/// logical pixels.
pub const LETTER_RISE: f32 = 14.0;

/// How far each letter of the landing's wordmark has arrived MOVED seconds
/// into the landing, 0 to 1: its opacity, and the share of its rise it has
/// made.  All set out at once, each a little slower than the one before.
#[must_use]
pub fn letters(moved: f64) -> [f32; 6] {
    [1.87, 2.015, 2.16, 2.305, 2.45, 2.595].map(|length| px::narrow(late((moved / length).clamp(0.0, 1.0))))
}

/// U (0 to 1) held back to its last third: the cubic Bezier through
/// (0.96, 0) and (0.66, 0).
fn late(u: f64) -> f64 {
    if u >= 1.0 { return 1.0; }
    let (mut low, mut high) = (0.0, 1.0);
    for _ in 0..32 {
        let t: f64 = f64::midpoint(low, high);
        let x = 3.0 * (1.0 - t) * t * ((1.0 - t) * 0.96 + t * 0.66) + t.powi(3);
        if u < x { high = t } else { low = t }
    }
    low.powi(3)
}

/// The landing's wordmark in RECT (frame pixels), cut to CLIP, in COLOUR, each
/// letter ARRIVED that far (`letters`): drawn over the glyphs of its frame.
#[derive(Clone, Debug, PartialEq)]
pub struct Wordmark {
    pub rect: Rect,
    pub clip: Rect,
    pub colour: [u8; 3],
    pub arrived: [f32; 6],
}
