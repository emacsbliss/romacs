//! The logo of the loading screen: a block of a window's character cells
//! that shows it still, and that the render thread draws the lit, turning
//! mark and the wordmark over where a GPU allows it.
use crate::frame_glyphs::{DisplaySlotId, FrameGlyph, FrameGlyphBuffer};
use crate::types::Rect;

/// The logo over window WINDOW's text: its first ROWS by COLS cells.
#[derive(Clone, Debug, PartialEq)]
pub struct LaunchLogo {
    /// The window, as its glyphs name it.
    pub window: u64,
    pub cols: u32,
    pub rows: u32,
    /// Motion is reduced: the mark stands in its pose.
    pub still: bool,
    pub colours: LogoColours,
}

/// The colours the logo takes from the theme: the mark's light (the
/// `romacs-landing-mark' face's foreground) and the wordmark's (the
/// `romacs-landing-word' face's).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct LogoColours {
    pub mark: [u8; 3],
    pub word: [u8; 3],
}

impl Default for LogoColours {
    /// The stock theme's: its accent and the logo's own wordmark grey.
    fn default() -> Self {
        let [_, r, g, b] = romacs_logo::WORDMARK_COLOUR.to_be_bytes();
        Self { mark: [0xd4, 0x8a, 0x20], word: [r, g, b] }
    }
}

/// The wordmark in RECT (frame pixels), cut to CLIP, in COLOUR: drawn over
/// the glyphs of its frame.
#[derive(Clone, Debug, PartialEq)]
pub struct Wordmark {
    pub rect: Rect,
    pub clip: Rect,
    pub colour: [u8; 3],
}

/// GLYPH's slot, when it is a text cell of LOGO's window.
fn text_slot(glyph: &FrameGlyph, logo: &LaunchLogo) -> Option<DisplaySlotId> {
    match glyph {
        FrameGlyph::Char { slot_id, row_role, composed: None, .. }
            if row_role.is_text_row() && slot_id.window_id.get().cast_unsigned() == logo.window => Some(*slot_id),
        _ => None,
    }
}

/// LOGO's window's first text row and column in FRAME, where its block is
/// placed from.  Slots count from the frame's corner.
fn origin(frame: &FrameGlyphBuffer, logo: &LaunchLogo) -> Option<(u32, u16)> {
    frame.glyphs().filter_map(|glyph| text_slot(&glyph, logo)).map(|slot| (slot.row, slot.col))
        .reduce(|(row, col), (r, c)| (row.min(r), col.min(c)))
}

/// The row and column of GLYPH in LOGO's block placed from ORIGIN, if it is in it.
fn cell_of(glyph: &FrameGlyph, logo: &LaunchLogo, origin: (u32, u16)) -> Option<(u32, u16)> {
    let slot = text_slot(glyph, logo)?;
    let (row, col) = (slot.row.checked_sub(origin.0)?, slot.col.checked_sub(origin.1)?);
    (row < logo.rows && u32::from(col) < logo.cols).then_some((row, col))
}

/// A glyph of LOGO's block in FRAME with its row and column there.
#[must_use]
pub fn cell(frame: &FrameGlyphBuffer, logo: &LaunchLogo) -> Option<(FrameGlyph, (u32, u16))> {
    let origin = origin(frame, logo)?;
    frame.glyphs().find_map(|glyph| cell_of(&glyph, logo, origin).map(|at| (glyph, at)))
}

/// Take LOGO's block out of FRAME, for the scene drawn over it: its cells
/// paint nothing but ink on the frame's own ground.
pub fn clear(frame: &mut FrameGlyphBuffer, logo: &LaunchLogo) {
    let Some(origin) = origin(frame, logo) else { return };
    frame.retain_glyphs(|glyph| cell_of(glyph, logo, origin).is_none());
}
