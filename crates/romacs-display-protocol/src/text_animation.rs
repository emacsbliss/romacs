//! Text animations: a block of a window's character cells that the render
//! thread redraws frame after frame, over the glyphs the evaluator laid
//! out, with no evaluator work per frame.  Lisp registers one with its
//! parameters (lisp/ui/romacs-animate.el) and changes it only when they
//! change; the render thread keeps the clock, the motion time and the
//! frames.
use crate::face::{Face, FaceAttributes, FrameFaceMap};
use crate::font::{CharFontTable, ResolvedCharGlyph};
use crate::frame_glyphs::{DisplaySlotId, FrameGlyph, FrameGlyphBuffer};
use crate::types::{Color, FaceId};
use rustc_hash::{FxHashMap, FxHashSet};
use std::time::Duration;

mod motion;
pub use motion::{LETTER_RISE, Wordmark, ease_in_out, letters};

/// One animation over window WINDOW's text: its ROWS by COLS cells,
/// whose first row is the window's visual row TOP (negative when scrolled
/// above it), starting at column 0.
#[derive(Clone, Debug, PartialEq, serde::Serialize, serde::Deserialize)]
pub struct TextAnimation {
    /// The window, as its glyphs name it.
    pub window: u64,
    pub top: i32,
    pub cols: u32,
    pub rows: u32,
    pub fps: u32,
    /// Whether it moves; else it shows the frame it reached.
    pub moving: bool,
    /// Motion is off (`romacs-animation` reduced or nil): it shows its
    /// still frame, not the frame it reached.
    pub still: bool,
    pub kind: TextAnimationKind,
}

/// What draws the cells.
#[derive(Clone, Debug, PartialEq, serde::Serialize, serde::Deserialize)]
pub enum TextAnimationKind {
    /// The Romacs mark and wordmark (romacs-logo) in cells `CELL_ASPECT` as
    /// wide as high, a sweep of light crossing them.  A new EPOCH starts
    /// the motion over.
    Logo {
        cell_aspect: f64,
        epoch: u64,
        colours: LogoColours,
    },
    /// The launch screen starts at the landing's assembled pose. Its
    /// fallback is the still logo already laid out by the startup host.
    LaunchLogo { colours: LogoColours },
}

/// The colours the logo takes from the theme: the mark's light (the
/// `romacs-landing-mark' face's foreground) and the wordmark's (the
/// `romacs-landing-word' face's).
#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub struct LogoColours {
    pub mark: [u8; 3],
    pub word: [u8; 3],
    /// Accent for the luminous ribbons around the mark, when requested.
    #[serde(default)]
    pub ribbon: Option<[u8; 3]>,
}

impl Default for LogoColours {
    /// The stock theme's: its accent and the logo's own wordmark grey.
    fn default() -> Self {
        let [_, r, g, b] = romacs_logo::WORDMARK_COLOUR.to_be_bytes();
        Self {
            mark: [0xd4, 0x8a, 0x20],
            ribbon: None,
            word: [r, g, b],
        }
    }
}

impl TextAnimationKind {
    /// Its EPOCH: a new one starts its motion over.
    #[must_use]
    pub fn epoch(&self) -> u64 {
        match *self {
            Self::LaunchLogo { .. } => 0,
            Self::Logo { epoch, .. } => epoch,
        }
    }

    /// The seconds after which it shows the same for good: the landing's
    /// length; None for the loading screen's, which goes on while work does.
    #[must_use]
    pub fn settles_after(&self) -> Option<f64> {
        matches!(self, Self::Logo { .. }).then(|| Duration::from_millis(romacs_logo::landing::MOTION_MS).as_secs_f64())
    }
}

impl TextAnimation {
    /// Whether NEXT continues this one's motion rather than restarting it:
    /// the same kind in the same epoch.
    #[must_use]
    pub fn continues(&self, next: &Self) -> bool {
        std::mem::discriminant(&self.kind) == std::mem::discriminant(&next.kind) && self.kind.epoch() == next.kind.epoch()
    }

    /// The cells after MOVED seconds of motion, each a character and its
    /// colour (none for an empty cell).
    #[must_use]
    pub fn cells(&self, moved: f64) -> Vec<romacs_logo::Cell> {
        match self.kind {
            TextAnimationKind::Logo { cell_aspect, .. } => {
                let view = romacs_logo::View {
                    cols: self.cols as usize,
                    rows: self.rows as usize,
                    cell_aspect,
                };
                if !view.valid() {
                    vec![]
                } else if self.still || self.kind.settles_after().is_some_and(|end| moved >= end) {
                    romacs_logo::frame(view, 0.0)
                } else {
                    romacs_logo::landing::moving_frame(view, moved)
                }
            }
            // Drawn over the block, leaving its laid-out fallback intact.
            TextAnimationKind::LaunchLogo { .. } => vec![],
        }
    }
}

/// Put CELLS (rows of ANIMATION's columns) over FRAME's glyphs for
/// ANIMATION's block: each cell's character in its colour, a new face like
/// the one the evaluator laid the block out in with that foreground; an
/// empty cell in that face.  A character takes, in its new face, the
/// font and glyph layout resolved for it in the evaluator's frame (a
/// fallback font where the face's own lacks it).  A cell the evaluator
/// laid out no glyph for gets one like its row's others.
///
/// Slots count rows and columns from the frame's corner, so the block is
/// placed from the window's first text row and column: those of its text
/// glyphs, which the evaluator lays out for every cell of the block.
pub fn paint(frame: &mut FrameGlyphBuffer, animation: &TextAnimation, cells: &[romacs_logo::Cell]) {
    let cols = animation.cols as usize;
    if cols == 0 || cols.checked_mul(animation.rows as usize) != Some(cells.len()) {
        return;
    }
    let Some(origin) = origin(frame, animation) else { return };
    let mut at = vec![None; cells.len()];
    let mut models = vec![None; animation.rows as usize];
    for (index, glyph) in frame.glyphs().enumerate() {
        if let Some(slot) = text_slot(&glyph, animation)
            && let Some(cell) = cell_of(animation, origin, &slot)
        {
            at[cell] = Some(index);
            models[cell / cols].get_or_insert(glyph);
        }
    }

    let Some(base) = models.iter().flatten().next().and_then(face_of) else { return };
    let Some(mut palette) = Palette::new(&frame.faces, base) else { return };
    let resolved = resolved_chars(&frame.char_fonts);
    let mut painted = FxHashMap::default();
    for (row, model) in models.iter().enumerate() {
        let Some(model) = model else { continue };
        // Restart at the window's first column each row. Excess columns
        // have no slot and must never wrap back to column zero.
        let start = row * cols;
        for (col, cell) in (origin.1..=u16::MAX).zip(start..start + cols) {
            let (ch, colour) = cells[cell];
            let face = colour.map_or(base, |rgb| palette.foreground(&mut frame.faces, rgb));
            if let Some(index) = at[cell] {
                painted.insert(index, (ch, face));
            } else {
                fill_cell(frame, model.clone(), col, ch, face);
            }
            if face != base && let Some(&glyph) = resolved.get(&ch) {
                frame.char_fonts.entry(face).or_default().insert(ch, glyph);
            }
        }
    }
    let span = painted.keys().min().map_or(0..0, |&first| first..painted.keys().max().map_or(first, |&last| last + 1));
    frame.rows.update(span, |index, glyph| {
        if let (Some(&(ch, face)), FrameGlyph::Char { char, face_id, .. }) = (painted.get(&index), glyph) {
            (*char, *face_id) = (ch, face);
        }
    });
}

/// Allocate one face per distinct foreground over the block's original face.
struct Palette {
    template: Face,
    next: u32,
    colours: FxHashMap<u32, FaceId>,
}

impl Palette {
    fn new(faces: &FrameFaceMap, base: FaceId) -> Option<Self> {
        let template = faces.get(&base)?.clone();
        let last = faces.keys().map(|id| id.get()).max()?;
        let next = last.max(crate::face::FIRST_DYNAMIC_FACE_ID) + 1;
        Some(Self { template, next, colours: FxHashMap::default() })
    }

    fn foreground(&mut self, faces: &mut FrameFaceMap, rgb: u32) -> FaceId {
        *self.colours.entry(rgb).or_insert_with(|| {
            let id = FaceId::new(self.next);
            self.next += 1;
            faces.insert(id, Face { id, foreground: Color::from_pixel(rgb), ..self.template.clone() });
            id
        })
    }
}

/// Keep the evaluator's first font and glyph for each character.
fn resolved_chars(fonts: &CharFontTable) -> FxHashMap<char, ResolvedCharGlyph> {
    let mut resolved = FxHashMap::default();
    for glyphs in fonts.values() {
        for (&ch, &glyph) in glyphs {
            resolved.entry(ch).or_insert(glyph);
        }
    }
    resolved
}

/// Give a missing cell the same metrics as the first glyph on its row.
fn fill_cell(frame: &mut FrameGlyphBuffer, mut model: FrameGlyph, col: u16, ch: char, face: FaceId) {
    if let FrameGlyph::Char { x, slot_id, char, face_id, .. } = &mut model {
        *x += (f32::from(col) - f32::from(slot_id.col)) * frame.char_width;
        (slot_id.col, *char, *face_id) = (col, ch, face);
        frame.rows.push(model);
    }
}

/// GLYPH's slot, when it is a text cell of ANIMATION's window.
fn text_slot(glyph: &FrameGlyph, animation: &TextAnimation) -> Option<DisplaySlotId> {
    match glyph {
        FrameGlyph::Char {
            slot_id,
            row_role,
            composed: None,
            ..
        } if row_role.is_text_row() && slot_id.window_id.get().cast_unsigned() == animation.window => Some(*slot_id),
        _ => None,
    }
}

/// ANIMATION's window's first text row and column in FRAME, where its
/// block is placed from.
fn origin(frame: &FrameGlyphBuffer, animation: &TextAnimation) -> Option<(u32, u16)> {
    frame.glyphs().filter_map(|glyph| text_slot(&glyph, animation)).fold(None, |origin: Option<(u32, u16)>, slot| {
        Some(origin.map_or((slot.row, slot.col), |(r, c)| (r.min(slot.row), c.min(slot.col))))
    })
}

/// SLOT's cell in ANIMATION's block placed from ORIGIN, if it is in it.
fn cell_of(animation: &TextAnimation, (first_row, first_col): (u32, u16), slot: &DisplaySlotId) -> Option<usize> {
    let (cols, rows) = (animation.cols as usize, animation.rows as usize);
    let row = usize::try_from(i64::from(slot.row) - i64::from(first_row) - i64::from(animation.top)).ok()?;
    let col = usize::from(slot.col).checked_sub(usize::from(first_col))?;
    (row < rows && col < cols).then(|| row * cols + col)
}

/// Clear ANIMATION's block in FRAME for a scene drawn over it: a cell
/// whose face paints nothing past the frame's own background (its
/// background, and no box, line, or inverse video) is
/// taken out; any other is blanked, its face kept, as `paint` with blank
/// cells does.  The same pixels as blanking every cell, and a frame of the
/// block's other glyphs alone where its faces are plain, not a glyph for
/// every one of its cells.
pub fn clear(frame: &mut FrameGlyphBuffer, animation: &TextAnimation) {
    let Some(origin) = origin(frame, animation) else { return };
    let in_block = |glyph: &FrameGlyph| text_slot(glyph, animation).and_then(|slot| cell_of(animation, origin, &slot)).is_some();
    let plain = plain_faces(frame);
    frame.retain_glyphs(|glyph| !(in_block(glyph) && face_of(glyph).is_some_and(|id| plain.contains(&id))));
    frame.blank_glyphs(in_block);
}

/// The faces of FRAME that paint nothing past its own background.
fn plain_faces(frame: &FrameGlyphBuffer) -> FxHashSet<FaceId> {
    let decorated = FaceAttributes::UNDERLINE | FaceAttributes::OVERLINE | FaceAttributes::STRIKE_THROUGH
        | FaceAttributes::INVERSE | FaceAttributes::BOX;
    let background = frame.background;
    frame.faces.iter()
        .filter(|(_, face)| face.background == background && !face.attributes.intersects(decorated))
        .map(|(id, _)| *id).collect()
}

fn face_of(glyph: &FrameGlyph) -> Option<FaceId> {
    match glyph {
        FrameGlyph::Char { face_id, .. } => Some(*face_id),
        _ => None,
    }
}

#[cfg(test)]
mod tests;
