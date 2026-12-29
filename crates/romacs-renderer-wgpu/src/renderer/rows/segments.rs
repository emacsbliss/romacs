//! A frame's glyphs cut into rows. A row layout placed from its line's
//! cache is one (`Glyphs::Placed`): known by its id, it is read as glyphs
//! only when tessellated. So is one whose glyphs were changed since: its
//! extent is the placed row's, however far apart the cells left in it are.
//! Glyphs made one by one are cut into runs of one window's characters,
//! stretches and media whose cells overlap vertically, the visual row that
//! underline, band and box runs keep to (an underline over glyphs of two
//! heights, a CJK fallback taller than its ASCII neighbours).
//!
//! Window backgrounds, borders and fringe bitmaps are drawn apart, every
//! frame: they span rows, or read where they are (a periodic fringe tiles
//! from its absolute row).

use std::cell::OnceCell;
use std::rc::Rc;

use romacs_display_protocol::display_rows::{FrameRow, FrameRows, PlacedRow, RowFilm, RowPlace};
use romacs_display_protocol::frame_glyphs::{FrameGlyph, FrameGlyphBuffer, TextBlock};
use romacs_display_protocol::types::{DisplayWindowId, Rect};

use super::super::blocks::{BlockIndex, on_boxes, under_row};

/// A row's glyphs: a placed row's, or a run of the frame's own.
pub(super) enum Glyphs<'f> {
    Placed(&'f PlacedRow),
    /// A run's, and the films they show, by their places in it.
    Loose(Vec<&'f FrameGlyph>, &'f [RowFilm]),
}

/// One row of a frame.
pub(in crate::renderer) struct Segment<'f> {
    pub(super) glyphs: Glyphs<'f>,
    pub(in crate::renderer) window: DisplayWindowId,
    /// The top and bottom of its glyphs' cells.
    pub(in crate::renderer) top: f32,
    pub(in crate::renderer) bottom: f32,
    /// The frame rows every clip of its glyphs lets through.
    pub(super) clip: (f32, f32),
    /// Per-frame block index shared across this frame's segments.
    blocks: Option<Rc<BlockIndex<'f>>>,
    /// The boxes it stands on, once asked for.
    boxes: OnceCell<Vec<&'f TextBlock>>,
}

impl<'f> Segment<'f> {
    /// GLYPHS of WINDOW from TOP to BOTTOM, seen where CLIP lets them.
    fn new(glyphs: Glyphs<'f>, RowPlace { window, top, bottom }: RowPlace, clip: (f32, f32), blocks: Option<Rc<BlockIndex<'f>>>) -> Self {
        Self { glyphs, window, top, bottom, clip, blocks, boxes: OnceCell::new() }
    }

    #[cfg(test)]
    pub(in crate::renderer) fn for_test(window: DisplayWindowId, role: romacs_display_protocol::frame_glyphs::GlyphRowRole, top: f32, bottom: f32) -> Self {
        use std::sync::Arc;
        use romacs_display_protocol::display_rows::DisplayRow;
        let placed = Box::leak(Box::new(PlacedRow {
            origin: (0.0, top), window, role, clip: None, ink_clip: None, cell: (8.0, bottom - top),
            palette: Arc::from([]), row: Arc::new(DisplayRow::new(vec![], vec![])),
        }));
        Self::new(Glyphs::Placed(placed), RowPlace { window, top, bottom }, (f32::NEG_INFINITY, f32::INFINITY), None)
    }

    /// The boxes of FRAME, whose row it is, that it may stand on.
    pub(in crate::renderer) fn boxes(&self, frame: &'f FrameGlyphBuffer) -> &[&'f TextBlock] {
        self.boxes.get_or_init(|| match &self.blocks {
            Some(index) => index.under_row(self),
            None => under_row(frame, self),
        })
    }

    /// Whether any of it is a window's text, and not its chrome.
    pub(in crate::renderer) fn has_text(&self) -> bool {
        match &self.glyphs {
            Glyphs::Placed(placed) => !placed.role.is_chrome(),
            Glyphs::Loose(glyphs, _) => glyphs.iter().any(|glyph| on_boxes(glyph)),
        }
    }

    /// Whether it may hold a glyph in BOUNDS of WINDOW.
    pub(in crate::renderer) fn meets(&self, window: DisplayWindowId, bounds: Rect) -> bool {
        self.window == window && self.top < bounds.y + bounds.height && bounds.y < self.bottom
    }

    /// The films its glyphs show, by their places in it.
    pub(super) fn films(&self) -> &[RowFilm] {
        match &self.glyphs {
            Glyphs::Placed(placed) => &placed.row.films,
            Glyphs::Loose(_, films) => films,
        }
    }

    /// WITH given its glyphs as the frame's, in order: a placed row's read
    /// for it.
    pub(super) fn with_glyphs<T>(&self, with: impl FnOnce(&[&FrameGlyph]) -> T) -> T {
        match &self.glyphs {
            Glyphs::Loose(glyphs, _) => with(glyphs),
            Glyphs::Placed(placed) => {
                let owned: Vec<FrameGlyph> = placed.glyphs().collect();
                crate::cost::add(crate::cost::GLYPHS_WALKED, owned.len());
                with(&owned.iter().collect::<Vec<_>>())
            }
        }
    }
}

/// Whether GLYPH is drawn apart from the rows, every frame.
pub(super) fn direct(glyph: &FrameGlyph) -> bool {
    matches!(glyph, FrameGlyph::Background { .. } | FrameGlyph::Border { .. } | FrameGlyph::FringeBitmap { .. })
}

/// A frame's rows, and the glyphs drawn apart from them.
pub(super) struct Rows<'f> {
    pub(super) segments: Vec<Segment<'f>>,
    pub(super) direct: Vec<&'f FrameGlyph>,
}

/// FRAME's rows: each placed row one, the rest of its glyphs, each read
/// (`cost::GLYPHS_WALKED`), cut into rows.
pub(super) fn rows<'f>(frame: &'f FrameRows, blocks: Option<&Rc<BlockIndex<'f>>>) -> Rows<'f> {
    let mut out = Rows { segments: Vec::new(), direct: Vec::new() };
    for row in frame.rows() {
        match row {
            FrameRow::Placed(placed) => out.segments.extend(placed_segment(placed, blocks.cloned())),
            FrameRow::Loose { glyphs, films, place, .. } => {
                crate::cost::add(crate::cost::GLYPHS_WALKED, glyphs.len());
                match place {
                    Some(place) => out.segments.push(changed_segment(*place, glyphs, films, blocks.cloned())),
                    None => out.cut(glyphs, blocks),
                }
            }
        }
    }
    out
}

impl<'f> Rows<'f> {
    /// RUN, glyphs made one by one, each in the row before it in the run
    /// when they overlap.
    fn cut(&mut self, run: &'f [FrameGlyph], blocks: Option<&Rc<BlockIndex<'f>>>) {
        let first = self.segments.len();
        for glyph in run { self.add(first, glyph, blocks); }
    }

    /// GLYPH, made one by one: in the last row, from the row FIRST on, when they overlap.
    fn add(&mut self, first: usize, glyph: &'f FrameGlyph, blocks: Option<&Rc<BlockIndex<'f>>>) {
        let Some((window, cell)) = glyph.window_id().zip(cell(glyph)).filter(|_| !direct(glyph)) else {
            self.direct.push(glyph);
            return;
        };
        let (top, bottom, clip) = (cell.y, cell.y + cell.height, clip_rows(glyph));
        match self.segments[first..].last_mut() {
            Some(row @ Segment { glyphs: Glyphs::Loose(..), .. }) if row.window == window && top < row.bottom && bottom >= row.top => {
                if let Glyphs::Loose(glyphs, _) = &mut row.glyphs { glyphs.push(glyph); }
                (row.top, row.bottom) = (row.top.min(top), row.bottom.max(bottom));
                row.clip = (row.clip.0.max(clip.0), row.clip.1.min(clip.1));
            }
            _ => self.segments.push(Segment::new(Glyphs::Loose(vec![glyph], &[]), RowPlace { window, top, bottom }, clip, blocks.cloned())),
        }
    }
}

/// PLACED's row, where its glyphs reach and its clips let them; none
/// when it has no glyph.
fn placed_segment<'f>(placed: &'f PlacedRow, blocks: Option<Rc<BlockIndex<'f>>>) -> Option<Segment<'f>> {
    if placed.row.glyphs.is_empty() { return None; }
    let (clip, ink) = (rows_of(placed.clip), rows_of(placed.ink_clip));
    let clip = (clip.0.max(ink.0), clip.1.min(ink.1));
    Some(Segment::new(Glyphs::Placed(placed), placed.place(), clip, blocks))
}

/// The row of GLYPHS, a placed row's changed, which stood at PLACE and
/// shows FILMS.
fn changed_segment<'f>(place: RowPlace, glyphs: &'f [FrameGlyph], films: &'f [RowFilm], blocks: Option<Rc<BlockIndex<'f>>>) -> Segment<'f> {
    let clip = glyphs.iter().map(clip_rows).fold(rows_of(None), |(a, b), (c, d)| (a.max(c), b.min(d)));
    Segment::new(Glyphs::Loose(glyphs.iter().collect(), films), place, clip, blocks)
}

/// The frame rows CLIP lets through: all without one.
fn rows_of(clip: Option<Rect>) -> (f32, f32) {
    clip.map_or((f32::NEG_INFINITY, f32::INFINITY), |clip| (clip.y, clip.y + clip.height))
}

/// The rows of the frame GLYPH paints in: its box's, an image's, else its cell's.
fn cell(glyph: &FrameGlyph) -> Option<Rect> {
    glyph.box_rect()
}

/// The frame rows GLYPH's clips let it draw in.
fn clip_rows(glyph: &FrameGlyph) -> (f32, f32) {
    let ink = match glyph {
        FrameGlyph::Char { ink_clip, .. } | FrameGlyph::Shaped { ink_clip, .. } => *ink_clip,
        _ => None,
    };
    let ((a, b), (c, d)) = (rows_of(glyph.clip_rect()), rows_of(ink));
    (a.max(c), b.min(d))
}

/// GLYPH with its clips open top and bottom: drawn so, a row holds all of
/// its ink, to be cut where the row crosses its clips' rows.
pub(super) fn opened(glyph: &FrameGlyph) -> FrameGlyph {
    /// Far past any frame, and exact in f32 when a row's origin is added.
    const OPEN: f32 = 1.0e7;
    let open = |clip: &mut Option<Rect>| {
        if let Some(clip) = clip {
            (clip.y, clip.height) = (-OPEN, 2.0 * OPEN);
        }
    };
    let mut glyph = glyph.clone();
    match &mut glyph {
        FrameGlyph::Char { clip_rect, ink_clip, .. } | FrameGlyph::Shaped { clip_rect, ink_clip, .. } => {
            open(clip_rect);
            open(ink_clip);
        }
        FrameGlyph::Stretch { clip_rect, .. } | FrameGlyph::Image { clip_rect, .. } | FrameGlyph::Surface { clip_rect, .. } => {
            open(clip_rect);
        }
        FrameGlyph::FringeBitmap { .. } | FrameGlyph::Background { .. } | FrameGlyph::Border { .. } => {}
    }
    glyph
}
