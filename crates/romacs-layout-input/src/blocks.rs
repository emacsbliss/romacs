//! Boxes behind stretches of a window's text (the `romacs-block`
//! property). The room they keep free (`rooms.rs`) is all that a row knows
//! of them.
use crate::{BoxRoom, FaceHandle};
use romacs_motion::Lit;
use std::ops::Range;

/// How wide a block's box is.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, romacs_snapshot::Snapshot)]
pub enum Extent {
    /// From its left to the text area's right edge less its right inset.
    #[default]
    Full,
    /// As wide as its widest shown row.
    Fit,
    /// A box a row, over the row's part of the text.
    Inline,
    /// One box per occupied tile, including padding.
    Tile,
}

/// What a block does that keeps still text as it is.
#[derive(Clone, Debug, PartialEq, romacs_snapshot::Snapshot)]
pub enum Moves {
    /// It marks this row or tile as selected (`TextBlock::selected`).
    Selected(u64),
    /// It is light, in its face's foreground, and no box: on the box its
    /// text has in the window, else on the text alone, with its `radius`.
    Lit(Lit),
}

/// A rule along a box's bottom edge: a full-width hairline when `share` is
/// none, or a lower-edge progress bar across `share` (in `0.0..=1.0`) of the
/// box's width.
#[derive(Clone, Copy, Debug, PartialEq, romacs_snapshot::Snapshot)]
pub struct BlockRule {
    pub face: FaceHandle,
    pub share: Option<f32>,
}

// SMELL(wide-struct): Keep one snapshot per box. Both decorations and
// structural boxes can have zero room, so the paint pass needs its own flag.
/// One box behind the text of BYTES, display bytes of the window's text. A
/// window lists its outer blocks before the ones nested in them, whose
/// ranges need no other order, and its lights last.
#[derive(Clone, Debug, PartialEq, romacs_snapshot::Snapshot)]
pub struct Block {
    pub bytes: Range<usize>,
    /// How many blocks it nests in.
    pub depth: u8,
    /// Its background fills the box; its foreground draws the `edge`.
    pub face: Option<FaceHandle>,
    pub edge: bool,
    /// Its foreground colours the bar down the box's left edge.
    pub rail: Option<FaceHandle>,
    pub extent: Extent,
    /// Pixels, as everything below: the corners' radius, the box's left
    /// from the text area's (or its first glyph's), and its right inset.
    pub radius: f32,
    pub left: f32,
    pub inset_right: f32,
    /// How far the box grows past its rows: on each side, then up and
    /// down, over a blank row shown. Negative, how far it stands inside
    /// them.
    pub bleed: (f32, [f32; 2]),
    /// What it keeps free inside its box and around it.
    pub room: BoxRoom,
    /// It draws over the boxes that decide where adjacent gaps meet.
    pub paint_only: bool,
    /// Where hairlines in the edge's colour go down the whole box, over the
    /// boxes nested in it: from where `left` is measured.
    pub columns: Vec<f32>,
    /// Rule along its bottom edge: a full-width hairline or a lower-edge
    /// progress bar (`BlockRule`); none for none.
    pub rule: Option<BlockRule>,
    /// The block goes on above the first byte of the window's text, and
    /// below the last.
    pub open: [bool; 2],
    pub moves: Option<Moves>,
}

impl Block {
    #[must_use]
    pub fn paints(&self) -> bool { self.face.is_some() || self.rail.is_some() || self.rule.is_some() }

    /// A whole-line box can separate two inner gaps even when its own gap is zero.
    #[must_use]
    pub fn in_layout(&self) -> bool {
        debug_assert!(!self.paint_only || self.room == BoxRoom::default());
        !self.paint_only && (matches!(self.extent, Extent::Full | Extent::Fit) || self.room != BoxRoom::default())
    }

    #[must_use]
    pub fn selected(&self) -> Option<u64> { if let Some(Moves::Selected(row)) = self.moves { Some(row) } else { None } }
    #[must_use]
    pub fn lit(&self) -> Option<&Lit> { if let Some(Moves::Lit(lit)) = &self.moves { Some(lit) } else { None } }
}

/// Whether every block of BLOCKS lies on TEXT and names faces a table of
/// FACES has.
#[must_use]
pub fn blocks_fit(blocks: &[Block], text: &str, faces: usize) -> bool {
    blocks.iter().all(|block| {
        let sizes = [block.radius, block.left, block.inset_right, block.bleed.0, block.bleed.1[0], block.bleed.1[1]];
        block.bytes.start < block.bytes.end
            && text.is_char_boundary(block.bytes.start)
            && text.is_char_boundary(block.bytes.end)
            && block.face.into_iter().chain(block.rail).chain(block.rule.map(|rule| rule.face)).all(|face| (face.0 as usize) < faces)
            && block.rule.and_then(|rule| rule.share).is_none_or(|share| share.is_finite() && (0.0..=1.0).contains(&share))
            && sizes.iter().chain(&block.columns).all(|size| size.is_finite())
    })
}
