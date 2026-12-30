//! Resolve tree connector colours and fit connectors and image slices to each settled row.
use crate::ink::Mark;
use crate::wrap::Op;
use romacs_display_protocol::{FrameGlyph, FrameGlyphBuffer, frame_glyphs::TreeConnector};
use romacs_layout_input::TreeConnector as Snapshot;

/// ADVANCE at X, cut to end at EDGE when given: a ruled stretch's on a
/// truncating row whose glyphs end there, so a rule aligned to the
/// window's edge stops short of the truncation glyph's column rather than
/// being truncated whole.
pub(crate) fn rule_fit(advance: f32, x: f32, edge: Option<f32>) -> f32 {
    edge.map_or(advance, |edge| advance.min((edge - x).max(0.0)))
}

/// `tree` as the frame's glyph carries it.
pub(crate) fn connector(tree: &Snapshot) -> TreeConnector {
    TreeConnector {
        step_px: tree.step_px, lane: tree.lane, parent: tree.parent, cont: tree.cont, child: tree.child,
        rails: tree.rails, active_rails: tree.active_rails, active_branch: tree.active_branch, node: tree.node,
        rail_color: crate::color(tree.rail_color), active_color: crate::color(tree.active_color),
        node_color: crate::color(tree.node_color),
    }
}

/// Both row representations visit glyphs in order, including each
/// image's background and body. Only cell slices grow with the row.
fn cell_marks(images: &[Mark], mut at: usize) -> impl FnMut() -> bool {
    let mut cells = images.iter().filter(|m| m.fit_cell).map(|m| m.at).peekable();
    move || {
        if images.is_empty() { return false; }
        let fit = cells.next_if_eq(&at).is_some();
        at += 1;
        fit
    }
}

/// A connector or slice fills the settled row or leaves with it when
/// the entire row has scrolled out.
pub(crate) fn extend_stretches(frame: &mut FrameGlyphBuffer, from: usize, images: &[Mark], top: f32, height: f32, visible: bool) {
    let mut cell = cell_marks(images, from);
    if !visible {
        frame.rows.retain_from(from, |glyph| !cell() && !matches!(glyph, FrameGlyph::Stretch { tree: Some(_), .. }));
        return;
    }
    frame.rows.update(from..frame.rows.len(), |_, glyph| match (cell(), glyph) {
        (fit, FrameGlyph::Stretch { y, height: h, tree, .. }) if fit || tree.is_some() => {
            (*y, *h) = (top, height);
        }
        (true, FrameGlyph::Image { y, height: h, slot_rect, box_rect, .. }) => {
            (*y, *h) = (top, height);
            (slot_rect.y, slot_rect.height) = (top, height);
            (box_rect.y, box_rect.height) = (top, height);
        }
        _ => {}
    });
}

/// As `extend_stretches`, before freezing a wrapped row.
pub(crate) fn extend_ops(ops: &mut Vec<Op>, images: &[Mark], height: f32, visible: bool) {
    let mut cell = cell_marks(images, 0);
    if !visible {
        ops.retain(|op| !cell() && !matches!(op, Op::Stretch { tree: Some(_), .. }));
        return;
    }
    for op in ops {
        match (cell(), op) {
            (fit, Op::Stretch { y, dy, height: h, tree, .. }) if fit || tree.is_some() => {
                (*y, *dy, *h) = (0.0, 0.0, height);
            }
            (true, Op::Image { y, dy, height: h, slot, .. }) => {
                (*y, *dy, *h) = (0.0, 0.0, height);
                (slot[1], slot[3]) = (0.0, height);
            }
            _ => {}
        }
    }
}
