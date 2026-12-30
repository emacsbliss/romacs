//! Pure root and child presentation validation for [`super::PaintHost`].

use romacs_display_protocol::{FrameGlyphBuffer, Px};

/// Children of ROOT, distinct and none ROOT itself, each parented to ROOT
/// or to a child before it: the scene lists them lowest first, and a
/// child is drawn above its parent.
pub(crate) fn validate_children(root: &FrameGlyphBuffer, children: &[FrameGlyphBuffer]) -> Result<(), String> {
    let root_id = root.frame_placement.frame().get();
    let mut ids = std::collections::HashSet::new();
    for child in children {
        let placement = child.frame_placement;
        let id = placement.frame().get();
        let parented = placement
            .parent()
            .map(romacs_display_protocol::DisplayFrameId::get)
            .is_some_and(|p| p == root_id || ids.contains(&p));
        if id == root_id
            || !parented
            || !ids.insert(id)
            || child.presentation_id != root.presentation_id
            || placement.presentation() != root.presentation_id
            || !(child.width.is_finite() && child.height.is_finite() && child.width > 0.0 && child.height > 0.0)
        {
            return Err("paint host requires distinct child frames of the root presentation".into());
        }
    }
    Ok(())
}

/// ROOT is a top-level frame: no parent, at its own origin, a positive
/// size, and a nonzero presentation it carries.
pub(crate) fn validate_frame(frame: &FrameGlyphBuffer) -> Result<(), String> {
    let rect = frame.frame_placement.outer_in_parent();
    if !frame.width.is_finite()
        || !frame.height.is_finite()
        || frame.width <= 0.0
        || frame.height <= 0.0
        || rect.x() != 0.0
        || rect.y() != 0.0
        || Px(rect.width()) != Px(frame.width)
        || Px(rect.height()) != Px(frame.height)
    {
        return Err("paint host requires coherent positive root geometry".into());
    }
    if frame.frame_placement.parent().is_some()
        || frame.presentation_id.get() == 0
        || frame.frame_placement.presentation() != frame.presentation_id
    {
        return Err("paint host requires a coherent nonzero top-level presentation".into());
    }
    Ok(())
}
