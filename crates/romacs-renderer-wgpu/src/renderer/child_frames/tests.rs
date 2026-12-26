use super::*;

#[test]
fn partial_child_clip_becomes_one_physical_scissor_for_all_render_passes() {
    let clip = RootSurfaceRect::new(10.25, 20.5, 30.25, 40.0).unwrap();
    assert_eq!(
        child_scissor(clip, 1.5, 200, 200),
        SurfaceScissor::intersect((15, 30, 46, 61), 200, 200)
    );
}

#[test]
fn child_clip_outside_surface_has_no_renderable_scissor() {
    let clip = RootSurfaceRect::new(300.0, 300.0, 20.0, 20.0).unwrap();
    assert_eq!(child_scissor(clip, 1.0, 200, 200), None);
}

#[test]
fn opaque_child_preparation_needs_no_scratch() {
    let child = FrameGlyphBuffer::with_size(96.0, 64.0);
    let size = super::super::SnapshotSize::new(96, 64).unwrap();
    let prepared = PreparedChildFrame::new(&child, 1.0, size, None).unwrap();
    assert!(matches!(prepared.composition, ChildComposition::Direct));
    // Match the existing draw boundary's normalization of invalid alpha.
    assert!(PreparedChildFrame::new(&child, f32::NAN, size, None).is_ok());
}

#[test]
fn a_fade_needs_a_picture_but_a_background_alone_does_not() {
    let mut child = FrameGlyphBuffer::with_size(96.0, 64.0);
    let size = super::super::SnapshotSize::new(96, 64).unwrap();
    for alpha in [0.0, 0.5, 1.0] {
        child.background_alpha = alpha;
        assert!(PreparedChildFrame::new(&child, 1.0, size, None).is_ok());
        assert_eq!(PreparedChildFrame::new(&child, 0.5, size, None).err(), Some(ChildPreparationError::MissingPicture));
    }
    child.background_alpha = 0.0;
    child.layer.glow_light = [10.0, 0.5];
    romacs_display_protocol::FrameGlyphBuilder::new(&mut child).add_background(0.0, 0.0, 40.0, 40.0, Color::BLACK);
    assert!(!PreparedChildFrame::needs_picture(&child, 1.0));
    child.layer.glow = Some(Color::WHITE);
    assert!(PreparedChildFrame::needs_picture(&child, 1.0));
}

#[test]
fn a_clear_selection_can_cut_its_own_outline() {
    use romacs_display_protocol::frame_glyphs::{Selected, TextBlock};
    use romacs_display_protocol::types::DisplayWindowId;

    let mut child = FrameGlyphBuffer::with_size(96.0, 64.0);
    child.background_alpha = 0.0;
    let bounds = Rect::new(0.0, 0.0, 96.0, 20.0);
    child.blocks = std::sync::Arc::new(vec![TextBlock {
        window: DisplayWindowId::new(1), depth: 0, bounds, clip: bounds, radius: 8.0,
        fill: Some(Color::BLUE), edge: Some(Color::WHITE), rail: None,
        base: child.background, within: None, selected: Some(Selected { row: 1, buffer: None }),
    }]);
    assert!(PreparedChildFrame::needs_picture(&child, 1.0));
}
