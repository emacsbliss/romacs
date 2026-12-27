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
}

fn outlined_block(child: &FrameGlyphBuffer) -> TextBlock {
    use romacs_display_protocol::DisplayWindowId;
    let bounds = Rect::new(0.0, 0.0, 96.0, 20.0);
    TextBlock {
        window: DisplayWindowId::new(1), depth: 0, bounds, clip: bounds, radius: 8.0,
        fill: Some(Color::BLUE), edge: Some(Color::WHITE), rail: None,
        base: child.background, within: None, selected: None,
    }
}

#[test]
fn child_paints_that_need_a_picture() {
    use romacs_display_protocol::{FrameGlyphBuilder, Ground, RoundedFill, Selected, frame_glyphs::BoxLight};

    type Case = (&'static str, fn(&mut FrameGlyphBuffer), bool);
    let cases: &[Case] = &[
        ("plain ink", |_| {}, false),
        ("fractional fill under glyphs", |c| c.background_alpha = 0.5, true),
        ("rounded fill", |c| c.rounded_fills.push(RoundedFill {
            bounds: Rect::new(0.0, 0.0, 40.0, 20.0), radius: 4.0,
            color: Color::BLUE, border: None, opaque: false,
        }), true),
        ("outline", |c| c.layer.outline = Some(Color::WHITE), true),
        ("border", |c| c.border_width = 1.0, true),
        ("radius", |c| c.layer.radius = 4.0, true),
        ("shadow", |c| c.layer.shadow = Some([6.0, 2.0, 0.5]), true),
        ("glow", |c| c.layer.glow = Some(Color::WHITE), true),
        ("ground", |c| c.layer.ground = Some(Ground {
            below: 2.0, beside: [0.0; 2], outlined: false, color: Color::BLACK,
        }), true),
        ("unselected box", |c| c.blocks = vec![outlined_block(c)].into(), false),
        ("selected box", |c| {
            let selected = Some(Selected { row: 1, buffer: None });
            c.blocks = vec![TextBlock { selected, ..outlined_block(c) }].into();
        }, true),
        ("light", |c| {
            let glow = romacs_motion::Glow::new(std::time::Duration::from_millis(300), &[(0.0, 1.0)]).unwrap();
            let bounds = Rect::new(0.0, 0.0, 40.0, 20.0);
            c.glows.lights.push(BoxLight { bounds, clip: bounds, radius: 4.0, within: None, colour: Color::WHITE,
                lit: romacs_motion::Lit { glow: glow.into(), once: None } });
        }, true),
        ("nested fill", |c| {
            let outer = outlined_block(c);
            c.blocks = vec![outer, TextBlock { depth: 1, ..outer }].into();
        }, true),
    ];
    for &(name, paint, picture) in cases {
        let mut child = FrameGlyphBuffer::with_size(96.0, 64.0);
        child.background_alpha = 0.0;
        child.layer.glow_light = [10.0, 0.5];
        FrameGlyphBuilder::new(&mut child).add_background(0.0, 0.0, 40.0, 40.0, Color::BLACK);
        paint(&mut child);
        assert_eq!(PreparedChildFrame::needs_picture(&child, 1.0), picture, "{name}");
    }
}
