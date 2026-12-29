//! What a pass draws of the child frames over a root, and records of them.
use super::*;

/// A dismissed child frame's ghost draws its last picture at its fading opacity,
/// through the opacity picture; once its fade ends nothing of it is drawn.
#[test]
fn a_dismissed_childs_ghost_fades_then_draws_nothing() {
    use romacs_display_protocol::frame_time::observe_platform_now;
    use std::time::Duration;
    let mut renderer = romacs_renderer_wgpu::gpu_policy::test_gpu::renderer(W, H).expect("GPU required for overlays");
    let mut render = GuiFrameRenderState::new(42, renderer.device(), 1.0);
    let mut root = FrameGlyphBuffer::with_size(96.0, 64.0);
    crate::render_thread::place_frame(&mut root, DisplayFrameId::new(42), DisplayFrameId::new(0), 0.0, 0.0, 0, 0.0, Color::BLACK, 1.0);
    render.set_current_frame(Some(root.clone()));
    render.compositor.child_frames.set_motion(true);
    assert!(render.update_child_frame(picture(43, 42, 64.0)));
    let start = observe_platform_now();
    render.compositor.child_frames.begin_pending(start);
    let dismissed = start.plus(Duration::from_millis(200));
    let draw_at = drawer(root);
    draw_at(&mut renderer, &mut render, dismissed);
    assert!(render.remove_child_frame(43));
    render.compositor.child_frames.begin_pending(dismissed);
    let data = draw_at(&mut renderer, &mut render, dismissed.plus(Duration::from_millis(10)));
    assert!(render.child_opacity_src.is_some(), "a ghost composites through the opacity picture");
    let green = (0..H).map(|y| px(&data, 48, y)[1]).max().unwrap_or(0);
    assert!(green > 60 && green < 245, "it drew, faded: {green}");
    let ended = dismissed.plus(Duration::from_millis(100));
    let data = draw_at(&mut renderer, &mut render, ended);
    assert!(!render.compositor.child_frames.animating(), "the frame without it ends it");
    assert!((0..H).all(|y| (0..W).all(|x| px(&data, x, y)[..3] == [0, 0, 0])), "nothing of it is left");
}

/// A blank child frame of the page's colour, filled or clear as a page's
/// sides are, shows at no moment of its reveal and fade: its edges then lie
/// within a pixel, and what is cut off beyond them must not show there.
#[test]
fn a_moving_child_shows_nothing_beyond_its_edges() {
    use romacs_display_protocol::frame_time::{EventTime, observe_platform_now};
    use std::time::Duration;
    let mut renderer = romacs_renderer_wgpu::gpu_policy::test_gpu::renderer(W, H).expect("GPU required for overlays");
    let mut root = FrameGlyphBuffer::with_size(96.0, 64.0);
    crate::render_thread::place_frame(&mut root, DisplayFrameId::new(42), DisplayFrameId::new(0), 0.0, 0.0, 0, 0.0, Color::BLACK, 1.0);
    root.background = Color::WHITE;
    let draw_at = drawer(root.clone());
    for fill in [1.0, 0.0] {
        let mut render = GuiFrameRenderState::new(42, renderer.device(), 1.0);
        render.set_current_frame(Some(root.clone()));
        render.compositor.child_frames.set_motion(true);
        let mut child = FrameGlyphBuffer::with_size(64.0, 48.0);
        crate::render_thread::place_frame(&mut child, DisplayFrameId::new(43), DisplayFrameId::new(42), 8.0, 8.0, 1, 0.0, Color::BLACK, fill);
        child.background = Color::WHITE;
        assert!(render.update_child_frame(child));
        let mut stays_blank = |render: &mut GuiFrameRenderState, start: EventTime, what: &str| {
            render.compositor.child_frames.begin_pending(start);
            for ms in (0..130).step_by(5) {
                let data = draw_at(&mut renderer, render, start.plus(Duration::from_millis(ms)));
                let row = (0..H).find(|&y| (0..W).any(|x| px(&data, x, y).iter().any(|&part| part < 254)));
                assert_eq!(row, None, "a row shows {ms} ms into its {what}, filled {fill}");
            }
        };
        let start = observe_platform_now();
        stays_blank(&mut render, start, "reveal");
        assert!(render.remove_child_frame(43));
        stays_blank(&mut render, start.plus(Duration::from_millis(200)), "fade");
    }
}

/// A layer shown in the place of one dismissed is whole in the pass that
/// first draws it, and nothing of the other is left round it.
#[test]
fn a_layer_in_anothers_place_is_all_the_first_pass_draws() {
    use romacs_display_protocol::frame_time::observe_platform_now;
    let mut renderer = romacs_renderer_wgpu::gpu_policy::test_gpu::renderer(W, H).expect("GPU required for overlays");
    let mut render = GuiFrameRenderState::new(42, renderer.device(), 1.0);
    let mut root = FrameGlyphBuffer::with_size(96.0, 64.0);
    crate::render_thread::place_frame(&mut root, DisplayFrameId::new(42), DisplayFrameId::new(0), 0.0, 0.0, 0, 0.0, Color::BLACK, 1.0);
    render.set_current_frame(Some(root.clone()));
    render.compositor.child_frames.set_motion(true);
    let blank = |id, (w, h): (f32, f32), (x, y): (f32, f32), colour| {
        let mut child = FrameGlyphBuffer::with_size(w, h);
        crate::render_thread::place_frame(&mut child, DisplayFrameId::new(id), DisplayFrameId::new(42), x, y, 0, 0.0, Color::BLACK, 1.0);
        child.background = colour;
        child
    };
    let draw_at = drawer(root);
    let start = observe_platform_now();
    assert!(render.update_child_frame(blank(43, (80.0, 48.0), (8.0, 8.0), Color::WHITE)));
    render.compositor.child_frames.begin_pending(start);
    let now = start.plus(std::time::Duration::from_millis(200));
    draw_at(&mut renderer, &mut render, now);
    assert!(render.remove_child_frame(43));
    assert!(render.update_child_frame(blank(44, (40.0, 24.0), (28.0, 20.0), Color::GREEN)));
    render.compositor.child_frames.begin_pending(now);
    let data = draw_at(&mut renderer, &mut render, now);
    assert_eq!((&px(&data, 12, 12)[..3], &px(&data, 48, 32)[..3]), (&[0, 0, 0][..], &[0, 255, 0][..]), "beside the new layer, and in it");
}

/// A pass drawing ROOT and its child frames at a given moment, presented
/// at once, through the opacity picture where one is needed; its pixels.
fn drawer(root: FrameGlyphBuffer) -> impl Fn(&mut WgpuRenderer, &mut GuiFrameRenderState, romacs_display_protocol::frame_time::EventTime) -> Vec<u8> {
    use romacs_display_protocol::frame_time::FrameSample;
    let size = romacs_renderer_wgpu::SnapshotSize::new(W, H).unwrap();
    move |renderer: &mut WgpuRenderer, render: &mut GuiFrameRenderState, at| {
        renderer.set_frame_sample(FrameSample::new(at, std::time::Duration::ZERO));
        render.child_opacity_src = super::super::super::composition_targets::prepare_child_targets(renderer, render, size).unwrap();
        let target = target(renderer);
        let view = target.create_view(&wgpu::TextureViewDescriptor::default());
        draw_root(renderer, render, &view, &root);
        render_frame_content_overlays(renderer, (W, H), render, &view, &root, false).unwrap();
        pixels(renderer, &target)
    }
}

/// S5: a child whose clip lies in the root but off the target draws no
/// pixel, so it is not recorded as drawn and leaves no ghost; a pass that
/// fails part-way records nothing of the children it drew before.
#[test]
fn only_a_child_drawn_on_the_target_by_a_pass_that_succeeds_is_recorded() {
    use romacs_display_protocol::frame_time::observe_platform_now;
    use std::time::Duration;
    let mut renderer = romacs_renderer_wgpu::gpu_policy::test_gpu::renderer(W, H).expect("GPU required for overlays");
    let mut render = GuiFrameRenderState::new(42, renderer.device(), 1.0);
    // A root larger than the target it is drawn on.
    let mut root = FrameGlyphBuffer::with_size(400.0, 400.0);
    crate::render_thread::place_frame(&mut root, DisplayFrameId::new(42), DisplayFrameId::new(0), 0.0, 0.0, 0, 0.0, Color::BLACK, 1.0);
    render.set_current_frame(Some(root.clone()));
    let mut away = picture(43, 42, 64.0);
    crate::render_thread::place_frame(&mut away, DisplayFrameId::new(43), DisplayFrameId::new(42), 200.0, 200.0, 1, 0.0, Color::BLACK, 1.0);
    render.compositor.child_frames.set_motion(true);
    assert!(render.update_child_frame(away));
    let start = observe_platform_now();
    render.compositor.child_frames.begin_pending(start);
    let shown = start.plus(Duration::from_millis(200));
    assert!(render.compositor.child_frames.frames[&43].clip_in_root != romacs_display_protocol::PresentedClip::Empty);
    let draw_at = drawer(root.clone());
    draw_at(&mut renderer, &mut render, shown);
    assert!(render.compositor.child_frames.frames[&43].last_drawn.is_none(), "off the target: not drawn");
    assert!(render.remove_child_frame(43));
    assert!(!render.compositor.child_frames.fading(), "no ghost of a frame never on screen");
    // A pass that fails: the opaque child draws, the translucent one has no
    // opacity picture to composite through.
    let mut root = FrameGlyphBuffer::with_size(96.0, 64.0);
    crate::render_thread::place_frame(&mut root, DisplayFrameId::new(42), DisplayFrameId::new(0), 0.0, 0.0, 0, 0.0, Color::BLACK, 1.0);
    render.set_current_frame(Some(root.clone()));
    assert!(render.update_child_frame(picture(44, 42, 32.0)));
    let mut over = picture(45, 42, 32.0);
    crate::render_thread::place_frame(&mut over, DisplayFrameId::new(45), DisplayFrameId::new(42), 40.0, 8.0, 2, 0.0, Color::BLACK, 1.0);
    assert!(render.update_child_frame(over));
    render.compositor.child_frames.begin_pending(start);
    render.compositor.child_frames.frames.get_mut(&45).unwrap().applied_frame_alpha = 0.5;
    render.child_opacity_src = None;
    renderer.set_frame_sample(romacs_display_protocol::frame_time::FrameSample::new(shown, Duration::ZERO));
    let target = target(&renderer);
    let view = target.create_view(&wgpu::TextureViewDescriptor::default());
    draw_root(&mut renderer, &mut render, &view, &root);
    assert!(render_frame_content_overlays(&mut renderer, (W, H), &mut render, &view, &root, false).is_err());
    assert!(render.compositor.child_frames.frames[&44].last_drawn.is_none(), "the failed pass recorded nothing");
    draw_at(&mut renderer, &mut render, shown);
    assert!(render.compositor.child_frames.frames[&44].last_drawn.is_some(), "a pass that succeeds records it");
}
