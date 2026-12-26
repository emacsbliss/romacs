use super::*;
use romacs_display_protocol::face::BoxVerticalEdges;
use romacs_display_protocol::frame_glyphs::DisplaySlotId;
use romacs_display_protocol::launch_logo::LogoColours;
use romacs_display_protocol::types::DisplayWindowId;

/// A frame whose window WINDOW shows ROWS rows of COLS cells, 9 by 22
/// pixels, from (5, 20).
pub(in super::super) fn frame(window: u64, rows: u32, cols: u16) -> FrameGlyphBuffer {
    let mut frame = FrameGlyphBuffer::new();
    frame.char_width = 9.0;
    for row in 0..rows {
        for col in 0..cols {
            let (x, y) = (5.0 + f32::from(col) * 9.0, 20.0 + px::of(row) * 22.0);
            frame.rows.push(FrameGlyph::Char {
                window_id: DisplayWindowId::new(window.cast_signed()),
                row_role: GlyphRowRole::Text,
                clip_rect: None,
                ink_clip: None,
                slot_id: DisplaySlotId { window_id: DisplayWindowId::new(window.cast_signed()), row, col },
                char: ' ',
                composed: None,
                x,
                y,
                baseline: y + 16.0,
                width: 9.0,
                height: 22.0,
                ascent: 16.0,
                face_id: FaceId::new(3),
                box_vertical_edges: BoxVerticalEdges::Both,
                byte: None,
            });
        }
    }
    frame
}

fn logo(window: u64) -> LaunchLogo {
    LaunchLogo { window, cols: 110, rows: 36, still: false, colours: LogoColours::default() }
}

impl Scene {
    /// One that draws, as after a frame.
    pub(in super::super) fn shown() -> Self {
        let view = romacs_logo::View { cols: 110, rows: 36, cell_aspect: 0.45 };
        Self { shown: mark::geometry(view, Size::new(9.0, 20.0)), ..Self::new() }
    }

    /// Where it draws LOGO in FRAME.
    pub(in super::super) fn placement(&self, frame: &FrameGlyphBuffer, logo: &LaunchLogo) -> Option<Rect> {
        Some(self.shown?.placement + block(frame, logo)?.origin.to_vec2())
    }
}

/// The scene goes over the logo's own cells and those alone go: the words
/// under them, and another window's text, stay.
#[test]
fn a_logo_is_placed_from_its_window_s_cells_and_takes_their_place() {
    let whole = frame(1, 40, 110);
    let at = block(&whole, &logo(1)).expect("a block");
    assert_eq!((at.origin, at.cell), (kurbo::Point::new(5.0, 20.0), Size::new(9.0, 22.0)));
    assert_eq!(block(&whole, &logo(2)), None, "another window's text");
    let view = crate::render_thread::launch_logo::LogoView::moving();
    let mut painted = std::sync::Arc::new(FrameGlyphBuffer { layout_identity: 7, ..whole.clone() });
    view.paint(&mut painted);
    let rows: Vec<_> = painted.glyphs().filter_map(|glyph| match glyph {
        FrameGlyph::Char { slot_id, .. } => Some(slot_id.row),
        _ => None,
    }).collect();
    assert!(rows.len() == 4 * 110 && rows.iter().all(|row| *row >= 36), "the words under the logo stay");
    assert!(painted.wordmark.is_some() && painted.len() == rows.len() + 1, "one glyph shows the mark");
    assert_eq!(painted.layout_identity, 0, "a retained root must not stand in for it");
}

#[test]
fn pointer_tilt_tracks_the_mark_and_holds_while_paused() {
    let mut tilt = Tilt::default();
    let at = Some(Point::new(375.0, 145.0));
    tilt.mark = Some((Rect::new(100.0, 100.0, 400.0, 300.0), None));
    let pose = tilt.sample(0.04, at);
    assert!(pose[0] > 0.0 && pose[0] < 8.0 && pose[1] < 0.0);
    assert_eq!(tilt.sample(0.04, None).map(f32::to_bits), pose.map(f32::to_bits));
    let away = tilt.sample(0.08, Some(Point::new(30.0, 40.0)));
    assert!(away[0] > 0.0 && away[0] < pose[0]);
}

/// A pointer over what the window clips away of the mark is elsewhere.
#[test]
fn the_mark_leans_to_a_pointer_that_sees_it() {
    let clipped = |clip| Tilt { mark: Some((Rect::new(100.0, 100.0, 400.0, 300.0), clip)), ..Tilt::default() };
    let at = Some(Point::new(375.0, 145.0));
    let level = |goal: [f32; 2]| goal.iter().all(|angle| angle.abs() < 1e-6);
    assert!(!level(clipped(None).goal(at)));
    assert!(level(clipped(Some(romacs_display_protocol::Rect::new(100.0, 100.0, 50.0, 50.0))).goal(at)));
}

fn draw_placement(app: &mut crate::render_thread::RenderApp, id: u64, scale: f64) -> (u32, u32) {
    use crate::render_thread::frame_windows::FrameLifecycle;
    let window = app.frame_windows.get_mut(id).unwrap();
    let FrameLifecycle::Pending { scale_factor, .. } = &mut window.lifecycle else { panic!("offscreen") };
    *scale_factor = scale;
    app.prepare_frame_state_for_render(id);
    let compositor = &mut app.frame_windows.get_mut(id).unwrap().render.compositor;
    let mut frame = compositor.current_frame.clone().unwrap();
    compositor.logo.paint(&mut frame);
    let placement = frame.glyphs().find_map(|glyph| match glyph {
        FrameGlyph::Surface { window_id, surface_id, .. } if window_id.get().cast_unsigned() == id => Some(surface_id.get()),
        _ => None,
    }).expect("placement on the drawing root");
    let (_, (width, _)) = app.renderer.as_ref().unwrap().surface_geometry(placement).unwrap();
    (placement, width)
}

#[test]
fn a_secondary_root_draws_and_frees_its_own_placements() {
    use crate::render_thread::{render_quality::RenderBackendProfile, runtime_tests::make_test_app};
    use romacs_display_protocol::{Color, DisplayFrameId, PresentationId};
    let mut app = make_test_app();
    app.install_backend_profile(RenderBackendProfile::hardware());
    let renderer = romacs_renderer_wgpu::gpu_policy::test_gpu::renderer(1000, 832).unwrap();
    app.frame_windows.adopt_primary_frame_id(7);
    app.frame_windows.prepare_window(9, 1000, 832, String::new());
    for id in [7, 9] {
        let render = &mut app.frame_windows.get_mut(id).unwrap().render;
        render.populate_glyph_atlas(renderer.device(), 1.0);
        render.set_current_frame(Some(frame(id, 36, 110)));
        render.compositor.logo.install(Some(logo(id)), None);
    }
    app.renderer = Some(renderer);
    let (second, wide) = draw_placement(&mut app, 9, 2.0);
    let (first, normal) = draw_placement(&mut app, 7, 1.0);
    assert_ne!(first, second);
    assert!(wide.abs_diff(2 * normal) <= 1);
    assert_eq!(draw_placement(&mut app, 9, 1.0), (second, normal), "same motion after DPI change");
    app.handle_window_occluded(9, true);
    let mut empty = FrameGlyphBuffer::with_size(1000.0, 832.0);
    empty.presentation_id = PresentationId::new(1);
    crate::render_thread::place_frame(&mut empty, DisplayFrameId::new(9), DisplayFrameId::new(0),
                                     0.0, 0.0, 0, 0.0, Color::BLACK, 1.0);
    app.ingest_paint(empty.into());
    assert!(!app.renderer.as_ref().unwrap().has_surface(second), "retired without drawing");
    assert!(app.renderer.as_ref().unwrap().has_surface(first));
    app.retire_window(9);
    app.retire_window(7);
    assert!(!app.renderer.as_ref().unwrap().has_shader_surfaces(), "running scene and its inputs freed");
}

#[test]
fn scene_inputs_survive_peer_rescaling_and_rebuild_after_device_loss() {
    let renderer = || romacs_renderer_wgpu::gpu_policy::test_gpu::renderer(1000, 832).unwrap();
    let mut gpu = renderer();
    let mut scene = Scene::new();
    let frame = frame(7, 36, 110);
    let Surfaces { field, mark } = scene.surfaces;
    let draw = |scene: &mut Scene, gpu: &mut WgpuRenderer| {
        scene.prepare(&frame, &logo(7), 0.1, None, 1.5, gpu);
        gpu.process_shader_surfaces();
    };
    let sizes = |gpu: &WgpuRenderer| [field, mark].map(|id| gpu.surface_geometry(id).unwrap().1);
    draw(&mut scene, &mut gpu);
    let expected = sizes(&gpu);
    assert_eq!(expected[0].1, mark::field_size().1 * 3 / 2);
    gpu.set_scale_factor(2.0);
    assert_eq!(sizes(&gpu), expected, "another root cannot resize these inputs");
    drop(gpu);
    let mut rebuilt = renderer();
    draw(&mut scene, &mut rebuilt);
    assert_eq!(sizes(&rebuilt), expected);
    scene.free(&mut rebuilt);
    assert!(!rebuilt.has_shader_surfaces());
}

/// A GPU that makes the field and refuses the mark leaves the block to its
/// cells, and the field goes with the scene that will not draw it.
#[test]
fn a_refused_mark_holds_no_surface_and_shows_no_scene() {
    let mut gpu = romacs_renderer_wgpu::gpu_policy::test_gpu::renderer(1000, 832).unwrap();
    let mut scene = Scene::new();
    let sources = (mark::field_wgsl(), "not a shader");
    assert!(!scene.ensure_surfaces(sources, (400, 400), 1.0, &mut gpu));
    assert!(scene.failed && !gpu.has_shader_surfaces());
    scene.prepare(&frame(7, 36, 110), &logo(7), 0.1, None, 1.0, &mut gpu);
    assert!(!scene.shows() && !gpu.has_shader_surfaces(), "and it is not tried again");
}
