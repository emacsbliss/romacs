use super::RenderApp;
use crate::thread_comm::{FrameRef, RenderCommand, ThreadComms, WindowCommand};
use romacs_display_protocol::{
    Color, DisplayFrameId, FrameGlyphBuffer, ParentFrameRect, PresentationId,
    PresentedFramePlacement,
};

pub(super) fn make_test_app() -> RenderApp {
    let (_producer, render) = ThreadComms::new().split();
    RenderApp::new(
        render,
        800,
        600,
        "core-free test".into(),
    )
}

fn paint(revision: u64, background: Color) -> FrameGlyphBuffer {
    let mut frame = FrameGlyphBuffer::with_size(800.0, 600.0);
    frame.presentation_id = PresentationId::new(revision);
    frame.frame_placement = PresentedFramePlacement::new(
        DisplayFrameId::new(1),
        frame.presentation_id,
        None,
        ParentFrameRect::new(0.0, 0.0, 800.0, 600.0).unwrap(),
        0,
    );
    frame.background = background;
    frame
        .char_fonts
        .insert(romacs_display_protocol::FaceId::new(77), rustc_hash::FxHashMap::default());
    frame
}

#[test]
fn core_free_paint_rejects_incoherent_and_stale_presentations() {
    let (producer, render) = ThreadComms::new().split();
    let mut app = make_test_app();
    app.comms = render;
    producer
        .cmd_tx
        .try_send(RenderCommand::Window(WindowCommand::AdoptPrimaryFrame {
            frame: FrameRef::Frame(1),
        }))
        .unwrap();
    let frame = paint(2, Color::RED);
    assert!(crate::paint_host::validate_frame(&frame).is_ok());
    let mut malformed = frame.clone();
    malformed.presentation_id = PresentationId::new(3);
    assert!(crate::paint_host::validate_frame(&malformed).is_err());
    producer
        .cmd_tx
        .try_send(RenderCommand::Paint(Box::new(malformed.into())))
        .unwrap();
    assert!(!app.process_commands());
    assert!(
        app.frame_windows
            .primary_window()
            .unwrap()
            .render
            .compositor
            .current_frame
            .is_none()
    );
    producer
        .cmd_tx
        .try_send(RenderCommand::Paint(Box::new(frame.into())))
        .unwrap();
    assert!(!app.process_commands());
    producer
        .cmd_tx
        .try_send(RenderCommand::Paint(Box::new(paint(1, Color::WHITE).into())))
        .unwrap();
    assert!(!app.process_commands());
    let active = app
        .frame_windows
        .primary_window()
        .unwrap()
        .render
        .compositor
        .current_frame
        .as_ref()
        .unwrap();
    assert_eq!(active.presentation_id.get(), 2);
    assert_eq!(active.background, Color::RED);
    assert!(!producer.input_rx.try_iter().any(|event| matches!(
        event,
        crate::thread_comm::InputEvent::PresentationActivated {
            presentation: 1,
            ..
        }
    )));
}

#[test]
fn core_free_paint_command_installs_and_replaces_scene() {
    let (producer, render) = ThreadComms::new().split();
    let mut app = make_test_app();
    app.comms = render;
    producer
        .cmd_tx
        .try_send(RenderCommand::Window(WindowCommand::AdoptPrimaryFrame {
            frame: FrameRef::Frame(1),
        }))
        .unwrap();
    for (revision, color) in [(1, Color::RED), (2, Color::WHITE)] {
        app.frame_windows
            .primary_window_mut()
            .unwrap()
            .render
            .compositor
            .dirty = false;
        producer
            .cmd_tx
            .try_send(RenderCommand::Paint(Box::new(paint(revision, color).into())))
            .unwrap();
        assert!(!app.process_commands());
        let active = app
            .frame_windows
            .primary_window()
            .unwrap()
            .render
            .compositor
            .current_frame
            .as_ref();
        assert!(
            active.is_some(),
            "Seam P command must install a frame in the shared compositor"
        );
        let active = active.unwrap();
        assert_eq!(
            active.presentation_id.get(),
            revision,
            "mutation must replace the scene"
        );
        assert_eq!(active.background, color);
        assert!(
            active
                .char_fonts
                .contains_key(&romacs_display_protocol::FaceId::new(77)),
            "font projection must survive the host ingress"
        );
        assert!(
            app.frame_windows
                .primary_window()
                .unwrap()
                .render
                .compositor
                .dirty,
            "a submitted mutation must demand repaint"
        );
    }
}

fn child(id: u64, revision: u64, x: f32) -> FrameGlyphBuffer {
    let mut frame = FrameGlyphBuffer::with_size(120.0, 40.0);
    frame.presentation_id = PresentationId::new(revision);
    frame.frame_placement = PresentedFramePlacement::new(
        DisplayFrameId::new(id),
        frame.presentation_id,
        Some(DisplayFrameId::new(1)),
        ParentFrameRect::new(x, 30.0, 120.0, 40.0).unwrap(),
        0,
    );
    frame
}

/// A paint scene's child frames are installed over the primary frame, move
/// with the next scene, and go when a scene leaves them out; a child that
/// is not the primary presentation's is refused with its scene.
#[test]
fn core_free_paint_scene_installs_moves_and_removes_child_frames() {
    let (producer, render) = ThreadComms::new().split();
    let mut app = make_test_app();
    app.comms = render;
    producer
        .cmd_tx
        .try_send(RenderCommand::Window(WindowCommand::AdoptPrimaryFrame {
            frame: FrameRef::Frame(1),
        }))
        .unwrap();
    let scene = |revision: u64, children: Vec<FrameGlyphBuffer>| {
        Box::new(crate::thread_comm::PaintScene { root: paint(revision, Color::RED), children, logo: None, input: false })
    };
    let placed = |app: &RenderApp| -> Vec<(u64, f32)> {
        let frames = &app.frame_windows.primary_window().unwrap().render.compositor.child_frames.frames;
        let mut placed: Vec<_> = frames.iter().map(|(&id, entry)| (id, entry.frame.frame_placement.outer_in_parent().x())).collect();
        placed.sort_by_key(|&(id, _)| id);
        placed
    };
    producer.cmd_tx.try_send(RenderCommand::Paint(scene(1, vec![child(2, 1, 10.0), child(3, 1, 50.0)]))).unwrap();
    app.process_commands();
    assert_eq!(placed(&app), vec![(2, 10.0), (3, 50.0)]);
    producer.cmd_tx.try_send(RenderCommand::Paint(scene(2, vec![child(3, 2, 70.0)]))).unwrap();
    app.process_commands();
    assert_eq!(placed(&app), vec![(3, 70.0)], "the next scene moves one child and drops the other");
    producer.cmd_tx.try_send(RenderCommand::Paint(scene(3, vec![child(3, 2, 90.0)]))).unwrap();
    app.process_commands();
    assert_eq!(placed(&app), vec![(3, 70.0)], "a child of another presentation is refused with its scene");
    producer.cmd_tx.try_send(RenderCommand::Paint(scene(4, vec![]))).unwrap();
    app.process_commands();
    assert!(placed(&app).is_empty());
    producer.cmd_tx.try_send(RenderCommand::Paint(scene(5, vec![child(3, 5, 20.0)]))).unwrap();
    app.process_commands();
    assert_eq!(placed(&app), vec![(3, 20.0)], "a removed child shows again in a later scene");
}

/// A key's scene arrives marked as one: a scene ingested after it, before
/// either draws, still carries the key, and a scene refused leaves the mark
/// as it was.
#[test]
fn core_free_paint_marks_a_keys_scene_until_it_draws() {
    use super::state::SceneDraw;
    let (producer, render) = ThreadComms::new().split();
    let mut app = make_test_app();
    app.comms = render;
    producer
        .cmd_tx
        .try_send(RenderCommand::Window(WindowCommand::AdoptPrimaryFrame {
            frame: FrameRef::Frame(1),
        }))
        .unwrap();
    let scene = |revision: u64, input: bool| {
        Box::new(crate::thread_comm::PaintScene { input, ..paint(revision, Color::RED).into() })
    };
    producer.cmd_tx.try_send(RenderCommand::Paint(scene(1, true))).unwrap();
    app.process_commands();
    producer.cmd_tx.try_send(RenderCommand::Paint(scene(2, false))).unwrap();
    app.process_commands();
    assert_eq!(app.frame_windows.get(1).unwrap().scene, SceneDraw::Arrived { input: true }, "the key's effect is in the newer scene too");
    app.frame_windows.get_mut(1).unwrap().scene = SceneDraw::Drawn;
    producer.cmd_tx.try_send(RenderCommand::Paint(scene(2, true))).unwrap();
    app.process_commands();
    assert_eq!(app.frame_windows.get(1).unwrap().scene, SceneDraw::Drawn, "a stale scene is refused, and draws nothing");
    producer.cmd_tx.try_send(RenderCommand::Paint(scene(3, false))).unwrap();
    app.process_commands();
    assert_eq!(app.frame_windows.get(1).unwrap().scene, SceneDraw::Arrived { input: false });
}

#[test]
fn two_native_roots_keep_independent_scenes_and_lifetimes() {
    let mut app = make_test_app();
    app.handle_window(WindowCommand::AdoptPrimaryFrame { frame: FrameRef::Frame(1) });
    app.ingest_paint(paint(9, Color::RED).into());
    app.handle_window(WindowCommand::RealizeFrame { version: crate::thread_comm::SizeVersion::default(),
        frame: FrameRef::Frame(2), title: "other".into(), width: 800, height: 600,
        adopt_primary: false, request: Some(12),
    });
    assert!(app.frame_windows.get(2).is_some(), "a second native root has its own pending window");
    assert!(app.frame_windows.take_answers().is_empty());
    let mut other = paint(3, Color::WHITE);
    other.frame_placement = PresentedFramePlacement::new(
        DisplayFrameId::new(2), other.presentation_id, None,
        ParentFrameRect::new(0.0, 0.0, 800.0, 600.0).unwrap(), 0,
    );
    app.ingest_paint(other.into());
    let current = |app: &RenderApp, id| app.frame_windows.get(id).unwrap()
        .render.compositor.current_frame.as_ref().unwrap().presentation_id.get();
    assert_eq!((current(&app, 1), current(&app, 2)), (9, 3));
    app.handle_window(WindowCommand::DestroyWindow { frame: FrameRef::Frame(1) });
    assert!(app.frame_windows.get(1).is_none());
    app.ingest_paint(paint(10, Color::RED).into());
    assert_eq!(current(&app, 2), 3, "a late paint for a retired root cannot replace the survivor");
    app.handle_window(WindowCommand::DestroyWindow { frame: FrameRef::Frame(2) });
    assert!(matches!(app.frame_windows.take_answers()[..], [(12, Err(_))]));
}

#[test]
fn failed_peer_wakes_the_reader_without_closing_the_session() {
    let (producer, render) = ThreadComms::new().split();
    let mut app = RenderApp::new(render, 800, 600, "two surfaces".into());
    app.handle_window(WindowCommand::AdoptPrimaryFrame { frame: FrameRef::Frame(1) });
    app.handle_window(WindowCommand::RealizeFrame { version: crate::thread_comm::SizeVersion::default(),
        frame: FrameRef::Frame(2), title: "other".into(), width: 800, height: 600,
        adopt_primary: false, request: Some(12),
    });
    app.failed_window(2, "cannot create peer surface");
    assert!(app.frame_windows.get(1).is_some());
    assert!(app.frame_windows.get(2).is_none());
    assert!(matches!(app.frame_windows.take_answers()[..], [(12, Err(_))]));
    assert!(matches!(producer.input_rx.try_recv(), Ok(crate::thread_comm::InputEvent::WindowFailed { emacs_frame_id: 2 })));
    app.failed_window(1, "no surface left");
    assert!(matches!(producer.input_rx.try_recv(), Ok(crate::thread_comm::InputEvent::WindowFailed { emacs_frame_id: 1 })));
    assert!(producer.input_rx.is_empty());
}

/// Each way a window ends tells its frame closed once, and a close the
/// user may still cancel tells nothing.
#[test]
fn a_frame_is_told_closed_once_when_its_window_ends_and_never_when_asked_to_close() {
    let (producer, render) = ThreadComms::new().split();
    let mut app = RenderApp::new(render, 800, 600, "closing".into());
    app.comms.keep_alive_without_frames = true;
    let closed = || producer.facts_rx.try_iter()
        .filter_map(|fact| if let crate::thread_comm::Fact::FrameClosed(frame) = fact { Some(frame) } else { None })
        .collect::<Vec<_>>();
    let realize = |app: &mut RenderApp, id| app.handle_window(WindowCommand::RealizeFrame { version: crate::thread_comm::SizeVersion::default(),
        frame: FrameRef::Frame(id), title: "window".into(), width: 800, height: 600,
        adopt_primary: id == 1, request: None,
    });
    let destroy = |app: &mut RenderApp, id| app.handle_window(WindowCommand::DestroyWindow { frame: FrameRef::Frame(id) });
    for id in 1..=4 { realize(&mut app, id); }
    app.send_window_close(2);
    assert!(closed().is_empty(), "Lisp may refuse the close");
    destroy(&mut app, 2);
    assert_eq!(closed(), [2], "deleted from Lisp");
    app.retire_window(3);
    app.send_window_close(3);
    destroy(&mut app, 3);
    assert_eq!(closed(), [3], "closed by the compositor, then deleted from Lisp");
    app.failed_window(4, "no surface");
    destroy(&mut app, 4);
    assert_eq!(closed(), [4], "never made");
    for _ in 0..2 {
        destroy(&mut app, 1);
        assert_eq!(closed(), [1], "the primary hidden");
        realize(&mut app, 1);
        assert!(app.frame_windows.get(1).is_some(), "and opened again");
    }
    let mut unnamed = make_test_app();
    let (producer, render) = ThreadComms::new().split();
    unnamed.comms = render;
    unnamed.retire_primary_window();
    assert!(matches!(producer.facts_rx.try_iter().collect::<Vec<_>>()[..],
        [crate::thread_comm::Fact::FrameClosed(crate::paint_host::INITIAL_FRAME)]), "before its adoption");
}

#[test]
fn frame_size_adopts_the_unnamed_primary_and_updates_only_the_pending_incarnation() {
    use crate::thread_comm::SizeVersion;
    let mut app = make_test_app();
    let version = SizeVersion { window: 0, stamp: 1 };
    app.handle_window(WindowCommand::SetFrameSize { frame: 1, version, width: Some(700), height: None });
    let primary = app.frame_windows.get(1).unwrap();
    assert_eq!(primary.native_size(), (700, 600));
    assert_eq!(primary.version, version);
    app.handle_window(WindowCommand::RealizeFrame { version: SizeVersion { window: 9, stamp: 1 },
        frame: FrameRef::Frame(2), width: 800, height: 400, title: String::new(), adopt_primary: false, request: Some(9) });
    app.handle_window(WindowCommand::SetFrameSize { frame: 2, version, width: Some(900), height: None });
    let next = SizeVersion { window: 9, stamp: 2 };
    app.handle_window(WindowCommand::SetFrameSize { frame: 2, version: next, width: None, height: Some(500) });
    app.frame_windows.clear_gpu_resident_state();
    app.frame_windows.retire_native_surfaces();
    let peer = app.frame_windows.get(2).unwrap();
    assert_eq!(peer.native_size(), (800, 500));
    assert_eq!(peer.version, next);
    assert!(matches!(peer.size_report(2), crate::thread_comm::InputEvent::WindowResize { version, emacs_frame_id: 2, .. } if version == next));
}

#[test]
fn frame_size_bounds_the_initial_and_pending_x11_window_in_physical_pixels() {
    use super::PixelPolicy;
    let mut app = make_test_app();
    let version = crate::thread_comm::SizeVersion::default();
    app.handle_window(WindowCommand::SetFrameSize { frame: 1, version, width: Some(65_536), height: None });
    app.handle_window(WindowCommand::RealizeFrame { frame: FrameRef::Frame(2), version,
        width: 900, height: 65_536, title: String::new(), adopt_primary: false, request: None });
    for id in [1, 2] {
        let (w, h) = app.frame_windows.get(id).unwrap().native_size();
        let pixels = PixelPolicy::Physical;
        let limit = pixels.surface_limit(None);
        let size = pixels.creation_size(w, h, 2.0, limit).to_physical::<u32>(2.0);
        assert!(u16::try_from(size.width).is_ok() && u16::try_from(size.height).is_ok());
        assert_eq!((size.width, size.height), if id == 1 { (limit, 600) } else { (900, limit) });
    }
}

#[test]
fn frame_size_limits_logical_creation_before_and_after_device_acquisition() {
    let policy = super::PixelPolicy::Logical;
    for limit in [policy.surface_limit(None), 16_384] {
        let size = policy.creation_size(65_536, 500, 2.0, limit).to_physical::<u32>(2.0);
        assert_eq!((size.width, size.height), (limit, 1000));
    }
}

#[test]
fn frame_size_budgets_creation_for_the_largest_available_scale() {
    use super::state::max_monitor_scale;
    let policy = super::PixelPolicy::Logical;
    for (scales, width) in [
        (&[1.0, 1.5][..], 5_461),
        (&[0.75, 0.5], 10_922),
        (&[], 8_192),
    ] {
        let scale = max_monitor_scale(scales.iter().copied());
        assert_eq!(policy.creation_size(12_000, 500, scale, 8_192), policy.window_size(width, 500));
    }
}

#[test]
fn frame_size_survives_fractional_wayland_rounding() {
    use winit::dpi::{LogicalSize, PhysicalSize, Size};
    for (width, scale, limit, logical, physical) in [
        (9_600, 0.75, 8_192, 9_600, 7_200),
        (6_827, 1.2, 8_192, 6_827, 8_192),
        (11_703, 1.4, 16_384, 11_703, 16_384),
        (11_000, 1.5, 16_384, 10_922, 16_383),
    ] {
        let created = super::PixelPolicy::Logical.creation_size(width, 500, scale, limit);
        let requested = super::state::physical_axis(width, scale, limit);
        let expected = LogicalSize::new(f64::from(logical), 500.0);
        let native = expected.to_physical::<u32>(scale);
        assert_eq!(native.width, physical);
        assert_eq!((created, requested), (Size::Logical(expected), physical), "scale {scale}");
        let actual = PhysicalSize::new(requested, native.height).to_logical::<u32>(scale).to_physical::<u32>(scale);
        assert_eq!(actual, native);
    }
}

#[test]
fn frame_size_bounds_compositor_feedback_without_reviving_a_suspended_surface() {
    use winit::dpi::PhysicalSize;
    for size in [PhysicalSize::new(16_385, 750), PhysicalSize::new(0, 32_768)] {
        let actual = super::state::surface_size(size, 16_384);
        assert_eq!(actual.width, size.width.min(16_384));
        assert_eq!(actual.height, size.height.min(16_384));
    }
}
