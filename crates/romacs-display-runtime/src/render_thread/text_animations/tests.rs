use super::*;
use crate::render_thread::frame_compositor::FrameCompositor;
use crate::render_thread::frame_sched::{
    FrameCoordinator, FrameTick, LoopWake, NativeWindowId, PacingAction, SubmissionResult, frame_interval,
};
use romacs_display_protocol::FaceId;
use romacs_display_protocol::frame_time::observe_platform_now;
use romacs_display_protocol::text_animation::{LogoColours, TextAnimationKind};
use std::collections::VecDeque;
use std::num::NonZeroU16;

const MS: Duration = Duration::from_millis(1);

/// A frame drawn at AT on a 60 Hz display.
fn sample(at: EventTime) -> FrameSample { FrameSample::new(at, MS * 16) }

/// One native window: what it shows, on which monitor, and its draws.
struct Root {
    id: NativeWindowId,
    compositor: FrameCompositor,
    hz: NonZeroU16,
    /// What its next draws come to; the ones after are submitted.
    failing: VecDeque<SubmissionResult>,
    /// Redraws asked for since the last pass, and by it.
    asked: bool,
    due: bool,
    drawn: Vec<EventTime>,
    failed: Vec<EventTime>,
}

impl Root {
    fn new(id: u64, hz: u16) -> Self {
        Self { id: NativeWindowId(id), compositor: FrameCompositor::new(None), hz: NonZeroU16::new(hz).unwrap(), failing: VecDeque::new(),
               asked: false, due: false, drawn: vec![], failed: vec![] }
    }

    /// Draw at NOW as `RenderApp::draw_frame` does.
    fn draw(&mut self, coordinator: &mut FrameCoordinator, now: EventTime) {
        let tick = FrameTick { frame_time: now, estimated_interval: frame_interval(self.hz) };
        let asked = coordinator.begin_frame(self.id, tick);
        let plan = if asked.should_present() { asked } else { coordinator.platform_redraw_plan(self.id, tick, true) };
        let result = self.failing.pop_front().unwrap_or(SubmissionResult::Submitted);
        self.compositor.text_animations.advance(plan.tick.sample());
        if result == SubmissionResult::Submitted {
            self.compositor.face_transitions.paint(&mut Arc::new(FrameGlyphBuffer::new()), now.into_instant());
            self.drawn.push(now);
        } else {
            self.compositor.text_animations.stop();
            self.failed.push(now);
        }
        self.asked = coordinator.finish_frame(self.id, &plan, result, now) == PacingAction::RequestRedraw;
    }

    fn occlude(&mut self, coordinator: &mut FrameCoordinator, occluded: bool) {
        self.compositor.occlude_animations(occluded);
        self.asked = coordinator.set_occluded(self.id, occluded) == PacingAction::RequestRedraw;
    }

    fn moved(&self, id: u64) -> f64 { self.compositor.text_animations.running[&id].moved }
}

/// Native windows on simulated monitors: the passes of the event loop and
/// the frames they draw, every wake a little late.
struct Display {
    coordinator: FrameCoordinator,
    now: EventTime,
    roots: Vec<Root>,
    wakes: usize,
}

impl Display {
    fn new(hz: u16) -> Self { Self::with(vec![Root::new(1, hz)]) }

    fn with(roots: Vec<Root>) -> Self {
        Self { coordinator: FrameCoordinator::new(), now: observe_platform_now(), roots, wakes: 0 }
    }

    fn root(&mut self) -> &mut Root { &mut self.roots[0] }

    /// A scene with ANIMATIONS arrives and draws at once.
    fn show(&mut self, animations: Vec<(u64, TextAnimation)>) {
        self.root().compositor.text_animations.replace(animations);
        self.draw();
    }

    fn draw(&mut self) { self.roots[0].draw(&mut self.coordinator, self.now); }

    /// One pass of the loop: whether a frame was asked for since the last,
    /// and its next wake.
    fn pass(&mut self) -> (bool, Option<EventTime>) {
        for root in &mut self.roots {
            let motion = root.compositor.motion(None, true);
            root.due = std::mem::take(&mut root.asked);
            root.due |= self.coordinator.pace_motion(root.id, motion, false, || root.hz, self.now) == PacingAction::RequestRedraw;
        }
        let service = self.coordinator.service_deadlines(self.now);
        for root in &mut self.roots { root.due |= service.redraw.contains(&root.id); }
        let wake = match service.wake { LoopWake::At(at) => Some(at.event_time()), LoopWake::Idle => None };
        (self.roots.iter().any(|root| root.due), wake)
    }

    /// Run the loop for SPAN; the frames the first window drew.
    fn run(&mut self, span: Duration) -> usize {
        let (end, before) = (self.now.plus(span), self.roots[0].drawn.len());
        loop {
            match self.pass() {
                (true, _) => for root in self.roots.iter_mut().filter(|root| root.due) {
                    let failed = root.failed.len();
                    root.draw(&mut self.coordinator, self.now);
                    // A redraw asked for again comes with the next refresh.
                    if root.failed.len() > failed { self.now = self.now.plus(frame_interval(root.hz)); }
                },
                (_, Some(wake)) if wake < end => {
                    self.wakes += 1;
                    self.now = wake.plus(Duration::from_micros(300));
                }
                _ => break,
            }
        }
        self.now = self.now.max(end);
        self.roots[0].drawn.len() - before
    }

    fn moved(&self, id: u64) -> f64 { self.roots[0].moved(id) }
}

fn logo(moving: bool, epoch: u64) -> TextAnimation {
    TextAnimation { window: 1, top: 0, cols: 10, rows: 4, fps: 25, moving, still: false,
                    kind: TextAnimationKind::Logo { cell_aspect: 0.5, epoch, colours: LogoColours::default() } }
}

fn shown_scene() -> PageScene {
    let mut scene = PageScene::new();
    scene.shown = page_scenes::landing::geometry(romacs_logo::View { cols: 110, rows: 36, cell_aspect: 0.45 }, kurbo::Size::new(9.0, 20.0), false);
    scene
}

#[test]
fn motion_is_capped_and_never_caught_up() {
    let mut animations = TextAnimations::default();
    let start = observe_platform_now();
    animations.replace(vec![(1, logo(true, 0))]);
    animations.advance(sample(start));
    assert_eq!(animations.running[&1].moved.abs().to_bits(), 0, "the first frame is a still one");
    animations.advance(sample(start.plus(MS * 40)));
    assert!((animations.running[&1].moved - 0.04).abs() < 1e-9);
    // A late frame advances at most 80ms.
    animations.advance(sample(start.plus(MS * 5000)));
    assert!((animations.running[&1].moved - 0.12).abs() < 1e-9);
    // Unfocused it asks for nothing; refocused: a still frame, then on.
    animations.focus(false);
    assert_eq!(animations.motion(), Motion::default());
    animations.focus(true);
    animations.advance(sample(start.plus(MS * 60_000)));
    assert!((animations.running[&1].moved - 0.12).abs() < 1e-9);
}

/// A landing drawn as its cells, which asks at the rate of the loops.
fn cells() -> TextAnimation { TextAnimation { fps: 30, ..logo(true, 0) } }

/// The rest of a landing drawn as its scene, 650 ms, which asks for every
/// refresh, beside OTHERS.
fn show_ending(display: &mut Display, others: &[(u64, TextAnimation)]) {
    display.show([(1, logo(true, 0))].into_iter().chain(others.iter().cloned()).collect());
    let ending = display.root().compositor.text_animations.running.get_mut(&1).unwrap();
    ending.scene = Some(shown_scene());
    ending.moved = ending.animation.kind.settles_after().unwrap() - 0.65;
}

/// Eight loops started 13.7 ms apart draw what one draws, on a whole divisor
/// of the refresh rate.
#[test]
fn loops_share_one_grid_however_they_start() {
    for (hz, fps, expected) in [(165, 60, 33.0), (120, 60, 30.0), (60, 60, 30.0), (75, 60, 25.0),
                                (165, 30, 27.5), (60, 30, 30.0), (165, 25, 165.0 / 7.0)] {
        let one = TextAnimation { fps, ..cells() };
        let mut display = Display::new(hz);
        for count in 1..=8 {
            display.show((0..count).map(|id| (id, one.clone())).collect());
            display.run(Duration::from_micros(13_700));
        }
        display.wakes = 0;
        let frames = display.run(MS * 4000);
        let rate = f64::from(u32::try_from(frames).unwrap()) / 4.0;
        assert!((rate - expected).abs() <= 0.5, "{rate} frames a second at {hz} Hz, {fps} registered");
        assert_eq!(display.wakes, frames, "a wake a frame");
    }
}

/// The union of two rates is the faster one: a one-shot's frames carry the
/// loops beside it, and once it settles the loops' own rate is back.
#[test]
fn one_shots_carry_the_loops_and_then_settle() {
    for hz in [60_u16, 120, 165, 240] {
        // One at every refresh while it plays.
        let refreshes = |ms: usize| usize::from(hz) * ms / 1000;
        let mut display = Display::new(hz);
        show_ending(&mut display, &[]);
        let alone = display.run(MS * 640);
        assert!(alone.abs_diff(refreshes(640)) <= 1, "{alone} at {hz} Hz");
        display.run(MS * 50);
        assert_eq!(display.pass(), (false, None), "settled: no more wakes");
        show_ending(&mut display, &[(2, cells())]);
        let both = display.run(MS * 600);
        assert!(both.abs_diff(refreshes(600)) <= 1, "{both} together at {hz} Hz");
        display.run(MS * 90);
        assert!(display.run(MS * 1000) <= 31, "the loop alone");
    }
}

/// Text of DISPLAY's window starts easing into a new colour, for SPAN.
fn ease(display: &mut Display, span: Duration) {
    use romacs_display_protocol::{Color, face::Face};
    for colour in [Color::WHITE, Color::RED] {
        let mut frame = window_text(1);
        frame.faces.insert(FaceId::new(0), Face { foreground: colour, ..Face::new(FaceId::new(0)) });
        let now = display.now.into_instant();
        display.root().compositor.face_transitions.observe(&frame, now, span);
    }
}

/// Text easing into a new colour shares the loops' frames, one at every
/// refresh, and wakes nothing once it has settled.
#[test]
fn a_face_transition_runs_on_the_same_clock() {
    for loops in [vec![], vec![(1, cells())]] {
        let mut display = Display::new(165);
        ease(&mut display, MS * 1000);
        display.show(loops.clone());
        let easing = display.run(MS * 990);
        assert!(easing.abs_diff(163) <= 1, "{easing}");
        display.run(MS * 50);
        assert_eq!(display.pass().1.is_some(), !loops.is_empty());
    }
}

/// A key's frame is drawn when it comes, moves everything to its time and
/// leaves the grid where it was.
#[test]
fn a_frame_drawn_for_a_key_carries_the_motion() {
    let mut display = Display::new(165);
    display.show(vec![(1, TextAnimation { fps: 33, ..cells() })]);
    let start = display.now;
    display.now = start.plus(MS * 20);
    display.draw();
    assert!((display.moved(1) - 0.02).abs() < 1e-9);
    // The key came between ticks 0 and 1 and moved neither: refresh 5 is next.
    assert_eq!(display.pass(), (false, Some(start.plus(Duration::from_nanos(30_303_031)))));
}

/// Nothing wakes for motion nobody sees, or while a redraw asked for is
/// still to come (a window the compositor shows no more).
#[test]
fn unseen_motion_asks_for_no_wake() {
    let mut display = Display::new(165);
    display.show(vec![(1, cells())]);
    assert!(display.pass().1.is_some());
    display.root().compositor.focus_animations(false);
    assert_eq!(display.pass(), (false, None), "unfocused");
    display.root().compositor.focus_animations(true);
    display.root().compositor.occlude_animations(true);
    assert_eq!(display.pass(), (false, None), "occluded");
    display.root().compositor.occlude_animations(false);
    display.now = display.now.plus(MS * 500);
    assert_eq!(display.pass(), (true, None), "due: one request");
    display.now = display.now.plus(MS * 500);
    assert_eq!(display.pass(), (false, None), "still to be drawn");
    display.draw();
    assert!(display.pass().1.is_some());
    display.root().compositor.text_animations.paint(&mut Arc::new(window_text(2)));
    assert_eq!(display.pass(), (false, None), "out of view");
}

#[test]
fn a_frame_keeps_motion_unless_it_starts_a_new_epoch_and_drops_what_it_omits() {
    let mut animations = TextAnimations::default();
    let start = observe_platform_now();
    animations.replace(vec![(1, logo(true, 0))]);
    animations.advance(sample(start));
    animations.advance(sample(start.plus(MS * 40)));
    animations.replace(vec![(1, logo(false, 0))]);
    assert_eq!(animations.motion(), Motion::default(), "paused");
    assert!((animations.running[&1].moved - 0.04).abs() < 1e-9);
    animations.replace(vec![(1, logo(true, 1))]);
    assert_eq!(animations.running[&1].moved.abs().to_bits(), 0);
    animations.replace(vec![]);
    assert!(animations.is_empty());
}

#[test]
fn cell_painting_invalidates_layout_identity() {
    let mut animations = TextAnimations::default();
    let mut frame = FrameGlyphBuffer::new();
    frame.layout_identity = 7;
    let mut frame = Arc::new(frame);
    animations.paint(&mut frame);
    assert_eq!(frame.layout_identity, 7, "nothing painted over it");
    animations.replace(vec![(1, logo(true, 0))]);
    animations.paint(&mut frame);
    assert_eq!(frame.layout_identity, 0, "a retained root must not stand in for it");
}

/// Window WINDOW's text "ab R cd" on a row at Y 100, its bytes from its row's start.
fn window_text(window: u64) -> FrameGlyphBuffer {
    use romacs_display_protocol::face::BoxVerticalEdges;
    use romacs_display_protocol::frame_glyphs::GlyphRowRole;
    use romacs_display_protocol::types::{DisplayWindowId, FaceId};
    let mut frame = FrameGlyphBuffer::new();
    frame.char_width = 8.0;
    let mut frame_b = romacs_display_protocol::FrameGlyphBuilder::new(&mut frame);
    frame_b.set_draw_context(DisplayWindowId::new(window.try_into().unwrap()), GlyphRowRole::Text, None);
    for (c, ch) in (0u16..).zip("ab R cd".chars()) {
        frame_b.add_char(ch, (f32::from(c) * 8.0, 100.0, 3), (8.0, 16.0, 12.0), FaceId::new(0), BoxVerticalEdges::Both);
        frame_b.edit_last_glyph(|glyph| if let romacs_display_protocol::frame_glyphs::FrameGlyph::Char { byte, .. } = glyph { *byte = Some(u32::from(c)); });
    }
    frame
}

/// A window that shows the landing, whole or in a few rows beside a file, is
/// free once it has played, however many frames editing sends meanwhile.
#[test]
fn a_landing_plays_once_whatever_is_edited_beside_it() {
    for rows in [28, 3] {
        let mut display = Display::new(60);
        let landing = TextAnimation { rows, ..logo(true, 0) };
        for ms in (0..20_000).step_by(50) {
            // A command every 50 ms, each with a frame of its own.
            display.show(vec![(1, landing.clone())]);
            if ms > 13_100 { assert_eq!(display.pass(), (false, None), "{rows} rows at {ms} ms"); }
            display.run(MS * 50);
        }
        assert!((13.0..13.1).contains(&display.moved(1)));
        display.show(vec![(1, TextAnimation { rows, ..logo(true, 1) })]);
        assert!(display.pass().1.is_some(), "played again");
    }
}

/// A pause holds the landing where it is, however long, and what is left of
/// its motion plays after.
#[test]
fn a_paused_landing_resumes_and_still_settles() {
    let mut display = Display::new(60);
    let mut play = |ms: u32, moving: bool| {
        display.show(vec![(1, logo(moving, 0))]);
        display.run(MS * ms);
        (display.moved(1), display.pass() != (false, None))
    };
    let (played, runs) = play(5_000, true);
    assert!((4.9..5.0).contains(&played) && runs);
    assert_eq!(play(25_000, false), (played, false), "paused");
    assert!(play(5_000, true).1, "it has 3 s left");
    let (settled, runs) = play(5_000, true);
    assert!(settled >= 13.0 && !runs, "settled at {settled}");
}

/// Every way a draw fails: motion asks for no frame of its own until the
/// failure's own recovery drew one, and the one-shot nobody saw plays then.
#[test]
fn failed_draws_hold_motion_until_one_is_seen() {
    use SubmissionResult::{AwaitingContent, Occluded, Skipped, SurfaceLost, Timeout};
    for result in [Timeout, SurfaceLost, Skipped, AwaitingContent, Occluded] {
        let mut display = Display::new(165);
        show_ending(&mut display, &[]);
        display.run(MS * 30);
        let (seen, moved) = (display.root().drawn.len(), display.moved(1));
        display.root().failing = vec![result; 8].into();
        for _ in 0..50 {
            if display.root().failing.is_empty() { break; }
            display.run(MS * 10);
        }
        if matches!(result, AwaitingContent | Occluded) {
            // Nothing asks again before a scene, or its exposure.
            assert_eq!(display.root().failed.len(), 1, "{result:?}");
            assert_eq!(display.pass(), (false, None), "{result:?}");
            display.root().failing.clear();
            if result == Occluded {
                let Display { coordinator, roots, .. } = &mut display;
                roots[0].occlude(coordinator, false);
                assert!(display.pass().0, "exposed");
            }
            display.draw();
        } else {
            assert_eq!(display.root().failed.len(), 8, "{result:?}");
        }
        // One step before the first failure, and what these passes drew since.
        assert!(display.moved(1) - moved <= 0.04, "{result:?} lost {} s", display.moved(1) - moved);
        display.run(MS * 800);
        let played = display.root().drawn.len() - seen;
        assert!((97..=109).contains(&played), "{result:?}: {played} frames of what was left");
        assert_eq!(display.pass(), (false, None), "{result:?}: settled");
    }
}

/// A surface that times out for a second while text eases is tried at the
/// timeout's pace alone; the frame that gets through settles the text.
#[test]
fn a_pending_face_transition_waits_out_timeouts() {
    let mut display = Display::new(165);
    display.show(vec![]);
    ease(&mut display, MS * 200);
    display.draw();
    display.root().failing = vec![SubmissionResult::Timeout; 1000].into();
    display.run(MS * 1000);
    let failed = std::mem::take(&mut display.root().failed);
    assert!((18..=20).contains(&failed.len()), "{} tries in a second", failed.len());
    for pair in failed.windows(2) { assert!(pair[1].saturating_since(pair[0]) >= MS * 50); }
    display.root().failing.clear();
    assert_eq!(display.run(MS * 100), 1, "one frame settles it");
    assert_eq!(display.pass(), (false, None));
}

/// A redraw the platform never answered (its window went dark) holds motion
/// without a wake; exposure asks again.
#[test]
fn an_unanswered_redraw_is_asked_for_again_on_exposure() {
    let mut display = Display::new(165);
    display.show(vec![(1, cells())]);
    display.now = display.now.plus(MS * 50);
    assert!(display.pass().0);
    for _ in 0..10 {
        display.now = display.now.plus(MS * 500);
        assert_eq!(display.pass(), (false, None), "one request is enough");
    }
    let moved = display.moved(1);
    let Display { coordinator, roots, .. } = &mut display;
    roots[0].occlude(coordinator, true);
    roots[0].occlude(coordinator, false);
    assert!(display.run(MS * 1000).abs_diff(28) <= 1, "and it moves on");
    assert!((0.9..1.0).contains(&(display.moved(1) - moved)), "from where it stopped");
}

/// Each native window keeps a clock of its own, at its monitor's rate and on
/// the new one's once it moves there, through a loss of focus and an occlusion.
#[test]
fn each_root_keeps_its_own_clock_on_its_own_monitor() {
    let mut landing = Root::new(1, 120);
    landing.compositor.text_animations.replace(vec![(1, logo(true, 0))]);
    landing.compositor.text_animations.running.get_mut(&1).unwrap().scene = Some(shown_scene());
    let mut looping = Root::new(2, 240);
    looping.compositor.text_animations.replace(vec![(1, cells())]);
    let mut display = Display::with(vec![landing, looping]);
    let Display { coordinator, roots, now, .. } = &mut display;
    for root in roots { root.draw(coordinator, *now); }

    let second = |display: &mut Display| {
        let before = display.roots[1].drawn.len();
        let landing = display.run(MS * 1000);
        (landing, display.roots[1].drawn.len() - before)
    };
    let near = |(a, b): (usize, usize), (x, y)| a.abs_diff(x) <= 1 && b.abs_diff(y) <= 1;
    let frames = second(&mut display);
    assert!(near(frames, (120, 30)), "{frames:?} at 120 and 240 Hz");
    display.roots[1].hz = NonZeroU16::new(75).unwrap();
    let frames = second(&mut display);
    assert!(near(frames, (120, 25)), "{frames:?}: the second window moved to 75 Hz");

    // Focus and exposure: no frame while it is lost, and no catching up.
    for lost in ["focus", "sight"] {
        let halt = |display: &mut Display, halted: bool| {
            let Display { coordinator, roots, .. } = display;
            if lost == "focus" { roots[1].compositor.focus_animations(!halted) } else { roots[1].occlude(coordinator, halted) }
        };
        let moved = display.roots[1].moved(1);
        halt(&mut display, true);
        let frames = second(&mut display);
        assert!(near(frames, (120, 0)), "{frames:?} without {lost}");
        halt(&mut display, false);
        let start = display.roots[1].drawn.len();
        display.run(MS * 1);
        assert_eq!(display.roots[1].drawn.len(), start + 1, "at once with {lost} back");
        assert!((display.roots[1].moved(1) - moved).abs() < 1e-9, "where it stopped");
        assert!(near(second(&mut display), (120, 25)), "and on");
    }
}

/// The app's own draw path, whose surface is not there: however often it
/// fails, it plays nothing past the first try.
#[test]
fn a_draw_that_fails_plays_nothing_more() {
    let mut app = crate::render_thread::runtime_tests::make_test_app();
    let animations = |app: &mut crate::render_thread::RenderApp| -> f64 {
        app.frame_windows.get(0).unwrap().render.compositor.text_animations.running[&1].moved
    };
    let compositor = &mut app.frame_windows.get_mut(0).unwrap().render.compositor;
    compositor.text_animations.replace(vec![(1, cells())]);
    compositor.text_animations.advance(sample(observe_platform_now()));
    app.draw_frame(0);
    let lost = animations(&mut app);
    for _ in 0..3 {
        std::thread::sleep(MS * 5);
        app.draw_frame(0);
        assert_eq!(animations(&mut app).to_bits(), lost.to_bits());
    }
}

/// Out of its window's view it is hidden and asks for no frames, its motion
/// kept, until a frame shows it: a still first frame, then on.
#[test]
fn a_landing_out_of_view_stops_until_it_shows_again() {
    let mut animations = TextAnimations::default();
    animations.replace(vec![(1, cells())]);
    let start = observe_platform_now();
    animations.advance(sample(start));
    animations.advance(sample(start.plus(MS * 40)));
    let moved = animations.running[&1].moved;
    animations.paint(&mut Arc::new(window_text(2)));
    assert_eq!((animations.drawn(1), animations.motion()), (Some(Drawn::Hidden), Motion::default()));
    let later = start.plus(MS * 2000);
    animations.advance(sample(later));
    animations.paint(&mut Arc::new(window_text(1)));
    assert_ne!(animations.motion(), Motion::default());
    animations.advance(sample(later));
    assert_eq!(animations.running[&1].moved.to_bits(), moved.to_bits(), "never caught up");
}

#[test]
fn the_braille_entrance_respects_pause_and_reduced_motion() {
    let mut animation = logo(true, 0);
    animation.cols = 80;
    animation.rows = 28;
    let sparks = animation.cells(0.35);
    animation.moving = false;
    assert_eq!(animation.cells(0.35), sparks);
    animation.still = true;
    let view = romacs_logo::View { cols: 80, rows: 28, cell_aspect: 0.5 };
    assert_eq!(animation.cells(0.35), romacs_logo::frame(view, 0.0));
    assert_ne!(animation.cells(0.35), sparks);
    animation.still = false;
    assert_eq!(animation.cells(13.0), romacs_logo::frame(view, 0.0), "it ends on its still frame");
}

#[test]
fn the_launch_logo_has_no_fallback_clock_and_retires_at_handoff() {
    let mut animations = TextAnimations::default();
    let mut launch = logo(true, 0);
    launch.kind = TextAnimationKind::LaunchLogo { colours: LogoColours::default() };
    launch.fps = 0;
    animations.replace(vec![(0, launch)]);
    assert_eq!(animations.motion(), Motion::default(), "no GPU placement, no frame demand");
    animations.running.get_mut(&0).unwrap().scene = Some(shown_scene());
    assert_eq!(animations.motion(), Motion::looping(LOOP_RATE));
    animations.occlude(true);
    assert_eq!(animations.motion(), Motion::default());
    animations.occlude(false);
    assert_eq!(animations.motion(), Motion::looping(LOOP_RATE));
    let retired = animations.replace(vec![]);
    assert_eq!(animations.motion(), Motion::default());
    assert_eq!(retired.len(), 1);
}

/// The landing plays at the one-shots' rate as a scene; its cells, where the
/// GPU refused it, at the rate it registered.
#[test]
fn a_failed_scene_keeps_the_rate_of_its_cells() {
    let mut animations = TextAnimations::default();
    animations.replace(vec![(1, logo(true, 0))]);
    animations.running.get_mut(&1).unwrap().scene = Some(shown_scene());
    assert_eq!(animations.motion(), Motion::every_refresh());
    animations.running.get_mut(&1).unwrap().scene.as_mut().unwrap().failed = true;
    assert_eq!(animations.motion(), Motion::looping(25));
}
