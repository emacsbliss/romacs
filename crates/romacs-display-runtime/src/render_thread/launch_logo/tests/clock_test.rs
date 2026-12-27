use super::*;
use crate::render_thread::frame_compositor::FrameCompositor;
use crate::render_thread::frame_sched::{
    FrameCoordinator, FrameTick, LoopWake, NativeWindowId, PacingAction, SubmissionResult, frame_interval,
};
use romacs_display_protocol::FaceId;
use romacs_display_protocol::frame_time::observe_platform_now;
use romacs_display_protocol::launch_logo::LogoColours;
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
        self.compositor.logo.advance(plan.tick.sample());
        if result == SubmissionResult::Submitted {
            self.compositor.face_transitions.paint(&mut Arc::new(FrameGlyphBuffer::new()), now.into_instant());
            self.drawn.push(now);
        } else {
            self.compositor.logo.stop();
            self.failed.push(now);
        }
        self.asked = coordinator.finish_frame(self.id, &plan, result, now) == PacingAction::RequestRedraw;
    }

    fn occlude(&mut self, coordinator: &mut FrameCoordinator, occluded: bool) {
        self.compositor.occlude_animations(occluded);
        self.asked = coordinator.set_occluded(self.id, occluded) == PacingAction::RequestRedraw;
    }

    fn moved(&self) -> f64 { moved(&self.compositor.logo) }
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

    /// A window of HZ that shows the logo and has drawn its first frame.
    fn moving(hz: u16) -> Self {
        let mut display = Self::new(hz);
        display.root().compositor.logo = LogoView::moving();
        display.draw();
        display
    }

    fn draw(&mut self) { self.roots[0].draw(&mut self.coordinator, self.now); }

    /// One pass of the loop: whether a frame was asked for since the last,
    /// and its next wake.
    fn pass(&mut self) -> (bool, Option<EventTime>) {
        for root in &mut self.roots {
            let motion = root.compositor.motion(true);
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

    fn moved(&self) -> f64 { self.roots[0].moved() }
}

fn logo() -> LaunchLogo {
    LaunchLogo { window: 1, cols: 110, rows: 36, still: false, colours: LogoColours::default() }
}

fn moved(view: &LogoView) -> f64 { view.running.as_ref().unwrap().moved }

impl LogoView {
    /// One whose logo was drawn as its scene, and moves.
    pub(in crate::render_thread) fn moving() -> Self {
        Self { running: Some(Running { logo: logo(), moved: 0.0, last: None, scene: Some(Scene::shown()) }), ..Self::default() }
    }
}

#[test]
fn motion_is_capped_and_never_caught_up() {
    let mut view = LogoView::moving();
    let start = observe_platform_now();
    view.advance(sample(start));
    assert_eq!(moved(&view).abs().to_bits(), 0, "the first frame is a still one");
    view.advance(sample(start.plus(MS * 40)));
    assert!((moved(&view) - 0.04).abs() < 1e-9);
    // A late frame advances at most 80ms.
    view.advance(sample(start.plus(MS * 5000)));
    assert!((moved(&view) - 0.12).abs() < 1e-9);
    // Unfocused it asks for nothing; refocused: a still frame, then on.
    view.focus(false);
    assert_eq!(view.motion(), Motion::default());
    view.focus(true);
    view.advance(sample(start.plus(MS * 60_000)));
    assert!((moved(&view) - 0.12).abs() < 1e-9);
}

/// It asks for frames only as its scene; each repaint of the progress goes
/// on with both, and the session's first frame, which has no logo, ends them.
#[test]
fn the_logo_goes_on_over_repaints_and_retires_at_handoff() {
    let mut view = LogoView::default();
    view.replace(Some(logo()));
    assert_eq!(view.motion(), Motion::default(), "its still cells ask for no frame");
    let mut view = LogoView::moving();
    let start = observe_platform_now();
    view.advance(sample(start));
    view.advance(sample(start.plus(MS * 40)));
    assert!(view.replace(Some(logo())).is_none());
    assert_eq!(view.motion(), Motion::looping());
    assert!((moved(&view) - 0.04).abs() < 1e-9);
    view.replace(Some(LaunchLogo { still: true, ..logo() }));
    assert_eq!(view.motion(), Motion::default(), "a failed launch holds it");
    assert!(view.replace(None).is_some(), "its scene is there to free");
    assert_eq!(view.motion(), Motion::default());
}

/// A loop draws on a whole divisor of the refresh rate, a wake a frame.
#[test]
fn a_loop_draws_at_a_divisor_of_the_refresh_rate() {
    for (hz, expected) in [(165, 132_usize), (120, 120), (60, 120), (75, 100)] {
        let mut display = Display::moving(hz);
        let frames = display.run(MS * 4000);
        assert!(frames.abs_diff(expected) <= 2, "{frames} frames in 4 s at {hz} Hz");
        assert_eq!(display.wakes, frames, "a wake a frame");
    }
}

/// Text of DISPLAY's window starts easing into a new colour, for SPAN.
fn ease(display: &mut Display, span: Duration) {
    use romacs_display_protocol::{Color, face::Face};
    for colour in [Color::WHITE, Color::RED] {
        let mut frame = window_text();
        frame.faces.insert(FaceId::new(0), Face { foreground: colour, ..Face::new(FaceId::new(0)) });
        let now = display.now.into_instant();
        display.root().compositor.face_transitions.observe(&frame, now, span);
    }
}

/// Text easing into a new colour draws at every refresh, frames that carry a
/// loop beside it; once it has settled the loop's own rate is back, or none.
#[test]
fn a_face_transition_carries_the_loops_and_then_settles() {
    for hz in [60_u16, 120, 165, 240] {
        for looping in [false, true] {
            let mut display = if looping { Display::moving(hz) } else { Display::new(hz) };
            ease(&mut display, MS * 1000);
            display.draw();
            let easing = display.run(MS * 990);
            assert!(easing.abs_diff(usize::from(hz) * 990 / 1000) <= 1, "{easing} at {hz} Hz");
            display.run(MS * 50);
            assert_eq!(display.pass().1.is_some(), looping);
            assert!(display.run(MS * 1000) <= if looping { 34 } else { 0 }, "the loop alone");
        }
    }
}

/// A key's frame is drawn when it comes, moves everything to its time and
/// leaves the grid where it was.
#[test]
fn a_frame_drawn_for_a_key_carries_the_motion() {
    let mut display = Display::moving(165);
    let start = display.now;
    display.now = start.plus(MS * 20);
    display.draw();
    assert!((display.moved() - 0.02).abs() < 1e-9);
    // The key came between ticks 0 and 1 and moved neither: refresh 5 is next.
    assert_eq!(display.pass(), (false, Some(start.plus(Duration::from_nanos(30_303_031)))));
}

/// Nothing wakes for motion nobody sees, or while a redraw asked for is
/// still to come (a window the compositor shows no more).
#[test]
fn unseen_motion_asks_for_no_wake() {
    let mut display = Display::moving(165);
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
}

/// Window 1's text "ab R cd" on a row at Y 100, its bytes from its row's start.
fn window_text() -> FrameGlyphBuffer {
    use romacs_display_protocol::face::BoxVerticalEdges;
    use romacs_display_protocol::frame_glyphs::GlyphRowRole;
    use romacs_display_protocol::types::DisplayWindowId;
    let mut frame = FrameGlyphBuffer::new();
    frame.char_width = 8.0;
    let mut frame_b = romacs_display_protocol::FrameGlyphBuilder::new(&mut frame);
    frame_b.set_draw_context(DisplayWindowId::new(1), GlyphRowRole::Text, None);
    for (c, ch) in (0u16..).zip("ab R cd".chars()) {
        frame_b.add_char(ch, (f32::from(c) * 8.0, 100.0, 3), (8.0, 16.0, 12.0), FaceId::new(0), BoxVerticalEdges::Both);
        frame_b.edit_last_glyph(|glyph| if let romacs_display_protocol::frame_glyphs::FrameGlyph::Char { byte, .. } = glyph { *byte = Some(u32::from(c)); });
    }
    frame
}

/// Every way a draw fails: motion asks for no frame of its own until the
/// failure's own recovery drew one, and goes on from there.
#[test]
fn failed_draws_hold_motion_until_one_is_seen() {
    use SubmissionResult::{AwaitingContent, Occluded, Skipped, SurfaceLost, Timeout};
    for result in [Timeout, SurfaceLost, Skipped, AwaitingContent, Occluded] {
        let mut display = Display::moving(165);
        display.run(MS * 100);
        let moved = display.moved();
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
        assert!(display.moved() - moved <= 0.07, "{result:?} lost {} s", display.moved() - moved);
        let moved = display.moved();
        let played = display.run(MS * 1000);
        assert!(played.abs_diff(33) <= 2, "{result:?}: {played} frames in the next second");
        assert!((0.9..=1.05).contains(&(display.moved() - moved)), "{result:?}: it goes on");
    }
}

/// A surface that times out for a second while text eases is tried at the
/// timeout's pace alone; the frame that gets through settles the text.
#[test]
fn a_pending_face_transition_waits_out_timeouts() {
    let mut display = Display::new(165);
    display.draw();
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
    let mut display = Display::moving(165);
    display.now = display.now.plus(MS * 50);
    assert!(display.pass().0);
    for _ in 0..10 {
        display.now = display.now.plus(MS * 500);
        assert_eq!(display.pass(), (false, None), "one request is enough");
    }
    let moved = display.moved();
    let Display { coordinator, roots, .. } = &mut display;
    roots[0].occlude(coordinator, true);
    roots[0].occlude(coordinator, false);
    assert!(display.run(MS * 1000).abs_diff(33) <= 1, "and it moves on");
    assert!((0.9..1.0).contains(&(display.moved() - moved)), "from where it stopped");
}

/// Each native window keeps a clock of its own, at its monitor's rate and on
/// the new one's once it moves there, through a loss of focus and an occlusion.
#[test]
fn each_root_keeps_its_own_clock_on_its_own_monitor() {
    let roots = [(1, 120), (2, 240)].map(|(id, hz)| {
        let mut root = Root::new(id, hz);
        root.compositor.logo = LogoView::moving();
        root
    });
    let mut display = Display::with(roots.into());
    let Display { coordinator, roots, now, .. } = &mut display;
    for root in roots { root.draw(coordinator, *now); }

    let second = |display: &mut Display| {
        let before = display.roots[1].drawn.len();
        let first = display.run(MS * 1000);
        (first, display.roots[1].drawn.len() - before)
    };
    let near = |(a, b): (usize, usize), (x, y)| a.abs_diff(x) <= 1 && b.abs_diff(y) <= 1;
    let frames = second(&mut display);
    assert!(near(frames, (30, 30)), "{frames:?} at 120 and 240 Hz");
    display.roots[1].hz = NonZeroU16::new(75).unwrap();
    let frames = second(&mut display);
    assert!(near(frames, (30, 25)), "{frames:?}: the second window moved to 75 Hz");

    // Focus and exposure: no frame while it is lost, and no catching up.
    for lost in ["focus", "sight"] {
        let halt = |display: &mut Display, halted: bool| {
            let Display { coordinator, roots, .. } = display;
            if lost == "focus" { roots[1].compositor.focus_animations(!halted) } else { roots[1].occlude(coordinator, halted) }
        };
        let moved = display.roots[1].moved();
        halt(&mut display, true);
        let frames = second(&mut display);
        assert!(near(frames, (30, 0)), "{frames:?} without {lost}");
        halt(&mut display, false);
        let start = display.roots[1].drawn.len();
        display.run(MS * 1);
        assert_eq!(display.roots[1].drawn.len(), start + 1, "at once with {lost} back");
        assert!((display.roots[1].moved() - moved).abs() < 1e-9, "where it stopped");
        assert!(near(second(&mut display), (30, 25)), "and on");
    }
}

/// The app's own draw path, whose surface is not there: however often it
/// fails, it plays nothing past the first try.
#[test]
fn a_draw_that_fails_plays_nothing_more() {
    let mut app = crate::render_thread::runtime_tests::make_test_app();
    let shown = |app: &crate::render_thread::RenderApp| moved(&app.frame_windows.get(0).unwrap().render.compositor.logo);
    let compositor = &mut app.frame_windows.get_mut(0).unwrap().render.compositor;
    compositor.logo = LogoView::moving();
    compositor.logo.advance(sample(observe_platform_now()));
    app.draw_frame(0);
    let lost = shown(&app);
    for _ in 0..3 {
        std::thread::sleep(MS * 5);
        app.draw_frame(0);
        assert_eq!(shown(&app).to_bits(), lost.to_bits());
    }
}
