//! The loading screen's logo as its window draws it over its frame
//! (`romacs_display_protocol::launch_logo`): its motion time and its scene
//! (`scene.rs`).  Nothing here waits for the evaluator, which is busy
//! starting: the window's clock (`motion_clock`) asks for the frames, and
//! every draw, whatever it is for, moves the logo on and paints it over its
//! copy of the current frame.
//!
//! It moves only while the window has focus and is not occluded.  Motion
//! stops at once, and starts again with a still first frame: a hidden
//! workspace or a lost focus costs nothing and is never caught up.
//!
//! Where the renderer allows no dynamic effects, or the GPU refuses the
//! scene, the frame's own still cells show.
use romacs_display_protocol::frame_time::{EventTime, FrameSample};
use romacs_display_protocol::FrameGlyphBuffer;
use romacs_display_protocol::launch_logo::{LaunchLogo, clear};
use romacs_display_protocol::types::Point;
use romacs_renderer_wgpu::WgpuRenderer;
use std::sync::Arc;
use std::time::Duration;

use super::motion_clock::Motion;
use scene::Scene;

mod mark;
mod scene;

/// Most motion one frame advances, however late it is.
const MAX_STEP: Duration = Duration::from_millis(80);

struct Running {
    logo: LaunchLogo,
    /// Seconds of motion so far.
    moved: f64,
    /// The frame that last moved it; None after a stop.
    last: Option<EventTime>,
    /// What draws it on the GPU.
    scene: Option<Scene>,
}

impl Running {
    fn advance(&mut self, sample: FrameSample) {
        // The first frame after a stop is the one it stopped at.
        if let Some(last) = self.last {
            self.moved += sample.since(last).min(MAX_STEP.max(sample.interval())).as_secs_f64();
        }
        self.last = Some(sample.frame_time());
    }
}

/// The logo of one window, if it is the loading screen's.
#[derive(Default)]
pub(crate) struct LogoView {
    running: Option<Running>,
    unfocused: bool,
    occluded: bool,
}

impl LogoView {
    /// Show LOGO from now on, or none.  The scene of one that goes is freed
    /// at once: a hidden or closing window may never prepare another frame.
    pub(super) fn install(&mut self, logo: Option<LaunchLogo>, renderer: Option<&mut WgpuRenderer>) {
        let retired = self.replace(logo);
        if let (Some(scene), Some(renderer)) = (retired, renderer) { scene.free(renderer); }
    }

    /// The logo of a new frame, which goes on with the motion and the scene
    /// of the last frame's; the scene of one that is gone.
    fn replace(&mut self, logo: Option<LaunchLogo>) -> Option<Scene> {
        let before = self.running.take();
        let Some(logo) = logo else { return before.and_then(|r| r.scene) };
        self.running = Some(match before {
            Some(before) => Running { logo, ..before },
            None => Running { logo, moved: 0.0, last: None, scene: None },
        });
        None
    }

    /// Bring its scene to its motion time in FRAME, where GPU allows one.
    pub(super) fn prepare(&mut self, frame: &FrameGlyphBuffer, gpu: bool, pointer: Option<Point>, scale: f32, renderer: &mut WgpuRenderer) {
        let Some(running) = self.running.as_mut() else { return };
        if !gpu {
            if let Some(scene) = running.scene.take() { scene.free(renderer); }
            return;
        }
        running.scene.get_or_insert_with(Scene::new).prepare(frame, &running.logo, running.moved, pointer, scale, renderer);
    }

    pub(super) fn focus(&mut self, focused: bool) {
        self.unfocused = !focused;
        if !focused { self.stop(); }
    }

    pub(super) fn occlude(&mut self, occluded: bool) {
        self.occluded = occluded;
        if occluded { self.stop(); }
    }

    /// Hold it where it is: the next frame drawn shows it there.
    pub(super) fn stop(&mut self) {
        if let Some(running) = &mut self.running { running.last = None; }
    }

    fn halted(&self) -> bool { self.unfocused || self.occluded }

    /// What it asks of the window's clock: nothing where its still cells show.
    pub(super) fn motion(&self) -> Motion {
        let moves = |r: &Running| !r.logo.still && r.scene.as_ref().is_some_and(Scene::shows);
        if !self.halted() && self.running.as_ref().is_some_and(moves) { Motion::looping() } else { Motion::default() }
    }

    /// Move it on to the frame about to be drawn.
    pub(super) fn advance(&mut self, sample: FrameSample) {
        if self.halted() { return; }
        if let Some(running) = self.running.as_mut().filter(|r| !r.logo.still) { running.advance(sample); }
    }

    /// Paint its scene over FRAME, in place of its cells.
    pub(super) fn paint(&self, frame: &mut Arc<FrameGlyphBuffer>) {
        let Some(running) = &self.running else { return };
        let Some((mark, word)) = running.scene.as_ref().and_then(|scene| scene.picture(frame, &running.logo)) else { return };
        let frame = Arc::make_mut(frame);
        // A picture kept of the root must not stand in for this one.
        frame.layout_identity = 0;
        clear(frame, &running.logo);
        frame.rows.push(mark);
        frame.wordmark = Some(word);
    }
}

#[cfg(test)]
#[path = "launch_logo/tests/clock_test.rs"]
mod tests;
