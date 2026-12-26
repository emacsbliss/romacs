//! The text animations a window draws over its evaluator frame
//! (`romacs_display_protocol::text_animation`): their pace, their motion
//! time and the cells of the frame they reached.  Nothing here runs Lisp
//! or waits for the evaluator: the window's clock (`motion_clock`) asks for
//! the frames, and every draw, whatever it is for, moves them on and paints
//! them over its copy of the current frame.
//!
//! An animation moves only while Lisp says it may (`moving`) and the
//! window has focus and is not occluded.  Motion stops at once, and starts
//! again with a still first frame: a pause, a hidden workspace or a lost
//! focus costs nothing and is never caught up.
//!
//! Where the renderer allows dynamic effects (a GPU), an animation is drawn
//! as a page scene (`page_scenes.rs`) over its blanked cells; elsewhere, and
//! if the GPU refuses the scene, as its cells.  The landing, once it has
//! settled, asks for no more frames; its mark moves again only while it turns
//! to the pointer. Under `ROMACS_DIAGNOSTICS=1` each change of how an
//! animation is drawn (scene and where, cells, or out of view) is a line on
//! stderr.
use super::frame_stats::write_message;
use romacs_display_protocol::frame_time::{EventTime, FrameSample};
use romacs_display_protocol::FrameGlyphBuffer;
use romacs_display_protocol::types::Point;
use romacs_display_protocol::text_animation::{TextAnimation, clear, paint};
use romacs_renderer_wgpu::WgpuRenderer;
use std::collections::BTreeMap;
use std::sync::Arc;
use std::time::Duration;

use super::motion_clock::{LOOP_RATE, Motion};
use super::page_scenes::{self, PageScene};

/// Most motion one frame advances, however late it is.
const MAX_STEP: Duration = Duration::from_millis(80);

struct Running {
    animation: TextAnimation,
    /// Seconds of motion so far.
    moved: f64,
    /// The frame that last moved it; None after a stop.
    last: Option<EventTime>,
    /// The cells for `moved`, computed once per frame reached.
    cells: Option<(f64, Vec<romacs_logo::Cell>)>,
    /// The scene drawing it on the GPU.
    scene: Option<PageScene>,
    /// How the last painted frame drew it.
    drawn: Option<Drawn>,
}

/// How a frame draws an animation.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) enum Drawn {
    /// As its scene, in this frame rectangle.
    Scene(kurbo::Rect),
    /// As its cells.
    Cells,
    /// Not at all: its block is out of its window's view.
    Hidden,
}

impl Running {
    fn drawn_as_scene(&self) -> bool {
        self.scene.as_ref().is_some_and(|s| s.shown.is_some() && !s.failed)
    }

    /// Whether it moves by itself, or turns to POINTER.
    fn runs(&self, halted: bool, pointer: Option<Point>) -> bool {
        self.animation.moving && !halted
            && (self.animation.kind.settles_after().is_none_or(|end| self.moved < end)
                || self.drawn_as_scene() && self.scene.as_ref().is_some_and(|scene| scene.leans(pointer)))
    }

    /// When it next changes what it shows, while it moves.  A loop keeps its
    /// registered rate where that is lower than the clock's; one drawn only
    /// by the GPU registers none.
    fn motion(&self) -> Motion {
        match self.animation.fps {
            _ if self.drawn_as_scene() && self.animation.kind.settles_after().is_some() => Motion::every_refresh(),
            0 if self.drawn_as_scene() => Motion::looping(LOOP_RATE),
            fps => Motion::looping(fps),
        }
    }

    fn advance(&mut self, sample: FrameSample) {
        // The first frame after a stop is the one it stopped at.
        if let Some(last) = self.last {
            // A wait it asked for, up to a refresh longer, is motion, not lateness.
            let period = Duration::from_secs(1).checked_div(self.animation.fps).unwrap_or_default();
            self.moved += sample.since(last).min(MAX_STEP.max(period + sample.interval())).as_secs_f64();
        }
        self.last = Some(sample.frame_time());
    }

    /// Whether the last painted frame drew it so a tick shows: not out of
    /// view.  Before any frame was painted, it may.
    fn drawable(&self) -> bool {
        match self.drawn {
            Some(Drawn::Hidden) => false,
            Some(Drawn::Cells) => self.animation.fps != 0,
            _ => true,
        }
    }

    /// Whether it moves now: it runs (`Self::runs`) and is drawn.  One out
    /// of view asks for no frames until a frame shows it again.
    fn moves(&self, halted: bool, pointer: Option<Point>) -> bool {
        self.drawable() && self.runs(halted, pointer)
    }
}

#[derive(Default)]
pub(crate) struct TextAnimations {
    running: BTreeMap<u64, Running>,
    unfocused: bool,
    occluded: bool,
    /// Where the pointer is in the window, while it is inside.
    pointer: Option<Point>,
}

impl TextAnimations {
    /// Release retired scenes immediately: a hidden or closing window may
    /// never prepare another frame. Device loss drops the entire renderer.
    pub(super) fn install(&mut self, animations: Vec<(u64, TextAnimation)>, renderer: Option<&mut WgpuRenderer>) {
        let retired = self.replace(animations);
        if let Some(renderer) = renderer {
            for scene in retired { scene.free(renderer); }
        }
    }

    /// The animations a new frame names, by key: these and no others.
    /// One that continues its motion keeps its motion time; one under the
    /// same key keeps its scene, which starts its motion over by itself.
    pub(crate) fn replace(&mut self, animations: Vec<(u64, TextAnimation)>) -> Vec<PageScene> {
        let mut retired = Vec::new();
        let mut previous = std::mem::take(&mut self.running);
        for (id, animation) in animations {
            let (scene, drawn, before) = match previous.remove(&id) {
                Some(mut r) => (r.scene.take(), r.drawn, Some(r).filter(|r| r.animation.continues(&animation))),
                None => (None, None, None),
            };
            let moved = before.as_ref().map_or(0.0, |r| r.moved);
            let last = before.as_ref().and_then(|r| r.last).filter(|_| animation.moving);
            let cells = before.filter(|r| r.animation == animation).and_then(|r| r.cells);
            self.running.insert(id, Running { animation, moved, last, cells, scene, drawn });
        }
        retired.extend(previous.into_values().filter_map(|r| r.scene));
        retired
    }

    /// Bring the scene of every animation to its motion time in FRAME, where
    /// GPU allows it; the others are drawn as cells.
    pub(crate) fn prepare_scenes(&mut self, frame: &FrameGlyphBuffer, gpu: bool,
                                 pointer: Option<Point>, scale: f32, renderer: &mut WgpuRenderer) {
        self.pointer = pointer;
        for running in self.running.values_mut() {
            if !gpu {
                if let Some(scene) = running.scene.take() { scene.free(renderer); }
                continue;
            }
            let scene = running.scene.get_or_insert_with(PageScene::new);
            if !scene.failed { scene.prepare(frame, &running.animation, running.moved, pointer, scale, renderer); }
        }
    }

    pub(crate) fn focus(&mut self, focused: bool) { self.halt_if(!focused, |s| &mut s.unfocused); }

    pub(crate) fn occlude(&mut self, occluded: bool) { self.halt_if(occluded, |s| &mut s.occluded); }

    fn halt_if(&mut self, halted: bool, flag: impl Fn(&mut Self) -> &mut bool) {
        *flag(self) = halted;
        if halted { self.stop(); }
    }

    /// Hold them where they are: the next frame drawn shows them there.
    pub(crate) fn stop(&mut self) {
        for running in self.running.values_mut() { running.last = None; }
    }

    /// The pointer's place in the window, none outside it.
    pub(super) fn point(&mut self, pointer: Option<Point>) { self.pointer = pointer; }

    fn halted(&self) -> bool { self.unfocused || self.occluded }

    /// What those that move ask of the window's clock.
    pub(super) fn motion(&self) -> Motion {
        self.running.values().filter(|r| r.moves(self.halted(), self.pointer))
            .fold(Motion::default(), |all, r| all.and(r.motion()))
    }

    /// Move them on to the frame about to be drawn.
    pub(crate) fn advance(&mut self, sample: FrameSample) {
        let (halted, pointer) = (self.halted(), self.pointer);
        for running in self.running.values_mut().filter(|r| r.moves(halted, pointer)) {
            running.advance(sample);
        }
    }

    /// Paint them over FRAME, in key order: later ones see earlier ones' edits.
    pub(crate) fn paint(&mut self, frame: &mut Arc<FrameGlyphBuffer>) {
        if self.running.is_empty() { return; }
        let frame = Arc::make_mut(frame);
        frame.layout_identity = 0;
        for running in self.running.values_mut() { running.paint(frame); }
    }

    #[cfg(test)]
    pub(crate) fn is_empty(&self) -> bool { self.running.is_empty() }

    /// How the last painted frame drew animation ID.
    #[cfg(test)]
    pub(crate) fn drawn(&self, id: u64) -> Option<Drawn> { self.running.get(&id).and_then(|r| r.drawn) }
}

impl Running {
    /// Paint its scene or its cells over FRAME.
    fn paint(&mut self, frame: &mut FrameGlyphBuffer) {
        let block = page_scenes::block(frame, &self.animation);
        let shown = self.scene.as_ref().zip(block)
            .and_then(|(scene, block)| scene.picture(frame, &self.animation, self.moved, &block));
        self.report(match (&shown, block) {
            (Some(scene), _) => Drawn::Scene(scene.at),
            (_, Some(_)) => Drawn::Cells,
            (_, None) => Drawn::Hidden,
        });
        if let Some(scene) = shown {
            // The scene covers the block: its cells are taken out, not
            // blanked, so a tick draws the scene and the rest alone.
            clear(frame, &self.animation);
            frame.rows.push(scene.mark);
            frame.wordmarks.push(scene.word);
            return;
        }
        let moved = self.moved;
        if self.cells.as_ref().map(|(at, _)| *at) != Some(moved) {
            self.cells = Some((moved, self.animation.cells(moved)));
        }
        if let Some((_, cells)) = &self.cells { paint(frame, &self.animation, cells); }
    }

    /// Keep how this frame draws it; say so when that changed.  Once it is
    /// no longer drawn its clock stops: it keeps its motion and starts
    /// again with a still first frame when a frame shows it again.
    fn report(&mut self, drawn: Drawn) {
        if self.drawn == Some(drawn) { return; }
        self.drawn = Some(drawn);
        if !self.drawable() { self.last = None; }
        if !super::diagnostics() { return; }
        let window = self.animation.window;
        match drawn {
            Drawn::Scene(r) => write_message(format_args!(
                "romacs-text-animation: window={window} drawn=scene x={} y={} width={} height={}", r.x0, r.y0, r.width(), r.height())),
            Drawn::Cells => write_message(format_args!("romacs-text-animation: window={window} drawn=cells")),
            Drawn::Hidden => write_message(format_args!("romacs-text-animation: window={window} drawn=hidden")),
        }
    }
}

#[cfg(test)]
mod tests;
