//! What a window plays by itself, on its clock's grid: whether it moves, and
//! when the next frame for it is due. The renderer knows what that is: the
//! films in its text and the light on its boxes (`romacs_motion`).
//!
//! The renderer draws it at the time given before a frame
//! ([`RenderApp::set_play_time`]) and says when what it drew next changes
//! ([`RenderApp::note_play_change`]). Until then the window sleeps, and a frame
//! drawn for anything else shows it at its own time. Where it may not move
//! its still shows and it asks for nothing; what it would ask is kept, so it
//! goes on at once when it may.

use romacs_display_protocol::frame_time::EventTime;
use romacs_motion::Change;
use romacs_renderer_wgpu::renderer::{PlayTime, Waits};
use std::time::Duration;

use super::RenderApp;
use super::frame_sched::{FramePlan, NativeWindowId};
use super::motion_clock::Motion;

#[derive(Default)]
pub(crate) struct Playing {
    /// When what the last frame drew changes: none if nothing does.
    films: Option<Change<EventTime>>,
    lights: Motion,
}

impl Playing {
    /// What its films ask of the window's clock where they may move.
    pub(super) fn films(&self) -> Motion { self.films.map_or_else(Motion::default, Motion::changing) }

    /// What its lights ask: one that ends, every refresh.
    pub(super) fn lights(&self) -> Motion { self.lights }

    /// What WAITS, of a frame drawn AT, come to.
    fn after(at: EventTime, waits: Waits) -> Self {
        let on = |change: Change<Duration>| change.map(|wait| at.plus(wait));
        let ends = if waits.lights.every { Motion::every_refresh() } else { Motion::default() };
        let loops = waits.lights.change.map_or_else(Motion::default, |change| Motion::changing(on(change)));
        Self { films: waits.films.map(on), lights: ends.and(loops) }
    }
}

#[cfg(test)]
mod tests;

impl RenderApp {
    /// Have the frame PLAN draws in window ID show what plays at its time.
    pub(super) fn set_play_time(&mut self, id: NativeWindowId, plan: &FramePlan) {
        let Some((renderer, window)) = self.renderer.as_mut().zip(self.frame_windows.get(id.0)) else { return };
        let (grid, at) = self.frame_coordinator.grid_at(id, plan.tick, Self::window_max_rate(window));
        let moving = window.render.compositor.plays(self.render_policy.plays_move());
        renderer.set_play_time(PlayTime { grid, at, clock: plan.tick.frame_time.on_clock(), moving });
    }

    /// Keep when what that frame drew next changes.
    pub(super) fn note_play_change(&mut self, id: NativeWindowId, plan: &FramePlan) {
        let Some((renderer, window)) = self.renderer.as_mut().zip(self.frame_windows.get_mut(id.0)) else { return };
        window.render.compositor.playing = Playing::after(plan.tick.frame_time, renderer.take_play_waits());
    }
}
