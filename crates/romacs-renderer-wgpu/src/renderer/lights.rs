//! Light on boxes (`BoxLight`): drawn at the frame's own time over the
//! backgrounds of the rows and under their text, all in one draw, from
//! nothing that is kept. A frame drawn again from its kept picture shows it
//! as it is then.

use romacs_display_protocol::frame_glyphs::BoxLight;
use romacs_display_protocol::types::{Color, Rect};
use romacs_motion::{Ask, LightTime};

use super::WgpuRenderer;
use super::super::vertex::{BoxInstance, QUAD_VERTICES, draw_count};
use super::blocks::{inside, sides, snapped};
use super::frame_pass::{FrameParams, FramePassCtx};

/// The lights of a frame being drawn: when it is, what they ask for, and
/// whether they are on a frame that is leaving, whose own clock draws it.
#[derive(Default)]
pub(super) struct FrameLights {
    pub(super) time: Option<LightTime>,
    pub(super) ask: Ask,
    pub(super) leaving: bool,
}

/// What A and B have in common, with a side of no length or less for nothing.
fn common(a: Rect, b: Rect) -> Rect {
    let (x, y) = (a.x.max(b.x), a.y.max(b.y));
    Rect::new(x, y, a.right().min(b.right()) - x, a.bottom().min(b.bottom()) - y)
}

/// The box of LIGHT in PARAMS' target, without its colour: none where no
/// pixel of it is drawn, but for what the round corners of its box take.
fn instance(light: &BoxLight, params: &FrameParams<'_>) -> Option<BoxInstance> {
    let (dx, dy) = params.offset;
    let bounds = snapped(light.bounds, params);
    let clip = Rect { x: light.clip.x + dx, y: light.clip.y + dy, ..light.clip };
    let scale = params.device_scale.get();
    let (within, inner) = light.within.map_or((bounds, -1.0), |outer| inside(&outer, params));
    let shown = common(common(bounds, clip), within);
    let device = Rect::new(shown.x * scale, shown.y * scale, shown.width * scale, shown.height * scale);
    if shown.width <= 0.0 || shown.height <= 0.0 || !device.intersects(&params.drawable) { return None; }
    Some(BoxInstance { bounds: sides(bounds), clip: sides(clip), within: sides(within), radii: [light.radius, inner], fill: [0; 4], edge: [0; 4], rail: [0; 4] })
}

impl WgpuRenderer {
    /// Whether the frame drawn next is leaving: its lights ask for nothing.
    pub fn draw_leaving(&mut self, leaving: bool) { self.lights.leaving = leaving; }

    /// Draw the lights of CTX's frame in its pass.
    pub(super) fn draw_lights(&mut self, ctx: &mut FramePassCtx<'_, '_>) {
        let frame = ctx.params.frame_glyphs;
        if frame.glows.lights.is_empty() { return; }
        let mut boxes = vec![];
        for light in &frame.glows.lights {
            let Some(shown) = instance(light, ctx.params) else { continue };
            let (level, ask) = self.lights.time.map_or_else(|| (light.lit.still(), Ask::default()), |time| light.lit.at(time));
            if !self.lights.leaving { self.lights.ask = self.lights.ask.and(ask); }
            let [r, g, b] = [light.colour.r, light.colour.g, light.colour.b].map(Color::linear_component_to_srgb_u8);
            let level = Color::round_byte(level * 255.0);
            if level > 0 { boxes.push(BoxInstance { fill: [r, g, b, level], ..shown }); }
        }
        let Some(upload) = self.arenas.boxes.upload(&self.device, &self.queue, &boxes) else { return };
        let share = f64::from(frame.background_alpha);
        ctx.pass.set_blend_constant(wgpu::Color { r: share, g: share, b: share, a: share });
        ctx.pass.set_vertex_buffer(0, upload.buffer_slice());
        ctx.pass.set_pipeline(ctx.pipes.box_fill());
        ctx.pass.draw(QUAD_VERTICES, 0..draw_count(&boxes));
        crate::cost::add(crate::cost::LIGHT_DRAWS, 1);
        crate::cost::add(crate::cost::LIGHT_BOXES, boxes.len());
    }
}
