//! The logo as the GPU draws it over a block of its window's text, in place
//! of its cells: a mark, a shader surface the frame shows as one glyph, and
//! the wordmark over that (`Wordmark`).
//!
//! The mark is a function of the logo's motion time, so a hidden window or a
//! lost focus stops it, never catching up.  One whose uniforms did not
//! change is not drawn again.

use romacs_display_protocol::px;
use std::sync::atomic::{AtomicU32, Ordering};

use kurbo::{Rect, Size};
use romacs_display_protocol::frame_glyphs::{FrameGlyph, FrameGlyphBuffer, GlyphRowRole};
use romacs_display_protocol::launch_logo::{LaunchLogo, Wordmark, cell};
use romacs_display_protocol::types::{FaceId, Point, SurfaceId};
use romacs_renderer_wgpu::WgpuRenderer;

use super::mark;

/// Surfaces logos own come from here up, far above the ids the
/// evaluator and the model store hand out.
const FIRST_SURFACE: u32 = 0xF000_0000;

fn next_surface() -> u32 {
    static NEXT: AtomicU32 = AtomicU32::new(FIRST_SURFACE);
    NEXT.fetch_add(1, Ordering::Relaxed)
}

/// Where a logo's block lies in its frame.
#[derive(Clone, Copy, Debug, PartialEq)]
struct Block {
    /// The block's top left in frame coordinates.
    origin: kurbo::Point,
    cell: Size,
    clip: Option<romacs_display_protocol::types::Rect>,
    window: romacs_display_protocol::types::DisplayWindowId,
    face: FaceId,
}

/// LOGO's block in FRAME, placed from one of its cells, whose row and column
/// fix the block's corner.
fn block(frame: &FrameGlyphBuffer, logo: &LaunchLogo) -> Option<Block> {
    let (glyph, (row, col)) = cell(frame, logo)?;
    let FrameGlyph::Char { x, y, height, clip_rect, face_id, window_id, .. } = glyph else { return None };
    let cell = Size::new(f64::from(frame.char_width), f64::from(height));
    Some(Block {
        origin: kurbo::Point::new(f64::from(x) - f64::from(col) * cell.width, f64::from(y) - f64::from(row) * cell.height),
        cell,
        clip: clip_rect,
        window: window_id,
        face: face_id,
    })
}

/// The surfaces a logo draws its mark with.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Surfaces {
    field: u32,
    mark: u32,
}

/// A low-pass filter on the motion clock. A repaint while paused
/// samples the same tilt, even if the pointer has crossed the window.
#[derive(Default)]
struct Tilt {
    time: f64,
    angles: [f32; 2],
    /// The mark in frame pixels and the clip its window shows it in, as last
    /// drawn; none before.
    mark: Option<(Rect, Option<romacs_display_protocol::Rect>)>,
}

impl Tilt {
    /// The angles that lean the mark, as last drawn, toward POINTER: level
    /// when that is elsewhere.
    fn goal(&self, pointer: Option<Point>) -> [f32; 2] {
        let Some((mark, clip)) = self.mark else { return [0.0; 2] };
        pointer.filter(|&p| clip.is_none_or(|clip| clip.contains(p))).map_or([0.0; 2], |p| {
            let at = kurbo::Point::new(f64::from(p.x), f64::from(p.y));
            if !mark.contains(at) { return [0.0; 2]; }
            let offset = (at - mark.center()) / mark.height();
            [px::narrow((offset.x * 17.0).clamp(-8.0, 8.0)), px::narrow(offset.y * 12.0)]
        })
    }

    fn sample(&mut self, moved: f64, pointer: Option<Point>) -> [f32; 2] {
        let dt = moved - self.time;
        self.time = moved;
        let weight = 1.0 - px::narrow((-dt.max(0.0) * 8.0).exp());
        let goal = self.goal(pointer);
        for (angle, goal) in self.angles.iter_mut().zip(goal) {
            *angle += weight * (goal - *angle);
        }
        self.angles
    }
}

/// A logo's scene and what it last drew.
pub(super) struct Scene {
    surfaces: Surfaces,
    /// The scale its surfaces were made at.
    scale: f32,
    tilt: Tilt,
    /// The mark's uniforms as its surface has them.
    uniforms: Option<mark::SurfaceValues>,
    /// The mark surface's logical size, once created.
    mark_size: Option<(u32, u32)>,
    /// Where it draws in its block, while that shows.
    shown: Option<mark::Geometry>,
    /// The GPU refused it: the logo is its still cells from now on.
    failed: bool,
}

impl Scene {
    pub(super) fn new() -> Self {
        Self {
            surfaces: Surfaces { field: next_surface(), mark: next_surface() },
            scale: 0.0,
            tilt: Tilt::default(),
            uniforms: None,
            mark_size: None,
            shown: None,
            failed: false,
        }
    }

    /// Whether it was last drawn in place of the logo's cells.
    pub(super) fn shows(&self) -> bool { self.shown.is_some() }

    /// Free what the renderer holds for it.
    pub(super) fn free(self, renderer: &mut WgpuRenderer) {
        self.free_surfaces(renderer);
        renderer.free_wordmark();
    }

    fn free_surfaces(&self, renderer: &mut WgpuRenderer) {
        renderer.free_surface(self.surfaces.field);
        renderer.free_surface(self.surfaces.mark);
    }

    /// Bring the mark's surface to motion time MOVED for LOGO's block in
    /// FRAME; it renders with the renderer's other shader surfaces.
    pub(super) fn prepare(&mut self, frame: &FrameGlyphBuffer, logo: &LaunchLogo, moved: f64,
                          pointer: Option<Point>, scale: f32, renderer: &mut WgpuRenderer) {
        self.shown = None;
        if self.failed { return; }
        let Some(block) = block(frame, logo) else { return };
        // Laid out in the cells as drawn, which may be taller than the
        // frame's character height the braille was sized by.
        let cell_aspect = block.cell.width / block.cell.height;
        let view = romacs_logo::View { cols: logo.cols as usize, rows: logo.rows as usize, cell_aspect };
        let Some(geometry) = mark::geometry(view, block.cell) else { return };
        let sources = (mark::field_wgsl(), mark::mark_wgsl());
        if !self.ensure_surfaces(sources, geometry.mark_size(), scale, renderer) { return; }
        let mut uniforms = mark::uniforms(&geometry, logo.colours, (!logo.still).then_some(moved));
        if !logo.still {
            self.tilt.mark = Some((geometry.mark + block.origin.to_vec2(), block.clip));
            let [yaw, pitch] = self.tilt.sample(moved, pointer);
            uniforms[0][0] += yaw;
            uniforms[1][0] += pitch;
        }
        self.send(uniforms, renderer);
        self.shown = Some(geometry);
    }

    /// Give the mark's surface the UNIFORMS it does not have yet.
    fn send(&mut self, uniforms: mark::SurfaceValues, renderer: &mut WgpuRenderer) {
        for (i, value) in uniforms.iter().enumerate() {
            if self.uniforms.as_ref().map(|held| &held[i]) != Some(value) {
                renderer.set_surface_uniform(self.surfaces.mark, &format!("u{i}"), *value);
            }
        }
        self.uniforms = Some(uniforms);
    }

    /// The mark and the word FRAME draws for LOGO, once prepared.
    pub(super) fn picture(&self, frame: &FrameGlyphBuffer, logo: &LaunchLogo) -> Option<(FrameGlyph, Wordmark)> {
        let geometry = self.shown?;
        let block = block(frame, logo)?;
        let within = |rect: Rect| frame_rect(rect + block.origin.to_vec2());
        let clip = clipped(geometry.placement + block.origin.to_vec2(), block.clip);
        let word = Wordmark { rect: within(geometry.word), clip, colour: logo.colours.word };
        Some((self.mark(&block, within(geometry.mark), clip), word))
    }

    /// The glyph that shows the mark's surface in RECT over BLOCK, cut to CLIP.
    fn mark(&self, block: &Block, rect: romacs_display_protocol::Rect, clip: romacs_display_protocol::Rect) -> FrameGlyph {
        FrameGlyph::Surface {
            window_id: block.window,
            row_role: GlyphRowRole::Text,
            clip_rect: Some(clip),
            slot_id: None,
            surface_id: SurfaceId::new(self.surfaces.mark),
            presentation: romacs_display_protocol::SurfacePresentation::default(),
            x: rect.x,
            y: rect.y,
            width: rect.width,
            height: rect.height,
            face_id: block.face,
            box_vertical_edges: romacs_display_protocol::face::BoxVerticalEdges::default(),
        }
    }

    /// Bring the field and the mark surfaces, drawn by SOURCES, to SIZE and
    /// SCALE; whether the mark can draw.  A new field renders at once, so the
    /// mark created after it samples a finished field in this very frame: no
    /// later frame may come to finish it (a still logo asks for none).
    fn ensure_surfaces(&mut self, (field_wgsl, mark_wgsl): (&str, &str), size: (u32, u32), scale: f32, renderer: &mut WgpuRenderer) -> bool {
        let Surfaces { field, mark } = self.surfaces;
        if self.scale.to_bits() != scale.to_bits() || !renderer.has_surface(field) {
            self.free_surfaces(renderer);
            (self.scale, self.mark_size) = (scale, None);
            let (width, height) = mark::field_size();
            let created = renderer.create_shader_surface(field, field_wgsl, &[], width, height, None, Some(scale));
            if !self.accepted(&created, renderer) { return false; }
            renderer.process_shader_surfaces();
        }
        if renderer.has_surface(mark) && self.mark_size.is_some() {
            let resized = self.mark_size == Some(size) || renderer.resize_shader_surface(mark, size.0, size.1);
            self.mark_size = resized.then_some(size);
            return resized;
        }
        self.uniforms = None;
        let created = renderer.create_shader_surface(mark, mark_wgsl, &mark::surface_layout(), size.0, size.1, Some(field), Some(scale));
        self.mark_size = Some(size);
        self.accepted(&created, renderer)
    }

    /// Whether the GPU took a surface; if not, the scene fails and holds none.
    fn accepted(&mut self, created: &Result<(), String>, renderer: &mut WgpuRenderer) -> bool {
        if let Err(error) = created {
            tracing::warn!("logo surface: {error}");
            self.failed = true;
            self.free_surfaces(renderer);
        }
        created.is_ok()
    }
}

fn frame_rect(r: Rect) -> romacs_display_protocol::Rect {
    romacs_display_protocol::Rect::new(px::narrow(r.x0), px::narrow(r.y0), px::narrow(r.width()), px::narrow(r.height()))
}

/// The part of AT inside CLIP.
fn clipped(at: Rect, clip: Option<romacs_display_protocol::Rect>) -> romacs_display_protocol::Rect {
    let within = clip.map_or(at, |c| Rect::new(f64::from(c.x), f64::from(c.y), f64::from(c.right()), f64::from(c.bottom())));
    frame_rect(at.intersect(within))
}

impl crate::render_thread::RenderApp {
    /// Bring the drawing window's logo to its motion time, before the shader
    /// surfaces render.
    pub(in crate::render_thread) fn prepare_logo(&mut self, id: u64) {
        let gpu = self.render_policy.allows_dynamic_effects();
        let (Some(renderer), Some(window)) = (self.renderer.as_mut(), self.frame_windows.get_mut(id)) else {
            return;
        };
        let scale = px::narrow(window.scale_factor());
        let pointer = window.render.pointer();
        let compositor = &mut window.render.compositor;
        if let Some(frame) = compositor.current_frame.as_ref() {
            compositor.logo.prepare(frame, gpu, pointer, scale, renderer);
        }
    }
}

#[cfg(test)]
#[path = "tests/scene_test.rs"]
pub(super) mod tests;
