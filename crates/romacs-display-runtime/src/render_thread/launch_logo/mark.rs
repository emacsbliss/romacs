//! The logo's mark: a lit, turning object (`mark.wgsl`, reading the mark's
//! distance field from `field.wgsl`) between two ribbons, and where it and
//! the wordmark under it lie in a block of text cells.  It draws nothing
//! where the mark is not, so the window's own background shows through at
//! the frame's opacity.  Every motion is a function of the time the logo has
//! moved, which the shader takes as uniforms (`uniforms`), and goes on for as
//! long as the logo shows; reduced motion has the mark in its pose.
//!
//! Pure: geometry and a time in, uniforms and WGSL out.  The mark's outlines
//! and where a view puts it and the wordmark come from romacs-logo, so this
//! rendition and the braille one sit in the same places.

use romacs_display_protocol::px;
use std::sync::OnceLock;

use kurbo::{Affine, BezPath, PathEl, Rect, Shape, Size};
use romacs_display_protocol::launch_logo::LogoColours;
use romacs_renderer_wgpu::shader_surface::SurfaceUniformInit;

/// The mark's yaw and pitch in degrees, how far its light has crossed it, the
/// margin round it in logical pixels, and its key light with the ribbons'
/// colour, both packed.
pub(super) type SurfaceValues = [[f32; 4]; 5];

pub(super) fn surface_layout() -> [SurfaceUniformInit; 5] {
    std::array::from_fn(|i| SurfaceUniformInit {
        name: format!("u{i}"), value: [0.0; 4], components: if i == 4 { 2 } else { 1 },
    })
}

/// The uniforms drawing GEOMETRY in COLOURS, MOVED seconds into the motion;
/// those of the pose without a time.
pub(super) fn uniforms(g: &Geometry, colours: LogoColours, moved: Option<f64>) -> SurfaceValues {
    let [yaw, pitch, light] = moved.map_or([YAW.1, PITCH.1, 1.0], pose);
    let one = |value| [value, 0.0, 0.0, 0.0];
    let ribbons = packed(colours.mark.map(|c| f32::from(c) / 255.0));
    [one(yaw), one(pitch), one(light), one(px::narrow(g.margin)), [packed(key_light(colours.mark)), ribbons, 0.0, 0.0]]
}

/// The mark's yaw and pitch, MOVED seconds into the motion, and how far its
/// light has crossed it.  The turn swings back the way it came, the light
/// starts over.
fn pose(moved: f64) -> [f32; 3] {
    let legs = |seconds: f64| (moved + STARTS_AT) / seconds;
    let swing = |(from, to): (f32, f32), seconds| {
        let leg = legs(seconds);
        let along = if leg % 2.0 >= 1.0 { 1.0 - leg.fract() } else { leg.fract() };
        from + (to - from) * px::narrow(ease_in_out(along))
    };
    [swing(YAW, 9.0), swing(PITCH, 13.0), px::narrow(legs(7.0).fract())]
}

/// How far along its turn the mark is on the first frame, in seconds: already
/// turning, its light a good way across it.
const STARTS_AT: f64 = 2.8;

/// How far T of a motion from 0 to 1 is, slow at both ends.
fn ease_in_out(t: f64) -> f64 {
    if t < 0.5 { 4.0 * t * t * t } else { 1.0 - (-2.0 * t + 2.0).powi(3) / 2.0 }
}

/// The turn: yaw and pitch in degrees, each swinging between two values.
const YAW: (f32, f32) = (12.0, -7.0);
const PITCH: (f32, f32) = (-6.0, 4.0);
/// The clear margin around the mark, in mark heights.
const MARGIN: f64 = 0.17;

/// The smallest mark worth drawing as an object, in logical pixels; a
/// smaller one stays in its braille cells.
const MIN_MARK: f64 = 48.0;

/// The distance field's surface size in logical pixels: its height.
const FIELD_HEIGHT: u32 = 640;

/// Where the logo draws in a block of text cells, in logical pixels.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(super) struct Geometry {
    /// The placement within the block.
    pub placement: Rect,
    /// The mark's shader box within the block; the mark is this box
    /// less `margin` above and below, with space to the sides for ribbons.
    pub mark: Rect,
    pub margin: f64,
    /// The wordmark's box within the block.
    pub word: Rect,
}

impl Geometry {
    pub(super) fn mark_size(&self) -> (u32, u32) {
        (px::extent64(self.mark.width().round()), px::extent64(self.mark.height().round()))
    }
}

/// The logo in a VIEW whose cells are CELL logical pixels, or `None` when it
/// would be too small to draw.
pub(super) fn geometry(view: romacs_logo::View, cell: Size) -> Option<Geometry> {
    if !view.valid() || cell.width < 1.0 || cell.height < 1.0 {
        return None;
    }
    let placed = romacs_logo::placement(view);
    let px = |(x, y, w, h): (f64, f64, f64, f64)| {
        Rect::new(x, y, x + w, y + h).scale_from_origin(cell.height)
    };
    let (mark, word) = (px(placed.mark), px(placed.word));
    if mark.height() < MIN_MARK {
        return None;
    }
    let margin = (mark.height() * MARGIN).round();
    let cols = f64::from(u16::try_from(view.cols).ok()?);
    let rows = f64::from(u16::try_from(view.rows).ok()?);
    let block = Rect::new(0.0, 0.0, cols * cell.width, rows * cell.height);
    let sides = (0.5 * (block.width() - mark.width())).min(mark.height() * 1.1).max(margin);
    let shader = mark.inflate(sides, margin);
    let placement = shader.union(word.inflate(2.0, 2.0)).intersect(block).expand();
    if placement.is_zero_area() {
        return None;
    }
    Some(Geometry { placement, mark: shader, margin, word })
}

/// The distance field's surface size in logical pixels.
pub(super) fn field_size() -> (u32, u32) {
    let (half, _) = halves();
    (px::extent64((f64::from(FIELD_HEIGHT) * half.0 / half.1).round()), FIELD_HEIGHT)
}

/// The mark's key light for the theme colour MARK: white tinted toward
/// MARK at its full brightness, so it keeps the mark lit on any theme and
/// takes the theme's hue.  The stock accent gives the warm light the mark
/// was drawn with.
pub(super) fn key_light(mark: [u8; 3]) -> [f32; 3] {
    let peak = f32::from(mark.into_iter().max().unwrap_or(0)).max(1.0);
    mark.map(|c| 1.0 - KEY_TINT * (1.0 - f32::from(c) / peak))
}

/// How far the key light is tinted toward the theme colour.
const KEY_TINT: f32 = 0.43;

/// RGB, each from 0 to 1, as one uniform: 8 bits a channel, 0xRRGGBB, which
/// an f32 holds exactly (`mark.wgsl` `key_light` unpacks it).
pub(super) fn packed(rgb: [f32; 3]) -> f32 {
    let [r, g, b] = rgb.map(romacs_display_protocol::Color::channel);
    f32::from(u16::from_be_bytes([r, g])) * 256.0 + f32::from(b)
}

/// The mark's outlines in object space: its height spans y -1 to 1, y up,
/// centred.  The R (with its counter) first, then the crescent.
fn mark_outlines() -> (BezPath, BezPath) {
    let mut paths = romacs_logo::mark_paths()
        .into_iter()
        .map(|(_, d)| BezPath::from_svg(d).unwrap_or_default());
    let (mut r, mut crescent) = (paths.next().unwrap_or_default(), paths.next().unwrap_or_default());
    let bounds = r.bounding_box().union(crescent.bounding_box());
    let to_object = Affine::scale_non_uniform(2.0 / bounds.height(), -2.0 / bounds.height())
        * Affine::translate(-bounds.center().to_vec2());
    r.apply_affine(to_object);
    // Leave room between the two bevels as the mark turns.
    let centre = crescent.bounding_box().center().to_vec2();
    let inset = Affine::translate(centre) * Affine::scale_non_uniform(0.98, 0.89) * Affine::translate(-centre);
    crescent.apply_affine(Affine::translate((-0.035, 0.0)) * to_object * inset);
    (r, crescent)
}

/// The mark's half extent in object space and the field's.
fn halves() -> ((f64, f64), (f64, f64)) {
    static HALVES: OnceLock<((f64, f64), (f64, f64))> = OnceLock::new();
    *HALVES.get_or_init(|| {
        let (r, crescent) = mark_outlines();
        let b = r.bounding_box().union(crescent.bounding_box());
        let mark = (b.width() / 2.0, b.height() / 2.0);
        (mark, (mark.0 + 0.38, mark.1 + 0.38))
    })
}

/// Line segments along PATH, within TOLERANCE.
fn segments(path: &BezPath, tolerance: f64) -> Vec<[f64; 4]> {
    let mut out = Vec::new();
    let (mut start, mut at) = (kurbo::Point::ZERO, kurbo::Point::ZERO);
    kurbo::flatten(path, tolerance, |el| match el {
        PathEl::MoveTo(p) => (start, at) = (p, p),
        PathEl::LineTo(p) => {
            out.push([at.x, at.y, p.x, p.y]);
            at = p;
        }
        PathEl::ClosePath => {
            if at != start {
                out.push([at.x, at.y, start.x, start.y]);
            }
            at = start;
        }
        _ => {}
    });
    out
}

fn vec2(name: &str, (x, y): (f64, f64)) -> String {
    format!("const {name}: vec2<f32> = vec2<f32>({x:.5}, {y:.5});\n")
}

/// The distance field's WGSL: `field.wgsl` after the mark's segments.
pub(super) fn field_wgsl() -> &'static str {
    static SOURCE: OnceLock<String> = OnceLock::new();
    SOURCE.get_or_init(|| {
        let (r, crescent) = mark_outlines();
        let (r, crescent) = (segments(&r, 0.00055), segments(&crescent, 0.00055));
        let all: Vec<String> = r.iter().chain(&crescent)
            .map(|[ax, ay, bx, by]| format!("vec4<f32>({ax:.5}, {ay:.5}, {bx:.5}, {by:.5})"))
            .collect();
        let (_, field) = halves();
        format!(
            "const SEGMENT_COUNT: u32 = {n}u;\nconst R_SEGMENTS: u32 = {nr}u;\n{half}\
             var<private> SEGMENTS: array<vec4<f32>, {n}> = array<vec4<f32>, {n}>(\n{list});\n{body}",
            n = all.len(),
            nr = r.len(),
            half = vec2("FIELD_HALF", field),
            list = all.join(",\n"),
            body = include_str!("field.wgsl"),
        )
    })
}

/// The lit mark's WGSL: `mark.wgsl` after the extents it shares with
/// the field.
pub(super) fn mark_wgsl() -> &'static str {
    static SOURCE: OnceLock<String> = OnceLock::new();
    SOURCE.get_or_init(|| {
        let (mark, field) = halves();
        format!("{}{}{}", vec2("FIELD_HALF", field), vec2("MARK_HALF", mark), include_str!("mark.wgsl"))
    })
}

#[cfg(test)]
#[path = "tests/mark_test.rs"]
mod tests;
