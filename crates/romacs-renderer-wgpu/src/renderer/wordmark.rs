//! The logo's wordmark as a GPU mask: rasterized once for the size the word
//! has and the fraction of a pixel it rests on, so it is sharp.

use super::WgpuRenderer;
use super::scissor::SurfaceScissor;
use super::svg_mask::MaskLayers;
use crate::vertex::GlyphVertex;
use kurbo::{Affine, BezPath, Shape as _};
use romacs_display_protocol::launch_logo::Wordmark;
use romacs_display_protocol::{Color, Rect, px};
use std::sync::OnceLock;

/// The word's outline, one high from its top left.
fn outline() -> &'static BezPath {
    static OUTLINE: OnceLock<BezPath> = OnceLock::new();
    OUTLINE.get_or_init(|| {
        let word: BezPath = romacs_logo::wordmark_paths().into_iter()
            .flat_map(|letter| BezPath::from_svg(letter).unwrap_or_default()).collect();
        let bounds = word.bounding_box();
        Affine::scale(1.0 / bounds.height().max(f64::EPSILON)) * Affine::translate(-bounds.origin().to_vec2()) * word
    })
}

/// The mask of the word last drawn, and what it was drawn for: its place in
/// device pixels.
pub(super) struct WordMask {
    word: Rect,
    /// The whole pixels it covers, a clear one all round.
    at: kurbo::Rect,
    binding: wgpu::BindGroup,
}

/// WORD's outline where it is drawn, and the whole pixels round it.
fn placed(word: Rect) -> (BezPath, kurbo::Rect) {
    let path = Affine::translate((f64::from(word.x), f64::from(word.y))) * Affine::scale(f64::from(word.height)) * outline();
    let at = path.bounding_box().expand().inflate(1.0, 1.0);
    (path, at)
}

/// PATH over the pixels AT, white on nothing.
fn svg(path: &BezPath, at: kurbo::Rect) -> String {
    format!(
        r#"<svg xmlns="http://www.w3.org/2000/svg" width="{}" height="{}" fill="white" fill-rule="evenodd"><path d="{}"/></svg>"#,
        at.width(), at.height(), (Affine::translate(-at.origin().to_vec2()) * path).to_svg(),
    )
}

/// CLIP, in frame pixels, as what a pass of SIZE at SCALE cuts to: none where
/// it shows nothing.
fn cut(clip: Rect, scale: f32, size: (u32, u32)) -> Option<SurfaceScissor> {
    let [left, top] = [clip.x, clip.y].map(|v| (v * scale).floor().max(0.0));
    let (right, bottom) = ((clip.right() * scale).ceil().max(left), (clip.bottom() * scale).ceil().max(top));
    SurfaceScissor::intersect((px::extent(left), px::extent(top), px::extent(right - left), px::extent(bottom - top)), size.0, size.1)
}

impl WgpuRenderer {
    /// Draw WORDMARK, the root frame's, over VIEW, SIZE device pixels.
    pub fn render_wordmark(&mut self, view: &wgpu::TextureView, size: (u32, u32), wordmark: &Wordmark) {
        let scale = self.scale_factor;
        let Wordmark { rect, clip, colour: [r, g, b] } = *wordmark;
        let Some(scissor) = cut(clip, scale, size) else { return };
        let word = Rect::new(rect.x * scale, rect.y * scale, rect.width * scale, rect.height * scale);
        let Some((at, mask)) = self.word_mask(word) else { return };
        let ink = Color::from_pixel(u32::from_be_bytes([255, r, g, b]));
        let quad = GlyphVertex::quad([at.x0, at.y0, at.x1, at.y1].map(px::narrow), [0.0, 0.0, 1.0, 1.0], [ink.r, ink.g, ink.b, 1.0]);
        let layers = MaskLayers { mark: quad.into(), ..Default::default() };
        self.draw_mask_layers(view, [px::of(size.0), px::of(size.1)], &layers, Some(&mask), Some(scissor));
    }

    /// The mask of WORD and the pixels it covers, kept or rasterized now;
    /// None where it has no extent.
    fn word_mask(&mut self, word: Rect) -> Option<(kurbo::Rect, wgpu::BindGroup)> {
        if self.caches.word_mask.as_ref().is_none_or(|held| held.word != word) {
            let (path, at) = placed(word);
            self.caches.word_mask = self.rasterize_mask(&svg(&path, at)).map(|binding| WordMask { word, at, binding });
        }
        self.caches.word_mask.as_ref().map(|held| (held.at, held.binding.clone()))
    }

    /// Forget the word's mask: its logo went. Another still shown makes its
    /// own again.
    pub fn free_wordmark(&mut self) {
        self.caches.word_mask = None;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A GPU whose textures are smaller than the decoder's largest raster
    /// gets a mask it can hold.
    #[test]
    fn a_mask_fits_the_devices_largest_texture() {
        let limits = wgpu::Limits { max_texture_dimension_2d: 2048, ..wgpu::Limits::downlevel_defaults() };
        let (device, queue) = crate::gpu_policy::test_gpu::device(&wgpu::DeviceDescriptor { required_limits: limits, ..Default::default() })
            .expect("GPU required");
        let mut renderer = WgpuRenderer::offscreen(device.into(), queue.into());
        assert_eq!(renderer.device.limits().max_texture_dimension_2d, 2048);
        assert!(renderer.word_mask(Rect::new(0.0, 0.0, 4950.0, 450.0)).is_some());
    }
}

#[cfg(test)]
#[path = "wordmark_test.rs"]
mod drawn;
