//! A window that shows nothing but the logo, drawn offscreen the way the
//! render thread draws one, and its pixels.

use super::super::super::scene::{Scene, tests::frame};
use romacs_display_protocol::launch_logo::{LaunchLogo, LogoColours};
use romacs_display_protocol::types::FaceId;
use romacs_display_protocol::{
    Color, DeviceScale, FrameGlyphBuffer, GeometrySize, LogicalPixels, PresentMapping, PresentationExtent, SurfaceState, px,
};
use romacs_renderer_wgpu::gpu_policy::test_gpu;
use romacs_renderer_wgpu::{WgpuGlyphAtlas, WgpuRenderer};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::Duration;

const FORMAT: wgpu::TextureFormat = wgpu::TextureFormat::Rgba8UnormSrgb;

pub(super) type Device = (wgpu::Device, wgpu::Queue);

/// A device on the software rasterizer, whose pixels do not depend on the
/// machine, or on the GPU the program would choose: one of each for the
/// test binary.
pub(super) fn device(software: bool) -> Option<Device> {
    static DEVICES: std::sync::Mutex<Vec<(bool, Option<Device>)>> = std::sync::Mutex::new(Vec::new());
    let mut devices = DEVICES.lock().unwrap_or_else(std::sync::PoisonError::into_inner);
    if let Some((_, found)) = devices.iter().find(|(s, _)| *s == software) {
        return found.clone();
    }
    let adapter = if software { test_gpu::software_adapter() } else { test_gpu::adapter() };
    let made = adapter.map(|adapter| {
        eprintln!("logo GPU adapter: {}", adapter.get_info().name);
        open(adapter)
    });
    devices.push((software, made.clone()));
    made
}

fn open(adapter: &wgpu::Adapter) -> Device {
    pollster::block_on(adapter.request_device(&wgpu::DeviceDescriptor { label: Some("logo"), ..Default::default() }))
        .expect("logo device")
}

fn renderer((device, queue): &Device, scale: f32) -> WgpuRenderer {
    WgpuRenderer::with_device(Arc::new(device.clone()), Arc::new(queue.clone()), FORMAT, scale)
}

/// What a page looks like: the logo's cells, the page behind it and its
/// opacity, the logo's colours and the display's scale.
#[derive(Clone, Copy)]
pub(super) struct Look {
    pub cells: (u16, u32),
    pub page: [u8; 3],
    pub alpha: f32,
    pub colours: LogoColours,
    pub scale: f32,
}

impl Default for Look {
    fn default() -> Self {
        Self { cells: (110, 36), page: [0; 3], alpha: 1.0, colours: LogoColours::default(), scale: 1.0 }
    }
}

pub(super) struct Page {
    device: Device,
    renderer: WgpuRenderer,
    atlas: WgpuGlyphAtlas,
    frame: FrameGlyphBuffer,
    logo: LaunchLogo,
    scene: Scene,
    scale: f32,
}

impl Page {
    /// LOOK's page, its logo at the start of its motion.
    pub fn new(device: Device, look: Look) -> Self {
        let (cols, rows) = look.cells;
        let mut frame = frame(1, rows, cols);
        (frame.width, frame.height) = (10.0 + f32::from(cols) * 9.0, 40.0 + px::of(rows) * 22.0);
        let [r, g, b] = look.page;
        frame.background = Color::from_pixel(u32::from_be_bytes([255, r, g, b]));
        frame.background_alpha = look.alpha;
        frame.set_face_with_font(FaceId::new(3), Color::WHITE, Some(frame.background), "monospace", 400, false, 14.0, 0, None, 0, None, 0, None);
        let logo = LaunchLogo { window: 1, cols: cols.into(), rows, still: false, colours: look.colours };
        let renderer = renderer(&device, look.scale);
        let mut page = Self { atlas: WgpuGlyphAtlas::new(&device.0), scene: Scene::new(), device, renderer, frame, logo, scale: look.scale };
        // Its motion begins with the first frame.
        page.draw(0.0);
        page
    }

    /// LOOK's page with motion off.
    pub fn still(device: Device, look: Look) -> Self {
        let mut page = Self::new(device, look);
        page.logo.still = true;
        page
    }

    /// Go on with another software device and all its renderer holds, as
    /// the render thread does when it loses its own.
    pub fn lose_device(&mut self) {
        self.device = open(test_gpu::software_adapter().expect("the adapter it had"));
        self.renderer = renderer(&self.device, self.scale);
        self.atlas = WgpuGlyphAtlas::new(&self.device.0);
    }

    /// The page MOVED seconds into the motion.
    pub fn draw(&mut self, moved: f64) -> Picture {
        self.scene.prepare(&self.frame, &self.logo, moved, None, self.scale, &mut self.renderer);
        self.renderer.process_shader_surfaces();
        let mut frame = self.frame.clone();
        let (mark, word) = self.scene.picture(&frame, &self.logo).expect("the logo draws as a scene");
        frame.rows.push(mark);
        frame.wordmark = Some(word);
        self.render(&frame)
    }

    /// The logo alone MOVED seconds into the motion.
    pub fn logo(&mut self, moved: f64) -> Picture {
        self.draw(moved).crop(self.placed())
    }

    /// Where the logo draws in the page, in device pixels.
    pub fn placed(&self) -> kurbo::Rect {
        self.scene.placement(&self.frame, &self.logo).expect("a placement").scale_from_origin(f64::from(self.scale))
    }

    fn render(&mut self, frame: &FrameGlyphBuffer) -> Picture {
        let (device, queue) = &self.device;
        let size = [frame.width, frame.height].map(|edge| px::extent((edge * self.scale).round()));
        let target = device.create_texture(&wgpu::TextureDescriptor {
            label: Some("logo frame"),
            size: wgpu::Extent3d { width: size[0], height: size[1], depth_or_array_layers: 1 },
            mip_level_count: 1,
            sample_count: 1,
            dimension: wgpu::TextureDimension::D2,
            format: FORMAT,
            usage: wgpu::TextureUsages::RENDER_ATTACHMENT | wgpu::TextureUsages::COPY_SRC,
            view_formats: &[],
        });
        let view = target.create_view(&wgpu::TextureViewDescriptor::default());
        let scale = DeviceScale::new(self.scale).expect("scale");
        let SurfaceState::Drawable(surface) = SurfaceState::from_device_size(size[0], size[1], scale).expect("surface") else {
            panic!("an undrawable surface");
        };
        let extent = GeometrySize::<LogicalPixels>::from_px(frame.width, frame.height).expect("size");
        let mapping = PresentMapping::top_left_clip(surface, PresentationExtent::new(frame.presentation_id, extent));
        self.renderer.render_frame_glyphs(&view, frame, &mut self.atlas, mapping, false);
        if let Some(word) = &frame.wordmark { self.renderer.render_wordmark(&view, size.into(), word); }
        let rgba = test_gpu::read_texture(device, queue, &target, Duration::from_mins(2));
        Picture { width: size[0], height: size[1], rgba }
    }
}

pub(super) struct Picture {
    pub width: u32,
    pub height: u32,
    pub rgba: Vec<u8>,
}

impl Picture {
    /// The part inside RECT, on whole pixels.
    fn crop(&self, rect: kurbo::Rect) -> Self {
        let [left, top, right, bottom] = [rect.x0, rect.y0, rect.x1, rect.y1].map(|edge| px::extent64(edge.round()));
        let line = |y: u32| ((y * self.width + left) * 4) as usize..((y * self.width + right) * 4) as usize;
        let rgba = (top..bottom).flat_map(|y| &self.rgba[line(y)]).copied().collect();
        Self { width: right - left, height: bottom - top, rgba }
    }

    pub fn at(&self, x: u32, y: u32) -> [u8; 4] {
        let i = ((y * self.width + x) * 4) as usize;
        self.rgba[i..i + 4].try_into().expect("a pixel")
    }

    /// The share of its pixels for which FOUND holds.
    pub fn share(&self, found: impl Fn(&[u8]) -> bool) -> f64 {
        self.fraction(self.rgba.chunks(4).filter(|p| found(p)).count())
    }

    pub fn fraction(&self, count: usize) -> f64 {
        f64::from(u32::try_from(count).unwrap()) / f64::from(self.width * self.height)
    }

    /// The pixels a channel of which is further than 8 from OTHER's.
    pub fn differs(&self, other: &Self) -> usize {
        self.rgba.chunks(4).zip(other.rgba.chunks(4))
            .filter(|(a, b)| a.iter().zip(*b).any(|(x, y)| x.abs_diff(*y) > 8))
            .count()
    }

    pub fn write(&self, path: &Path) {
        std::fs::create_dir_all(path.parent().expect("parent")).expect("png dir");
        let file = std::fs::File::create(path).expect("png file");
        let mut encoder = png::Encoder::new(std::io::BufWriter::new(file), self.width, self.height);
        encoder.set_color(png::ColorType::Rgba);
        encoder.set_depth(png::BitDepth::Eight);
        let mut writer = encoder.write_header().expect("png header");
        writer.write_image_data(&self.rgba).expect("png data");
    }

    pub fn read(path: &Path) -> Option<Self> {
        let decoder = png::Decoder::new(std::io::BufReader::new(std::fs::File::open(path).ok()?));
        let mut reader = decoder.read_info().ok()?;
        let mut buf = vec![0; reader.output_buffer_size()?];
        let info = reader.next_frame(&mut buf).ok()?;
        buf.truncate(info.buffer_size());
        Some(Self { width: info.width, height: info.height, rgba: buf })
    }
}

/// A theme's name, page, light and word.
type Theme = (&'static str, [u8; 3], [u8; 3], [u8; 3]);

/// Gruvbox dark and Omarchy's Lupine, as those themes set the page, the
/// mark's light and the word.
const THEMES: [Theme; 2] = [
    ("dark", [0x28, 0x28, 0x28], [0xfa, 0xbd, 0x2f], [0xfb, 0xf1, 0xc7]),
    ("light", [0xfa, 0xfa, 0xfa], [0x32, 0x64, 0xeb], [0x00, 0x00, 0x00]),
];

/// Seconds into the motion: along the turn, and back.
const TIMES: [f64; 5] = [0.0, 1.0, 5.0, 9.0, 13.0];

/// The logo as PNG files in the directory `ROMACS_LOGO_FRAMES` names, to look
/// at and to compare two revisions by; on the software adapter when
/// `ROMACS_LOGO_SOFTWARE` is set.
#[test]
#[ignore = "writes pictures for review; run explicitly"]
fn logo_pictures() {
    let dir = PathBuf::from(std::env::var_os("ROMACS_LOGO_FRAMES").expect("ROMACS_LOGO_FRAMES names a directory"));
    let device = device(std::env::var_os("ROMACS_LOGO_SOFTWARE").is_some()).expect("an adapter to draw on");
    for (theme, page, mark, word) in THEMES {
        for scale in [1.0, 1.25, 2.0] {
            let look = Look { cells: (150, 45), page, colours: LogoColours { mark, word }, scale, ..Look::default() };
            let mut moving = Page::new(device.clone(), look);
            for at in TIMES {
                moving.draw(at).write(&dir.join(format!("{theme}-{scale}x-{at:04.1}s.png")));
            }
            Page::still(device.clone(), look).draw(0.0).write(&dir.join(format!("{theme}-{scale}x-still.png")));
        }
    }
}
