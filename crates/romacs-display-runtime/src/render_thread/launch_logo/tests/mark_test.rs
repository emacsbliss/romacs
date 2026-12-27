use super::*;
use romacs_renderer_wgpu::shader_surface::{SurfaceContract, validate_surface_wgsl};

fn view() -> romacs_logo::View {
    romacs_logo::View { cols: 110, rows: 36, cell_aspect: 0.45 }
}

fn cell() -> Size {
    Size::new(9.0, 20.0)
}

fn geometry_of() -> Geometry {
    geometry(view(), cell()).expect("a logo fits")
}

#[test]
fn the_mark_sits_where_the_braille_logo_does() {
    let g = geometry_of();
    let placed = romacs_logo::placement(view());
    let mark = Rect::new(placed.mark.0, placed.mark.1, placed.mark.0 + placed.mark.2, placed.mark.1 + placed.mark.3)
        .scale_from_origin(cell().height);
    let block = Rect::new(0.0, 0.0, 110.0 * 9.0, 36.0 * 20.0);
    assert!(block.contains_rect(g.placement), "{:?} in {block:?}", g.placement);
    // The shader box is the mark grown by its margin, and its ribbons.
    assert!((g.mark.center() - mark.center()).hypot() < 1e-6);
    assert!((g.mark.height() - 2.0 * g.margin - mark.height()).abs() < 1e-6 && g.mark.width() > 1.5 * mark.width());
    assert!(g.word.y0 > g.mark.y1 - g.margin, "the wordmark is under the mark");
}

#[test]
fn a_view_too_small_has_no_mark() {
    assert_eq!(geometry(romacs_logo::View { cols: 4, rows: 2, cell_aspect: 0.5 }, cell()), None);
    assert_eq!(geometry(view(), Size::new(0.0, 20.0)), None);
}

/// Its first frames as they have been since the mark was drawn, then the
/// turn back the way it came and the light that starts over.
#[test]
fn the_mark_turns_and_its_light_crosses_it_without_end() {
    let near = |moved, want: [f32; 3]| {
        let pose = pose(moved);
        assert!(pose.iter().zip(want).all(|(a, b)| (a - b).abs() < 1e-4), "at {moved}: {pose:?}, not {want:?}");
    };
    near(0.0, [9.711_538, -5.600_328, 0.4]);
    near(1.7, [2.5, -4.340_92, 0.642_857]);
    near(4.2, [-6.165_98, 0.067_365, 0.0]);
    assert!((pose(6.2 - 0.5)[0] - pose(6.2 + 0.5)[0]).abs() < 1e-4, "it turns back the way it came");
    assert!(pose(600.0)[..2] != pose(600.1)[..2] && pose(4.3)[2] < 0.1, "work goes on");
}

/// The mark's key light and the ribbons take the theme's colour.
#[test]
fn the_mark_takes_the_themes_colours() {
    let lit = |colours| uniforms(&geometry_of(), colours, None)[4];
    let stock = LogoColours::default();
    let ribbon = lit(LogoColours { mark: [0x12, 0x34, 0x56], ..stock })[1];
    assert_eq!(ribbon.to_bits(), 1_193_046_f32.to_bits());
    let blue = lit(LogoColours { mark: [0x7a, 0xa2, 0xf7], ..stock })[0];
    let [r, g, b] = [blue.div_euclid(65_536.0), blue.div_euclid(256.0) % 256.0, blue % 256.0];
    assert!(b.to_bits() == 255.0_f32.to_bits() && r < g && g < b, "a blue mark lights the mark blue: {:?}", [r, g, b]);
    // The stock accent gives the warm light the mark was drawn in.
    let [r, g, b] = key_light(stock.mark);
    assert!(r.to_bits() == 1.0_f32.to_bits() && (g - 0.86).abs() < 0.02 && (b - 0.62).abs() < 0.02, "{:?}", [r, g, b]);
}

#[test]
fn the_shaders_compile_against_the_surface_contract() {
    validate_surface_wgsl(field_wgsl(), &[], SurfaceContract::V1).expect("field WGSL");
    let uniforms: Vec<_> = surface_layout().into_iter().map(|u| (u.name, u.components)).collect();
    validate_surface_wgsl(mark_wgsl(), &uniforms, SurfaceContract::V1).expect("mark WGSL");
    assert!(field_wgsl().contains("R_SEGMENTS"));
    let (width, height) = field_size();
    assert!(width > height && height == 640, "{width}x{height}");
}

#[path = "page.rs"]
mod page;

/// The logo as a window shows it on the software Vulkan adapter (lavapipe).
mod gpu {
    use super::*;
    use super::page::{Look, Page, Picture, device};
    use std::path::PathBuf;

    /// The share of pixels that are far from a black page and red-dominant:
    /// the lit R.
    fn red(picture: &Picture) -> f64 {
        picture.share(|p| p[0] > 90 && p[0] > p[1].saturating_add(40))
    }

    #[test]
    fn the_ribbons_follow_the_theme_and_stop_with_the_mark() {
        let Some(device) = device(true) else {
            eprintln!("SKIP: no software (lavapipe) Vulkan adapter");
            return;
        };
        let look = |mark| Look { colours: LogoColours { mark, ..Default::default() }, ..Look::default() };
        let still = Page::still(device.clone(), look([0, 184, 173])).logo(0.0);
        assert_eq!(still.differs(&Page::still(device.clone(), look([0, 184, 173])).logo(30.0)), 0);
        assert!(still.differs(&Page::still(device.clone(), look([240, 150, 0])).logo(0.0)) > 1000);
        let mut moving = Page::new(device, look([0, 184, 173]));
        assert!(moving.logo(5.0).differs(&moving.logo(6.0)) > 1000);
        assert_eq!(still.at(0, 0), [0, 0, 0, 255], "no backdrop: the page shows through");
    }

    /// The logo of reduced motion on the software adapter against its
    /// reference.  `ROMACS_SCENE_BLESS=1` rewrites it.
    #[test]
    fn the_logo_draws_on_the_software_adapter() {
        let Some(device) = device(true) else {
            eprintln!("SKIP: no software (lavapipe) Vulkan adapter");
            return;
        };
        let still = Page::still(device, Look { page: [0x0a; 3], ..Look::default() }).logo(0.0);
        assert!(red(&still) > 0.04, "the lit R fills its place: {:.3}", red(&still));
        let path = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("src/render_thread/launch_logo/tests/fixtures/still.png");
        if std::env::var_os("ROMACS_SCENE_BLESS").is_some() {
            still.write(&path);
        }
        let blessed = Picture::read(&path).unwrap_or_else(|| panic!("no reference at {}", path.display()));
        assert_eq!((blessed.width, blessed.height), (still.width, still.height));
        let changed = still.differs(&blessed);
        assert!(still.fraction(changed) < 0.002, "{changed} pixels differ from {}", path.display());
    }

    /// A lost device takes the mark's surfaces and the word's mask with
    /// it: the next frame draws both again, as they were.
    #[test]
    fn the_logo_comes_back_whole_after_a_lost_device() {
        let Some(device) = device(true) else {
            eprintln!("SKIP: no software (lavapipe) Vulkan adapter");
            return;
        };
        let mut page = Page::still(device, Look::default());
        let before = page.logo(0.0);
        page.lose_device();
        assert!(page.logo(0.0).rgba == before.rgba, "the logo is not what it was");
    }

    fn decode(c: u8) -> f64 {
        let c = f64::from(c) / 255.0;
        if c <= 0.04045 { c / 12.92 } else { ((c + 0.055) / 1.055).powf(2.4) }
    }

    fn encode(linear: f64) -> f64 {
        let l = linear.clamp(0.0, 1.0);
        255.0 * if l <= 0.003_130_8 { l * 12.92 } else { 1.055 * l.powf(1.0 / 2.4) - 0.055 }
    }

    /// The logo over a translucent page far from black is the logo
    /// over that page: where it draws nothing the page shows at its
    /// opacity, to the logo's edges, and what it draws covers the page
    /// as far as the same logo covers a black and a white one (no
    /// backdrop, no dark halo round the glow, no holes).
    #[test]
    fn the_logo_composites_over_a_translucent_frame() {
        const ALPHA: f32 = 0.7;
        let Some(device) = device(true) else {
            eprintln!("SKIP: no software (lavapipe) Vulkan adapter");
            return;
        };
        let over = |page, alpha| Page::still(device.clone(), Look { page, alpha, ..Look::default() }).logo(0.0);
        let (black, white) = (over([0; 3], 1.0), over([255; 3], 1.0));
        let shown = over([124, 195, 178], ALPHA);
        let page = shown.at(0, 0);
        assert!(page[3].abs_diff(romacs_display_protocol::Color::channel(ALPHA)) <= 1, "the page is translucent: {page:?}");
        assert!(page[1] > 60, "the page is far from black: {page:?}");
        for (x, y) in [(shown.width - 1, 0), (0, shown.height - 1), (shown.width - 1, shown.height - 1), (0, 4)] {
            assert_eq!(shown.at(x, y), page, "({x}, {y}) at the logo's edge shows the page");
        }
        let (mut off, mut solid) = (0, 0);
        for ((got, black), white) in shown.rgba.chunks(4).zip(black.rgba.chunks(4)).zip(white.rgba.chunks(4)) {
            let clear = |c: usize| (decode(white[c]) - decode(black[c])).clamp(0.0, 1.0);
            let near = |got: u8, want: f64| (f64::from(got) - want).abs() <= 4.0;
            let lit = (0..3).all(|c| near(got[c], encode(decode(black[c]) + decode(page[c]) * clear(c))));
            off += usize::from(!lit || !near(got[3], 255.0 - (255.0 - f64::from(page[3])) * clear(1)));
            solid += usize::from(got[3] == 255);
        }
        assert!(shown.fraction(off) < 0.002, "{off} pixels are not the logo over the page");
        assert!(shown.fraction(solid) > 0.05, "the R is opaque over the translucent page: {solid}");
    }
}
