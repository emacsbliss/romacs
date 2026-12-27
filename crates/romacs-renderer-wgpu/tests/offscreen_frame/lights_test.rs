//! Light on boxes (`BoxLight`): what it lies on and under, what a frame of it
//! costs, and the frames it asks for.
use super::blocks_test::{BAND, BASE, RAIL, TEXT, block, frame};
use super::films_test::grid;
use super::*;
use romacs_display_protocol::{RoundBox, call_count};
use romacs_display_protocol::frame_glyphs::BoxLight;
use romacs_display_protocol::types::Rect;
use romacs_motion::{Ask, Glow, Lit, Once};
use romacs_renderer_wgpu::renderer::PlayTime;
use romacs_renderer_wgpu::{RowCache, cost};
use std::sync::Arc;
use std::time::Duration;

const MS: Duration = Duration::from_millis(1);

/// Light over BOUNDS, all of its colour at first and none at 300 ms.
fn light(bounds: Rect, once: Option<Duration>) -> BoxLight {
    let glow = Arc::new(Glow::new(MS * 300, &[(0.0, 1.0), (1.0, 0.0)]).unwrap());
    let shape = block(bounds);
    BoxLight { bounds, clip: shape.clip, radius: 0.0, within: None, colour: RAIL, lit: Lit { glow, once: once.map(|start| Once { start, length: MS * 300 }) } }
}

/// SHOWN through ROWS at AT, on a frame LEAVING or not: its pixels, the lights drawn and in how many
/// draws, the glyphs walked, and what they ask for.
fn draw(h: &mut Harness, rows: &mut RowCache, shown: &FrameGlyphBuffer, (at, leaving): (Duration, bool)) -> (Vec<u8>, [u64; 3], Ask) {
    let counts = || [cost::LIGHT_BOXES, cost::LIGHT_DRAWS, cost::GLYPHS_WALKED].map(call_count::of);
    h.renderer.set_scale_factor(1.0);
    h.atlas.set_current_frame_fonts(shown.font_bindings());
    h.renderer.set_play_time(PlayTime { grid: grid(), at, clock: at, moving: true });
    h.renderer.draw_leaving(leaving);
    let ((texture, view), before) = (make_tex(&h.renderer, "lights"), counts());
    h.renderer.render_frame_rows(&view, shown, &mut h.atlas, rows, mapping_for_scale(shown, W, H, 1.0), true);
    let after = counts();
    (read_tex(&h.renderer, &texture), std::array::from_fn(|at| after[at] - before[at]), h.renderer.take_play_waits().lights)
}

/// Light lies over a face's own background, which hides a box, and under the
/// text. Twenty are one draw, and a frame that only they changed in walks no
/// glyph and leaves what they lit as it was.
#[test]
fn light_lies_over_the_backgrounds_and_under_the_text() {
    let mut h = try_harness().expect("light needs a GPU adapter");
    let mut shown = frame(1.0, &TEXT, &[]);
    shown.layout_identity = 7;
    let (dark, ..) = draw(&mut h, &mut RowCache::default(), &shown, (Duration::ZERO, false));
    shown.glows.lights = (0..20).map(|at| light(Rect::new(4.0 + px::count(at) * 4.4, 10.0, 4.4, 10.0), Some(Duration::ZERO))).collect();
    let mut rows = RowCache::default();
    let (lit, cost, ask) = draw(&mut h, &mut rows, &shown, (Duration::ZERO, false));
    assert_eq!((&cost[..2], ask), (&[20, 1][..], Ask { every: true, change: None }));
    let colour = |pixels: &[u8], x, y| px(pixels, x, y).map(|v| if v > 128 { 255 } else { 0 });
    let of = |color: Color| [color.r, color.g, color.b, 1.0].map(|v| if v > 0.5 { 255 } else { 0 });
    assert_eq!([colour(&lit, 50, 15), colour(&lit, 80, 15), colour(&lit, 50, 5)], [of(RAIL), of(RAIL), of(BASE)]);
    assert_eq!(colour(&dark, 80, 15), of(BAND));
    let ink = |pixels: &[u8]| (4..40).flat_map(|x| (10..20).map(move |y| (x, y))).filter(|&(x, y)| px(pixels, x, y)[1] > 60).count();
    assert!(ink(&dark) > 20 && ink(&lit) == ink(&dark), "the text is as it was: {} of {}", ink(&lit), ink(&dark));
    let (later, cost, _) = draw(&mut h, &mut rows, &shown, (MS * 200, false));
    assert_eq!(cost, [20, 1, 0]);
    assert!((60..200).contains(&px(&later, 50, 15)[0]), "a third of it is left: {}", px(&later, 50, 15)[0]);
    let (over, cost, ask) = draw(&mut h, &mut rows, &shown, (MS * 300, false));
    assert!(over == dark && cost == [0; 3] && ask == Ask::default(), "{cost:?}, {ask:?}");
}

/// What no pixel shows of, and what a frame that is leaving shows, asks for
/// no frame. Defect: a flash scrolled away held the display's rate.
#[test]
fn light_out_of_sight_asks_for_nothing() {
    let mut h = try_harness().expect("light needs a GPU adapter");
    let mut asked = |light, leaving| {
        let mut shown = frame(1.0, &TEXT, &[]);
        shown.glows.lights = vec![light];
        draw(&mut h, &mut RowCache::default(), &shown, (Duration::ZERO, leaving)).2
    };
    let (seen, above) = (Rect::new(10.0, 10.0, 30.0, 10.0), Rect::new(10.0, -20.0, 30.0, 10.0));
    for once in [None, Some(Duration::ZERO)] {
        let under_another_window = BoxLight { clip: Rect::new(60.0, 0.0, 20.0, 40.0), ..light(seen, once) };
        let round = |x| Some(RoundBox { bounds: Rect::new(x, 5.0, 30.0, 20.0), radius: 4.0, edge: false });
        let [in_its_box, beside_its_box] = [5.0, 50.0].map(|x| BoxLight { within: round(x), ..light(seen, once) });
        let around = Some(RoundBox { bounds: Rect::new(5.0, 5.0, 70.0, 20.0), radius: 4.0, edge: false });
        let scrolled_away = BoxLight { within: around, ..under_another_window.clone() };
        let (width, wide) = (W as f32, |x| Rect::new(x, 10.0, 40.0, 10.0));
        let past_the_edge = Some(RoundBox { bounds: Rect::new(width + 5.0, 5.0, 40.0, 20.0), radius: 4.0, edge: false });
        let across_the_edge = BoxLight { clip: Rect::new(0.0, 0.0, 2.0 * width, 40.0), ..light(wide(width - 20.0), once) };
        let shown_past_the_edge = BoxLight { within: past_the_edge, ..across_the_edge.clone() };
        assert_ne!(asked(light(seen, once), false), Ask::default());
        assert_ne!(asked(across_the_edge, false), Ask::default());
        assert_eq!(asked(shown_past_the_edge, false), Ask::default(), "shown only beside the frame, which it reaches into");
        assert_ne!(asked(in_its_box, false), Ask::default());
        assert_eq!(asked(beside_its_box, false), Ask::default(), "cut away by the box it is in");
        assert_eq!(asked(scrolled_away, false), Ask::default(), "out of sight in a box that shows in part");
        assert_eq!(asked(light(above, once), false), Ask::default(), "off the frame");
        assert_eq!(asked(under_another_window, false), Ask::default(), "out of its window, on the frame");
        assert_eq!(asked(light(seen, once), true), Ask::default(), "on a frame that is leaving");
    }
}

/// Light on a layer mixes with what shows there by its own strength, however
/// clear the layer, drawn straight over the root or through a picture.
/// Defect: it took the layer's opacity, so a clear layer showed none.
#[test]
fn light_on_a_layer_is_as_strong_however_clear_the_layer_is() {
    use super::child_replay_test::{PLAIN, child, draw as draw_child};
    let mut h = try_harness().expect("light needs a GPU adapter");
    let linear = |pixels: &[u8], x, y| {
        let [r, g, b, _] = px(pixels, x, y).map(|v| f32::from(v) / 255.0);
        let color = Color::rgb(r, g, b).srgb_to_linear();
        [color.r, color.g, color.b]
    };
    for alpha in [0.0, 0.53, 1.0] {
        let mut shown = child(&["mWiw"], 0);
        shown.background_alpha = alpha;
        let (dark, _) = draw_child(&mut h, None, &shown, PLAIN);
        let glow = Arc::new(Glow::new(MS * 300, &[(0.0, 0.6), (1.0, 0.6)]).unwrap());
        shown.glows.lights = vec![BoxLight { lit: Lit { glow, once: None }, ..light(Rect::new(4.0, 4.0, 40.0, 30.0), None) }];
        let (lit, _) = draw_child(&mut h, None, &shown, PLAIN);
        let (before, after) = (linear(&dark, 30, 32), linear(&lit, 30, 32));
        for (at, own) in [RAIL.r, RAIL.g, RAIL.b].into_iter().enumerate() {
            let expected = 0.6 * own + 0.4 * before[at];
            assert!((after[at] - expected).abs() < 0.02, "at {alpha}, {before:?} lit is {after:?}");
        }
        let far = Rect::new(50.0, 38.0, 1.0, 1.0);
        let inner = romacs_display_protocol::frame_glyphs::TextBlock { depth: 1, clip: far, ..block(far) };
        shown.blocks = vec![inner].into();
        assert!(alpha.eq(&1.0) || romacs_renderer_wgpu::renderer::PreparedChildFrame::needs_picture(&shown, 1.0));
        let (pictured, _) = draw_child(&mut h, None, &shown, PLAIN);
        let same = (4..36).flat_map(|y| (6..56).map(move |x| (x, y))).all(|(x, y)| px(&lit, x, y).iter().zip(px(&pictured, x, y)).all(|(a, b)| a.abs_diff(b) <= 2));
        assert!(same, "at {alpha}, through a picture it is otherwise");
    }
}
