//! A pixel scroll can drop a short glyph before the row leaves the window.
use super::{Rng, both, face, frame, placed_rows, tree};
use romacs_display_protocol::call_count;
use romacs_layout_input::{FaceHandle, FaceRun, InlineImage, LineWrap, Stretch, StretchWidth, WindowSnapshot};
use std::rc::Rc;
use std::sync::Arc;

fn window(text: &str) -> WindowSnapshot {
    let mut window = crate::metrics_snapshot(&face("Liberation Mono", 20.0));
    window.width = 300;
    window.height = 120;
    window.text.utf8 = text.into();
    window
}

#[test]
fn typing_in_two_panes_looks_up_each_painted_row_once() {
    let mut engine = crate::test_fonts::engine();
    let mut first = window("one\ntwo");
    let mut second = window("three\nfour");
    second.id = 2;
    for step in 1..=4 {
        first.text.utf8.push('x');
        first.point_byte = first.text.utf8.len();
        let snapshot = Rc::new(frame(vec![first.clone(), second.clone()]));
        let before = call_count::of("layout.row-lookups");
        let (painted, _) = engine.layout_frame(&snapshot, step, None).unwrap();
        assert_eq!(placed_rows(&painted).len(), 4);
        assert_eq!(call_count::of("layout.row-lookups") - before, 4);
    }
}

#[test]
fn scrolling_both_panes_keeps_rows_while_all_glyphs_survive() {
    let mut engine = crate::test_fonts::engine();
    let mut first = window("one\ntwo");
    let mut second = window("three\nfour");
    second.id = 2;
    let mut paint = |scroll| {
        first.vscroll_px = scroll;
        second.vscroll_px = scroll;
        let snapshot = Rc::new(frame(vec![first.clone(), second.clone()]));
        let (painted, _) = engine.layout_frame(&snapshot, u64::from(scroll) + 1, None).unwrap();
        placed_rows(&painted)
    };
    let original = paint(0);
    assert_eq!(original.len(), 4);
    for scroll in 1..=15 {
        let before = call_count::of("layout.row-lookups");
        let moved = paint(scroll);
        assert_eq!(moved.len(), original.len());
        assert!(original.iter().zip(&moved).all(|(a, b)| Arc::ptr_eq(a, b)), "scroll {scroll}");
        assert_eq!(call_count::of("layout.row-lookups") - before, 4, "scroll {scroll}");
    }
}

#[test]
fn clipping_each_pixel_agrees_with_whole_for_marks_images_and_connectors() {
    let mut engine = crate::test_fonts::engine();
    assert!(engine.store.check);
    let mut wrapped = window("XXXXXXXXXXXX\ntail");
    wrapped.width = 96;
    wrapped.wrap = LineWrap::Window;
    wrapped.faces.push(face("Liberation Mono", 36.0));
    wrapped.text.face_runs.push(FaceRun { bytes: 0..12, face: FaceHandle(1) });
    let mut mixed = window("  Xy\ntail");
    mixed.faces.push(face("Liberation Mono", 36.0));
    mixed.text.face_runs.push(FaceRun { bytes: 2..3, face: FaceHandle(1) });
    mixed.stretches.push(Stretch {
        byte: 0, width: StretchWidth::Width { width: 24, zero_ok: false }, tree: Some(tree(&mut Rng(11))), rule: None,
    });
    mixed.images.push(InlineImage {
        byte: 1, image: 7, surface: 0, presentation: romacs_display_protocol::SurfacePresentation::default(),
        width: 12, ascent: 7, descent: 2, body_x: 0, body_y: 0, fit_cell: false, source: (0, 0, 12, 9), full: (12, 9), relief: 0, relief_background: None,
    });
    mixed.point_byte = 1;
    let mut truncated = mixed.clone();
    truncated.wrap = LineWrap::Truncate;
    truncated.width = 40;
    let mut rtl = window("אבxג\ntail");
    rtl.faces.push(face("Liberation Mono", 9.0));
    rtl.text.face_runs.push(FaceRun { bytes: 4..5, face: FaceHandle(1) });
    rtl.point_byte = 4;
    for mut pane in [wrapped, mixed, truncated, rtl] {
        for scroll in 0..=80 {
            pane.vscroll_px = scroll;
            both(&mut engine, &frame(vec![pane.clone()]), u64::from(scroll) + 1);
        }
    }
}

#[test]
fn scaled_slices_fill_the_placeholder_spaces_and_keep_the_next_character() {
    use romacs_display_protocol::FrameGlyph;
    let mut engine = crate::test_fonts::engine();
    let mut pane = window("  x");
    let geometry = |frame: &romacs_display_protocol::FrameGlyphBuffer| frame.glyphs().filter_map(|g| match g {
        FrameGlyph::Char { x, y, width, height, .. } | FrameGlyph::Image { x, y, width, height, .. } =>
            Some((x, y, width, height)),
        _ => None,
    }).collect::<Vec<_>>();
    let plain = geometry(&engine.layout(&pane, 1).unwrap());
    assert_eq!(plain.len(), 3);
    for (byte, side) in [(0, 2), (1, 64)] {
        pane.images.push(InlineImage {
            byte, image: 7, surface: 0, presentation: romacs_display_protocol::SurfacePresentation::default(), fit_cell: true,
            width: 12, ascent: 7, descent: 2, body_x: 0, body_y: 0, source: (side, 0, side, side),
            full: (2 * side, side), relief: 0, relief_background: None,
        });
    }
    let painted = engine.layout(&pane, 2).unwrap();
    assert_eq!(geometry(&painted), plain);
    assert_eq!(painted.glyphs().filter(|g| matches!(g, FrameGlyph::Image { .. })).count(), 2);
    both(&mut engine, &frame(vec![pane]), 3);
}

#[test]
fn scaled_slices_keep_subpixel_source_edges_when_cropped() {
    let image = InlineImage { source: (2, 0, 2, 1), full: (4, 1), ..slice() };
    let fitted = crate::ink::fit(image, (8.0, 16.0), (1.0, 3.0));
    assert_eq!(fitted.size, (4.0, 16.0));
    assert_eq!(fitted.source, romacs_display_protocol::ImageSourceRect::new(0.5625, 0.0, 0.25, 1.0));
}

fn slice() -> InlineImage {
    InlineImage {
        byte: 0, image: 7, surface: 0, presentation: romacs_display_protocol::SurfacePresentation::default(), fit_cell: true,
        width: 0, ascent: 0, descent: 0, body_x: 0, body_y: 0, source: (0, 0, 1, 1),
        full: (1, 1), relief: 0, relief_background: None,
    }
}

#[test]
fn scaled_slice_spans_the_settled_row_even_when_its_face_scrolls_out() {
    use romacs_display_protocol::FrameGlyph;
    let mut engine = crate::test_fonts::engine();
    let mut pane = window(" X\ntail");
    pane.faces.push(face("Liberation Mono", 36.0));
    pane.text.face_runs.push(FaceRun { bytes: 1..2, face: FaceHandle(1) });
    pane.images.push(slice());
    for scroll in [0, 25] {
        pane.vscroll_px = scroll;
        let painted = engine.layout(&pane, 1).unwrap();
        let row = painted.glyphs().find_map(|g| match g {
            FrameGlyph::Char { char: 'X', y, height, .. } => Some((y, height)),
            _ => None,
        }).unwrap();
        let (body, slot, bounds) = painted.glyphs().find_map(|g| match g {
            FrameGlyph::Image { y, height, slot_rect, box_rect, .. } => Some(((y, height), slot_rect, box_rect)),
            _ => None,
        }).unwrap();
        assert_eq!(body, row);
        assert_eq!((slot.y, slot.height), row);
        assert_eq!(slot, bounds);
        both(&mut engine, &frame(vec![pane.clone()]), u64::from(scroll) + 2);
    }
}

#[test]
fn a_crop_too_thin_to_sample_never_draws_the_whole_image() {
    use romacs_display_protocol::FrameGlyph;
    use romacs_layout_input::{BoxRoom, Extent, Hscroll};
    let mut engine = crate::test_fonts::engine();
    let mut pane = window(" ");
    pane.wrap = LineWrap::Truncate;
    pane.images.push(InlineImage { full: (16_384, 1), ..slice() });
    let mut block = super::rooms::chip(0..1, BoxRoom::default());
    block.extent = Extent::Full;
    block.room.pad.left = 2;
    pane.blocks.push(block);
    for shift in [0, 11] {
        pane.hscroll = Hscroll::uniform(shift);
        let painted = engine.layout(&pane, 1).unwrap();
        let shown = painted.glyphs().any(|g| matches!(g, FrameGlyph::Image { .. }));
        assert_eq!(shown, shift == 0);
        both(&mut engine, &frame(vec![pane.clone()]), u64::from(shift) + 2);
    }
}
