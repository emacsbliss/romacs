//! Where the boxes of a window's blocks lie: over their rows, as wide as
//! their extent says, square where the window cuts them, and never moving
//! a row or a glyph.

use crate::support;
use romacs_display_protocol::{Color, FrameGlyph, FrameGlyphBuffer, Px, Rect, RoundBox, TextBlock};
use romacs_layout::LayoutEngine;
use romacs_layout_input::{Block, BlockRule, BoxRoom, Count, Extent, Face, FaceHandle, Hscroll, InlineImage, LineNumbers, LineWrap, Prefix, PrefixRun, RuleStyle, Sides, Stretch, StretchWidth, Strip, StripShape, WindowEnd, WindowSnapshot};
use std::ops::Range;
use std::rc::Rc;

fn faces() -> Vec<Face> {
    let plain = support::face("Liberation Mono", 16.0);
    vec![plain.clone(), Face { background: [40, 60, 90], foreground: [200, 100, 50], ..plain }]
}

/// The line height and column width of the text.
fn cell() -> (f32, f32) {
    let (line, column) = romacs_layout::frame_metrics(&faces()[0]).unwrap();
    (support::px(line), support::px(column))
}

fn block(bytes: Range<usize>, extent: Extent) -> Block {
    Block { bytes, depth: 0, face: Some(FaceHandle(1)), edge: false, rail: None, extent, radius: 8.0, left: 0.0, inset_right: 0.0, bleed: (0.0, [0.0; 2]), room: BoxRoom::default(), columns: vec![], rule: None, open: [false; 2], paint_only: false, moves: None }
}

/// Light on BYTES, over and over.
fn light(bytes: Range<usize>) -> Block {
    let glow = romacs_motion::Glow::new(std::time::Duration::from_millis(300), &[(0.0, 1.0)]).unwrap();
    Block { moves: Some(romacs_layout_input::Moves::Lit(romacs_motion::Lit { glow: std::sync::Arc::new(glow), once: None })), radius: 4.0, ..block(bytes, Extent::Full) }
}

/// TEXT in a window 20 columns wide and ROWS tall, with BLOCKS.
fn window(text: &str, rows: u32, blocks: Vec<Block>) -> WindowSnapshot {
    let (line, column) = romacs_layout::frame_metrics(&faces()[0]).unwrap();
    WindowSnapshot { blocks, ..support::window(20 * column, rows * line, support::slice(text), faces()) }
}

fn lay_out(engine: &mut LayoutEngine, snapshot: &WindowSnapshot) -> (FrameGlyphBuffer, WindowEnd) {
    let frame = support::frame(snapshot.width, snapshot.height, vec![support::placed(0, 0, snapshot.clone())]);
    let (frame, mut ends) = engine.layout_frame(&Rc::new(frame), 1, None).unwrap();
    (frame, ends.remove(0))
}

fn boxes(snapshot: &WindowSnapshot) -> std::sync::Arc<Vec<TextBlock>> {
    lay_out(&mut LayoutEngine::new().unwrap(), snapshot).0.blocks
}

/// RECT in columns and rows, from its left to its right and its top to its bottom.
fn cells(rect: Rect) -> [Px; 4] {
    let (line, column) = cell();
    [rect.x / column, rect.right() / column, rect.y / line, rect.bottom() / line].map(Px)
}

fn at(cells: [f32; 4]) -> [Px; 4] { cells.map(Px) }

/// A tile's text has a stretch on every line of tiles. It is one tile, so
/// its selection is one box, and one that glows. Text that is no rectangle,
/// wrapped or read both ways, keeps its runs: a box round them all would
/// cover what is between them.
#[test]
fn the_pieces_of_a_selected_tile_are_one_box() {
    let piece = |bytes| Block { moves: Some(romacs_layout_input::Moves::Selected(2)), ..block(bytes, Extent::Inline) };
    let of = |text: &str, blocks| boxes(&window(text, 6, blocks));
    let places = |made: &[TextBlock]| made.iter().map(|block| cells(block.bounds)).collect::<Vec<_>>();
    let made = of("one two \nsix four\n", vec![piece(4..8), piece(13..17), block(9..12, Extent::Inline)]);
    assert_eq!(places(&made), [at([4.0, 8.0, 0.0, 2.0]), at([0.0, 3.0, 1.0, 2.0])]);
    assert_eq!(made[0].selected.map(|selected| selected.row), Some(2));
    assert_eq!(places(&of("one two\nthree four\n", vec![piece(4..13)])), [at([4.0, 7.0, 0.0, 1.0]), at([0.0, 5.0, 1.0, 2.0])]);
    let text = "ab \u{5d0}\u{5d1} \u{5d2}\u{5d3} cd\n";
    let made = of(text, vec![piece(0..text.find('\u{5d0}').unwrap() + 4)]);
    assert_eq!(made.len(), 2, "not over the word between: {made:?}");
}

#[test]
fn a_full_box_spans_the_text_area_over_its_rows() {
    let (_, column) = cell();
    let text = "ab\ncd\nef\ngh\n";
    let made = boxes(&window(text, 6, vec![block(3..9, Extent::Full)]));
    assert_eq!(made.len(), 1);
    assert_eq!(cells(made[0].bounds), at([0.0, 20.0, 1.0, 3.0]));
    assert_eq!((made[0].fill, made[0].base, made[0].edge), (Some(Color::from_pixel(0x0028_3c5a)), Color::from_pixel(0), None));
    let inset = Block { left: column, inset_right: 2.0 * column, bleed: (column, [cell().0; 2]), edge: true, rail: Some(FaceHandle(1)), ..block(1..7, Extent::Full) };
    let made = boxes(&window("\ncd\nef\n\ngh\n", 6, vec![inset]));
    assert_eq!(cells(made[0].bounds), at([0.0, 19.0, 0.0, 4.0]));
    let ink = Some(Color::from_pixel(0x00c8_6432));
    assert_eq!((made[0].edge, made[0].rail), (ink, ink));
}

#[test]
fn a_box_stands_inside_its_rows_and_its_corners_stay_out_of_sight() {
    let within = |bytes| Block { bleed: (0.0, [-3.0, 1.0]), ..block(bytes, Extent::Full) };
    let made = boxes(&window("ab\ncd\nef\n\ngh\n", 6, vec![within(3..9)]));
    assert_eq!((made[0].bounds.y, made[0].bounds.height), (cell().0 + 3.0, 2.0 * cell().0 - 2.0));
    // Cut by the window's end, no corner shows there.
    let inside = Block { bleed: (0.0, [-9.0; 2]), ..block(3..9, Extent::Full) };
    let made = boxes(&window("ab\ncd\nef\ngh\n", 2, vec![inside]));
    assert!(made[0].bounds.bottom() >= 2.0 * cell().0 + made[0].radius);
}

/// The box of a pad is around the room, and one within it inside that.
#[test]
fn a_padded_box_holds_its_room_and_the_box_in_it_stands_in_that() {
    let (line, column) = cell();
    let padded = |bytes, [left, top, right, bottom]: [u16; 4], extent| Block { room: BoxRoom { pad: Sides { left, top, right, bottom }, ..BoxRoom::default() }, ..block(bytes, extent) };
    let inner = |extent| Block { depth: 1, ..padded(6..9, [3, 2, 1, 5], extent) };
    let of = |extent| {
        let made = boxes(&window("ab\ncd\nef\ngh\n", 9, vec![padded(3..9, [10, 4, 20, 6], Extent::Full), inner(extent)]));
        [made[0].bounds, made[1].bounds]
    };
    let width = 20.0 * column;
    let rect = |left, right, top, bottom| Rect::new(left, top, right - left, bottom - top);
    // Rows: ab, 4 and cd, 2 and ef and 5 and 6, gh.
    let ef = 2.0 * line + 4.0;
    assert_eq!(of(Extent::Full), [rect(0.0, width, line, ef + line + 13.0), rect(10.0, width - 20.0, ef, ef + line + 7.0)]);
    assert_eq!(of(Extent::Fit)[1], rect(10.0, 13.0 + 2.0 * column + 1.0, ef, ef + line + 7.0));
}

/// Two boxes with room side by side, in a row too short for both: neither is
/// broken, though the words in them could be.
#[test]
fn a_box_in_a_line_keeps_its_room_and_goes_to_the_next_row_whole() {
    let (line, column) = cell();
    let sides = |h, v| Sides { left: h, top: v, right: h, bottom: v };
    let chip = |bytes, gap| Block { room: BoxRoom { pad: sides(10, 2), gap: sides(gap, 6) }, ..block(bytes, Extent::Inline) };
    let of = |text: &str, blocks| boxes(&window(text, 9, blocks)).iter().map(|block| block.shown().unwrap()).collect::<Vec<_>>();
    let rect = |left, width, top| Rect::new(left, top, width, line + 4.0);
    // The larger of two gaps is between them, and none is before the first.
    assert_eq!(of("a bcd ef\n", vec![chip(0..3, 8), chip(3..7, 5)]), [rect(0.0, 3.0 * column + 20.0, 0.0), rect(3.0 * column + 28.0, 4.0 * column + 20.0, 0.0)]);
    let next = line + 4.0 + 6.0;
    assert_eq!(of("aaa aaaabbb bbbb c\n", vec![chip(0..8, 8), chip(8..16, 8)]), [rect(0.0, 8.0 * column + 20.0, 0.0), rect(0.0, 8.0 * column + 20.0, next)]);
    // One wider than the row is broken, and has its sides where it starts and stops.
    let text = format!("ab {}\n", "c".repeat(30));
    let made = of(&text, vec![chip(3..33, 8)]);
    assert_eq!((made.len(), Px(made[0].x), Px(made[0].y), Px(made[1].x)), (2, Px(0.0), Px(next), Px(0.0)));
    assert_eq!(Px(made[0].width + made[1].width), Px(30.0 * column + 20.0));
    // A box in another adds its own inside that one's.
    let inner = Block { depth: 1, ..chip(0..2, 3) };
    let made = of("ab cd\n", vec![chip(0..5, 8), inner]);
    assert_eq!(made, [Rect::new(0.0, 0.0, 5.0 * column + 20.0 + 26.0 + 3.0 - 3.0, line + 8.0), rect(13.0, 2.0 * column + 20.0, 2.0)]);
}

/// Defect: a tab after a wrapped row stopping short of its column, once more
/// by the pad for each row above it.
#[test]
fn a_padded_line_is_laid_out_as_in_a_window_that_much_narrower() {
    let column = cell().1;
    let pad = Sides { left: 11, top: 0, right: 7, bottom: 0 };
    let shown = |text: &str, wrap, wider: u32, blocks| {
        let mut shown = WindowSnapshot { wrap, blocks, ..window(text, 12, vec![]) };
        shown.width = romacs_layout::frame_metrics(&faces()[0]).unwrap().1 * 6 + wider;
        shown.chrome.right_fringe = 8;
        let (frame, end) = lay_out(&mut LayoutEngine::new().unwrap(), &shown);
        let letters: Vec<_> = frame.glyphs().filter_map(|glyph| match glyph { FrameGlyph::Char { char, x, y, .. } => Some((char, x, Px(y))), _ => None }).collect();
        (letters, end.rows.iter().map(|row| row.start).collect::<Vec<_>>())
    };
    for text in ["abcdefg\tZ", "abcdefabcdefabcdefg\tZ", "ab cd ef\tgh ij\tk lm\tZ", "אבגדהוז\tש", "אב גד הו\tזח טי\tכ ל"] {
        for wrap in [LineWrap::default(), LineWrap::Word] {
            let narrow = shown(text, wrap, 0, vec![]);
            let padded = Block { room: BoxRoom { pad, ..BoxRoom::default() }, ..block(0..text.len(), Extent::Full) };
            let (letters, rows) = shown(text, wrap, 18, vec![padded]);
            assert!(rows.len() > 1, "{text:?} is wrapped");
            let moved: Vec<_> = letters.into_iter().map(|(char, x, y)| (char, Px(x - 11.0), y)).collect();
            assert_eq!((moved, rows), (narrow.0.into_iter().map(|(char, x, y)| (char, Px(x), y)).collect(), narrow.1), "{text:?} {wrap:?} in columns of {column}");
        }
    }
}

/// Defect: a box whose pad is wider than the window showing none of its text.
#[test]
fn a_pad_wider_than_the_window_leaves_the_text_a_cell() {
    let (line, column) = cell();
    let width = 20.0 * column;
    for [left, right] in [[400u16, 0], [400, 400], [0, 400], [120, 400]] {
        let padded = |depth, extent| Block { depth, room: BoxRoom { pad: Sides { left, top: 0, right, bottom: 0 }, ..BoxRoom::default() }, ..block(0..3, extent) };
        for extent in [Extent::Full, Extent::Fit] {
            let (frame, end) = lay_out(&mut LayoutEngine::new().unwrap(), &window("abc", 4, vec![padded(0, extent), padded(1, extent)]));
            let letters: Vec<_> = frame.glyphs().filter_map(|glyph| match glyph { FrameGlyph::Char { char, x, .. } if char.is_alphabetic() => Some((char, x)), _ => None }).collect();
            assert_eq!((letters.iter().map(|&(char, _)| char).collect::<String>().as_str(), end.rows.len()), ("abc", 3), "{left} {right}");
            assert!(letters.iter().all(|&(_, x)| x >= 0.0 && x + column <= width), "{letters:?} in {width}");
            // Each box is round its text, the inner one too.
            for made in frame.blocks.iter() {
                assert!(made.bounds.x <= letters[0].1 && letters[0].1 + column <= made.bounds.right() + 0.5 && Px(made.bounds.height) == Px(3.0 * line), "{:?} round {letters:?}", made.bounds);
            }
        }
    }
}

/// Defect: a box broken between rows drawn as if it ended there, its edge on
/// the letters at the break.
#[test]
fn a_box_in_a_line_is_open_where_a_row_breaks_it() {
    let sides = Sides { left: 10, top: 2, right: 10, bottom: 2 };
    let wide = |room, bytes| Block { edge: true, room, ..block(bytes, Extent::Inline) };
    // At a side past what shows, and its corner too, there is no edge.
    let open = |made: &TextBlock| {
        let shown = made.shown().unwrap();
        [shown.x - made.bounds.x, made.bounds.right() - shown.right()].map(|past| { assert!(past < 0.5 || past > made.radius); past > 0.5 })
    };
    let padded = BoxRoom { pad: sides, ..BoxRoom::default() };
    for (letter, ends) in [("c", [[false, true], [true, true], [true, false]]), ("ש", [[true, false], [true, true], [false, true]])] {
        let text = format!("{}\n", letter.repeat(50));
        let of = |room| boxes(&window(&text, 9, vec![wide(room, 0..text.len() - 1)])).iter().map(open).collect::<Vec<_>>();
        assert_eq!(of(padded), ends, "{letter}");
        // Light on it fills what is drawn of it, no more. Defect: it went on
        // over the text past the break.
        let (frame, _) = lay_out(&mut LayoutEngine::new().unwrap(), &window(&text, 9, vec![wide(padded, 0..text.len() - 1), light(0..text.len() - 1)]));
        let drawn: Vec<_> = frame.blocks.iter().map(|made| (made.bounds, made.clip)).collect();
        assert_eq!(frame.glows.lights.iter().map(|light| (light.bounds, light.clip)).collect::<Vec<_>>(), drawn, "{letter}");
        // One that keeps no room is drawn as ever.
        assert_eq!(of(BoxRoom::default()), [[false; 2]; 3]);
    }
}

/// Defect: a picture wider than its room painting over the pad
/// beside it, up to the window's edge.
#[test]
fn a_picture_wider_than_its_room_is_cut_at_the_pad() {
    let (line, _) = cell();
    let image = InlineImage { byte: 0, image: 7, surface: 0, presentation: romacs_display_protocol::SurfacePresentation::default(), width: 90, ascent: 12, descent: 0,
        body_x: 2, body_y: 2, fit_cell: false, source: (0, 0, 86, 8), full: (86, 8), relief: 2, relief_background: None };
    for (text, wrap, shift, whole) in [(" \n", LineWrap::Truncate, 0, 90.0), (" \n", LineWrap::Truncate, 5, 85.0), (" ab\n", LineWrap::default(), 0, 90.0), (" \u{5d0}\u{5d1}\n", LineWrap::default(), 0, 100.0)] {
        let paints = |right| {
            let padded = Block { room: BoxRoom { pad: Sides { left: 0, top: 0, right, bottom: 0 }, ..BoxRoom::default() }, face: None, ..block(0..text.len(), Extent::Full) };
            let shown = WindowSnapshot { width: 100, wrap, images: vec![image], hscroll: Hscroll::uniform(shift), ..window(text, 6, vec![padded]) };
            let (frame, end) = lay_out(&mut LayoutEngine::new().unwrap(), &shown);
            let ends: Vec<_> = frame.glyphs().filter_map(|glyph| match glyph {
                FrameGlyph::Image { x, width, slot_rect, .. } => Some((x + width).max(slot_rect.right())),
                FrameGlyph::Stretch { x, y, width, .. } if y < line => Some(x + width),
                _ => None,
            }).collect();
            (ends.into_iter().fold(0.0f32, f32::max), end.rows)
        };
        let ((free, rows), (cut, padded)) = (paints(0), paints(30));
        assert_eq!([Px(free), Px(cut)], [Px(whole), Px(70.0)], "{text:?} by {shift}");
        assert_eq!(rows, padded, "its advance is its own");
    }
}

/// An Org rule is one placeholder with a hairline many columns wide.
/// Defect: light took it for a dot and lit a disc as large as the window.
#[test]
fn a_rule_is_lit_along_its_row() {
    let (line, column) = romacs_layout::frame_metrics(&faces()[0]).unwrap();
    let across = 10 * column;
    let rule = Stretch { byte: 0, width: StretchWidth::Width { width: i64::from(across), zero_ok: true }, tree: None, rule: Some(RuleStyle::Hairline) };
    let (frame, _) = lay_out(&mut LayoutEngine::new().unwrap(), &WindowSnapshot { stretches: vec![rule], ..window(" \n", 4, vec![light(0..1)]) });
    assert_eq!(frame.glows.lights.iter().map(|light| light.bounds).collect::<Vec<_>>(), [Rect::new(0.0, 0.0, support::px(across), support::px(line))]);
}

/// Light has no shape of its own: it takes that of the box its text has in
/// each window, all of it or the lines it covers, that of the chip on the
/// same text, and with no box that of the text. It moves nothing.
#[test]
fn a_light_takes_the_shape_of_the_box_its_text_has() {
    let lay = |snapshot: &WindowSnapshot| lay_out(&mut LayoutEngine::new().unwrap(), snapshot);
    let text = "ab\ncd ef gh\nij\nkl\n";
    let ((line, column), (tall, wide)) = (cell(), romacs_layout::frame_metrics(&faces()[0]).unwrap());
    let card = Block { bleed: (0.0, [-2.0; 2]), ..block(3..15, Extent::Full) };
    let chip = Block { depth: 1, radius: 3.0, ..block(6..8, Extent::Inline) };
    let still = lay(&window(text, 6, vec![card.clone(), chip.clone()]));
    let on = |bytes| {
        let (frame, end) = lay(&window(text, 6, vec![card.clone(), chip.clone(), light(bytes)]));
        assert_eq!((&frame.blocks, end), (&still.0.blocks, still.1.clone()), "the boxes and rows are as they were");
        frame.glows.lights.iter().map(|light| (cells(light.bounds), Px(light.radius), light.within.map(|within| Px(within.radius)))).collect::<Vec<_>>()
    };
    let rows = |top, bottom| [0.0, 20.0, top, bottom];
    assert_eq!(on(3..15), [(at(rows(1.0 + 2.0 / line, 3.0 - 2.0 / line)), Px(0.0), Some(Px(8.0)))], "the card, inside its corners");
    assert_eq!(on(12..15), [(at(rows(2.0, 3.0 - 2.0 / line)), Px(0.0), Some(Px(8.0)))], "a line of it");
    assert_eq!(on(9..11), [(at([6.0, 8.0, 1.0, 2.0]), Px(4.0), Some(Px(8.0)))], "a word of it");
    assert_eq!(on(6..8), [(at([3.0, 5.0, 1.0, 2.0]), Px(3.0), None)], "the chip");
    assert_eq!(on(0..2), [(at([0.0, 2.0, 0.0, 1.0]), Px(4.0), None)], "no box");
    let across = 0.75 * line;
    let disc = Rect::new((column - across) / 2.0, (line - across) / 2.0, across, across);
    assert_eq!(on(0..1), [(cells(disc), Px(across / 2.0), None)], "a disc around a dot");
    // A window half as wide wraps the text and has a box of its own.
    let narrow = |blocks| lay(&WindowSnapshot { blocks, ..support::window(6 * wide, 8 * tall, support::slice(text), faces()) }).0;
    let frame = narrow(vec![card.clone(), light(3..15)]);
    assert_eq!(frame.glows.lights[0].bounds, frame.blocks[0].bounds);
    assert_eq!(cells(frame.blocks[0].bounds), at([0.0, 6.0, 1.0 + 2.0 / line, 4.0 - 2.0 / line]));
    // With no box each row is lit as far as its letters go, of six columns
    // one the wrap's mark. Defect: a wrapped heading lit the empty end of its
    // last row.
    let bare = narrow(vec![light(3..12)]).glows.lights;
    assert_eq!(bare.iter().map(|light| cells(light.bounds)).collect::<Vec<_>>(), [at([0.0, 5.0, 1.0, 2.0]), at([0.0, 3.0, 2.0, 3.0])]);
}

/// The number is beside its line's text, not at the top of the room over it.
#[test]
fn a_line_s_number_stands_beside_its_first_row_of_text() {
    let numbers = LineNumbers { beside: 4, width: 36, ground: true, face: FaceHandle(0), current: FaceHandle(0), count: Count::Lines { point: 0, starts: vec![(0, 7), (3, 8)], from: None } };
    let pad = Sides { left: 5, top: 9, right: 0, bottom: 4 };
    let padded = Block { room: BoxRoom { pad, ..BoxRoom::default() }, ..block(0..3, Extent::Full) };
    let shown = WindowSnapshot { line_numbers: Some(numbers), ..window("ab\ncd\n", 4, vec![padded]) };
    let (frame, _) = lay_out(&mut LayoutEngine::new().unwrap(), &shown);
    let top = |wanted: char| frame.glyphs().find_map(|glyph| match glyph { FrameGlyph::Char { char, y, .. } if char == wanted => Some(Px(y)), _ => None });
    let line = cell().0;
    assert_eq!([top('7'), top('a'), top('8'), top('c')], [9.0, 9.0, line + 13.0, line + 13.0].map(|y| Some(Px(y))));
}

#[test]
fn a_box_covers_wrapped_rows_and_blank_lines() {
    let text = format!("{}\n\nz\n", "a".repeat(45));
    let made = boxes(&window(&text, 8, vec![block(0..47, Extent::Full)]));
    assert_eq!(cells(made[0].bounds)[2..], at([0.0, 0.0, 0.0, 4.0])[2..]);
}

#[test]
fn a_fitted_box_is_as_wide_as_its_widest_shown_row() {
    let text = "a\nabcde\nabc\nabcdefgh\n";
    let made = boxes(&window(text, 8, vec![block(0..12, Extent::Fit)]));
    assert_eq!(cells(made[0].bounds), at([0.0, 5.0, 0.0, 3.0]));
    // The wide row is below the window.
    let made = boxes(&window(text, 2, vec![block(0..text.len(), Extent::Fit)]));
    assert_eq!(cells(made[0].bounds)[1], Px(5.0));
}

#[test]
fn lines_between_columns_go_down_the_whole_box_over_the_boxes_in_it() {
    let column = cell().1;
    let table = Block { left: column, columns: vec![0.5 * column, 2.0 * column, 4.0 * column, 9.0 * column], edge: true, ..block(3..13, Extent::Fit) };
    let head = Block { depth: 1, radius: 0.0, left: column, ..block(3..8, Extent::Fit) };
    let made = boxes(&window("ab\ncdefg\nhijk\nl\n", 6, vec![table, head]));
    let lines: Vec<_> = made.iter().filter(|made| made.bounds.width < 1.0).collect();
    // The first is before the box, the last past it.
    assert_eq!(lines.iter().map(|line| cells(line.bounds)[0]).collect::<Vec<_>>(), [Px(2.0), Px(4.0)]);
    for line in lines {
        // One device pixel is drawn at least: more than one at no scale.
        assert!(line.bounds.width < 0.1);
        assert_eq!(cells(line.bounds)[2..], cells(made[0].bounds)[2..]);
        assert!(line.fill == Some(Color::from_pixel(0x00c8_6432)) && made.iter().all(|made| made.bounds.width < 1.0 || made.depth < line.depth));
    }
    // The square one, and it alone, keeps to the round one's corners.
    let within = Some(RoundBox { bounds: made[0].bounds, radius: 8.0, edge: true });
    assert_eq!(made.iter().filter(|made| made.bounds.width > 1.0).map(|made| made.within).collect::<Vec<_>>(), [None, within]);
}

/// Defect: a card under a heading painting over the heading's descenders.
#[test]
fn a_box_grows_over_blank_rows_alone() {
    let line = cell().0;
    let grows = |text: &str, bytes: Range<usize>| {
        let made = boxes(&window(text, 6, vec![Block { bleed: (0.0, [0.5 * line; 2]), ..block(bytes, Extent::Full) }]));
        [cells(made[0].bounds)[2], cells(made[0].bounds)[3]]
    };
    assert_eq!(grows("ab\n\ncd\n\nef\n", 4..7), [Px(1.5), Px(3.5)]);
    assert_eq!(grows("ab\ncd\nef\n", 3..6), [Px(1.0), Px(2.0)]);
    // At the window's top its edge stays in sight.
    assert_eq!(grows("ab\n\ncd\n", 0..3), [Px(0.0), Px(1.5)]);
    // It stands inside its rows whatever is beside them.
    let inside = Block { bleed: (0.0, [-0.25 * line; 2]), ..block(3..6, Extent::Full) };
    assert_eq!(cells(boxes(&window("ab\ncd\nef\n", 6, vec![inside]))[0].bounds)[2..], [Px(1.25), Px(1.75)]);
}

#[test]
fn a_rule_goes_along_the_last_row_of_a_box() {
    // A table's first row: it paints nothing itself, and its line goes on
    // to the sides of the wider table, inside its corners.
    let hairline = Some(BlockRule { face: FaceHandle(1), share: None });
    let row = Block { face: None, rule: hairline, radius: 0.0, depth: 1, ..block(0..3, Extent::Fit) };
    let made = boxes(&window("ab\ncdef\n", 6, vec![block(0..8, Extent::Fit), row]));
    let (table, rule) = (made[0].bounds, &made[1]);
    assert_eq!((made.len(), rule.bounds.x.to_bits(), rule.bounds.width.to_bits(), Px(rule.bounds.y)), (2, table.x.to_bits(), table.width.to_bits(), Px(cell().0 - 1.0)));
    assert!(rule.bounds.height < 0.1 && rule.fill == Some(Color::from_pixel(0x00c8_6432)) && rule.within.is_some_and(|round| round.bounds == table));
    // On no box it may stand among the letters of the next row.
    let row = Block { face: None, rule: hairline, radius: 0.0, bleed: (0.0, [0.0, 2.0]), ..block(0..3, Extent::Fit) };
    assert_eq!(Px(boxes(&window("ab\ncdef\n", 6, vec![row]))[0].bounds.y), Px(cell().0 + 1.0));
}

#[test]
fn a_rule_share_draws_a_lower_edge_progress_bar_clipped_to_corners() {
    let of = |extent, share| {
        let card = Block { edge: true, rule: Some(BlockRule { face: FaceHandle(1), share: Some(share) }), ..block(0..8, extent) };
        boxes(&window("ab\ncdef\n", 6, vec![card]))
    };
    for extent in [Extent::Full, Extent::Fit] {
        let made = of(extent, 0.4);
        assert_eq!(made.len(), 2, "{extent:?}");
        let (card, bar) = (&made[0], &made[1]);
        assert_eq!(Px(bar.bounds.x), Px(card.bounds.x));
        assert_eq!(Px(bar.bounds.y), Px(card.bounds.bottom() - 3.0));
        assert_eq!(Px(bar.bounds.width), Px(card.bounds.width * 0.4));
        assert_eq!(Px(bar.bounds.height), Px(3.0));
        assert_eq!(bar.fill, Some(Color::from_pixel(0x00c8_6432)));
        assert_eq!(bar.within, Some(RoundBox { bounds: card.bounds, radius: card.radius, edge: true }));
        assert_eq!(of(extent, 0.0).len(), 1, "{extent:?}: 0% draws no bar, card still paints");
        let full = of(extent, 1.0);
        assert_eq!(Px(full[1].bounds.width), Px(full[0].bounds.width), "{extent:?}: 100% spans full width");
    }
}

#[test]
fn a_tile_rule_draws_per_slot_and_inline_draws_none() {
    let pad = Sides { left: 6, top: 4, right: 6, bottom: 4 };
    let strip = Strip { start: 0, shape: std::sync::Arc::new(StripShape { columns: 2, rows: 1, gap: 8, below: 0, pad, tiles: vec![vec![0..3], vec![4..7]] }) };
    let rule = Some(BlockRule { face: FaceHandle(1), share: Some(0.5) });
    let tiled = WindowSnapshot { strips: vec![strip], ..window("one two\n", 4, vec![Block { rule, ..block(0..8, Extent::Tile) }]) };
    let made = boxes(&tiled);
    let (cards, bars): (Vec<&TextBlock>, Vec<&TextBlock>) = made.iter().partition(|b| b.depth == 0);
    assert_eq!((cards.len(), bars.len()), (2, 2));
    for (card, bar) in cards.iter().zip(&bars) {
        assert_eq!(Px(bar.bounds.x), Px(card.bounds.x));
        assert_eq!(Px(bar.bounds.y), Px(card.bounds.bottom() - 3.0));
        assert_eq!(Px(bar.bounds.width), Px(card.bounds.width * 0.5));
        assert_eq!(Px(bar.bounds.height), Px(3.0));
        assert_eq!(bar.within, Some(RoundBox { bounds: card.bounds, radius: card.radius, edge: false }));
    }
    let inline = boxes(&window("one two\n", 4, vec![Block { rule, ..block(0..3, Extent::Inline) }]));
    assert_eq!(inline.len(), 1, "Extent::Inline draws no rule");
    let hairline = Some(BlockRule { face: FaceHandle(1), share: None });
    let tiled_hairline = WindowSnapshot { strips: tiled.strips, ..window("one two\n", 4, vec![Block { rule: hairline, ..block(0..8, Extent::Tile) }]) };
    let (hcards, hrules): (Vec<TextBlock>, Vec<TextBlock>) = boxes(&tiled_hairline).iter().copied().partition(|b| b.depth == 0);
    assert_eq!((hcards.len(), hrules.len()), (2, 2));
    assert!(hcards.iter().zip(&hrules).all(|(c, r)| r.bounds.height < 0.1 && Px(r.bounds.width) == Px(c.bounds.width)));
}

#[test]
fn an_untiled_tile_falls_back_to_a_full_width_box_selection_and_rule() {
    let wrapped = format!("{}\nrest\n", "a".repeat(25));
    let rule = Some(BlockRule { face: FaceHandle(1), share: Some(0.5) });
    let card = Block { edge: true, rule, ..block(0..26, Extent::Tile) };
    let selected = Block { depth: 1, moves: Some(romacs_layout_input::Moves::Selected(7)), ..block(0..26, Extent::Tile) };
    let (frame, _) = lay_out(&mut LayoutEngine::new().unwrap(), &window(&wrapped, 6, vec![card.clone(), selected, light(0..26)]));
    let cards: Vec<_> = frame.blocks.iter().filter(|b| b.depth == 0 && b.selected.is_none()).collect();
    let picks: Vec<_> = frame.blocks.iter().filter(|b| b.selected.is_some()).collect();
    let bars: Vec<_> = frame.blocks.iter().filter(|b| b.depth == TextBlock::RULE_DEPTH).collect();
    assert_eq!((cards.len(), picks.len(), bars.len()), (1, 1, 1), "blocks: {:?}", frame.blocks);
    assert_eq!(cells(cards[0].bounds), at([0.0, 20.0, 0.0, 2.0]));
    assert_eq!(cells(picks[0].bounds), at([0.0, 20.0, 0.0, 2.0]));
    assert_eq!(picks[0].selected.map(|s| s.row), Some(7));
    assert_eq!(Px(bars[0].bounds.x), Px(cards[0].bounds.x));
    assert_eq!(Px(bars[0].bounds.y), Px(cards[0].bounds.bottom() - 3.0));
    assert_eq!(Px(bars[0].bounds.width), Px(cards[0].bounds.width * 0.5));
    assert_eq!(Px(bars[0].bounds.height), Px(3.0));
    assert_eq!(bars[0].within, Some(RoundBox { bounds: cards[0].bounds, radius: cards[0].radius, edge: true }));
    assert_eq!(frame.glows.lights.iter().map(|l| (l.bounds, Px(l.radius))).collect::<Vec<_>>(),
               [(cards[0].bounds, Px(cards[0].radius)), (picks[0].bounds, Px(picks[0].radius))]);
    // Suppressed when cut below the viewport or open at the bottom.
    assert!(boxes(&window(&wrapped, 1, vec![card.clone()])).iter().all(|b| b.depth < TextBlock::RULE_DEPTH));
    assert!(boxes(&window(&wrapped, 2, vec![Block { open: [false, true], ..card }])).iter().all(|b| b.depth < TextBlock::RULE_DEPTH));
    // Reordered untiled text populates `row.lie` with `tiles: []`; fallback still fires.
    let bidi = "ab \u{5d0}\u{5d1} cd\n";
    let bidi_made = boxes(&window(bidi, 4, vec![block(0..bidi.len(), Extent::Tile)]));
    assert_eq!(bidi_made.len(), 1);
    assert_eq!(cells(bidi_made[0].bounds), at([0.0, 20.0, 0.0, 1.0]));
}

#[test]
fn an_untiled_tile_fallback_agrees_with_enclosing_room_tile_room_and_bleed() {
    let (line, column) = cell();
    let width = 20.0 * column;
    let outer_room = BoxRoom {
        pad: Sides { left: 10, top: 4, right: 12, bottom: 6 },
        gap: Sides { left: 2, top: 2, right: 2, bottom: 2 },
    };
    let outer = Block { edge: true, room: outer_room, ..block(0..6, Extent::Full) };
    let first_tile = Block { depth: 1, radius: 0.0, ..block(0..3, Extent::Tile) };
    let last_tile = Block { depth: 1, radius: 0.0, ..block(3..6, Extent::Tile) };
    let (frame, end) = lay_out(&mut LayoutEngine::new().unwrap(), &window("ab\ncd\n", 6, vec![outer, first_tile, last_tile]));
    assert_eq!(end.rows.iter().map(|r| Px(r.height)).collect::<Vec<_>>(), [Px(line + 6.0), Px(line + 8.0), Px(line)]);
    let rect = |left, right, top, bottom| Rect::new(left, top, right - left, bottom - top);
    let expected_outer = rect(2.0, width - 2.0, 2.0, 2.0 * line + 12.0);
    let outer_round = Some(RoundBox { bounds: expected_outer, radius: 8.0, edge: true });
    assert_eq!(frame.blocks.len(), 3);
    assert_eq!(frame.blocks[0].bounds, expected_outer);
    assert_eq!(frame.blocks[1].bounds, rect(12.0, width - 14.0, 6.0, 6.0 + line));
    assert_eq!(frame.blocks[2].bounds, rect(12.0, width - 14.0, 6.0 + line, 6.0 + 2.0 * line));
    assert_eq!((frame.blocks[1].within, frame.blocks[2].within), (outer_round, outer_round));
    // A tile block's own room moves no rows; its bleed grows horizontally and insets/grows vertically.
    let tile_room = BoxRoom { pad: Sides { left: 7, top: 5, right: 7, bottom: 5 }, gap: Sides { left: 3, top: 2, right: 3, bottom: 2 } };
    let plain = lay_out(&mut LayoutEngine::new().unwrap(), &window("ab\n\ncd\n\nef\n", 6, vec![])).1;
    let tiled_own = Block { room: tile_room, bleed: (4.0, [-2.0, -2.0]), ..block(4..7, Extent::Tile) };
    let (own_frame, own_end) = lay_out(&mut LayoutEngine::new().unwrap(), &window("ab\n\ncd\n\nef\n", 6, vec![tiled_own]));
    assert_eq!(own_end.rows, plain.rows, "Extent::Tile room must not shift measured rows");
    assert_eq!(own_frame.blocks[0].bounds, rect(-4.0, width + 4.0, 2.0 * line + 2.0, 3.0 * line - 2.0));
    let bleed_blank = Block { bleed: (0.0, [4.0, 4.0]), ..block(4..7, Extent::Tile) };
    let blank_made = boxes(&window("ab\n\ncd\n\nef\n", 6, vec![bleed_blank]));
    assert_eq!(blank_made[0].bounds, rect(0.0, width, 2.0 * line - 4.0, 3.0 * line + 4.0));
    let bleed_text = Block { bleed: (0.0, [4.0, 4.0]), ..block(3..6, Extent::Tile) };
    let text_made = boxes(&window("ab\ncd\nef\n", 6, vec![bleed_text]));
    assert_eq!(text_made[0].bounds, rect(0.0, width, line, 2.0 * line));
    // Mixed tiled and untiled lines under one Extent::Tile block emit slots on tiled rows and a fallback box on untiled rows.
    let pad = Sides { left: 6, top: 4, right: 6, bottom: 4 };
    let strip = Strip { start: 0, shape: std::sync::Arc::new(StripShape { columns: 2, rows: 1, gap: 8, below: 0, pad, tiles: vec![vec![0..3], vec![4..7]] }) };
    let mixed = WindowSnapshot { strips: vec![strip], ..window("one two\nthree\n", 6, vec![block(0..14, Extent::Tile)]) };
    let mixed_made = boxes(&mixed);
    assert_eq!(mixed_made.len(), 3, "two tiled slots plus one fallback row: {mixed_made:?}");
    assert_eq!(Px(mixed_made[2].bounds.width), Px(width));
    // Wrapped line inside a padded enclosing box: full line takes top on row 0 and bottom on row 1,
    // while row-scoped blocks omit bottom on row 0 (`same_below`) and top on row 1 (`same_above`).
    let wrapped = format!("{}\n", "a".repeat(25));
    let wrap_outer = Block { edge: true, room: outer_room, ..block(0..26, Extent::Full) };
    let wrap_full = Block { depth: 1, radius: 0.0, ..block(0..26, Extent::Tile) };
    let (wframe, wend) = lay_out(&mut LayoutEngine::new().unwrap(), &window(&wrapped, 6, vec![wrap_outer.clone(), wrap_full]));
    assert_eq!(wend.rows.iter().map(|r| Px(r.height)).collect::<Vec<_>>(), [Px(line + 6.0), Px(line + 8.0), Px(line)]);
    assert_eq!(wframe.blocks[1].bounds, rect(12.0, width - 14.0, 6.0, 6.0 + 2.0 * line));
    let split_at = wend.rows[1].start;
    let (r0, r1) = (Block { depth: 1, radius: 0.0, ..block(0..split_at, Extent::Tile) }, Block { depth: 1, radius: 0.0, ..block(split_at..26, Extent::Tile) });
    let split = boxes(&window(&wrapped, 6, vec![wrap_outer, r0, r1]));
    assert_eq!(split[1].bounds, rect(12.0, width - 14.0, 6.0, 6.0 + line));
    assert_eq!(split[2].bounds, rect(12.0, width - 14.0, 6.0 + line, 6.0 + 2.0 * line));
}

#[test]
fn a_shared_row_untiled_tile_uses_text_runs_instead_of_overlapping_full_width() {
    let text = "maps  12 rivers  8\n";
    let rule_a = Some(BlockRule { face: FaceHandle(1), share: Some(0.5) });
    let rule_b = Some(BlockRule { face: FaceHandle(1), share: Some(0.25) });
    let outer = Block { edge: true, ..block(0..text.len(), Extent::Full) };
    let first = Block { depth: 1, radius: 0.0, rule: rule_a, ..block(0..8, Extent::Tile) };
    let second = Block { depth: 1, radius: 0.0, rule: rule_b, ..block(9..18, Extent::Tile) };
    let pick_a = Block { depth: 1, moves: Some(romacs_layout_input::Moves::Selected(1)), ..block(0..8, Extent::Tile) };
    let pick_b = Block { depth: 1, moves: Some(romacs_layout_input::Moves::Selected(2)), ..block(9..18, Extent::Tile) };
    let made = boxes(&window(text, 4, vec![outer, first, second, pick_a, pick_b]));
    let outer_round = Some(RoundBox { bounds: made[0].bounds, radius: made[0].radius, edge: true });
    let cards: Vec<_> = made.iter().filter(|b| b.depth == 1 && b.selected.is_none()).collect();
    let picks: Vec<_> = made.iter().filter(|b| b.selected.is_some()).collect();
    let bars: Vec<_> = made.iter().filter(|b| b.depth == TextBlock::RULE_DEPTH).collect();
    assert_eq!((cards.len(), picks.len(), bars.len()), (2, 2, 2), "made: {made:?}");
    assert_eq!(cells(cards[0].bounds), at([0.0, 8.0, 0.0, 1.0]));
    assert_eq!(cells(cards[1].bounds), at([9.0, 18.0, 0.0, 1.0]));
    assert_eq!(cells(picks[0].bounds), at([0.0, 8.0, 0.0, 1.0]));
    assert_eq!(cells(picks[1].bounds), at([9.0, 18.0, 0.0, 1.0]));
    assert_eq!((cards[0].within, cards[1].within), (outer_round, outer_round));
    assert_eq!(Px(bars[0].bounds.width), Px(cards[0].bounds.width * 0.5));
    assert_eq!(Px(bars[1].bounds.width), Px(cards[1].bounds.width * 0.25));
    // F6: shared-row positive vertical bleed must not extend over neighboring text lines.
    let line = cell().0;
    let bleed_shared = Block { bleed: (0.0, [4.0, 4.0]), ..block(3..5, Extent::Tile) };
    let bleed_made = boxes(&window("aa\nab cd\nef\n", 4, vec![bleed_shared]));
    assert_eq!(bleed_made.len(), 1);
    assert_eq!((Px(bleed_made[0].bounds.y), Px(bleed_made[0].bounds.bottom())), (Px(line), Px(2.0 * line)));
}

#[test]
fn a_bidi_shared_row_tile_selection_clips_each_run_to_its_own_parent() {
    let bidi = "ab \u{5d0}\u{5d1} \u{5d2}\u{5d3} cd\n";
    let bidi_end = bidi.find('\u{5d0}').unwrap() + 4;
    for bleed in [(0.0, [0.0; 2]), (25.0, [0.0; 2])] {
        let bidi_card = Block { depth: 0, edge: true, radius: 8.0, bleed, ..block(0..bidi_end, Extent::Tile) };
        let bidi_pick = Block { depth: 0, radius: 0.0, bleed, moves: Some(romacs_layout_input::Moves::Selected(4)), ..block(0..bidi_end, Extent::Tile) };
        let bidi_made = boxes(&window(bidi, 4, vec![bidi_card, bidi_pick]));
        let bidi_cards: Vec<_> = bidi_made.iter().filter(|b| b.selected.is_none()).collect();
        let bidi_picks: Vec<_> = bidi_made.iter().filter(|b| b.selected.is_some()).collect();
        assert_eq!((bidi_cards.len(), bidi_picks.len()), (2, 2), "bleed {bleed:?}: {bidi_made:?}");
        for (card, pick) in bidi_cards.iter().zip(&bidi_picks) {
            assert_eq!(pick.within, Some(RoundBox { bounds: card.bounds, radius: card.radius, edge: true }), "bleed {bleed:?}");
        }
    }
}

#[test]
fn join_tiles_does_not_merge_wrapped_selections_with_distinct_within_clips() {
    let text = format!("{} tail\n", "a".repeat(45));
    let card = Block { depth: 0, edge: true, radius: 8.0, ..block(0..45, Extent::Tile) };
    let pick = Block { depth: 0, radius: 0.0, moves: Some(romacs_layout_input::Moves::Selected(5)), ..block(0..45, Extent::Tile) };
    let made = boxes(&window(&text, 6, vec![card, pick]));
    let cards: Vec<_> = made.iter().filter(|b| b.selected.is_none()).collect();
    let picks: Vec<_> = made.iter().filter(|b| b.selected.is_some()).collect();
    assert_eq!((cards.len(), picks.len()), (3, 3), "wrapped pieces with distinct within must stay separate: {made:?}");
    for (card, pick) in cards.iter().zip(&picks) {
        assert_eq!(pick.bounds, card.bounds);
        assert_eq!(pick.within, Some(RoundBox { bounds: card.bounds, radius: card.radius, edge: true }));
    }
}

#[test]
fn mixed_tiled_and_untiled_rows_keep_within_and_rules_per_run() {
    let pad = Sides { left: 6, top: 4, right: 6, bottom: 4 };
    let rule = Some(BlockRule { face: FaceHandle(1), share: Some(0.5) });
    // Order 1: tiled row 0 followed by untiled row 1.
    let strip0 = Strip { start: 0, shape: std::sync::Arc::new(StripShape { columns: 2, rows: 1, gap: 8, below: 0, pad, tiles: vec![vec![0..3], vec![4..7]] }) };
    let outer1 = Block { edge: true, rule, ..block(0..14, Extent::Tile) };
    let inner1 = Block { depth: 1, radius: 0.0, ..block(8..14, Extent::Tile) };
    let made1 = boxes(&WindowSnapshot { strips: vec![strip0], ..window("one two\nthree\n", 6, vec![outer1, inner1]) });
    let untiled1 = made1.iter().find(|b| b.depth == 0 && b.bounds.y > 0.0).expect("row 1 untiled outer");
    let nested1 = made1.iter().find(|b| b.depth == 1).expect("row 1 nested inner");
    assert_eq!(nested1.within, Some(RoundBox { bounds: untiled1.bounds, radius: untiled1.radius, edge: true }));
    // Order 2: untiled row 0 followed by tiled row 1.
    let strip1 = Strip { start: 6, shape: std::sync::Arc::new(StripShape { columns: 2, rows: 1, gap: 8, below: 0, pad, tiles: vec![vec![0..3], vec![4..7]] }) };
    let outer2 = Block { edge: true, rule, ..block(0..14, Extent::Tile) };
    let inner2 = Block { depth: 1, radius: 0.0, ..block(0..6, Extent::Tile) };
    let made2 = boxes(&WindowSnapshot { strips: vec![strip1], ..window("three\none two\n", 6, vec![outer2, inner2]) });
    let untiled2 = made2.iter().find(|b| b.depth == 0 && Px(b.bounds.y) == Px(0.0)).expect("row 0 untiled outer");
    let nested2 = made2.iter().find(|b| b.depth == 1).expect("row 0 nested inner");
    assert_eq!(nested2.within, Some(RoundBox { bounds: untiled2.bounds, radius: untiled2.radius, edge: true }));
    let rules2: Vec<_> = made2.iter().filter(|b| b.depth == TextBlock::RULE_DEPTH).collect();
    assert_eq!(rules2.len(), 3, "untiled row 0 + two tiled slots on row 1 must all emit rules: {rules2:?}");
    assert!(rules2.iter().any(|r| Px(r.bounds.y) == Px(untiled2.bounds.bottom() - 3.0) && Px(r.bounds.width) == Px(untiled2.bounds.width * 0.5)));
}

#[test]
fn an_equal_depth_square_tile_selection_clips_to_its_rounded_card() {
    let card = Block { depth: 0, edge: true, radius: 8.0, ..block(0..6, Extent::Tile) };
    let pick = Block { depth: 0, radius: 0.0, moves: Some(romacs_layout_input::Moves::Selected(3)), ..block(0..5, Extent::Tile) };
    let made = boxes(&window("hello\n", 4, vec![card, pick]));
    assert_eq!(made.len(), 2);
    assert_eq!(made[1].within, Some(RoundBox { bounds: made[0].bounds, radius: 8.0, edge: true }));
    // F3 trailing newline: selection covering the newline (`0..6`) over a card without it (`0..5`).
    let card_no_nl = Block { depth: 0, edge: true, radius: 8.0, ..block(0..5, Extent::Tile) };
    let pick_with_nl = Block { depth: 0, radius: 0.0, moves: Some(romacs_layout_input::Moves::Selected(4)), ..block(0..6, Extent::Tile) };
    let made_nl = boxes(&window("hello\n", 4, vec![card_no_nl, pick_with_nl]));
    assert_eq!(made_nl.len(), 2);
    assert_eq!(made_nl[1].within, Some(RoundBox { bounds: made_nl[0].bounds, radius: 8.0, edge: true }));
}

#[test]
fn an_inner_square_rule_share_uses_its_own_box_and_clips_to_outer() {
    let outer = Block { edge: true, ..block(0..12, Extent::Fit) };
    let inner = Block { depth: 1, radius: 0.0, rule: Some(BlockRule { face: FaceHandle(1), share: Some(0.5) }), ..block(0..3, Extent::Fit) };
    let made = boxes(&window("ab\ncdefghij\n", 6, vec![outer, inner]));
    assert_eq!(made.len(), 3);
    let (card, row, bar) = (&made[0], &made[1], &made[2]);
    assert!(card.bounds.width > row.bounds.width && card.bounds.bottom() > row.bounds.bottom());
    assert_eq!(Px(bar.bounds.x), Px(row.bounds.x));
    assert_eq!(Px(bar.bounds.y), Px(row.bounds.bottom() - 3.0));
    assert_eq!(Px(bar.bounds.width), Px(row.bounds.width * 0.5));
    assert_eq!(Px(bar.bounds.height), Px(3.0));
    assert_eq!(bar.within, Some(RoundBox { bounds: card.bounds, radius: card.radius, edge: true }));
}

#[test]
fn a_rule_on_a_box_cut_below_the_window_is_suppressed() {
    let text = "a\nb\nc\nd\ne\nf\ng\nh\n";
    let rule = Some(BlockRule { face: FaceHandle(1), share: Some(0.5) });
    let cut = Block { radius: 0.0, rule, ..block(2..text.len(), Extent::Full) };
    assert!(boxes(&window(text, 3, vec![cut])).iter().all(|b| b.depth < TextBlock::RULE_DEPTH));
    let open = Block { radius: 0.0, rule, open: [false, true], ..block(0..4, Extent::Full) };
    assert!(boxes(&window("a\nb\n", 2, vec![open])).iter().all(|b| b.depth < TextBlock::RULE_DEPTH));
}

#[test]
fn a_square_or_outlined_box_keeps_rule_within_its_edge() {
    let bar = Block { radius: 0.0, edge: true, rule: Some(BlockRule { face: FaceHandle(1), share: Some(0.5) }), ..block(0..3, Extent::Fit) };
    let made = boxes(&window("ab\n", 4, vec![bar]));
    assert_eq!(made.len(), 2);
    assert_eq!(made[1].within, Some(RoundBox { bounds: made[0].bounds, radius: 0.0, edge: true }));
    let hairline = Block { edge: true, rule: Some(BlockRule { face: FaceHandle(1), share: None }), ..block(0..3, Extent::Fit) };
    let made = boxes(&window("ab\n", 4, vec![hairline]));
    assert_eq!(made.len(), 2);
    assert_eq!(Px(made[1].bounds.y), Px(made[0].bounds.bottom() - 2.0));
    assert_eq!(made[1].within, Some(RoundBox { bounds: made[0].bounds, radius: made[0].radius, edge: true }));
}

#[test]
fn inline_boxes_take_each_row_s_part_of_the_text() {
    let made = boxes(&window("ab cdef gh\n", 4, vec![block(3..7, Extent::Inline)]));
    assert_eq!(made.iter().map(|b| cells(b.bounds)).collect::<Vec<_>>(), [at([3.0, 7.0, 0.0, 1.0])]);
    // Over two lines and the wrap of the second, whose mark is outside.
    let text = format!("abcd\n{}\n", "e".repeat(25));
    let made = boxes(&window(&text, 6, vec![block(2..text.len(), Extent::Inline)]));
    assert_eq!(made.iter().map(|b| cells(b.bounds)).collect::<Vec<_>>(),
               [at([2.0, 4.0, 0.0, 1.0]), at([0.0, 19.0, 1.0, 2.0]), at([0.0, 6.0, 2.0, 3.0])]);
}

#[test]
fn an_inline_box_leaves_a_prefix_and_a_stretch_before_it_out() {
    let space = Prefix::Space(StretchWidth::Width { width: 30, zero_ok: true });
    let mut snapshot = window("ab\n", 3, vec![block(0..2, Extent::Inline)]);
    snapshot.prefixes = vec![PrefixRun { bytes: 0..3, line: Some(space.into()), wrap: None }];
    let made = boxes(&snapshot);
    assert_eq!((Px(made[0].bounds.x), Px(made[0].bounds.width)), (Px(30.0), Px(2.0 * cell().1)));
    let mut snapshot = window("a b\n", 3, vec![block(2..3, Extent::Inline)]);
    snapshot.stretches = vec![Stretch { byte: 1, width: StretchWidth::Width { width: 50, zero_ok: true }, tree: None, rule: None }];
    assert_eq!(Px(boxes(&snapshot)[0].bounds.x), Px(50.0 + cell().1));
}

#[test]
fn an_inline_box_in_reordered_text_follows_what_is_seen() {
    // Two Hebrew words in a left-to-right line: the first in the text is
    // the right one on the screen.
    let text = "ab \u{5d0}\u{5d1} \u{5d2}\u{5d3} cd\n";
    let first = text.find('\u{5d0}').unwrap();
    let second = text.find('\u{5d2}').unwrap();
    let made = boxes(&window(text, 3, vec![block(first..first + 4, Extent::Inline), block(second..second + 4, Extent::Inline)]));
    assert_eq!(made.len(), 2);
    assert!(made[0].bounds.x >= made[1].bounds.right(), "{:?} right of {:?}", made[0].bounds, made[1].bounds);
    // Over the direction's change it is a box for each unbroken run.
    let made = boxes(&window(text, 3, vec![block(0..first + 4, Extent::Inline)]));
    assert_eq!(made.len(), 2, "{made:?}");
}

#[test]
fn a_box_cut_by_the_window_goes_on_past_it_by_more_than_its_corners() {
    let text = "a\nb\nc\nd\ne\nf\ng\nh\n";
    let line = cell().0;
    let mut snapshot = window(text, 3, vec![block(2..text.len(), Extent::Full)]);
    let below = boxes(&snapshot)[0];
    assert_eq!(Px(below.bounds.y), Px(line), "its top shows, round");
    assert!(below.bounds.bottom() > below.clip.bottom() + below.radius);
    assert_eq!(Px(below.shown().unwrap().bottom()), Px(3.0 * line), "nothing past the text area");
    // Started inside the block, in the text and by a cut text alike.
    snapshot.start_byte = 4;
    let above = boxes(&snapshot)[0];
    assert!(above.bounds.y < -above.radius);
    snapshot = window("b\nc\n", 3, vec![Block { open: [true, false], ..block(0..2, Extent::Full) }]);
    assert!(boxes(&snapshot)[0].bounds.y < -8.0);
    // Its first row half scrolled out: the corners go with it.
    snapshot = window(text, 3, vec![block(0..4, Extent::Full)]);
    snapshot.vscroll_px = 10;
    assert_eq!(Px(boxes(&snapshot)[0].bounds.y), Px(-10.0));
    // Off screen, none.
    snapshot = window(text, 3, vec![block(10..12, Extent::Full)]);
    assert!(boxes(&snapshot).is_empty());
}

#[test]
fn a_scrolled_full_box_stays_and_the_others_move_with_their_text() {
    let column = cell().1;
    let blocks = vec![block(0..12, Extent::Full), block(0..12, Extent::Fit), block(5..8, Extent::Inline)];
    let mut snapshot = window("abcdefghijkl\n", 3, blocks);
    snapshot.wrap = LineWrap::Truncate;
    let still: Vec<_> = boxes(&snapshot).iter().map(|b| b.bounds.x).map(Px).collect();
    snapshot.hscroll = Hscroll::uniform(support::coordinate(3.0 * column).unsigned_abs());
    let moved: Vec<_> = boxes(&snapshot).iter().map(|b| b.bounds.x).map(Px).collect();
    assert_eq!(still, [Px(0.0), Px(0.0), Px(5.0 * column)]);
    assert_eq!(moved, [Px(0.0), Px(-3.0 * column), Px(2.0 * column)]);
}

#[test]
fn a_block_moves_no_row_and_no_glyph() {
    let text = format!("abc\n{}\n\nxyz\n", "words of text ".repeat(6));
    let bare = window(&text, 8, vec![]);
    let nested = vec![Block { bleed: (9.0, [7.0; 2]), ..block(0..60, Extent::Full) }, block(4..30, Extent::Fit), block(6..9, Extent::Inline)];
    let (plain, plain_end) = lay_out(&mut LayoutEngine::new().unwrap(), &bare);
    let (boxed, boxed_end) = lay_out(&mut LayoutEngine::new().unwrap(), &WindowSnapshot { blocks: nested, ..bare });
    assert_eq!(plain_end, boxed_end);
    assert_eq!(plain.rows, boxed.rows);
    assert!(boxed.blocks.len() >= 3);
}

/// A frame kept across changes shows the boxes one laid out afresh does.
#[test]
fn a_kept_layout_shows_the_boxes_of_a_fresh_one() {
    let mut kept = LayoutEngine::new().unwrap();
    let first = window("one\ntwo\nthree\nfour\n", 6, vec![block(4..14, Extent::Fit)]);
    let recoloured = Face { background: [1, 2, 3], ..faces().remove(1) };
    let steps = [
        first.clone(),
        WindowSnapshot { point_byte: 5, ..first.clone() },
        WindowSnapshot { cursor_off: true, ..first.clone() },
        // Only the block differs.
        WindowSnapshot { blocks: vec![block(4..8, Extent::Fit)], ..first.clone() },
        WindowSnapshot { blocks: vec![], ..first.clone() },
        // A line above it.
        window("new\none\ntwo\nthree\nfour\n", 6, vec![block(8..18, Extent::Fit)]),
        // A longer row in it, then a scroll, then another theme.
        window("one\ntwo\nthree more\nfour\n", 6, vec![block(4..19, Extent::Fit)]),
        WindowSnapshot { start_byte: 8, ..first.clone() },
        WindowSnapshot { faces: vec![faces().remove(0), recoloured].into(), ..first },
    ];
    for (i, step) in steps.iter().enumerate() {
        assert_eq!(lay_out(&mut kept, step).0.blocks, boxes(step), "step {i}");
    }
}

#[test]
fn a_child_frame_shows_its_blocks() {
    let snapshot = window("a\nb\n", 3, vec![block(0..2, Extent::Full)]);
    let mut frame = support::frame(400, 300, vec![support::placed(0, 0, window("root\n", 3, vec![]))]);
    frame.children = vec![romacs_layout_input::ChildFrameSnapshot {
        id: 9, x: 20, y: 20, width: snapshot.width, height: snapshot.height, border: 0, border_color: [0; 3], background: [0; 3], background_alpha: 1.0,
        windows: vec![support::placed(0, 0, snapshot)], selection: None, radius: 0, glow: None, shadow: false, ground: None, pointer_passthrough: false, anchor: None, outline: None, cursor_color: None,
    }];
    let (children, _) = LayoutEngine::new().unwrap().layout_children(&frame, 1, None).unwrap();
    assert_eq!(cells(children[0].blocks[0].bounds), at([0.0, 20.0, 0.0, 1.0]));
}

#[test]
fn a_block_off_the_text_or_the_faces_is_refused() {
    let refused = |block: Block| {
        let snapshot = window("a\u{e9}\n", 3, vec![block]);
        let frame = support::frame(snapshot.width, snapshot.height, vec![support::placed(0, 0, snapshot)]);
        LayoutEngine::new().unwrap().layout_frame(&Rc::new(frame), 1, None).is_err()
    };
    assert!(refused(block(0..2, Extent::Full)));
    assert!(refused(block(0..40, Extent::Full)));
    assert!(refused(Block { rail: Some(FaceHandle(7)), ..block(0..1, Extent::Full) }));
    assert!(refused(Block { rule: Some(BlockRule { face: FaceHandle(7), share: None }), ..block(0..1, Extent::Full) }));
    for bad in [-0.01_f32, 1.01, f32::NAN, f32::INFINITY, f32::NEG_INFINITY] {
        assert!(refused(Block { rule: Some(BlockRule { face: FaceHandle(1), share: Some(bad) }), ..block(0..1, Extent::Full) }), "share {bad}");
    }
    assert!(!refused(Block { rule: Some(BlockRule { face: FaceHandle(1), share: Some(0.5) }), ..block(0..1, Extent::Full) }));
    assert!(!refused(block(0..1, Extent::Full)));
}
