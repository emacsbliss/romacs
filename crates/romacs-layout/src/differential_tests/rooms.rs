//! Lines in boxes that keep room (`:pad`), alone and nested, in every kind of
//! window: drawn as the whole layout draws them, and asked where they are drawn.
use super::{Rng, both, frame, snapshot};
use romacs_display_protocol::FrameGlyph;
use romacs_layout_input::{BidiPolicy, Block, BoxRoom, Extent, FaceHandle, Goal, Hscroll, LineNumbers, LineWrap, OneColumn, PlacedPos, Prefix, PrefixRun, Query, Reply, Rooms, Row, Sides, SliceView, TextSlice,
    WindowCtx, WindowEnd, WindowSnapshot};

fn sides(rng: &mut Rng) -> Sides {
    let mut side = || *rng.pick(&[0, 0, 3, 12, 40]);
    Sides { left: side(), top: side(), right: side(), bottom: side() }
}

/// A box on BYTES, part of a line, that keeps ROOM.
pub(super) fn chip(bytes: std::ops::Range<usize>, room: BoxRoom) -> Block {
    Block { bytes, depth: 1, face: Some(FaceHandle(0)), edge: false, rail: None, extent: Extent::Inline, radius: 4.0, left: 0.0, inset_right: 0.0,
        bleed: (0.0, [0.0; 2]), room, columns: vec![], rule: None, open: [false; 2], paint_only: false, moves: None }
}

/// Plain TEXT from its start in a wide window.
pub(super) fn plain(text: &str) -> WindowSnapshot {
    let mut window = snapshot(&mut Rng(5), 1);
    (window.text, window.start_byte, window.point_byte) = (TextSlice { utf8: text.into(), face_runs: vec![], raw: vec![], extends: vec![] }.into(), 0, 0);
    (window.stretches, window.images, window.wrap_flips, window.line_numbers) = (vec![], vec![], vec![], None);
    (window.hscroll, window.vscroll_px, window.width, window.wrap) = (Hscroll::default(), 0, 800, LineWrap::Window);
    window
}

/// Boxes over lines of TEXT within BYTES, DEPTH deep and one inside another.
fn nest(rng: &mut Rng, text: &str, bytes: std::ops::Range<usize>, depth: u8, blocks: &mut Vec<Block>) {
    let starts: Vec<_> = std::iter::once(bytes.start).chain(text[bytes.clone()].match_indices('\n').map(|(at, _)| bytes.start + at + 1)).collect();
    let mut at = 0;
    while at < starts.len() && depth < 3 {
        let end = (at + 1 + rng.below(4)).min(starts.len());
        let to = starts.get(end).copied().unwrap_or(bytes.end);
        if starts[at] < to && rng.chance(70) {
            blocks.push(Block { bytes: starts[at]..to, depth, face: rng.chance(60).then_some(FaceHandle(1)), edge: rng.chance(50), rail: None,
                extent: *rng.pick(&[Extent::Full, Extent::Fit]), radius: 4.0, left: 0.0, inset_right: 0.0, bleed: (0.0, [0.0; 2]),
                room: BoxRoom { pad: sides(rng), gap: if rng.chance(50) { sides(rng) } else { Sides::default() } }, columns: vec![], rule: None,
                open: [at == 0 && rng.chance(10), end == starts.len() && rng.chance(10)], paint_only: false, moves: None });
            nest(rng, text, starts[at]..to, depth + 1, blocks);
        }
        at = end;
    }
}

/// Boxes on parts of the lines of TEXT within BYTES, side by side and apart and
/// one in another, some over more than a line.
fn parts(rng: &mut Rng, text: &str, bytes: std::ops::Range<usize>, depth: u8, blocks: &mut Vec<Block>) {
    let mut at = bytes.start;
    while at < bytes.end && depth < 5 {
        let most = *rng.pick(&[3, 9, 40]);
        let to = text.ceil_char_boundary((at + 1 + rng.below(most)).min(bytes.end));
        if rng.chance(50) {
            let mut room = if rng.chance(80) { BoxRoom { pad: sides(rng), gap: sides(rng) } } else { BoxRoom::default() };
            // Wider than any window.
            if rng.chance(5) { *[&mut room.pad.left, &mut room.pad.right, &mut room.gap.left, &mut room.gap.right][rng.below(4)] = 2000; }
            blocks.push(Block { bytes: at..to, depth, face: rng.chance(60).then_some(FaceHandle(1)), edge: rng.chance(50), rail: None,
                extent: Extent::Inline, radius: 4.0, left: 0.0, inset_right: 0.0, bleed: (0.0, [0.0; 2]), room, columns: vec![], rule: None,
                open: [at == 0 && rng.chance(10), to == text.len() && rng.chance(10)], paint_only: false, moves: None });
            parts(rng, text, at..to, depth + 1, blocks);
        }
        at = if rng.chance(40) { to } else { text.ceil_char_boundary((to + 1 + rng.below(6)).min(bytes.end)) };
    }
}

/// A generated window with boxes, some of its words in Greek and Hebrew.
fn window(rng: &mut Rng) -> WindowSnapshot {
    let mut window = snapshot(rng, 1);
    // As long as the words they are for: nothing else in the window moves.
    for (word, other) in [("display", "ώρα7"), ("streamed", "שלום"), ("wraps", "אב1"), ("line", "εξ")] {
        if rng.chance(50) { window.text.utf8 = window.text.utf8.replace(word, other); }
    }
    let text = window.text.utf8.clone();
    let floor = |at: usize| text.floor_char_boundary(at);
    for run in &mut window.text.face_runs { run.bytes = floor(run.bytes.start)..floor(run.bytes.end); }
    window.text.face_runs.retain(|run| !run.bytes.is_empty());
    for flip in &mut window.wrap_flips { *flip = floor(*flip); }
    window.wrap_flips.dedup();
    (window.start_byte, window.point_byte) = (floor(window.start_byte), floor(window.point_byte));
    window.bidi = if rng.chance(20) { BidiPolicy::fixed(rng.chance(50)) } else { BidiPolicy::default() };
    if rng.chance(60) { nest(rng, &text, 0..text.len(), 0, &mut window.blocks); }
    if rng.chance(50) { parts(rng, &text, 0..text.len(), 3, &mut window.blocks); }
    // Overlays that only paint, from one box into another.
    for _ in 0..rng.below(4) {
        let from = text.floor_char_boundary(rng.below(text.len() + 1));
        let bytes = from..text.ceil_char_boundary((from + 1 + rng.below(9)).min(text.len()));
        if !bytes.is_empty() { window.blocks.push(Block { face: Some(FaceHandle(1)), depth: 4, paint_only: true, ..chip(bytes, BoxRoom::default()) }); }
    }
    window.blocks.sort_by_key(|block| block.depth);
    if rng.chance(30) {
        let mark = |text: &str| Some(std::sync::Arc::new(Prefix::Text(text.chars().map(|ch| (ch, FaceHandle(1))).collect())));
        window.prefixes.push(PrefixRun { bytes: 0..text.len() + 1, line: mark("* "), wrap: mark("  ") });
    }
    window
}

#[test]
fn generated_boxes_with_room_lay_out_as_whole() {
    let mut engine = crate::test_fonts::engine();
    for seed in 1..400u64 {
        let mut rng = Rng(seed.wrapping_mul(0x9e37_79b9_7f4a_7c15) | 1);
        let mut window = window(&mut rng);
        // Some pictures wider than any room.
        for image in &mut window.images { if rng.chance(30) { (image.width, image.source.2, image.full.0) = (602, 600, 600); } }
        both(&mut engine, &frame(vec![window]), seed);
    }
}

/// Defect: rows after an edit to a long line taken from the line as it was,
/// where the boxes on it have not moved with its letters.
#[test]
fn boxes_on_a_long_line_lie_as_whole_through_edits() {
    let mut engine = crate::test_fonts::engine();
    let mut window = snapshot(&mut Rng(41), 1);
    (window.hscroll, window.height, window.width, window.start_byte, window.point_byte, window.vscroll_px) = (Hscroll::default(), 700, 600, 0, 0, 0);
    (window.stretches, window.images, window.wrap_flips, window.line_numbers) = (vec![], vec![], vec![], None);
    window.text = TextSlice { utf8: "some words of a reply ".repeat(60), face_runs: vec![], raw: vec![], extends: vec![] }.into();
    let pad = Sides { left: 9, top: 4, right: 9, bottom: 4 };
    window.blocks = (0..12).map(|at| chip(at * 100 + 45..at * 100 + 63, BoxRoom { pad, gap: pad })).collect();
    for step in 0..12u64 {
        window.wrap = if step < 6 { LineWrap::Word } else { LineWrap::Window };
        both(&mut engine, &frame(vec![window.clone()]), step + 1);
        spans_what_is_drawn(&mut engine, &window, step);
        // As wide as the letter it is for and a byte longer, so the rows after
        // it start where they did.
        let at = window.text.utf8.find('e').unwrap();
        window.text.utf8.replace_range(at..=at, "é");
    }
}

/// Of the boxes on parts of lines that are drawn, each holds the letters of
/// its text and no others, whatever has room beside it and in it.
#[test]
fn a_box_on_part_of_a_line_holds_its_letters_alone() {
    let mut engine = crate::test_fonts::engine();
    let (mut held, mut hebrew, mut apart) = (0, 0, 0);
    for seed in 1..250u64 {
        let mut rng = Rng(seed.wrapping_mul(0x9e6c_63d0_876a_68ad) | 1);
        let mut window = window(&mut rng);
        // Only one block is drawn.
        let inline: Vec<_> = (0..window.blocks.len()).filter(|&at| window.blocks[at].extent == Extent::Inline && window.blocks[at].bytes.end > window.start_byte).take(6).collect();
        for block in &mut window.blocks { (block.face, block.edge) = (None, false); }
        for &at in &inline {
            window.blocks[at].face = Some(FaceHandle(1));
            let on = window.blocks[at].bytes.clone();
            let Ok((frame, ends)) = engine.layout_frame(&std::rc::Rc::new(frame(vec![window.clone()])), seed, None) else { panic!("the window is refused") };
            for glyph in frame.rows.glyphs() {
                let (FrameGlyph::Char { x, y, width, height, byte: Some(byte), clip_rect: Some(area), .. } | FrameGlyph::Shaped { x, y, width, height, byte: Some(byte), clip_rect: Some(area), .. }) = glyph else { continue };
                // What shows of the letter: a scrolled line has some left of the text area.
                let (left, right) = (x.max(area.x), (x + width).min(area.right()));
                if left >= right { continue; }
                let middle = (f32::midpoint(left, right), y + height / 2.0);
                // A header line may hide half of the first row.
                if middle.1 < ends[0].origin_y { continue; }
                let Some(row) = ends[0].rows.iter().find(|row| row.y + ends[0].origin_y <= middle.1 && middle.1 < row.y + ends[0].origin_y + row.height) else { continue };
                let byte = row.start + byte as usize;
                let Some(char) = window.text.utf8[byte..].chars().next().filter(|char| char.is_alphabetic() && width >= 1.0) else { continue };
                let inside = on.contains(&byte);
                // Where its line goes on, a box reaches past what shows of it.
                let over = frame.blocks.iter().any(|block| block.bounds.y <= middle.1 && middle.1 < block.bounds.bottom()
                    && [block.bounds, block.clip].iter().all(|on| on.x <= middle.0 && middle.0 < on.right()));
                assert_eq!(inside, over, "seed {seed}: {char:?} at {x} {y} of {on:?}, boxes {:?}", frame.blocks.iter().map(|block| (block.bounds, block.clip)).collect::<Vec<_>>());
                if inside { held += 1; hebrew += u32::from(char > '\u{590}' && char < '\u{600}'); } else { apart += 1; }
            }
            window.blocks[at].face = None;
        }
    }
    assert!(held > 700 && hebrew > 40 && apart > 10_000, "{held} {hebrew} {apart}");
}

pub(super) fn ask(engine: &mut crate::LayoutEngine, window: &WindowSnapshot, body_height: f32, query: Query) -> Reply {
    // A question is asked of the boxes that keep room alone.
    let blocks: Vec<_> = window.blocks.iter().filter(|block| block.in_layout()).cloned().collect();
    let rooms = Rooms::of(&blocks, &window.text.utf8);
    let view = SliceView { strips: &window.strips, prefixes: &window.prefixes, rooms: &rooms, ..SliceView::with_elements(&window.text, &window.stretches, &window.images, &window.wrap_flips) };
    let frame = frame(vec![]);
    let ctx = WindowCtx { bidi: window.bidi.clone(), window_id: window.id, width: window.width, body_height, vscroll_px: window.vscroll_px,
        hscroll: window.hscroll, wrap: window.wrap, tab_width: window.tab_width, left_fringe: window.chrome.left_fringe,
        right_fringe: window.chrome.right_fringe, line_glyphs: [None; 2], spacing: window.spacing,
        faces: &window.faces, start_byte: Some(window.start_byte), point_byte: Some(window.point_byte), font_selection: frame.font_selection,
        font_alternatives: &frame.font_alternatives, fontsets: &frame.fontsets, no_font: &frame.no_font };
    let Ok(reply) = engine.query(&view, &ctx, &OneColumn, query) else { panic!("{query:?} is refused") };
    reply
}

/// Where WINDOW's point is, as asked, and where a click there finds it.
fn asked(engine: &mut crate::LayoutEngine, window: &WindowSnapshot, end: &WindowEnd) -> Option<(PlacedPos, PlacedPos)> {
    let start = window.start_byte;
    let Reply::Visible(place) = ask(engine, window, end.body_height, Query::Visible { start, pos: Some(window.point_byte) }) else { unreachable!() };
    let place = place?;
    let (x, y) = (place.rect[0] + place.rect[2] / 2.0, place.rect[1] + place.rect[3] / 2.0);
    let Reply::PositionAtXy(hit) = ask(engine, window, end.body_height, Query::PositionAtXy { win_start: start, x, y }) else { unreachable!() };
    Some((place, hit?))
}

pub(super) fn lay_out(engine: &mut crate::LayoutEngine, window: &WindowSnapshot) -> WindowEnd {
    let Ok(mut ends) = engine.lay_out(&frame(vec![window.clone()]), &OneColumn) else { panic!("the window is refused") };
    ends.remove(0)
}

/// The rows from WINDOW's start on, as asked, are those drawn.
fn spans_what_is_drawn(engine: &mut crate::LayoutEngine, window: &WindowSnapshot, seed: u64) {
    let window = WindowSnapshot { height: 5000, vscroll_px: 0, ..window.clone() };
    let end = lay_out(engine, &window);
    let whole = Query::RowsBetween { row_start: true, from: window.start_byte, to: window.text.utf8.len(), y_limit: Some(end.body_height) };
    let Reply::RowsBetween(asked) = ask(engine, &window, end.body_height, whole) else { unreachable!() };
    // The last row stands on its glyphs' baseline when they are in view.
    let whole = |rows: &[Row]| rows.iter().filter(|row| row.y + row.height <= end.body_height).copied().collect::<Vec<_>>();
    assert_eq!(whole(&asked.rows), whole(&end.rows), "seed {seed}");
    let places = |rows: &[Row]| rows.iter().map(|row| (row.start, row.y)).collect::<Vec<_>>();
    assert_eq!(places(&asked.rows), places(&end.rows), "seed {seed}");
}

#[test]
fn only_the_outer_boxes_of_the_text_separate_inner_gaps() {
    let mut engine = crate::test_fonts::engine();
    let mut window = plain("a\nb\nc\nd\n");
    let outer = |bytes| Block { depth: 0, extent: Extent::Full, ..chip(bytes, BoxRoom::default()) };
    let gap = Sides { top: 5, bottom: 5, ..Sides::default() };
    window.blocks = vec![outer(0..2), outer(2..8)];
    window.blocks.extend((0..8).step_by(2).map(|at| Block { extent: Extent::Full, ..chip(at..at + 2, BoxRoom { gap, ..BoxRoom::default() }) }));
    let rows = lay_out(&mut engine, &window).rows;
    // The first pair has distinct outer boxes. The second pair shares one.
    assert!((rows[1].height - rows[2].height - 5.0).abs() < f32::EPSILON, "{rows:?}");
    spans_what_is_drawn(&mut engine, &window, 0);
    window.blocks.insert(2, Block { paint_only: true, moves: Some(romacs_layout_input::Moves::Selected(1)), ..outer(4..6) });
    assert_eq!(lay_out(&mut engine, &window).rows, rows);
    spans_what_is_drawn(&mut engine, &window, 1);
}

/// A measure from WINDOW's point, inside a line with room in it, finds the rows
/// of the line as they are drawn, from the one that point is on.
fn measured_from_inside(engine: &mut crate::LayoutEngine, window: &WindowSnapshot, seed: u64) {
    let window = &WindowSnapshot { height: 20_000, vscroll_px: 0, ..window.clone() };
    let end = &lay_out(engine, window);
    let from = window.point_byte;
    let to = window.text.utf8[from..].find('\n').map_or(window.text.utf8.len(), |at| from + at);
    let Reply::RowsBetween(asked) = ask(engine, window, end.body_height, Query::RowsBetween { row_start: false, from, to, y_limit: None }) else { unreachable!() };
    let Some(first) = end.rows.iter().rposition(|row| row.start <= from) else { panic!("seed {seed}: the row of {from} is not drawn") };
    let shape = |rows: &[Row]| rows.iter().take_while(|row| row.start <= to).map(|row| (row.start, row.height)).collect::<Vec<_>>();
    assert_eq!(shape(&asked.rows), shape(&end.rows[first..]), "seed {seed} from {from} to {to}");
}

#[test]
fn a_place_is_asked_for_and_clicked_where_it_is_drawn() {
    let mut engine = crate::test_fonts::engine();
    let mut seen = 0;
    for seed in 1..200u64 {
        let mut rng = Rng(seed.wrapping_mul(0x2545_f491_4f6c_dd1d) | 1);
        let mut window = window(&mut rng);
        window.start_byte = window.text.utf8[..window.start_byte].rfind('\n').map_or(0, |at| at + 1);
        let bounds: Vec<_> = window.text.utf8.char_indices().map(|(at, _)| at).filter(|&at| at >= window.start_byte).collect();
        spans_what_is_drawn(&mut engine, &window, seed);
        for _ in 0..12 {
            if bounds.is_empty() { break; }
            window.point_byte = *rng.pick(&bounds);
            let end = &lay_out(&mut engine, &window);
            let Some((place, hit)) = asked(&mut engine, &window, end) else { continue };
            let Some(row) = end.rows.iter().rfind(|row| row.start <= window.point_byte) else { panic!("seed {seed}: the row asked for is not drawn") };
            assert_eq!((place.row_start, place.row_y, place.row_height), (row.start, row.y, row.height), "seed {seed} at {}", window.point_byte);
            let Reply::XOf(x) = ask(&mut engine, &window, end.body_height, Query::XOf { pos: window.point_byte }) else { unreachable!() };
            assert_eq!(Some(x), end.point, "seed {seed} at {}", window.point_byte);
            assert_eq!((hit.row_start, hit.row_y), (row.start, row.y), "seed {seed} at {}", window.point_byte);
            if Rooms::of(&window.blocks, &window.text.utf8).inline(window.point_byte).is_some() { measured_from_inside(&mut engine, &window, seed); }
            // Only a letter in view is sure to be the glyph in the middle.
            let letter = window.text.utf8[window.point_byte..].chars().next().is_some_and(char::is_alphabetic);
            if !letter || place.rect[2] < 4.0 || place.left_hidden || place.right_hidden { continue; }
            let Reply::PositionAt(at) = ask(&mut engine, &window, end.body_height, Query::PositionAt { row_start: row.start, goal: Goal::Text(place.text_x + 1.0) }) else { unreachable!() };
            assert_eq!((hit.byte, at), (window.point_byte, window.point_byte), "seed {seed} in {}", &window.text.utf8[row.start..]);
            seen += 1;
        }
    }
    assert!(seen > 300, "{seen}");
}

/// The pad of a box is its own: a click there finds the letter beside it. One
/// in the gap finds what comes after.
#[test]
fn a_click_beside_the_letters_of_a_box_finds_them() {
    let mut engine = crate::test_fonts::engine();
    // The second line is a reordered one.
    for text in ["ab cd ef\n", "ab cd ef אב\n"] {
        let mut window = plain(text);
        let sides = |side| Sides { left: side, top: 0, right: side, bottom: 0 };
        window.blocks = vec![chip(3..5, BoxRoom { pad: sides(20), gap: sides(10) })];
        let mut place = |pos| { let Reply::XOf(place) = ask(&mut engine, &window, 400.0, Query::XOf { pos }) else { unreachable!() }; place.x };
        let [space, c, d, after] = [2, 3, 4, 5].map(&mut place);
        let cell = d - c;
        assert_eq!([c - space, after - d].map(crate::Px), [cell + 30.0, cell + 30.0].map(crate::Px));
        for (x, byte) in [(c - 25.0, 3), (c - 5.0, 3), (c + 1.0, 3), (d + cell + 5.0, 4), (after - 5.0, 5)] {
            let Reply::PositionAt(at) = ask(&mut engine, &window, 400.0, Query::PositionAt { row_start: 0, goal: Goal::Text(x) }) else { unreachable!() };
            assert_eq!(at, byte, "at {x}, letters at {c} and {d}");
        }
    }
}

/// A chip with more room than a narrow window has leaves a cell for its text,
/// as a box of whole lines does.
#[test]
fn the_room_of_a_chip_never_takes_the_last_cell() {
    let mut engine = crate::test_fonts::engine();
    let cell = |engine: &mut crate::LayoutEngine| { let Reply::XOf(place) = ask(engine, &plain("ab\n"), 400.0, Query::XOf { pos: 1 }) else { unreachable!() }; place.x };
    let cell = cell(&mut engine);
    for text in ["X", "Xy", "abX", "ab אX", "א", "אבג"] {
        for (wrap, prefix) in [LineWrap::Window, LineWrap::Word, LineWrap::Truncate].into_iter().flat_map(|wrap| [(wrap, false), (wrap, true)]) {
            let mut window = plain(text);
            (window.width, window.wrap) = (40, wrap);
            let at = text.find(['X', 'א']).unwrap_or_default();
            let side = |left, right| Sides { left, right, ..Sides::default() };
            window.blocks = vec![chip(at..text.len(), BoxRoom { pad: side(80, 80), gap: side(30, 30) }), chip(at..text.len(), BoxRoom { pad: side(7, 7), gap: side(3, 3) })];
            if prefix { window.prefixes.push(PrefixRun { bytes: 0..text.len(), line: Some(std::sync::Arc::new(Prefix::Text(vec![('>', FaceHandle(0))]))), wrap: None }); }
            both(&mut engine, &frame(vec![window.clone()]), 1);
            if wrap == LineWrap::Truncate && at > 0 { continue; }
            let Reply::Visible(Some(place)) = ask(&mut engine, &window, 400.0, Query::Visible { start: 0, pos: Some(at) }) else { panic!("{text:?} {wrap:?} is out of view") };
            assert!(place.rect[0] >= 0.0 && place.rect[0] + cell <= 40.0, "{text:?} {wrap:?} {prefix}: {:?}", place.rect);
        }
    }
}

/// A chip on some words of TEXT, a few rows of a narrow window, over which it has
/// more room than under them, as they are drawn.
fn a_long_chip(text: &str) -> romacs_display_protocol::FrameGlyphBuffer {
    let mut window = plain(text);
    window.width = 160;
    window.chrome.left_margin = 40;
    window.line_numbers = Some(LineNumbers { beside: 8, width: 40, ground: true, face: FaceHandle(0), current: FaceHandle(0), count: romacs_layout_input::Count::Rows(1) });
    window.blocks = vec![Block { rail: Some(FaceHandle(1)), edge: true, radius: 0.0, ..chip(text.floor_char_boundary(5)..text.len() - 5, BoxRoom { pad: Sides { left: 2, top: 12, right: 2, bottom: 2 }, ..BoxRoom::default() }) }];
    let Ok((frame, _)) = crate::test_fonts::engine().layout_frame(&std::rc::Rc::new(frame(vec![window])), 1, None) else { panic!("the window is refused") };
    frame
}

/// Defect: a number at the top of its row, where the text is under a chip's pad.
#[test]
fn a_number_stands_with_the_text_of_a_line_with_a_chip() {
    let frame = a_long_chip("some words that go on for a few rows of a narrow window\n");
    let y_of = |wanted: char| frame.glyphs().find_map(|glyph| match glyph { FrameGlyph::Char { char, y, .. } if char == wanted => Some(y), _ => None });
    assert_eq!((y_of('1'), y_of('s')), (Some(12.0), Some(12.0)));
}

/// Defect: a rail on each row that a chip goes on to, and in a line read from the
/// right, where the last of them has its left end.
#[test]
fn a_rail_is_where_its_chip_starts_alone() {
    for (text, starts) in [("some words that go on for a few rows of a narrow window\n", true), ("אבגד הוזח טיכל מנסע פצקר שתאב גדהו זחטי כלמנ סעפצ\n", false)] {
        let rails: Vec<_> = a_long_chip(text).blocks.iter().map(|block| block.rail.is_some()).collect();
        assert!(rails.len() > 2 && rails[0] == starts && !rails[1..].contains(&true), "{rails:?}");
    }
}
