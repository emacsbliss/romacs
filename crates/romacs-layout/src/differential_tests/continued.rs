//! The rows a line goes on in, asked for from where one of them starts, as
//! motion does: they are those drawn from the line's own start.
use super::{Rng, rooms::{ask, lay_out}, snapshot};
use romacs_layout_input::{BidiPolicy, Goal, Hscroll, LineWrap, Query, Reply};

/// A tab and a space to a column reach as far as the line before the row leaves
/// them, and a face's box that is open there has no edge.
#[test]
fn a_row_asked_for_from_its_start_is_the_one_drawn() {
    let mut engine = crate::test_fonts::engine();
    let (mut rows, mut letters) = (0, 0);
    for seed in 1..60u64 {
        let mut window = snapshot(&mut Rng(seed.wrapping_mul(0x9e37_79b9_7f4a_7c15) | 1), 1);
        if window.wrap == LineWrap::Truncate { continue; }
        // Text in no need of a direction is read from the row on, not the line.
        (window.bidi, window.line_numbers, window.hscroll) = (BidiPolicy::disabled(), None, Hscroll::default());
        (window.start_byte, window.height, window.vscroll_px) = (0, 5000, 0);
        let end = lay_out(&mut engine, &window);
        let text = &window.text.utf8;
        for (at, pair) in end.rows.windows(2).enumerate().filter(|(_, pair)| pair[0].start > 0 && text.as_bytes()[pair[0].start - 1] != b'\n') {
            let (row, next) = (&pair[0], pair[1].start);
            let from = Query::RowsBetween { row_start: true, from: row.start, to: text.len(), y_limit: Some(end.body_height) };
            let Reply::RowsBetween(asked) = ask(&mut engine, &window, end.body_height, from) else { unreachable!() };
            let drawn = end.rows[at..].iter().map(|row| (row.start, row.height));
            assert!(drawn.zip(&asked.rows).all(|(drawn, asked)| drawn == (asked.start, asked.height)), "seed {seed} from {}: {:?}", row.start, asked.rows);
            rows += 1;
            for (pos, _) in text[row.start..next].char_indices().filter(|(_, ch)| ch.is_ascii_alphabetic()) {
                let pos = row.start + pos;
                let Reply::XOf(place) = ask(&mut engine, &window, end.body_height, Query::XOf { pos }) else { unreachable!() };
                let Reply::PositionAt(found) = ask(&mut engine, &window, end.body_height, Query::PositionAt { row_start: row.start, goal: Goal::Text(place.x + 1.0) }) else { unreachable!() };
                assert_eq!(found, pos, "seed {seed} in {:?}", &text[row.start..next]);
                letters += 1;
            }
        }
    }
    assert!(rows > 100 && letters > 1000, "{rows} {letters}");
}

/// Also from a start inside a row, where an edit before it left the window's.
#[test]
fn point_is_asked_for_where_it_is_drawn_from_any_start() {
    let mut engine = crate::test_fonts::engine();
    let mut seen = 0;
    for seed in 1..150u64 {
        let mut rng = Rng(seed.wrapping_mul(0x2545_f491_4f6c_dd1d) | 1);
        let mut window = snapshot(&mut rng, 1);
        if window.wrap == LineWrap::Truncate { continue; }
        (window.bidi, window.line_numbers, window.hscroll, window.vscroll_px) = (BidiPolicy::disabled(), None, Hscroll::default(), 0);
        let bounds: Vec<_> = window.text.utf8.char_indices().map(|(at, _)| at).collect();
        if bounds.is_empty() { continue; }
        for _ in 0..4 {
            window.start_byte = *rng.pick(&bounds);
            window.point_byte = *rng.pick(&bounds[bounds.partition_point(|&at| at < window.start_byte)..]);
            let end = lay_out(&mut engine, &window);
            let Reply::XOf(place) = ask(&mut engine, &window, end.body_height, Query::XOf { pos: window.point_byte }) else { unreachable!() };
            let Some(drawn) = end.point else { continue };
            assert_eq!(place, drawn, "seed {seed} from {} at {}", window.start_byte, window.point_byte);
            seen += 1;
        }
    }
    assert!(seen > 150, "{seen}");
}
