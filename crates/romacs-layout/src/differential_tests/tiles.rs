//! Exercise the real frame comparison, including the cursor on separators,
//! partially visible strips, and different numbers of occupied slots.
use super::{Rng, both, frame, runs, snapshot};
use romacs_layout_input::{Sides, Strip, StripShape, TextSlice, WindowSnapshot};

fn strip(rng: &mut Rng, text: &mut String, rows: u16) -> Strip {
    let columns = 1 + u16::try_from(rng.below(4)).unwrap();
    let start = text.len();
    let mut tiles = vec![];
    for i in 0..=rng.below(usize::from(columns)) {
        if i > 0 { text.push(' '); }
        let mut tile = vec![];
        for j in 0..if rng.chance(25) { 1 } else { rows } {
            if j > 0 { text.push_str(" · "); }
            let begin = text.len() - start;
            for _ in 0..rng.below(5) {
                text.push_str(rng.pick(&["Lake ", "ώρες", "שלום", "אב1", "עִבְרִית", "🌿", "👩‍🚀", "🇬🇷", "❤️", "42"]));
            }
            tile.push(begin..text.len() - start);
        }
        tiles.push(tile);
    }
    let gap = *rng.pick(&[0, 5, 12]);
    let mut side = || *rng.pick(&[0, 4, 16]);
    let pad = Sides { top: side(), bottom: side(), left: side(), right: side() };
    Strip { start, shape: StripShape { columns, rows, pad, gap, below: gap, tiles }.into() }
}

fn page(seed: u64) -> WindowSnapshot {
    let mut rng = Rng(seed.wrapping_mul(0x9e37_79b9_7f4a_7c15));
    let mut page = snapshot(&mut rng, 1);
    let mut text = String::from("Field notes\n");
    for rows in [1, 2, 2] {
        page.strips.push(strip(&mut rng, &mut text, rows));
        text.push('\n');
    }
    if rng.chance(50) { text.push_str("End"); }
    page.text = TextSlice { face_runs: runs(&mut rng, &text, page.faces.len()), utf8: text, raw: vec![], extends: vec![] }.into();
    page.width = *rng.pick(&[1212, 558, 320, 100]);
    page.start_byte = if rng.chance(30) { page.strips[0].start } else { 0 };
    page.line_numbers = None;
    page.images.clear();
    page.stretches.clear();
    page.wrap_flips.clear();
    page
}

#[test]
fn tiles_draw_as_whole_at_every_character() {
    let mut engine = crate::test_fonts::engine();
    for seed in 1..=48 {
        let mut page = page(seed);
        for at in page.text.utf8.char_indices().map(|(i, _)| i).chain([page.text.utf8.len()]) {
            println!("tile seed {seed}, byte {at}");
            page.point_byte = at;
            both(&mut engine, &frame(vec![page.clone()]), seed);
        }
    }
}

/// Only two of three slots are occupied. The second has no note, but
/// its selection must still fill its slot and leave the gutter clear.
#[test]
fn selection_uses_the_slot_without_changing_the_letters() {
    use super::rooms::{chip, plain};
    use romacs_layout_input::{BoxRoom, Extent, Moves};
    let mut engine = crate::test_fonts::engine();
    let mut page = plain("One note Two\n");
    page.chrome = super::WindowChrome::default();
    page.width = 580;
    let shape = StripShape {
        columns: 3, rows: 2, pad: Sides { left: 7, right: 7, top: 4, bottom: 5 }, gap: 20, below: 12,
        tiles: vec![vec![0..3, 4..8], std::iter::once(9..12).collect()],
    };
    page.strips.push(Strip { start: 0, shape: shape.into() });
    let render = |page, engine: &mut crate::LayoutEngine| engine.layout_frame(&std::rc::Rc::new(frame(vec![page])), 1, None).unwrap();
    let (before, _) = render(page.clone(), &mut engine);
    let mut selection = chip(9..12, BoxRoom::default());
    selection.extent = Extent::Tile;
    selection.moves = Some(Moves::Selected(1));
    page.blocks.push(selection);
    let (after, ends) = render(page, &mut engine);
    assert_eq!(before.glyph_list(), after.glyph_list());
    assert_eq!(after.blocks.len(), 1);
    let slot = after.blocks[0].bounds;
    assert_eq!((slot.x, slot.width, slot.height), (200.0, 180.0, ends[0].rows[0].height - 12.0));
}

/// Sample every horizontal pixel in both bands. In particular a click
/// past the last filled slot must not escape to the following strip.
#[test]
fn clicks_stay_in_the_slot_and_goals_use_its_first_band() {
    use super::rooms::{ask, lay_out, plain};
    use romacs_layout_input::{Goal, Query, Reply};
    let mut engine = crate::test_fonts::engine();
    let mut page = plain("Sun clear Fog damp\nEnd");
    page.width = 580;
    let shape = StripShape {
        columns: 3, rows: 2, pad: Sides::default(), gap: 20, below: 12,
        tiles: vec![vec![0..3, 4..9], vec![10..13, 14..18]],
    };
    page.strips.push(Strip { start: 0, shape: shape.into() });
    let end = lay_out(&mut engine, &page);
    let mut query = |q| ask(&mut engine, &page, end.body_height, q);
    let height = end.rows[0].height - 12.0;
    for x in 0..580u16 {
        let start = if x < 200 { 0 } else { 10 };
        let x = f32::from(x);
        let Reply::PositionAt(goal) = query(Query::PositionAt { row_start: 0, goal: Goal::Text(x) }) else { unreachable!() };
        for (y, band) in [(height / 4.0, start..=start + 3), (0.75 * height, start + 4..=if start == 0 { 9 } else { 18 })] {
            let Reply::PositionAtXy(Some(hit)) = query(Query::PositionAtXy { win_start: 0, x, y }) else { panic!("no hit at {x},{y}") };
            assert!(band.contains(&hit.byte), "{x},{y} gave {hit:?} outside {band:?}");
            if *band.start() == start { assert_eq!(hit.byte, goal, "goal at {x}"); }
        }
    }
}
