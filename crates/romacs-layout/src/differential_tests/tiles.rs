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
    page.text = TextSlice { face_runs: runs(&mut rng, &text, page.faces.len()), utf8: text, raw: vec![], extends: vec![] };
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
