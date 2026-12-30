//! What placing, deleting and making room cost a terminal that shows many
//! images, by the instructions of this thread.

use super::seen::terminal;
use super::states::block;
use super::*;
use crate::terminal::kitty::{MAX_CELLS, MAX_IMAGES};

const STEPS: u32 = 240;

type Sent<'a> = &'a dyn Fn(std::ops::Range<u32>) -> String;

/// One-cell placements with these names, 80 to a line.
fn placed(names: std::ops::Range<u32>) -> String {
    let place = |p| format!("\x1b_Gq=2,a=p,i=7,p={p},c=1,r=1,C=1\x1b\\");
    names.map(|p| place(p) + if p % 80 == 79 { "\r\n" } else { "\x1b[C" }).collect()
}

fn cost(h: &mut Harness, steps: u32, stream: &str) -> u64 {
    let count = || romacs_vm::host::instruction_count().expect("no instruction counter on this thread");
    let before = count();
    h.send(stream);
    (count() - before) / u64::from(steps)
}

/// What it costs to place and to delete one of N placements.
fn costs(n: u32) -> [u64; 2] {
    let mut h = terminal();
    h.send(UPLOAD);
    let n = n.next_multiple_of(80);
    h.send(&placed(0..n));
    let delete = |p| format!("\x1b_Gq=2,a=d,d=i,i=7,p={p}\x1b\\");
    [cost(&mut h, STEPS, &placed(n..n + STEPS)), cost(&mut h, STEPS, &(n..n + STEPS).map(delete).collect::<String>())]
}

/// The indexes are trees, so 64 times the placements add a few levels. A walk
/// over them costs far more.
#[test]
fn many_placements_do_not_slow_the_next_one() {
    let (few, many) = (costs(512), costs(32_768));
    for (what, (few, many)) in ["place", "delete"].into_iter().zip(few.into_iter().zip(many)) {
        assert!(many * 2 < few * 3, "to {what}: {few} instructions, then {many}");
    }
}

/// What a character typed on a line of its own costs to send.
fn typed(h: &mut Harness) -> u64 {
    h.capture();
    let count = || romacs_vm::host::instruction_count().unwrap();
    let steps = (0..STEPS).map(|_| {
        h.send("x\x08");
        let before = count();
        assert!(h.capture().is_some());
        count() - before
    });
    steps.sum::<u64>() / u64::from(STEPS)
}

/// A picture of the rows given that shows nothing on a terminal made narrow:
/// it starts past the edge, or another covers the ten columns it has there.
#[test]
fn a_keystroke_does_not_pay_for_cells_a_narrow_terminal_hides() {
    for left in [40, 30] {
        let hidden = |rows: usize| {
            let mut h = terminal();
            h.dimensions(200, 300);
            h.send(&format!("\x1b[1;{}H{}", left + 1, block(200 - left, rows, 7, ",C=1")));
            h.dimensions(40, 300);
            if left < 40 {
                h.send(&format!("\x1b[1;{}H{}", left + 1, block(40 - left, rows, 7, ",C=1")));
            }
            h.send("\x1b[H");
            let sent = h.capture().unwrap().pixels.uploads.len();
            assert_eq!(sent, usize::from(left < 40), "only what is seen is sent");
            typed(&mut h)
        };
        let (few, many) = (hidden(10), hidden(300));
        // It looks once at each row, and at the ten columns.
        assert!(many < few * 6, "from column {left}: {few} instructions for 10 rows, then {many}");
    }
}

/// With all of the table visible, the walk for more to end finds nothing, so
/// a pass makes it once. What could go is counted no further than it has to be.
#[test]
fn a_full_table_costs_each_placement_what_it_ends() {
    let images = |names: std::ops::Range<u32>| -> String {
        names.map(|p| block(1, 1, 7, ",C=1") + if p % 80 == 79 { "\r\n" } else { "\x1b[C" }).collect()
    };
    let limits: [(usize, &str, Sent); 2] = [(MAX_CELLS, UPLOAD, &placed), (MAX_IMAGES, "", &images)];
    for (full, first, sent) in limits {
        let full = u32::try_from(full).unwrap();
        let mut h = terminal();
        h.dimensions(80, 900);
        h.send(first);
        let room = cost(&mut h, full, &sent(0..full));
        let [short, long] = [full..full + STEPS, full + STEPS..full + 3 * STEPS].map(|names| cost(&mut h, 1, &sent(names)));
        let more = long.saturating_sub(short) / u64::from(STEPS);
        assert!(more < room * 2, "{full}: {room} instructions with room, then {more}");
    }
}

/// A picture takes the cells of one other or of a thousand placements. Beside
/// its own cells, ending those is little, and the other 64,000 cost nothing.
#[test]
fn making_room_among_many_placements_costs_what_ends() {
    let picture = "\x1b_Gq=2,a=p,i=7,c=80,r=13\x1b\\";
    let count = |h: &Harness| lock(&h.tap.shared).images.placed();
    let evicting = |older: &str| {
        let mut h = terminal();
        h.send(&format!("{UPLOAD}{older}"));
        let before = count(&h);
        // A pass for each. The first of them ends a quarter of the table.
        let spent: u64 = (0..48).map(|_| cost(&mut h, 1, picture)).sum();
        (before, before + 48 - count(&h), spent / 48)
    };
    let few = evicting(&picture.repeat(63));
    let many = evicting(&placed(0..u32::try_from(MAX_CELLS).unwrap()));
    assert_eq!([(few.0, few.1), (many.0, many.1)], [(63, 51), (65_536, 50_496)], "placements before and ended");
    assert!(many.2 < few.2 * 3, "{} instructions a picture among few, then {}", few.2, many.2);
}
