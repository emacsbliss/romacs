//! What placing, deleting and making room cost a terminal that shows many
//! images, by the instructions of this thread.

use super::seen::terminal;
use super::*;
use crate::terminal::kitty::MAX_CELLS;

const STEPS: u32 = 240;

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

/// Making room comes a quarter of the table at a time.
#[test]
fn a_full_table_costs_each_placement_what_it_ends() {
    let mut h = terminal();
    h.send(UPLOAD);
    let full = u32::try_from(MAX_CELLS).unwrap();
    let room = cost(&mut h, full, &placed(0..full));
    let none = cost(&mut h, full / 2, &placed(full..full / 2 * 3));
    assert!(none < room * 2, "{room} instructions with room, then {none}");
}
