//! What placing, deleting and evicting cost a terminal that shows many
//! images, by the instructions of this thread.

use super::seen::terminal;
use super::states::block;
use super::*;
use crate::terminal::kitty::MAX_CELLS;

const STEPS: u32 = 240;

/// One-cell placements with these names, 80 to a line.
fn placed(names: std::ops::Range<u32>) -> String {
    let place = |p| format!("\x1b_Gq=2,a=p,i=7,p={p},c=1,r=1,C=1\x1b\\");
    names.map(|p| place(p) + if p % 80 == 79 { "\r\n" } else { "\x1b[C" }).collect()
}

fn cost(h: &mut Harness, stream: &str) -> u64 {
    let count = || romacs_vm::host::instruction_count().expect("no instruction counter on this thread");
    let before = count();
    h.send(stream);
    (count() - before) / u64::from(STEPS)
}

/// What it costs to place, to delete and to evict one of N placements.
fn costs(n: u32) -> [u64; 3] {
    let mut h = terminal();
    h.send(UPLOAD);
    let small = n.next_multiple_of(80);
    h.send(&placed(0..small));
    let placing = cost(&mut h, &placed(small..small + STEPS));
    let delete = |p| format!("\x1b_Gq=2,a=d,d=i,i=7,p={p}\x1b\\");
    let deleting = cost(&mut h, &(small..small + STEPS).map(delete).collect::<String>());
    // Large images take the cells that are left, so the small ones, which are
    // older, have to make room.
    let left = MAX_CELLS - small as usize;
    h.send(&format!("{}{}\r\n", block(80, left / 80, 1, ""), block(left % 80, 1, 1, "")));
    let cells = |h: &Harness| lock(&h.tap.shared).images.cells();
    assert_eq!(cells(&h), MAX_CELLS);
    let evicting = cost(&mut h, &placed(small..small + STEPS));
    assert_eq!(cells(&h), MAX_CELLS);
    [placing, deleting, evicting]
}

/// The indexes are trees, so 64 times the placements add a few levels. The
/// three measured 15, 20 and 9 percent more. A walk over them costs far more.
#[test]
fn many_placements_do_not_slow_the_next_one() {
    let (few, many) = (costs(512), costs(32_768));
    for (what, (few, many)) in ["place", "delete", "evict"].into_iter().zip(few.into_iter().zip(many)) {
        assert!(many * 2 < few * 3, "to {what}: {few} instructions, then {many}");
    }
}
