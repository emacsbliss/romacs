//! Lisp that spoils the frames it is run for: the loop gives up on them after
//! a few, and the next thing that happens gets its own.

#![cfg(target_os = "linux")]

use std::time::Duration;

#[path = "support/display_test.rs"]
mod display_test;
#[expect(dead_code, reason = "what the journeys of its own frames drive")]
#[path = "support/native_frames.rs"]
mod harness;

use harness::{Key, Session, XK_F8, kv_u64, start_x11};

/// The loop waits, with every frame spoiled. The frame for the next key is
/// spoiled once, and what the key changed is painted with no other event.
#[test]
fn x11_a_key_after_spoiled_frames_is_painted() {
    let Some(mut s) = Session::launch("x11", "spoiled", start_x11) else { return };
    let timeout = Duration::from_secs(15);
    let ready = s.wait_kv("ready", Duration::from_secs(25));
    let first = kv_u64(&ready, "frame1_id");
    s.wait_rendered(first, Some("ONE_"), timeout);
    let width = u32::try_from(kv_u64(&ready, "frame1_width")).expect("width");
    let window = s.x11().expect("X11").find_initial_window(width, timeout).expect("the first window");
    s.x11().expect("X11").focus_window(window);
    s.send(Key::MakeFrame);
    let second = kv_u64(&s.wait_kv("frame2-created", timeout), "frame2_id");
    s.wait_rendered(second, Some("TWO_"), timeout);
    let other = s.x11().expect("X11").wait_for_second_window(window, timeout).expect("the second window");
    s.x11().expect("X11").focus_window(other);
    s.send(Key::F7);
    s.wait_kv("spoiled", timeout);
    // The paints of the other frame end, and wake it no more.
    std::thread::sleep(Duration::from_millis(500));
    let x = s.x11().expect("X11");
    x.fake_key(x.keycode(XK_F8), true); // held: its release would be another event
    let painted = s.try_wait_rendered(first, Some("ONE_late"), Duration::from_secs(4));
    assert!(painted, "{}", s.diagnostics());
    s.shutdown();
}
