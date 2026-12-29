//! Lisp a redisplay runs that changes the frames it draws. The loop gives up
//! on those it spoils after a few, and the next thing that happens gets its
//! own; a frame it lets change size keeps that.

#![cfg(target_os = "linux")]

use std::time::Duration;

#[path = "support/display_test.rs"]
mod display_test;
#[expect(dead_code, reason = "what the journeys of its own frames drive")]
#[path = "support/native_frames.rs"]
mod harness;

use harness::{Key, Session, XK_F8, kv_u64, start_x11};
use x11rb::protocol::xproto::{ConfigureWindowAux, ConnectionExt as _, Window};

/// SCENARIO's session with its second frame focused, and the first's id and
/// window.
fn two_frames(scenario: &str) -> Option<(Session, u64, Window)> {
    let mut s = Session::launch("x11", scenario, start_x11)?;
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
    Some((s, first, window))
}

/// The loop waits, with every frame spoiled. The frame for the next key is
/// spoiled once, and what the key changed is painted with no other event.
#[test]
fn x11_a_key_after_spoiled_frames_is_painted() {
    let Some((mut s, first, _)) = two_frames("spoiled") else { return };
    let timeout = Duration::from_secs(15);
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

/// The first frame's window is resized while the redisplay waits in its title.
#[test]
fn x11_a_frame_resized_during_its_title_keeps_its_new_size() {
    let Some((mut s, _, window)) = two_frames("title") else { return };
    let timeout = Duration::from_secs(15);
    s.send(Key::F7);
    s.wait_kv("in-title", timeout);
    let size = ConfigureWindowAux::new().width(500).height(400);
    s.x11().expect("X11").conn.configure_window(window, &size).expect("resize").check().expect("resized");
    let sized = s.wait_kv("sized", timeout);
    assert_eq!((kv_u64(&sized, "read"), kv_u64(&sized, "kept")), (500, 500), "{}", s.diagnostics());
    s.shutdown();
}
