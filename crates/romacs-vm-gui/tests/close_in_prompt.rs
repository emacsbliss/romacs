//! The window closed while a prompt over unsaved text waits on a child, by
//! labwc's Close binding and by X11's `WM_DELETE_WINDOW`.

#![cfg(target_os = "linux")]

use std::path::Path;
use std::time::Duration;

use romacs_infra::display::DisplaySession;

#[path = "support/display_test.rs"]
mod display_test;
#[expect(dead_code, reason = "its second frame")]
#[path = "support/native_frames.rs"]
mod harness;

use harness::{Backend, Key, Session, kv_str, kv_u64, start_wayland, start_x11};

/// The close ends the prompt and asks on screen, so what the user meant for
/// the prompt, `my` RET with its `y`, discards nothing.
fn close_while_the_prompt_waits(label: &'static str, start: fn(&Path) -> Option<(DisplaySession, Backend)>) {
    let Some(mut s) = Session::launch(label, "close-prompt", start) else { return };
    let timeout = Duration::from_secs(10);
    let ready = s.wait_kv("ready", Duration::from_secs(25));
    let frame = kv_u64(&ready, "frame1_id");
    s.wait_rendered(frame, Some("ONE_"), Duration::from_secs(15));
    if let Some(x) = s.x11() {
        let width = u32::try_from(kv_u64(&ready, "frame1_width")).expect("frame width");
        x.focus_window(x.find_initial_window(width, timeout).expect("the editor's window"));
    }
    s.send(Key::F6);
    s.wait_rendered(frame, Some("nf-answer:"), timeout);
    s.send(Key::F7);
    s.wait_kv("child-started", timeout);
    s.send(Key::CloseFocused);
    let asked = s.wait_kv("asked", timeout);
    let shown = s.try_wait_rendered(frame, Some("Modified file buffers exist"), Duration::from_secs(3));
    // A prompt still waiting goes on, and takes the keys.
    s.open_gate("gate");
    // The question takes no key typed before it is drawn.
    let cancelled = (0..10).any(|_| {
        s.send(Key::Letter('m'));
        s.try_wait_kv("cancelled", Duration::from_millis(300)).is_some()
    });
    s.send(Key::Letter('y'));
    s.send(Key::Return);
    s.send(Key::F8);
    let kept = s.wait_kv("sync-done", timeout);
    assert!(kv_str(&kept, "buf1_text").starts_with("ONE_m"), "{label}: {kept:?}");
    assert_eq!((kv_str(&asked, "minibuffer_depth"), shown, cancelled), ("0", true, true), "{label}\n{}", s.diagnostics());
    s.shutdown();
}

#[test]
fn wayland_close_while_a_prompt_waits_asks_and_keeps_the_text() { close_while_the_prompt_waits("wayland", start_wayland); }
#[test]
fn x11_close_while_a_prompt_waits_asks_and_keeps_the_text() { close_while_the_prompt_waits("x11", start_x11); }
