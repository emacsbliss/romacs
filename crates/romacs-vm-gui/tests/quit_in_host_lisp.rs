//! A quit in Lisp the session itself runs between commands ends that Lisp,
//! never the session: xdisp.c's `safe_call`, through which GNU calls
//! `pre-redisplay-function` and the window change functions, catches a quit
//! as it catches an error. SIGTERM's shutdown goes on with the next function
//! of `kill-emacs-hook`, so what later ones save is saved.

#![cfg(target_os = "linux")]

use std::{path::Path, process::Command, time::Duration};

use romacs_infra::display::DisplaySession;

#[path = "support/display_test.rs"]
#[expect(dead_code, reason = "its X11 half: these sessions need one display")]
mod display_test;

const LABWC: &str = "<labwc_config><core><xwayland>no</xwayland></core></labwc_config>";

/// The editor, not yet running, for CASE of `quit-in-host-lisp.el`: with -Q,
/// but for a pane header's, which is one of Romacs's defaults.
fn editor(root: &Path, display: &DisplaySession, case: &str) -> Command {
    let log = std::fs::File::create(root.join("editor.log")).unwrap();
    let mut editor = display.isolated_command(root, "timeout").unwrap();
    editor.args(["--kill-after=5", "90"]).arg(display_test::editor_binary())
        .args((!case.ends_with("pane-header")).then_some("-Q"))
        .args(["--loadup", "--geometry", "640x480", "-l"])
        .arg(romacs_infra::crate_root!().join("tests/fixtures/quit-in-host-lisp.el"))
        .env("ROMACS_RUNTIME_ROOT", romacs_infra::workspace_root())
        .env("ROMACS_WORLD", "off").env("QUIT_CASE", case)
        .stdout(log.try_clone().unwrap()).stderr(log);
    editor
}

/// The lines the session wrote so far; None before the first.
fn said(root: &Path) -> Option<String> { std::fs::read_to_string(root.join("home/quit-result")).ok() }

/// What an ended session wrote; its log when it wrote nothing.
fn told(root: &Path) -> String {
    said(root).unwrap_or_else(|| std::fs::read_to_string(root.join("editor.log")).unwrap_or_default())
}

/// The lines a session running CASE wrote, and its exit code. None without a
/// display.
fn session(case: &str) -> Option<(String, Option<i32>)> {
    let root = tempfile::tempdir().unwrap();
    let root = root.path();
    let display = display_test::start_untyped_labwc_or_skip(root, LABWC)?;
    let status = editor(root, &display, case).status().expect("run the editor");
    Some((told(root), status.code()))
}

/// As `session`, with C-g typed TIMES once CASE's Lisp runs away and F7 once
/// it ended, however it did: a session that is usable then says so.
fn quit_by_keys(case: &str, times: usize) -> Option<(String, Option<i32>)> {
    const CTRL_G: [&str; 5] = ["-M", "ctrl", "g", "-m", "ctrl"];
    let root = tempfile::tempdir().unwrap();
    let root = root.path();
    let (display, wtype) = display_test::start_labwc_or_skip(root, LABWC)?;
    let wtype = wtype.to_string_lossy();
    // One keyboard stays on the seat, so that the window keeps its focus.
    let mut seat = display.isolated_command(root, &wtype).unwrap().args(["-s", "90000", "-k", "Shift_L"]).spawn().unwrap();
    let mut editor = editor(root, &display, case).spawn().expect("run the editor");
    let mut wait = |lines: usize| {
        while said(root).is_none_or(|said| said.lines().count() < lines) && editor.try_wait().unwrap().is_none() {
            std::thread::sleep(Duration::from_millis(50));
        }
    };
    let press = |keys: &[&str]| assert!(display.isolated_command(root, &wtype).unwrap().args(keys).status().unwrap().success());
    wait(1);
    for _ in 0..times {
        press(&CTRL_G);
        std::thread::sleep(Duration::from_millis(100));
    }
    wait(2);
    // For the C-g to be read, and what the session says of it to be seen.
    std::thread::sleep(Duration::from_millis(500));
    // The quit drops what was typed before its C-g is read, as GNU's does.
    let status = loop {
        if let Some(status) = editor.try_wait().unwrap() { break status; }
        press(&["-k", "F7"]);
        std::thread::sleep(Duration::from_secs(1));
    };
    seat.kill().and_then(|()| seat.wait()).unwrap();
    Some((told(root), status.code()))
}

#[test]
fn a_quit_before_a_redisplay_leaves_the_session_running() {
    let Some(ended) = session("pre-redisplay") else { return };
    assert_eq!(ended, ("quit\nalive\n".into(), Some(0)));
}

#[test]
fn a_quit_in_a_window_change_function_leaves_the_session_running() {
    let Some(ended) = session("window-change") else { return };
    assert_eq!(ended, ("quit\nalive\n".into(), Some(0)));
}

#[test]
fn a_quit_in_an_echo_area_function_leaves_the_session_running() {
    let Some(ended) = session("echo-area") else { return };
    assert_eq!(ended, ("quit\nalive\n".into(), Some(0)));
}

/// What a failing function says is no reason to run it again: with the log
/// on screen too, it runs for the session's timers alone.
#[test]
fn a_function_failing_before_every_redisplay_leaves_the_session_idle() {
    let Some(ended) = session("failing") else { return };
    assert_eq!(ended, ("said once\nidle\n".into(), Some(0)));
}

/// A message at every redisplay is held, but only for the function that left
/// one: what another says, and what runs while it waits, is heard.
#[test]
fn a_function_that_left_a_message_does_not_hide_another_s_failure() {
    let Some(ended) = session("failing-later") else { return };
    assert_eq!(ended, ("said once\nidle\n".into(), Some(0)));
}

#[test]
fn a_held_function_that_waits_does_not_mute_a_timer_or_a_filter() {
    let Some(ended) = session("waiting") else { return };
    assert_eq!(ended, ("said 2\nidle\n".into(), Some(0)));
}

#[test]
fn a_quit_in_kill_emacs_hook_goes_on_with_the_next_function() {
    let Some(ended) = session("shutdown") else { return };
    assert_eq!(ended, ("quit\nnext function\n".into(), Some(15)));
}

/// The display's own Lisp runs between commands. The first C-g is a key; a
/// second while it runs ends it, the session takes the next key, and the next
/// frame asks for the same again, from the start the window was given.
#[test]
fn a_second_c_g_ends_a_header_line_that_runs_away() {
    let Some(ended) = quit_by_keys("header-line", 2) else { return };
    assert_eq!(ended, ("runs away\nended early\nruns again\nusable\n".into(), Some(0)));
}

#[test]
fn a_second_c_g_ends_a_fontification_function_that_runs_away() {
    let Some(ended) = quit_by_keys("fontification", 2) else { return };
    assert_eq!(ended, ("runs away\nended early\nruns again\nusable\n".into(), Some(0)));
}

/// The first C-g alone ends it too, a moment after it was typed, in Lisp that
/// runs as in Lisp that waits, and is still read as a key, once.
#[test]
fn one_c_g_ends_what_runs_away_and_is_read() {
    for case in ["one-header-line", "one-fontification", "one-pane-header", "one-sleep", "one-process"] {
        let Some(ended) = quit_by_keys(case, 1) else { return };
        assert_eq!(ended, ("runs away\nended early\nruns again\n1 C-g read, usable\n".into(), Some(0)), "{case}");
    }
}

/// One that a terminal took for its program, past the command loop, was read:
/// it ends no Lisp the display runs later.
#[test]
fn a_c_g_sent_to_a_terminal_ends_no_later_lisp() {
    let Some(ended) = quit_by_keys("terminal", 1) else { return };
    assert_eq!(ended, ("waits\nran on\n".into(), Some(0)));
}

/// Text that is only slow to fontify is cut short by a C-g meant for
/// something else, and drawn at the next frame.
#[test]
fn slow_text_a_c_g_cut_short_is_drawn_again() {
    let Some(ended) = quit_by_keys("one-slow", 1) else { return };
    assert_eq!(ended, ("draws\ndraws\ndrawn\n1 C-g read, usable\n".into(), Some(0)));
}

/// A buffer a restart brought back gets its mode at its first showing. The
/// one C-g that ends a mode that hangs leaves it to the next window to show
/// the buffer, a split's too, and the session says what the buffer lacks.
#[test]
fn a_mode_one_c_g_ended_at_a_showing_is_set_by_a_split() {
    let Some(ended) = quit_by_keys("wake", 1) else { return };
    let said = "C-g left \u{2018}quit-woken\u{2019} without its modes; switch away and back to set them up";
    assert_eq!(ended, (format!("runs away\nended early\n{said}\nruns again\n"), Some(0)));
}

/// One that had run for over a second is stuck: the display does without it
/// until its mode is turned off and on.
#[test]
fn a_stuck_header_line_is_set_aside_until_turned_on_again() {
    let Some(ended) = quit_by_keys("stuck-header-line", 2) else { return };
    assert_eq!(ended, ("runs away\nended early\nset aside, usable\nruns again\n".into(), Some(0)));
}

#[test]
fn a_stuck_fontification_function_is_set_aside_until_turned_on_again() {
    let Some(ended) = quit_by_keys("stuck-fontification", 2) else { return };
    assert_eq!(ended, ("runs away\nended early\nset aside, usable\nruns again\n".into(), Some(0)));
}

/// The default window shows `mode-line-misc-info` and its like in the pane
/// header, not by `mode-line-format`, and keeps the header it drew.
#[test]
fn a_second_c_g_ends_a_form_that_runs_away_in_the_pane_header() {
    let Some(ended) = quit_by_keys("pane-header", 2) else { return };
    assert_eq!(ended, ("runs away\nended early\nruns again\nusable\n".into(), Some(0)));
}

#[test]
fn a_stuck_form_in_the_pane_header_is_set_aside_until_turned_on_again() {
    let Some(ended) = quit_by_keys("stuck-pane-header", 2) else { return };
    assert_eq!(ended, ("runs away\nended early\nset aside, usable\nruns again\n".into(), Some(0)));
}

/// The display's Lisp that a command runs is the command's: its one C-g ends
/// both, once, and the same command run again goes on to its end.
#[test]
fn a_c_g_in_a_mode_line_a_command_expands_ends_the_command() {
    let Some(ended) = quit_by_keys("command", 1) else { return };
    assert_eq!(ended, ("runs away\nended early\ncommand quit\nusable\nruns again\ncommand went on\n".into(), Some(0)));
}
