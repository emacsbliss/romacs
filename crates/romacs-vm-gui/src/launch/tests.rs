use super::*;
use crossbeam_channel::{bounded, never};
use romacs_display_runtime::host_types::FrontendKey;

fn key(c: char) -> InputEvent {
    InputEvent::Key { key: FrontendKey::Character(c), modifiers: 0, pressed: true, emacs_frame_id: 1 }
}

// finish_startup replays held input before it can settle the surface.
// A capacity-one queue forces the producer to need the evaluator's help.
#[test]
fn saturated_input_reaches_the_prompt_in_order_and_obeys_restart_discard() {
    for restoring in [false, true] {
        let mut host = prompt::Shared { discard: restoring.then(prompt::Discard::default), ..Default::default() };
        let (events, input) = bounded(1);
        let (answer, ready) = bounded(1);
        let native = host_wait::HostWake::default();
        let wake = native.clone();
        events.send(key('a')).unwrap();
        let producer = std::thread::spawn(move || {
            events.send(InputEvent::WindowFocus { focused: true, emacs_frame_id: 1 }).unwrap();
            events.send(key('b')).unwrap();
            answer.send(Ok(())).unwrap();
            wake.wake();
            events
        });
        let until = Instant::now() + Duration::from_secs(5);
        assert!(matches!(wait(&ready, &mut host, &input, &native.ready(), until), Ok(Window::Ready)));
        let _events = producer.join().unwrap();
        prompt::take_arrivals(&mut host, &input, None);
        if !restoring { assert!(matches!(host.pending.pop_front(), Some(InputEvent::Key { key: FrontendKey::Character('a'), .. }))); }
        assert!(matches!(host.pending.pop_front(), Some(InputEvent::WindowFocus { focused: true, .. })));
        if !restoring { assert!(matches!(host.pending.pop_front(), Some(InputEvent::Key { key: FrontendKey::Character('b'), .. }))); }
        assert!(host.pending.is_empty());
    }
}

#[test]
fn only_a_successful_surface_releases_init() {
    let (answer, ready) = bounded(1);
    let (events, input) = bounded(1);
    let mut host = prompt::Shared::default();
    let mut poll = |until| wait(&ready, &mut host, &input, &never(), until).map(|w| matches!(w, Window::Ready));
    let until = Instant::now() + Duration::from_secs(5);
    events.send(key('a')).unwrap();
    assert!(poll(Instant::now()).unwrap_err().contains("timed out"));
    assert!(input.try_recv().is_ok());
    events.send(InputEvent::WindowClose { emacs_frame_id: 1 }).unwrap();
    assert_eq!(poll(until), Ok(false));
    answer.send(Err(romacs_display_runtime::paint_host::STARTUP_CLOSED.into())).unwrap();
    assert_eq!(poll(until), Ok(false));
    answer.send(Err("surface failed".into())).unwrap();
    assert!(poll(until).unwrap_err().contains("surface failed"));
    drop(answer);
    let mut window = Window::Opening(ready);
    assert!(window.ready(&mut host, &input, &never()).unwrap_err().contains("disconnected"));
    assert_eq!(window.ready(&mut host, &input, &never()), Ok(false));
}

#[test]
fn standalone_close_behind_input_wins_over_teardown() {
    for destroyed in [false, true] {
        let (events, input) = bounded(2);
        let (answer, ready) = bounded(1);
        events.send(key('a')).unwrap();
        events.send(InputEvent::WindowClose { emacs_frame_id: 0 }).unwrap();
        if destroyed { answer.send(Err("Native windows destroyed".into())).unwrap(); }
        drop(answer);
        let mut host = prompt::Shared::default();
        let mut window = Window::Opening(ready);
        assert_eq!(window.ready(&mut host, &input, &never()), Ok(false));
        assert!(matches!(host.pending.pop_front(), Some(InputEvent::Key { .. })));
    }
}

fn starting_server() -> prompt::Shared {
    prompt::Shared {
        server: Some(prompt::ServerWindow {
            state: prompt::ServerState::Starting { frame: true }, size: (640, 480), title: "romacs".into(),
        }),
        ..Default::default()
    }
}

// Rendezvous forces the close behind the reply, or the reply behind
// consumption of the close. Both are needed before windowless init.
#[test]
fn server_requires_both_retirement_and_the_ordered_close() {
    for reply_first in [true, false] {
        let (events, input) = bounded(0);
        let (answer, ready) = bounded(1);
        let native = host_wait::HostWake::default();
        let wake = native.clone();
        let cancelled = || Err(romacs_display_runtime::paint_host::STARTUP_CLOSED.into());
        if reply_first { answer.send(cancelled()).unwrap(); }
        let producer = std::thread::spawn(move || {
            events.send(InputEvent::WindowClose { emacs_frame_id: 1 }).unwrap();
            if !reply_first {
                events.send(key('b')).unwrap();
                answer.send(cancelled()).unwrap();
                wake.wake();
            }
            events
        });
        let mut host = starting_server();
        let until = Instant::now() + Duration::from_secs(5);
        assert!(matches!(wait(&ready, &mut host, &input, &native.ready(), until), Ok(Window::Closed)));
        drop(input);
        let _events = producer.join().unwrap();
        assert!(matches!(host.pending.pop_front(), Some(InputEvent::WindowClose { .. })));
        if !reply_first { assert!(matches!(host.pending.pop_front(), Some(InputEvent::Key { .. }))); }
        assert!(host.pending.is_empty());
    }
}

#[test]
fn a_cancelled_server_frame_leaves_the_close_for_lisp_but_app_quit_stops() {
    for quit in [false, true] {
        let (events, input) = bounded(3);
        let (answer, ready) = bounded(1);
        events.send(key('a')).unwrap();
        events.send(InputEvent::WindowClose { emacs_frame_id: 1 }).unwrap();
        if quit {
            events.send(InputEvent::Key {
                key: FrontendKey::Event("ns-power-off"), modifiers: 0, pressed: true, emacs_frame_id: 1,
            }).unwrap();
        }
        answer.send(Err(romacs_display_runtime::paint_host::STARTUP_CLOSED.into())).unwrap();
        let mut host = starting_server();
        let mut window = Window::Opening(ready);
        assert_eq!(window.ready(&mut host, &input, &never()), Ok(false));
        assert_eq!(host.closed, !quit);
        if !quit {
            assert!(matches!(host.pending.pop_front(), Some(InputEvent::Key { .. })));
            assert!(matches!(host.pending.pop_front(), Some(InputEvent::WindowClose { .. })));
            assert!(host.pending.is_empty());
        }
    }
}

#[test]
fn readiness_is_consumed_once_even_if_the_producer_is_gone() {
    let (answer, ready) = bounded(1);
    answer.send(Ok(())).unwrap();
    drop(answer);
    let mut window = Window::Opening(ready);
    let mut host = prompt::Shared::default();
    assert_eq!(window.ready(&mut host, &never(), &never()), Ok(true));
    assert_eq!(window.ready(&mut host, &never(), &never()), Ok(true));
}

// A bootstrap GC can ask key_pending and drain the channel before the gate.
#[test]
fn launch_observes_input_already_taken_by_the_host() {
    let (answer, ready) = bounded(1);
    let mut host = starting_server();
    host.enqueue(key('a'));
    host.enqueue(InputEvent::WindowClose { emacs_frame_id: 2 });
    answer.send(Err(romacs_display_runtime::paint_host::STARTUP_CLOSED.into())).unwrap();
    let (events, input) = bounded(1);
    events.send(InputEvent::WindowClose { emacs_frame_id: 1 }).unwrap();
    prompt::take_arrivals(&mut host, &input, None);
    drop(events);
    let until = Instant::now() + Duration::from_secs(5);
    assert!(matches!(wait(&ready, &mut host, &input, &never(), until), Ok(Window::Closed)));
    assert!(matches!(host.pending.pop_front(), Some(InputEvent::Key { .. })));
    assert!(matches!(host.pending.pop_front(), Some(InputEvent::WindowClose { emacs_frame_id: 2 })));
    assert!(matches!(host.pending.pop_front(), Some(InputEvent::WindowClose { emacs_frame_id: 1 })));
    assert!(host.pending.is_empty());
}

#[test]
fn a_buffered_application_quit_or_standalone_close_preempts_success() {
    for mut host in [starting_server(), prompt::Shared::default()] {
        let (answer, ready) = bounded(1);
        answer.send(Ok(())).unwrap();
        host.enqueue(InputEvent::WindowClose { emacs_frame_id: 1 });
        if host.server.is_some() {
            host.enqueue(InputEvent::Key {
                key: FrontendKey::Event("ns-power-off"), modifiers: 0, pressed: true, emacs_frame_id: 0,
            });
        }
        let until = Instant::now() + Duration::from_secs(5);
        assert!(matches!(wait(&ready, &mut host, &never(), &never(), until), Ok(Window::Unavailable)));
    }
}

#[test]
fn an_unrelated_close_cannot_confirm_retirement() {
    let (answer, ready) = bounded(1);
    let (events, input) = bounded(1);
    events.send(InputEvent::WindowClose { emacs_frame_id: 2 }).unwrap();
    drop(events);
    answer.send(Err(romacs_display_runtime::paint_host::STARTUP_CLOSED.into())).unwrap();
    let mut host = starting_server();
    let until = Instant::now() + Duration::from_secs(5);
    assert!(matches!(wait(&ready, &mut host, &input, &never(), until), Err(error) if error.contains("input disconnected")));
    assert!(matches!(host.pending.front(), Some(InputEvent::WindowClose { emacs_frame_id: 2 })));
}

#[test]
fn retired_launch_only_takes_its_own_close_at_the_front() {
    let mut host = starting_server();
    host.enqueue(key('a'));
    host.enqueue(InputEvent::WindowClose { emacs_frame_id: 2 });
    host.enqueue(InputEvent::WindowClose { emacs_frame_id: 1 });
    host.enqueue(key('b'));
    host.begin_window(prompt::ServerState::Closing);
    assert!(!host.take_first_close());
    assert!(matches!(host.pending.pop_front(), Some(InputEvent::Key { key: FrontendKey::Character('a'), .. })));
    assert!(!host.take_first_close());
    assert!(matches!(host.pending.pop_front(), Some(InputEvent::WindowClose { emacs_frame_id: 2 })));
    assert!(host.take_first_close());
    assert!(matches!(host.pending.pop_front(), Some(InputEvent::Key { key: FrontendKey::Character('b'), .. })));
    assert!(!host.take_launch_close());
    assert!(host.pending.is_empty());
}
