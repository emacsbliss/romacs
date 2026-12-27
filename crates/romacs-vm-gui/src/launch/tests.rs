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
        assert!(wait(&ready, &mut host, &input, &native.ready(), until).unwrap());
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
    let mut poll = |until| wait(&ready, &mut host, &input, &never(), until);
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
