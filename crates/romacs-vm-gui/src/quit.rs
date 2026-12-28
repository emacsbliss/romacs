//! The render thread's half of GNU's out-of-band `C-g` (`romacs_vm`'s
//! quit.rs): keyboard.c never queues the quit character typed while Lisp
//! runs, it sets `quit-flag` at once (`kbd_buffer_store_buffered_event`,
//! `handle_interrupt`).
use romacs_display_protocol::input_progress::InputDelivery;
use romacs_display_runtime::backend::wgpu::ROMACS_CTRL_MASK;
use romacs_display_runtime::host_types::FrontendKey;
use romacs_display_runtime::thread_comm::{InputCutoff, InputEvent, InputInterrupt, delivery};
use romacs_vm::{CommandEvent, QUIT_CHAR, QuitSignal};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

/// Takes the quit character out of band while the evaluator is busy, and
/// stamps queued user input against the shared `discard-input` cutoff, which
/// learns when each was typed.
pub struct QuitHook {
    pub signal: Arc<QuitSignal>,
    cutoff: Arc<InputCutoff>,
    launching_server: AtomicBool,
}

impl QuitHook {
    #[must_use]
    pub fn new(signal: Arc<QuitSignal>, cutoff: Arc<InputCutoff>, launching_server: bool) -> Self {
        Self { signal, cutoff, launching_server: AtomicBool::new(launching_server) }
    }

    pub fn enter_command_loop(&self) {
        self.launching_server.store(false, Ordering::Release);
    }
}

impl InputInterrupt for QuitHook {
    fn interrupt(&self, event: &InputEvent) -> bool {
        if !is_quit_char(event) || self.cutoff.is_discarded(event) { return false; }
        let delivery = delivery(event);
        // Before the evaluator can see the press, and report its quit.
        if let Some(at) = delivery.and_then(InputDelivery::typed) { self.cutoff.quit_typed(at); }
        self.signal.interrupt_from(crate::native::event_root(event), delivery.map(InputDelivery::receipt).as_ref())
    }
    fn input_generation(&self) -> u64 { self.cutoff.current() }
    fn window_closed(&self) {
        // The ordered event still reaches a startup prompt or the loop.
        // Interrupting bootstrap would abort the server before it listens.
        if !self.launching_server.load(Ordering::Acquire) { self.signal.close_terminal(); }
    }
    fn busy_marks(&self, now: romacs_display_protocol::frame_time::EventTime) -> Vec<romacs_display_protocol::busy_logo::BusyMark> {
        self.signal.busy_marks(now)
    }
}

/// Whether EVENT is the quit character as typed: its key with its control
/// folded in (`make_ctrl_char`) and no other modifier, before
/// `keyboard-translate-table` or any key map, as GNU compares it.
/// Unwraps `InputEvent::Tracked` by reference without cloning its receipt.
#[must_use]
pub fn is_quit_char(event: &InputEvent) -> bool {
    match event {
        InputEvent::Tracked { event, .. } => is_quit_char(event),
        InputEvent::Key { pressed: true, .. } => {
            crate::native::translate(event.clone()) == Some(CommandEvent::Character(QUIT_CHAR))
        }
        _ => false,
    }
}

/// The quit character as a key event typed in FRAME: what `read_char`
/// returns for a quit that is pending when it reads.
#[must_use]
pub fn quit_key(frame: u64) -> InputEvent {
    InputEvent::Key { key: FrontendKey::Character('g'), modifiers: ROMACS_CTRL_MASK, pressed: true, emacs_frame_id: frame }
}

#[cfg(test)]
mod tests {
    use super::*;
    use romacs_display_runtime::backend::wgpu::{ROMACS_META_MASK, ROMACS_SHIFT_MASK};

    fn key(c: char, modifiers: u32) -> InputEvent {
        InputEvent::Key { key: FrontendKey::Character(c), modifiers, pressed: true, emacs_frame_id: 1 }
    }

    #[test]
    fn only_a_plain_control_g_is_the_quit_character() {
        assert!(is_quit_char(&quit_key(1)));
        assert!(is_quit_char(&quit_key(7)), "typed in any frame");
        assert!(!is_quit_char(&key('g', 0)));
        assert!(!is_quit_char(&key('g', ROMACS_CTRL_MASK | ROMACS_META_MASK)), "C-M-g is a key");
        assert!(!is_quit_char(&key('G', ROMACS_CTRL_MASK | ROMACS_SHIFT_MASK)), "C-S-g is a key");
        let released = InputEvent::Key { key: FrontendKey::Character('g'), modifiers: ROMACS_CTRL_MASK, pressed: false, emacs_frame_id: 1 };
        assert!(!is_quit_char(&released));
        let greek = |modifiers| InputEvent::Key { key: FrontendKey::Foreign { typed: 'γ', latin: 'g' }, modifiers, pressed: true, emacs_frame_id: 1 };
        assert!(is_quit_char(&greek(ROMACS_CTRL_MASK)), "the same key under a Greek layout");
        assert!(!is_quit_char(&greek(0)), "typed as text");
    }

    #[test]
    fn redisplay_yields_to_a_queued_quit_without_taking_it() {
        let vm = romacs_vm::Vm::new();
        let signal = vm.quit_signal();
        let hook = QuitHook::new(signal.clone(), Arc::new(InputCutoff::default()), false);
        signal.set_busy(false);
        let stop = vm.redisplay_probe();
        assert!(!hook.interrupt(&key('x', 0)));
        assert!(!stop());
        assert!(!hook.interrupt(&quit_key(1)), "queued for read_char");
        assert!(stop());
        let retry = vm.redisplay_probe();
        assert!(!retry());
        assert_eq!(signal.set_busy(true), 0);
        assert!(hook.interrupt(&quit_key(1)));
        assert!(retry());
        assert_eq!(signal.set_busy(false), 1, "the evaluator still owns its quit");
    }

    #[test]
    fn server_launch_close_spares_bootstrap_and_does_not_replay() {
        let mut vm = romacs_vm::Vm::new();
        let hook = QuitHook::new(vm.quit_signal(), Arc::new(InputCutoff::default()), true);
        vm.share_quit_signal(hook.signal.clone());
        let poll = "(let ((n 20000)) (while (> n 0) (setq n (1- n)) (cons n n)))";
        hook.window_closed();
        assert!(vm.eval_source(poll).is_ok());
        hook.enter_command_loop();
        assert!(vm.eval_source(poll).is_ok());
        hook.window_closed();
        let stopped = vm.eval_source(poll).err();
        assert!(stopped.is_some_and(|reason| reason.contains("quit")));
    }

    #[test]
    fn the_hook_takes_it_only_from_a_busy_evaluator() {
        let signal = Arc::new(QuitSignal::new());
        let hook = QuitHook::new(signal.clone(), Arc::new(InputCutoff::default()), false);
        signal.set_busy(false);
        assert!(!hook.interrupt(&quit_key(1)), "waiting: queued as a key");
        signal.set_busy(true);
        assert!(!hook.interrupt(&key('x', 0)));
        assert!(hook.interrupt(&quit_key(2)), "from any frame's window");
        assert_eq!(signal.set_busy(false), 1);
    }

    #[test]
    fn tracked_control_g_is_recognized_as_the_quit_character() {
        use romacs_display_protocol::input_progress::InputDelivery;
        let wrap = |event| InputEvent::Tracked { delivery: InputDelivery::new(), event: Box::new(event) };
        assert!(is_quit_char(&wrap(quit_key(1))));
        assert!(is_quit_char(&wrap(wrap(quit_key(3)))), "nested Tracked unwraps");
        assert!(!is_quit_char(&wrap(key('x', 0))));
        assert!(!is_quit_char(&wrap(key('g', ROMACS_CTRL_MASK | ROMACS_META_MASK))));
        let released = InputEvent::Key { key: FrontendKey::Character('g'), modifiers: ROMACS_CTRL_MASK, pressed: false, emacs_frame_id: 1 };
        assert!(!is_quit_char(&wrap(released)));
        assert!(!is_quit_char(&wrap(InputEvent::WindowClose { emacs_frame_id: 1 })));

        let signal = Arc::new(QuitSignal::new());
        let hook = QuitHook::new(signal.clone(), Arc::new(InputCutoff::default()), false);
        signal.set_busy(true);
        assert!(hook.interrupt(&wrap(quit_key(1))));
        assert_eq!(signal.set_busy(false), 1);
    }

    /// Whether the quit is reported soon or late, and the C-g was taken out
    /// of band or waits as a key: `b` came before it and `a` after.
    #[test]
    fn a_quit_discards_what_was_typed_before_its_c_g_and_nothing_since() {
        use romacs_display_protocol::frame_time::observe_platform_now;
        use std::time::Duration;
        let start = observe_platform_now();
        for busy in [true, false] {
            let (signal, cutoff) = (Arc::new(QuitSignal::new()), Arc::new(InputCutoff::default()));
            signal.set_busy(busy);
            let hook = QuitHook::new(signal, cutoff.clone(), false);
            let typed = |event, ms| {
                let delivery = InputDelivery::with_ingress(Some(start.plus(Duration::from_millis(ms))));
                InputEvent::Tracked { event: Box::new(event), delivery: delivery.with_generation(cutoff.current()) }
            };
            let handled = |event: InputEvent, taken| {
                assert_eq!(hook.interrupt(&event), taken);
                event
            };
            let sent = |c, ms| handled(typed(key(c, 0), ms), false);
            let press = |ms| handled(typed(quit_key(1), ms), busy);
            // As the queue a discard empties takes it, and what still comes from the display.
            let kept = |event: &InputEvent, cut| {
                let kept = !cutoff.is_discarded(event);
                assert_eq!(kept, !cutoff.is_discarded_at(event, cut), "{event:?}");
                kept
            };
            let before = sent('b', 1);
            assert!(kept(&before, cutoff.discard_before_quit(&[])), "a quit that no C-g made");
            let first = press(2);
            let after = sent('a', 3);
            let second = typed(quit_key(1), 4);
            let cut = cutoff.discard_before_quit(&[]);
            assert_eq!([&before, &first, &after].map(|event| kept(event, cut)), [false, true, true]);
            // It had arrived when the first quit was reported, and is handled only now.
            let (second, later) = (handled(second, busy), sent('a', 5));
            let cut = cutoff.discard_before_quit(&[]);
            assert_eq!([&after, &second, &later].map(|event| kept(event, cut)), [false, true, true]);
            let prompt = cutoff.discard_except(&[1]);
            assert_eq!([&after, &later].map(|event| kept(event, prompt)), [false, true], "a parked reader's");
            // A peer's error came while it was parked, and now its own quit ends it.
            let (_, since) = (press(6), sent('a', 7));
            let peer = cutoff.discard_except(&[1]);
            assert!(kept(&since, peer));
            let cut = cutoff.discard_before_quit(&[]);
            assert_eq!([&later, &since].map(|event| kept(event, cut)), [false, true], "once parked");
            let last = typed(quit_key(1), 8);
            let cut = cutoff.discard_now();
            assert_eq!([&since, &last].map(|event| kept(event, cut)), [false, false], "an error discards all");
            handled(last, false);
        }
    }

    /// Every command a C-g ends discards for its quit, and an error does not.
    #[test]
    fn only_the_end_of_a_quit_spares_what_was_typed_since_its_c_g() {
        struct Discards(std::rc::Rc<std::cell::RefCell<Vec<bool>>>);
        impl romacs_vm::HostInput for Discards {
            fn input_pending(&mut self) -> bool { false }
            fn redisplay(&mut self, _: romacs_vm::HostFrame<'_>) -> Result<Vec<romacs_vm::WindowEnd>, String> { Ok(Vec::new()) }
            fn next_event(&mut self, _: Option<std::time::Duration>) -> Result<romacs_vm::HostEvent, String> { Ok(romacs_vm::HostEvent::Timeout) }
            fn discard_input(&mut self, _: &[u64], quit: bool) { self.0.borrow_mut().push(quit); }
        }
        let mut vm = crate::test_world::editor((800, 600, 20, 10), "quit-discards");
        let seen = std::rc::Rc::new(std::cell::RefCell::new(Vec::new()));
        vm.set_host_input(Some(Box::new(Discards(seen.clone()))));
        for (form, quit) in [
            ("(command-error-default-function '(quit) \"\" nil)", true),
            ("(command-error-default-function '(error \"x\") \"\" nil)", false),
            ("(minibuffer-error-function '(quit) \"\" nil)", true),
            ("(minibuffer-error-function '(error \"x\") \"\" nil)", false),
            ("(progn (isearch-mode t) (condition-case nil (isearch-abort) (quit nil)))", true),
        ] {
            vm.eval_source(&format!("(let ((noninteractive nil)) {form})")).unwrap();
            assert_eq!(seen.take(), [quit], "{form}");
        }
    }
}
