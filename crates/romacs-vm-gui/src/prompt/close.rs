//! What a window's close leaves in a session that goes on: a server with no
//! window, or a question whether to quit.
use super::{InputEvent, ServerState, Shared, discard::typed_at};
use romacs_display_protocol::frame_time::{EventTime, observe_platform_now};
use std::time::Duration;

/// Nobody reads a question and answers it this soon after it shows: a key
/// that comes before was on its way already.
const UNREAD: Duration = Duration::from_millis(150);

/// The quit question a close asked. A key pressed before it could be read,
/// still held or not, was meant for something else and answers nothing.
#[derive(Clone, Copy, Debug)]
pub(crate) enum Question {
    /// On screen once a paint after this one is drawn.
    Asked(u64),
    Shown(EventTime),
}

fn is_repeat(event: &InputEvent) -> bool {
    matches!(event, InputEvent::Tracked { delivery, .. } if delivery.is_repeat())
}

impl Shared {
    /// Finish a launch between commands. A server that closed its launch
    /// window runs on as a windowless one, even if a later Show fails. A
    /// prompt only reports focus, as its close hook may still Show.
    pub fn finish_launch(&mut self, input: &crossbeam_channel::Receiver<InputEvent>) -> Result<(), String> {
        if self.finish_hidden_launch()? { Ok(()) } else { self.report_ready(input) }
    }

    fn finish_hidden_launch(&mut self) -> Result<bool, String> {
        if !self.server.as_ref().is_some_and(|s| matches!(s.state, ServerState::Hidden)) { return Ok(false); }
        self.first_paint();
        if let Some(launch) = self.launch.take() { (launch.reply)(self.presentation)?; }
        Ok(true)
    }

    /// The session goes on after a close, its quit question ASKED or not. A
    /// launch ends here if the window did: the next command may wait for
    /// input before the pass ends.
    pub(crate) fn outlive_close(&mut self, asked: bool) -> Result<(), String> {
        self.question = asked.then_some(Question::Asked(self.presentation));
        self.finish_hidden_launch().map(drop)
    }

    /// Go on with the last paint DRAWN and a next one OWED or not.
    pub(crate) fn question_drawn(&mut self, (drawn, owed): (bool, bool)) {
        if let Some(Question::Asked(before)) = self.question && drawn && (!owed || self.presentation > before) {
            self.question = Some(Question::Shown(observe_platform_now()));
        }
    }

    /// Whether the close's question, if it still WAITS for an answer, drops
    /// EVENT: a key pressed before it could be read. A repeat is one, as a
    /// press since then has answered or cancelled the question. C-g ends the
    /// question whenever it was typed.
    pub(crate) fn question_refuses(&mut self, event: &InputEvent, waits: impl FnOnce() -> bool) -> bool {
        if self.question.is_some() && !waits() { self.question = None; }
        let early = match self.question {
            None => false,
            Some(Question::Asked(_)) => true,
            Some(Question::Shown(at)) => typed_at(event).saturating_since(at) < UNREAD || is_repeat(event),
        };
        early && crate::native::is_typed(event) && !crate::quit::is_quit_char(event)
    }

    // Defer a server's launch close to the ordinary frame dispatch after
    // listen. A sticky reread has no event frame, as does a read after
    // retirement, whose close is already queued.
    pub(super) fn close_stops_turn(&mut self) -> bool {
        if !self.server.as_ref().is_some_and(|s| matches!(s.state, ServerState::Starting { .. }))
            || crate::display_loss::shutting_down() || crate::termination_pending() {
            return true;
        }
        if let Some(emacs_frame_id) = self.event_frame.take() {
            self.pending.push_front(InputEvent::WindowClose { emacs_frame_id });
        }
        false
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{presentation::Presentation, prompt::{Launch, ServerWindow, forget_window, next_event}};
    use crossbeam_channel::never;
    use romacs_display_protocol::input_progress::InputDelivery;
    use romacs_display_runtime::host_types::FrontendKey;
    use romacs_vm::{HostEvent, HostFrame, HostInput, Vm, WindowEnd};
    use std::{cell::RefCell, rc::Rc, time::Duration};

    fn typed(c: char, at: EventTime) -> InputEvent {
        let event = InputEvent::Key { key: FrontendKey::Character(c), modifiers: 0, pressed: true, emacs_frame_id: 1 };
        InputEvent::Tracked { event: Box::new(event), delivery: InputDelivery::with_ingress(Some(at)) }
    }

    #[test]
    fn only_a_key_typed_once_the_question_can_be_read_answers_it() {
        let refuses = |shared: &mut Shared, event: &InputEvent| shared.question_refuses(event, || true);
        let now = || typed('y', observe_platform_now());
        let early = now();
        let mut shared = Shared { presentation: 7, ..Shared::default() };
        assert!(!refuses(&mut shared, &early));
        shared.outlive_close(true).unwrap();
        shared.question_drawn((true, true));
        assert!(refuses(&mut shared, &now()), "paint 7 is older than the question");
        let quit = InputEvent::Key { key: FrontendKey::Event("ns-power-off"), modifiers: 0, pressed: true, emacs_frame_id: 0 };
        assert!(!refuses(&mut shared, &quit), "AppKit waits for the reply");
        shared.presentation = 8;
        shared.question_drawn((false, false));
        assert!(refuses(&mut shared, &now()), "paint 8 is not drawn yet");
        shared.question_drawn((true, true));
        assert!(refuses(&mut shared, &early), "typed before, read after");
        let Some(Question::Shown(shown)) = shared.question else { panic!("not shown") };
        let after = |millis| typed('y', shown.plus(Duration::from_millis(millis)));
        assert!(refuses(&mut shared, &after(149)), "drawn, but not read yet");
        assert!(!refuses(&mut shared, &after(150)));
        forget_window(&mut shared);
        assert!(refuses(&mut shared, &now()), "the next window has yet to draw it");
        assert!(!refuses(&mut shared, &crate::quit::quit_key(1)));
    }

    #[test]
    fn a_held_key_repeats_again_once_the_question_is_over() {
        let held = |c, modifiers| InputEvent::Tracked {
            event: Box::new(InputEvent::Key { key: FrontendKey::Character(c), modifiers, pressed: true, emacs_frame_id: 1 }),
            delivery: InputDelivery::with_ingress(Some(observe_platform_now())).with_repeat(true),
        };
        let mut shared = Shared::default();
        shared.outlive_close(true).unwrap();
        shared.question_drawn((true, false));
        assert!(shared.question_refuses(&held('y', 0), || true), "pressed before the paint, repeated after");
        assert!(!shared.question_refuses(&held('g', romacs_display_protocol::TransportModifierBit::Ctrl.mask()), || true));
        assert!(!shared.question_refuses(&held('y', 0), || false), "answered or cancelled");
        assert!(!shared.question_refuses(&held('y', 0), || true), "another command's question");
    }

    /// Whoever saw the close, not only the loop's start: a command queued
    /// behind it may wait for input before the pass ends.
    #[test]
    fn a_close_that_leaves_no_window_finishes_the_launch_before_another_command() {
        let (settled, ready) = (Rc::new(RefCell::new(0)), Rc::new(RefCell::new(0)));
        let (settle, reply) = (settled.clone(), ready.clone());
        let host = Rc::new(RefCell::new(Shared {
            server: Some(ServerWindow { state: ServerState::Hidden, size: (640, 480), title: String::new() }),
            launch: Some(Launch { focus: Box::new(|| None), reply: Box::new(move |_| { *reply.borrow_mut() += 1; Ok(()) }) }),
            after_paint: Some(Box::new(move || *settle.borrow_mut() += 1)),
            ..Shared::default()
        }));
        let mut vm = Vm::new();
        vm.install_lisp_prelude().unwrap();
        vm.eval_source("(defun romacs-server-window-closed () nil)").unwrap();
        let (mut live, mut width, mut height) = (Presentation::default(), 640, 480);
        assert!(!crate::close_window(&mut vm, &host, crate::Lent { live: &mut live, width: &mut width, height: &mut height }).unwrap());
        assert_eq!((*settled.borrow(), *ready.borrow()), (1, 1));
    }

    /// The first paint after the close shows the question: one without it
    /// would count as the question's, and an unseen `y` as its answer. A `y`
    /// Lisp had already read, for a server too, answers nothing either.
    #[test]
    fn a_close_puts_its_question_in_the_next_paint() {
        for server in [false, true] { close_asks(server); }
    }

    fn close_asks(server: bool) {
        let mut vm = crate::test_world::editor((640, 480, 20, 10), "close-question");
        vm.set_echo_area_host(true);
        vm.eval_source(r#"(setq buffer-file-name "/nonexistent/close" unread-command-events (list ?y))
            (insert "unsaved")
            (defun romacs-server-window-closed () (romacs-gui-quit) romacs-gui-quit-requested)"#).unwrap();
        let server = server.then(|| ServerWindow { state: ServerState::Hidden, size: (640, 480), title: String::new() });
        let host = Rc::new(RefCell::new(Shared { server, ..Shared::default() }));
        let (mut live, mut width, mut height) = (Presentation::default(), 640, 480);
        assert!(!crate::close_window(&mut vm, &host, crate::Lent { live: &mut live, width: &mut width, height: &mut height }).unwrap());
        assert!(matches!(host.borrow().question, Some(Question::Asked(_))));
        assert!(crate::echo::text(&mut vm).unwrap().starts_with("Modified file buffers exist;"));
        assert!(!vm.unread_pending());
    }

    struct Reader(Rc<RefCell<Shared>>);

    impl HostInput for Reader {
        fn input_pending(&mut self) -> bool { true }
        fn redisplay(&mut self, _: HostFrame<'_>) -> Result<Vec<WindowEnd>, String> { Ok(Vec::new()) }
        fn next_event(&mut self, _: Option<Duration>) -> Result<HostEvent, String> {
            next_event(&self.0, &never(), None, &never(), Some(Duration::ZERO), &[])
        }
        fn close_stops_turn(&mut self) -> bool { self.0.borrow_mut().close_stops_turn() }
        fn event_frame(&mut self) -> Option<u64> { self.0.borrow().event_frame }
    }

    #[test]
    fn caught_launch_close_leaves_init_running_and_one_ordered_close() {
        let mut vm = Vm::new();
        vm.install_lisp_prelude().unwrap();
        vm.set_frame_geometry(640, 480, 20, 10).unwrap();
        let server = ServerWindow { state: ServerState::Starting { frame: true }, size: (640, 480), title: String::new() };
        let mut host = Shared { server: Some(server), ..Shared::default() };
        host.enqueue(InputEvent::WindowClose { emacs_frame_id: 1 });
        host.enqueue(InputEvent::WindowFocus { emacs_frame_id: 1, focused: false });
        let host = Rc::new(RefCell::new(host));
        vm.set_host_input(Some(Box::new(Reader(host.clone()))));
        let result = vm.eval_source("(let ((caught 0) (n 20000))
            (condition-case nil (read-event) (quit (setq caught 1)))
            (condition-case nil (read-event) (quit (setq caught (1+ caught))))
            (while (> n 0) (setq n (1- n))) caught)").unwrap();
        assert_eq!(result.display().unwrap(), "2");
        let mut host = host.borrow_mut();
        host.begin_window(ServerState::Shown);
        assert!(matches!(host.pending.pop_front(), Some(InputEvent::WindowClose { emacs_frame_id: 1 })));
        assert!(matches!(host.pending.pop_front(), Some(InputEvent::WindowFocus { focused: false, .. })));
        assert!(host.pending.is_empty());
    }
}
