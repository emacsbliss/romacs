//! What a window's close leaves in a session that goes on: a server with no
//! window, or a question whether to quit.
use super::{InputEvent, ServerState, Shared, discard::typed_at};
use romacs_display_protocol::frame_time::{EventTime, observe_platform_now};

/// The quit question a close asked. A key typed before it was on screen was
/// meant for something else and answers nothing.
#[derive(Clone, Copy, Debug)]
pub(crate) enum Question {
    /// On screen once a paint after this one is drawn.
    Asked(u64),
    Shown(EventTime),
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

    /// Whether EVENT is a key typed before the close's question was on
    /// screen. C-g ends the question whenever it was typed.
    pub(crate) fn precedes_question(&self, event: &InputEvent) -> bool {
        let early = match self.question {
            None => false,
            Some(Question::Asked(_)) => true,
            Some(Question::Shown(at)) => typed_at(event) < at,
        };
        early && matches!(crate::native::unwrap_ref(event), InputEvent::Key { .. }) && !crate::quit::is_quit_char(event)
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
    fn only_a_key_typed_once_the_question_is_drawn_answers_it() {
        let early = typed('y', observe_platform_now());
        let mut shared = Shared { presentation: 7, ..Shared::default() };
        assert!(!shared.precedes_question(&early));
        shared.outlive_close(true).unwrap();
        shared.question_drawn((true, true));
        assert!(shared.precedes_question(&typed('y', observe_platform_now())), "paint 7 is older than the question");
        shared.presentation = 8;
        shared.question_drawn((false, false));
        assert!(shared.precedes_question(&typed('y', observe_platform_now())), "paint 8 is not drawn yet");
        shared.question_drawn((true, true));
        assert!(shared.precedes_question(&early), "typed before, read after");
        assert!(!shared.precedes_question(&typed('y', observe_platform_now())));
        forget_window(&mut shared);
        assert!(shared.precedes_question(&typed('y', observe_platform_now())), "the next window has yet to draw it");
        assert!(!shared.precedes_question(&crate::quit::quit_key(1)));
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
