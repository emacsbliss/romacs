use super::{InputEvent, ServerState, Shared};

impl Shared {
    /// Finish a launch between commands. A server that closed its launch
    /// window runs on as a windowless one, even if a later Show fails. A
    /// prompt only reports focus, as its close hook may still Show.
    pub fn finish_launch(&mut self, input: &crossbeam_channel::Receiver<InputEvent>) -> Result<(), String> {
        if !self.server.as_ref().is_some_and(|s| matches!(s.state, ServerState::Hidden)) { return self.report_ready(input); }
        self.first_paint();
        if let Some(launch) = self.launch.take() { (launch.reply)(self.presentation)?; }
        Ok(())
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
    use crate::prompt::{ServerWindow, next_event};
    use crossbeam_channel::never;
    use romacs_vm::{HostEvent, HostFrame, HostInput, Vm, WindowEnd};
    use std::{cell::RefCell, rc::Rc, time::Duration};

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
