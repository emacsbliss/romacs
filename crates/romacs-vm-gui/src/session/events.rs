//! One pass resumes ready commands, takes the input already present, and
//! yields to redisplay. Only an immediate prompt loan skips input.
use super::CommandLoop;
use crate::{close_window, command_input, echo, exit, latency, leave_evaluator_busy,
            native, native_admission, prompt, queue, reply, report_command, roots, run_non_command,
            run_surface_event, service_native, shutdown_editor, tab_bar_click, terminate, timers,
            tracing, tracked};
use romacs_core::TurnId;
use romacs_display_protocol::frame_time::EventTime;
use romacs_display_runtime::thread_comm::InputEvent;
use romacs_vm::{CommandEvent, CommandOutcome, Vm};
use romacs_vm_gui::presentation::{self, PassInput};
use serde_json::json;
use std::time::Instant;

enum Batch {
    Parked,
    Yield(usize),
    End(exit::Exit),
}

enum Dispatch {
    Start(Option<CommandEvent>),
    Suffix(TurnId),
}

fn window_closed() -> exit::Exit { exit::Exit::new("window-close", "", 0) }
fn gui_quit() -> exit::Exit { exit::Exit::new("gui-quit", "", 0) }

impl Drop for CommandLoop<'_> {
    fn drop(&mut self) {
        self.session.host.borrow_mut().release_input();
    }
}

impl CommandLoop<'_> {
    /// With `launch_closed` the launch window is gone and Lisp has still to
    /// answer its close.
    pub(super) fn run(mut self, vm: &mut Vm, launch_closed: bool) -> Result<exit::Exit, String> {
        if launch_closed && close_window(vm, self.session.host, self.view.lend())? {
            return shutdown_editor(vm, self.session.sender, window_closed());
        }
        let live = self.session.options.live;
        let requests = (!live).then(super::transport::requests);
        let end = loop {
            if live && let Some(end) = self.resume(vm)? { break end; }
            let remaining = match self.batch(vm)? {
                Batch::Parked => continue,
                Batch::Yield(remaining) => remaining,
                Batch::End(end) => break end,
            };
            if let Some(requests) = &requests {
                if !self.handle_request(vm, requests)? { break exit::Exit::new("stdin-closed", "", 0); }
            } else if let Some(end) = self.after_batch(vm, remaining)? {
                return Ok(end);
            }
        };
        shutdown_editor(vm, self.session.sender, end)
    }

    fn resume(&mut self, vm: &mut Vm) -> Result<Option<exit::Exit>, String> {
        let host = self.session.host;
        let sender = self.session.sender;
        terminate(vm, host, self.view.lend())?;
        if let Some(end) = self.debug_event(vm)? { return Ok(Some(end)); }
        // Background callbacks are Lisp the loop runs, and may prompt.
        let lent = self.view.lend();
        let (native, closed) = lent.run(host, |_| service_native(vm));
        let native = native?;
        if native.ran { sender.evaluator_idle(); }
        if native.shown || native.ran { self.trigger.after_lisp(vm, native.shown, &mut self.view.presentation, &self.previous, sender, host)?; }
        if closed && close_window(vm, host, self.view.lend())? {
            return Ok(Some(window_closed()));
        }
        // Check the channel too. A quit behind the key that ended the
        // idle wait takes priority over an I/O result ready in this pass.
        let reader = vm.parked_prompt();
        if reader.is_some() && let Some((_, root)) = vm.blocked_prompt() {
            let mut shared = host.borrow_mut();
            shared.reserve_prompt(root);
            prompt::take_arrivals(&mut shared, sender.input(), Some(sender.input_cutoff()));
            shared.prompt_quits(|id| vm.quit_prompt_wait(id));
        }
        // Parked commands whose waits ended, or a C-g in their buffers quit.
        for (id, woke) in self.waits.take_turns(vm, Instant::now()) {
            if reader == Some(id) {
                host.borrow_mut().resume_prompt(vm.parked_prefixes().map(|(_, root)| root));
            }
            let lent = self.view.lend();
            let (outcome, closed) = lent.run(host, |live| live.resume_command_turn(vm, id, woke, &mut self.waits));
            if reader == Some(id) { host.borrow_mut().release_input(); }
            leave_evaluator_busy(vm, sender);
            match outcome {
                Ok(Some(outcome)) => report_command(outcome, self.session.last_presentation())?,
                Ok(None) => {}
                // A timer's that slept, perhaps beside a prompt.
                Err(error) => echo::say(vm, &error)?,
            }
            self.trigger.after_lisp(vm, true, &mut self.view.presentation, &self.previous, sender, host)?;
            if closed && close_window(vm, host, self.view.lend())? {
                return Ok(Some(window_closed()));
            }
            if vm.variable_non_nil("romacs-gui-quit-requested") == Some(true) {
                return Ok(Some(gui_quit()));
            }
        }
        Ok(None)
    }

    fn batch(&mut self, vm: &mut Vm) -> Result<Batch, String> {
        let host = self.session.host;
        let sender = self.session.sender;
        let live = self.session.options.live;
        // Limit this pass to input already here, including keys taken by reads.
        romacs_vm_gui::watchdog::input_taken();
        self.finger.release(&mut queue(host), live && self.view.presentation.due());
        prompt::take_arrivals(&mut host.borrow_mut(), sender.input(), Some(sender.input_cutoff()));
        if vm.parked_prompt().is_none() { host.borrow_mut().asks(None); }
        let mut unread_budget = presentation::UNREAD_PER_PASS;
        let began = Instant::now();
        loop {
            if vm.parked_prompt().is_some() {
                let Some((_, root)) = vm.blocked_prompt() else { return Ok(Batch::Parked) };
                let mut shared = host.borrow_mut();
                shared.reserve_prompt(root);
                if shared.prompt_quits(|id| vm.quit_prompt_wait(id)) { return Ok(Batch::Parked); }
            }
            self.finger.hold(&mut queue(host), live && self.view.presentation.due());
            // Drop the queue borrow before Lisp or a nested read can use it.
            let input = presentation::next_pass_input(vm, live, &mut queue(host), &mut unread_budget);
            let end = match input {
                PassInput::Unread => {
                    vm.timer_stop_idle();
                    self.command(vm, Dispatch::Start(None), None, Instant::now())?
                }
                PassInput::Host(mut event) => {
                    self.finger.taken(&mut event);
                    self.event(vm, event)?
                }
                PassInput::Yield => return Ok(Batch::Yield(unread_budget)),
            };
            if let Some(end) = end { return Ok(Batch::End(end)); }
            if live && presentation::pass_spent(began.elapsed(), &queue(host)) { return Ok(Batch::Yield(0)); }
        }
    }

    fn handle_close(&mut self, vm: &mut Vm, event: InputEvent, root: u64) -> Result<Option<exit::Exit>, String> {
        let host = self.session.host;
        if self.session.options.live && root != 0 {
            let Some(closed) = run_non_command(vm, host, self.view.lend(), self.session.sender, |vm| {
                roots::close(vm, root)
            })? else {
                return Ok(Some(window_closed()));
            };
            match closed {
                Ok(true) => { self.view.presentation.changed(); return Ok(None); }
                Ok(false) => {}
                Err(error) => { echo::show(vm, &error)?; self.view.presentation.changed(); return Ok(None); }
            }
        }
        // A server's closed window may report its end twice.
        if !host.borrow().window_shown() { return Ok(None); }
        // A question asked now would be hidden by the prompt. End its wait as
        // a C-g does: it then reads the close, unwinds, and the question comes.
        if vm.blocked_prompt().is_some_and(|(_, prompt)| vm.quit_prompt_wait(prompt)) {
            host.borrow_mut().hold_close(event);
            return Ok(None);
        }
        if !self.session.options.live || close_window(vm, host, self.view.lend())? {
            return Ok(Some(window_closed()));
        }
        Ok(None)
    }

    fn run_hook(
        &mut self,
        vm: &mut Vm,
        run: impl FnOnce(&mut Vm, &super::Session<'_>) -> Result<(), String>,
    ) -> Result<Option<exit::Exit>, String> {
        let session = &self.session;
        let Some(result) = run_non_command(vm, session.host, self.view.lend(), session.sender, |vm| run(vm, session))? else {
            return Ok(Some(window_closed()));
        };
        if let Err(error) = result { echo::show(vm, &error)?; }
        self.view.presentation.changed();
        Ok(None)
    }

    fn event(&mut self, vm: &mut Vm, event: InputEvent) -> Result<Option<exit::Exit>, String> {
        let host = self.session.host;
        let live = self.session.options.live;
        let root = native::event_root(&event).filter(|id| *id != 0).unwrap_or_else(|| vm.selected_root_id());
        if live && root != vm.selected_root_id() && vm.root_size(root).is_none()
            && native::released(&event).is_none() { return Ok(None); }
        if prompt::closes(&event) {
            return self.handle_close(vm, event, root);
        }
        if live && host.borrow_mut().question_refuses(&event, || vm.variable_non_nil("romacs-gui-pending") == Some(true)) { return Ok(None); }
        let (event, key, delivery, ingress) = native_admission(event);
        // read_char's timer_stop_idle: Emacs is idle until a key arrives.
        if live && (key.is_some() || timers::ends_idle(&event, Some(&self.previous.frame.snapshot))) { vm.timer_stop_idle(); }
        let command_start = Instant::now();
        if live && roots::handles_window_event(&event) {
            return self.run_hook(vm, |vm, session| roots::window_event(vm, host, &session.engine, &event, root));
        }
        // A click on the tab bar runs its binding there and then; a
        // window's press, a pane header's among them, ends in its release.
        let held = host.borrow().held;
        let click = if live && !held.released_by(&event) { tab_bar_click(host.borrow().roots.shown(root, &self.previous), &event) } else { None };
        if let Some(click) = click {
            return self.run_hook(vm, |vm, _| { vm.select_root(root)?; vm.eval_source(&click).map(drop) });
        }
        // A surface's special event (`prompt::surface_special`) runs its binding, then the
        // frame repaints. Its callbacks may read input: the keys queued ahead.
        if live && prompt::surface_special(&event) {
            let lent = self.view.lend();
            if run_surface_event(vm, host, lent, &event, (self.session.sender, &mut self.trigger, &self.previous))? {
                return Ok(Some(window_closed()));
            }
            return Ok(None);
        }
        let prefix = if self.waits.is_empty() { None } else {
            vm.parked_prefixes().find_map(|(id, own)| (own == root).then_some(id))
        };
        if live && prefix.is_none() && root == vm.selected_root_id() && terminal_key(vm, key.as_ref(), ingress)? { return Ok(None); }
        // The Lisp command loop reads the key itself, from the host keyboard's queue.
        let (raw, key) = command_input(event, key, live, &host.borrow().roots.shown(root, &self.previous).frame.snapshot, held);
        let Some(key) = key else { return Ok(None) };
        if raw.as_ref().is_some_and(native::motion) && vm.variable_non_nil("track-mouse") != Some(true) { return Ok(None); }
        if let Some(raw) = raw { queue(host).push_front(tracked(raw, delivery)); }
        let dispatch = prefix.map_or(Dispatch::Start(Some(key)), Dispatch::Suffix);
        self.command(vm, dispatch, ingress, command_start)
    }

    fn command(&mut self, vm: &mut Vm, dispatch: Dispatch, received: Option<EventTime>,
               command_start: Instant) -> Result<Option<exit::Exit>, String> {
        let host = self.session.host;
        let sender = self.session.sender;
        let live = self.session.options.live;
        self.trigger.command();
        let outcome = if live {
            let lent = self.view.lend();
            let (outcome, closed) = lent.run(host, |live| match dispatch {
                Dispatch::Suffix(id) => live.resume_command_turn(vm, id, self.waits.take_prefix(id), &mut self.waits),
                Dispatch::Start(first) => live.host_command_turn(vm, first.as_ref(), &mut self.waits),
            });
            leave_evaluator_busy(vm, sender);
            if closed && close_window(vm, host, self.view.lend())? {
                return Ok(Some(window_closed()));
            }
            outcome
        } else {
            // No host keyboard here: each key is one complete
            // sequence, whose read ends at once past it.
            vm.eval_source("(set-buffer (window-buffer (selected-window)))")?;
            let Dispatch::Start(Some(key)) = dispatch else { unreachable!("a host key") };
            vm.command_event(key).map(Some)
        };
        if live && vm.variable_non_nil("romacs-gui-quit-requested") == Some(true) {
            return Ok(Some(gui_quit()));
        }
        let command_ns = command_start.elapsed().as_nanos();
        if !live { self.paint_key(vm, received, command_start, command_ns)?; }
        let diagnostic_start = tracing().then(Instant::now);
        let reply_ns = self.report(outcome, diagnostic_start)?;
        if live && let (Some(trace), Some(ingress), Some(start)) = (&mut host.borrow_mut().trace, received, diagnostic_start) {
            let ready = Instant::now();
            trace.delivered(ingress, latency::Stages { start: command_start, ready, command_ns,
                diagnostic_ns: ready.duration_since(start).as_nanos() - reply_ns, reply_ns });
        }
        Ok(None)
    }

    fn report(&self, outcome: Result<Option<CommandOutcome>, String>, diagnostic_start: Option<Instant>) -> Result<u128, String> {
        let reply_start = diagnostic_start.map(|_| Instant::now());
        match outcome {
            Ok(Some(outcome)) => report_command(outcome, self.session.last_presentation())?,
            Ok(None) => return Ok(0),
            Err(error) => reply(&json!({"native_error":error,"presentation":self.session.last_presentation()}))?,
        }
        Ok(reply_start.map_or(0, |start| start.elapsed().as_nanos()))
    }
}

/// KEY, which the command loop would only send to the selected terminal, can
/// bypass the command loop once the keymaps have decided.
fn terminal_key(vm: &mut Vm, key: Option<&CommandEvent>, ingress: Option<EventTime>) -> Result<bool, String> {
    let Some(key) = key else { return Ok(false) };
    let fast_start = Instant::now();
    let fast = vm.terminal_passthrough_key(key);
    if tracing() {
        crate::diagnostic_line(&json!({"diagnostic":"terminal-passthrough","taken":fast == Ok(true),"ns":fast_start.elapsed().as_nanos()}));
    }
    match fast {
        Ok(true) => {
            if let Some(ingress) = ingress { romacs_vm_gui::watchdog::key_taken(ingress); }
            return Ok(true);
        }
        Ok(false) => {}
        Err(error) => echo::show(vm, &error)?,
    }
    Ok(false)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{cell::RefCell, rc::Rc};

    #[test]
    fn a_cancelled_window_hook_returns_to_the_loop_with_the_next_event_intact() {
        let mut vm = Vm::new();
        vm.install_lisp_prelude().unwrap();
        vm.set_frame_geometry(800, 400, 20, 10).unwrap();
        vm.eval_source(
            r#"(progn (current-global-map)
                      (defun handle-focus-in (_event) (interactive "e") (signal 'quit nil))
                      (defun handle-focus-out (_event) (interactive "e") (setq lost-focus t)))"#,
        ).unwrap();
        let host = Rc::new(RefCell::new(prompt::Shared::default()));
        let engine = RefCell::new(romacs_layout::LayoutEngine::new().unwrap());
        let root = vm.selected_root_id();
        queue(&host).extend([true, false].map(|focused| InputEvent::WindowFocus { focused, emacs_frame_id: root }));
        let next = |vm: &mut Vm| {
            let event = queue(&host).pop_front().unwrap();
            roots::window_event(vm, &host, &engine, &event, root)
        };
        let error = next(&mut vm).unwrap_err();
        assert!(error.to_lowercase().contains("quit"), "{error}");
        next(&mut vm).unwrap();
        assert_eq!(vm.variable_non_nil("lost-focus"), Some(true));
    }
}
