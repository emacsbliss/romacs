//! Only a launch window gates user Lisp. Later server windows open asynchronously.
use crate::{InputEvent, Opening, host_wait, prompt};
use crossbeam_channel::{Receiver, TryRecvError};
use std::time::{Duration, Instant};

pub(super) enum Window {
    Opening(Opening),
    Ready,
    /// A server lost its launch window. Lisp still answers the close, before
    /// any other input.
    Closed,
    Unavailable,
    /// Windowless, or handed over to the command loop.
    Session,
}

impl Window {
    /// A bootstrap error can reach the failure screen before the usual wait.
    /// Once the reply is taken neither path can wait again.
    pub fn ready(&mut self, host: &mut prompt::Shared, input: &Receiver<InputEvent>,
                 native: &Receiver<()>) -> Result<bool, String> {
        let Self::Opening(reply) = self else { return Ok(matches!(self, Self::Ready)); };
        let result = wait(reply, host, input, native, Instant::now() + Duration::from_secs(30));
        *self = Self::Unavailable;
        *self = result?;
        Ok(matches!(self, Self::Ready))
    }
}

pub(super) fn closes_launch(event: &InputEvent) -> bool {
    prompt::closes(event) && crate::native::event_root(event) == Some(romacs_display_runtime::paint_host::INITIAL_FRAME)
}

// A server's Lisp policy answers the close after listen. An application
// quit, or a standalone close, ends startup.
fn stop(event: &InputEvent, server: bool, closed: &mut bool) -> bool {
    if prompt::application_quit(event) { return true; }
    if !server { return prompt::closes(event); }
    *closed |= closes_launch(event);
    false
}

fn receive(event: InputEvent, host: &mut prompt::Shared, closed: &mut bool) -> bool {
    if stop(&event, host.server.is_some(), closed) { return true; }
    host.enqueue(event);
    false
}

// finish_startup can fill the bounded input channel before settle_ready
// answers. Keep its events for the first reader, without dispatching Lisp.
fn wait(reply: &Opening, host: &mut prompt::Shared, input: &Receiver<InputEvent>,
        native: &Receiver<()>, deadline: Instant) -> Result<Window, String> {
    let (mut retired, mut closed) = (false, host.closed);
    let server = host.server.is_some();
    // key_pending can drain the channel during bootstrap.
    if (!server && closed) || host.pending.iter().any(|event| stop(event, server, &mut closed)) {
        return Ok(Window::Unavailable);
    }
    loop {
        if crate::termination_pending() { return Ok(Window::Unavailable); }
        if Instant::now() >= deadline { return Err("launch surface timed out".into()); }
        let answer = (!retired).then(|| reply.try_recv());
        // The reply and input travel separately. A queued close behind
        // earlier input takes precedence over teardown or disconnection.
        for event in input.try_iter().take(input.len()) {
            if receive(event, host, &mut closed) { return Ok(Window::Unavailable); }
        }
        match answer {
            // The active window's close stays in order for a prompt or the loop.
            Some(Ok(Ok(()))) => return Ok(Window::Ready),
            Some(Ok(Err(error))) if error == romacs_display_runtime::paint_host::STARTUP_CLOSED => {
                if host.server.is_none() { return Ok(Window::Unavailable); }
                retired = true;
            }
            Some(Ok(Err(error))) => return Err(format!("launch surface: {error}")),
            Some(Err(TryRecvError::Disconnected)) => return Err("launch surface disconnected".into()),
            Some(Err(TryRecvError::Empty)) | None => {}
        }
        // Only the renderer can certify that driver work has stopped.
        if retired && closed {
            host.pending.retain(|event| !closes_launch(event));
            host.closed = true;
            return Ok(Window::Closed);
        }
        // A failed bootstrap may have no session waker installed.
        let left = deadline.saturating_duration_since(Instant::now());
        let wake = host_wait::wait(input, native, Some(left.min(crate::FAILED_SIGNAL_LOOK)), &[]);
        romacs_vm_gui::watchdog::resume_startup();
        match wake {
            host_wait::Wake::Input(event) => if receive(event, host, &mut closed) { return Ok(Window::Unavailable); },
            host_wait::Wake::Closed => return Err("launch surface input disconnected".into()),
            host_wait::Wake::Native | host_wait::Wake::Process | host_wait::Wake::Timeout => {}
        }
    }
}

#[cfg(test)]
mod tests;
