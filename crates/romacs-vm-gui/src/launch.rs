//! Only a launch window gates user Lisp. Later server windows open asynchronously.
use crate::{InputEvent, Opening, host_wait, prompt};
use crossbeam_channel::{Receiver, TryRecvError};
use std::time::{Duration, Instant};

pub(super) enum Window {
    Opening(Opening),
    Ready,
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
        *self = if matches!(result, Ok(true)) { Self::Ready } else { Self::Unavailable };
        result
    }
}

// finish_startup can fill the bounded input channel before settle_ready
// answers. Keep its events for the first reader, without dispatching Lisp.
fn wait(reply: &Opening, host: &mut prompt::Shared, input: &Receiver<InputEvent>,
        native: &Receiver<()>, deadline: Instant) -> Result<bool, String> {
    loop {
        if crate::termination_pending() { return Ok(false); }
        let left = deadline.saturating_duration_since(Instant::now());
        if left.is_zero() { return Err("launch surface timed out".into()); }
        match reply.try_recv() {
            Ok(Ok(())) => return Ok(true),
            Ok(Err(error)) if error == romacs_display_runtime::paint_host::STARTUP_CLOSED => return Ok(false),
            Ok(Err(error)) => return Err(format!("launch surface: {error}")),
            Err(TryRecvError::Disconnected) => return Err("launch surface disconnected".into()),
            Err(TryRecvError::Empty) => {}
        }
        // A failed bootstrap may have no session waker installed.
        match host_wait::wait(input, native, Some(left.min(crate::FAILED_SIGNAL_LOOK)), &[]) {
            host_wait::Wake::Input(event) if prompt::closes(&event) || prompt::application_quit(&event) => return Ok(false),
            host_wait::Wake::Input(event) => host.enqueue(event),
            host_wait::Wake::Closed => return Err("launch surface input disconnected".into()),
            host_wait::Wake::Native | host_wait::Wake::Process | host_wait::Wake::Timeout => {}
        }
    }
}

#[cfg(test)]
mod tests;
