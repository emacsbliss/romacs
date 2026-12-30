//! PTY byte ordering. VTE recognizes mode 2026, but the tap must replay
//! synchronized bytes so every sideband operation sees its own cursor.

use std::time::{Duration, Instant};

use alacritty_terminal::event::{Event, EventListener};
use alacritty_terminal::event_loop::PtyTap;
use alacritty_terminal::term::{Term, TermMode};
use alacritty_terminal::vte::ansi::Processor;

use super::osc::{Decoder, Osc, Scanner, Sequence};
use super::sideband::{Shared, cursor, lock};

const MAX_HELD: usize = 2 << 20;
const EXTEND: Duration = Duration::from_millis(150);

pub(super) struct Tap<U> {
    scanner: Scanner,
    decoder: Decoder,
    token: Option<String>,
    shared: Shared,
    listener: U,
    held: Vec<u8>,
    until: Option<Instant>,
}

impl<U: EventListener> Tap<U> {
    pub(super) fn new(token: Option<String>, shared: Shared, listener: U) -> Self {
        Self {
            scanner: Scanner::default(),
            decoder: Decoder::default(),
            token,
            shared,
            listener,
            held: Vec::new(),
            until: None,
        }
    }

    fn clears(&self, term: &mut Term<U>) {
        if let Some(rows) = term.take_image_clears() {
            let mut side = lock(&self.shared);
            for (index, cleared) in rows.into_iter().enumerate() {
                side.images.clear(index == 1, cleared);
            }
            term.track_image_clears(side.images.newest_rows());
        }
    }

    fn dispatch(&mut self, term: &mut Term<U>, sequence: Sequence) {
        match sequence {
            Sequence::Osc(payload) => {
                if let Some(osc) = self.decoder.decode(&payload) {
                    let at = matches!(osc, Osc::Mark(_)).then(|| cursor(term)).flatten();
                    lock(&self.shared).apply(osc, self.token.as_deref(), at);
                }
            }
            Sequence::Graphics(payload) => {
                self.clears(term);
                let alt = term.mode().contains(TermMode::ALT_SCREEN);
                let reply = {
                    let mut side = lock(&self.shared);
                    let reply = side.images.execute(&payload, term.grid(), alt, Instant::now());
                    term.track_image_clears(side.images.newest_rows());
                    reply
                };
                if let Some(reply) = reply {
                    self.listener.send_event(Event::PtyWrite(reply));
                }
            }
            Sequence::CellSize => {
                self.listener.send_event(Event::TextAreaSizeRequest(std::sync::Arc::new(|size| {
                    format!("\x1b[6;{};{}t", size.cell_height, size.cell_width)
                })));
            }
        }
    }

    fn segment(&mut self, parser: &mut Processor, term: &mut Term<U>, mut bytes: &[u8]) {
        while let Some((end, sequence)) = self.scanner.next(bytes) {
            parser.advance(term, &bytes[..end]);
            bytes = &bytes[end..];
            self.dispatch(term, sequence);
        }
        parser.advance(term, bytes);
        if let Some(until) = parser.sync_timeout().sync_timeout() {
            parser.stop_sync(term);
            self.until = Some(until);
        }
    }

    fn replay(&mut self, parser: &mut Processor, term: &mut Term<U>) {
        self.until = None;
        let mut bytes = std::mem::take(&mut self.held);
        for segment in bytes.split_inclusive(|&b| b == b'h') {
            self.segment(parser, term, segment);
        }
        self.until = None;
        bytes.clear();
        self.held = bytes;
    }

    fn hold(&mut self, bytes: &[u8]) -> Option<usize> {
        for (i, &byte) in bytes.iter().enumerate() {
            self.held.push(byte);
            if byte == b'h' && self.held.ends_with(b"\x1b[?2026h") {
                self.until = Some(Instant::now() + EXTEND);
            }
            if self.held.len() >= MAX_HELD || (byte == b'l' && self.held.ends_with(b"\x1b[?2026l")) {
                return Some(i + 1);
            }
        }
        None
    }
}

impl<U: EventListener + Send> PtyTap<U> for Tap<U> {
    fn parse(&mut self, parser: &mut Processor, term: &mut Term<U>, bytes: &[u8]) {
        // VTE can arm on a combined DECSET. Stop at every possible final.
        for mut segment in bytes.split_inclusive(|&b| b == b'h') {
            if self.until.is_some() {
                let Some(end) = self.hold(segment) else { continue };
                self.replay(parser, term);
                segment = &segment[end..];
            }
            self.segment(parser, term, segment);
        }
        self.clears(term);
    }

    fn deadline(&self) -> Option<Instant> {
        self.until.into_iter().chain(lock(&self.shared).images.deadline()).min()
    }

    fn held(&self) -> usize {
        self.held.len()
    }

    fn release(&mut self, parser: &mut Processor, term: &mut Term<U>, exiting: bool) {
        let now = Instant::now();
        if exiting || self.until.is_some_and(|until| now >= until) {
            self.replay(parser, term);
            self.clears(term);
        }
        lock(&self.shared).images.expire(now, exiting);
    }
}

#[cfg(test)]
#[path = "image_tests.rs"]
mod tests;
