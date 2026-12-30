//! PTY byte ordering. VTE recognizes mode 2026, but the tap must replay
//! synchronized bytes so every sideband operation sees its own cursor.

use std::time::{Duration, Instant};

use alacritty_terminal::event::{Event, EventListener};
use alacritty_terminal::event_loop::PtyTap;
use alacritty_terminal::term::{Term, TermMode};
use alacritty_terminal::grid::Dimensions;
use alacritty_terminal::vte::ansi::{Handler, Processor};

use super::geometry::{Fit, Mode};
use super::images::{Images, Showing, View};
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
    /// The terminal's resets that the images know of.
    resets: u64,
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
            resets: 0,
        }
    }

    fn clears(&mut self, term: &mut Term<U>) {
        if self.resets != term.resets() {
            self.resets = term.resets();
            lock(&self.shared).images.reset();
        }
        if let Some(rows) = term.take_image_clears() {
            let mut side = lock(&self.shared);
            for (index, cleared) in rows.into_iter().enumerate() {
                side.images.clear(index == 1, cleared);
            }
            term.track_image_clears(side.images.newest_rows());
        }
    }

    fn graphics(&mut self, term: &mut Term<U>, command: &[u8], allow_prune: &mut [bool; 2]) -> Option<String> {
        self.clears(term);
        let alternate = term.mode().contains(TermMode::ALT_SCREEN);
        let mut side = lock(&self.shared);
        let view = view_of(term, side.cell);
        let outcome = side.images.execute(command, view, Instant::now(), &mut allow_prune[usize::from(alternate)]);
        if let Some(showing) = outcome.showing {
            lay_out(term, &mut side.images, &showing);
            let view = view_of(term, side.cell);
            side.images.settle(&showing, &view, &mut allow_prune[usize::from(alternate)]);
        }
        term.track_image_clears(side.images.newest_rows());
        outcome.reply
    }

    fn advance(&mut self, parser: &mut Processor, term: &mut Term<U>, bytes: &[u8]) {
        parser.advance(term, bytes);
        if let Some(until) = parser.sync_timeout().sync_timeout() {
            parser.stop_sync(term);
            self.until = Some(until);
        }
    }

    fn segment<'a>(
        &mut self,
        parser: &mut Processor,
        term: &mut Term<U>,
        bytes: &'a [u8],
        allow_prune: &mut [bool; 2],
    ) -> &'a [u8] {
        let Some((end, sequence)) = self.scanner.next(bytes) else {
            self.advance(parser, term, bytes);
            return &[];
        };
        self.advance(parser, term, &bytes[..end]);
        match sequence {
            Sequence::SetMode => {}
            Sequence::Osc(payload) => {
                if let Some(osc) = self.decoder.decode(&payload) {
                    let at = matches!(osc, Osc::Mark(_)).then(|| cursor(term)).flatten();
                    lock(&self.shared).apply(osc, self.token.as_deref(), at);
                }
            }
            Sequence::Graphics(payload) => {
                if let Some(reply) = self.graphics(term, &payload, allow_prune) {
                    self.listener.send_event(Event::PtyWrite(reply));
                }
            }
            Sequence::CellSize => {
                self.listener.send_event(Event::TextAreaSizeRequest(std::sync::Arc::new(|size| {
                    format!("\x1b[6;{};{}t", size.cell_height, size.cell_width)
                })));
            }
        }
        &bytes[end..]
    }

    fn replay(&mut self, parser: &mut Processor, term: &mut Term<U>, allow_prune: &mut [bool; 2]) {
        self.until = None;
        let mut bytes = std::mem::take(&mut self.held);
        let mut rest = bytes.as_slice();
        while !rest.is_empty() {
            rest = self.segment(parser, term, rest, allow_prune);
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

fn view_of<U: EventListener>(term: &Term<U>, cell: [u32; 2]) -> View<'_> {
    let alternate = term.mode().contains(TermMode::ALT_SCREEN);
    View {
        grid: term.grid(),
        other: term.grid_for(!alternate),
        alternate,
        epoch: (term.screen_gen(), term.resets()),
        cell,
        wraps: term.wraps_next(),
    }
}

/// Put SHOWING on the grid, moving the terminal under it as text would.
fn lay_out<U: EventListener>(term: &mut Term<U>, images: &mut Images, showing: &Showing) {
    let row_at_cursor = |term: &Term<U>, below: u32| {
        let line = term.grid().cursor.point.line + below as usize;
        term.grid()[line].row_stamp().0
    };
    if showing.mode == Mode::Virtual {
        return;
    }
    let Fit { columns, rows, first_row, shown_rows, .. } = showing.fit;
    let recorded = first_row..first_row + shown_rows;
    if showing.still {
        for row in recorded {
            images.cover(showing, row, row_at_cursor(term, row));
        }
        return;
    }
    term.wrap_next();
    for row in 0..rows {
        let id = row_at_cursor(term, 0);
        if recorded.contains(&row) {
            images.cover(showing, row, id);
        }
        if row + 1 < rows {
            term.linefeed();
            // Below a scroll region the last line neither moves nor scrolls.
            if row_at_cursor(term, 0) == id {
                break;
            }
        }
    }
    let after = showing.column + columns as usize;
    term.set_cursor_column(if after < term.columns() { after } else { 0 });
    if after >= term.columns() {
        term.linefeed();
    }
}

impl<U: EventListener + Send> PtyTap<U> for Tap<U> {
    fn parse(&mut self, parser: &mut Processor, term: &mut Term<U>, mut bytes: &[u8]) {
        let mut allow_prune = [true; 2];
        while !bytes.is_empty() {
            if self.until.is_some() {
                let Some(end) = self.hold(bytes) else { break };
                self.replay(parser, term, &mut allow_prune);
                bytes = &bytes[end..];
            } else {
                bytes = self.segment(parser, term, bytes, &mut allow_prune);
            }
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
            let mut allow_prune = [true; 2];
            self.replay(parser, term, &mut allow_prune);
            self.clears(term);
        }
        lock(&self.shared).images.expire(now, exiting);
    }
}

#[cfg(test)]
#[path = "image_tests.rs"]
mod tests;
