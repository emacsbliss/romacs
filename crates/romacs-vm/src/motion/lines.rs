//! Logical movement and line edges count visible source newlines.
//! A tiled display row contains several of these lines.
use super::{Known, Newlines, Result, Value, Vm};

impl Vm {
    /// Motion by LINES buffer lines from byte PT of BUFFER's accessible text.
    pub(crate) fn line_motion(&self, buffer: Value, pt: usize, lines: i64) -> Result<(usize, i64)> {
        // Only the newlines it crosses are read, never a count to ZV.
        let b = self.shown_text(buffer)?;
        let (begv, zv) = (b.accessible().start.0, b.accessible().end.0);
        let pt = pt.clamp(begv, zv);
        if lines > 0 {
            let wanted = crate::text::newline_count(lines);
            let found = b.newlines_after(pt, zv, wanted);
            return Ok(found.last.filter(|_| found.count == wanted).map_or((zv, found.lines()), |nl| (nl + 1, lines)));
        }
        let wanted = crate::text::newline_count(lines).saturating_add(1);
        let found = b.newlines_before(pt, begv, wanted);
        Ok(found.last.filter(|_| found.count == wanted).map_or((begv, -found.lines()), |nl| (nl + 1, lines)))
    }

    /// LINES buffer lines from byte PT of BUFFER as `line-move' counts
    /// them: with HIDE, a newline WINDOW hides ends no line
    /// (`line-move-ignore-invisible'). Where it stopped, a line start
    /// unless it ran out of lines going down, and the lines moved.
    pub(crate) fn visible_line_motion(&mut self, window: Value, buffer: Value, pt: usize, lines: i64, hide: bool) -> Result<(usize, i64)> {
        let (at, moved) = self.line_motion(buffer, pt, lines)?;
        let invisible = self.known_symbol(Known::Invisible);
        let clear = !hide || self.char_property_absent(buffer, invisible, pt.min(at).saturating_sub(1)..pt.max(at));
        if clear { return Ok((at, moved)); }
        let (begv, zv) = { let r = self.shown_text(buffer)?.accessible(); (r.start.0, r.end.0) };
        let (mut at, mut moved) = (pt, 0);
        while moved != lines {
            if lines > 0 {
                let Some(next) = self.next_source_line(window, buffer, at, zv)? else { at = zv; break };
                (at, moved) = (next, moved + 1);
            } else {
                at = self.source_line_start(window, buffer, at)?;
                if at <= begv { break; }
                (at, moved) = (self.source_line_start(window, buffer, at - 1)?, moved - 1);
            }
            self.native_poll_text()?;
        }
        Ok((at, moved))
    }

    /// The start of the line after the first newline past AT that WINDOW
    /// shows; none when every newline to ZV is hidden.
    pub(super) fn next_source_line(&mut self, window: Value, buffer: Value, mut at: usize, zv: usize) -> Result<Option<usize>> {
        while let Some(newline) = self.shown_text(buffer)?.newline_after(at, zv) {
            if !self.hides_at(window, buffer, newline)? { return Ok(Some(newline + 1)); }
            at = self.hidden_run_end(window, buffer, newline, zv)?;
            self.native_poll_text()?;
        }
        Ok(None)
    }

    pub(super) fn source_line_start(&mut self, window: Value, buffer: Value, at: usize) -> Result<usize> {
        let line_start = |vm: &Self, at: usize| -> Result<(usize, usize)> {
            let b = vm.shown_text(buffer)?;
            let begv = b.accessible().start.0;
            Ok((begv, crate::window::line_start(b, begv, at)))
        };
        let (begv, mut start) = line_start(self, at)?;
        while start > begv && self.hides_at(window, buffer, start - 1)? {
            let run = self.hidden_run_start(window, buffer, start - 1, begv)?;
            start = line_start(self, run)?.1;
            self.native_poll_text()?;
        }
        Ok(start)
    }
}
