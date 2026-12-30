//! What the mini-window hides, left out where its rows are counted
//! (`resize_mini_window`) as the elements it draws leave it out
//! (`handle_stop` and `overlay_string_list` in `display_elements.rs`).
use super::{Segment, Spliced};
use crate::{Result, Value, Vm, coordinates::CharOffset, forwarded::fault_text, prim::Leaf, properties::Key};
use std::ops::Range;

/// Buffer bytes the mini-window hides, adjacent stretches as one. `BY_OVERLAY`
/// says whether an overlay hides the first of them, ELLIPSIS whether they
/// show as one.
struct Hidden {
    bytes: Range<usize>,
    by_overlay: bool,
    ellipsis: bool,
}

impl Spliced {
    /// Its text and segments with ELLIPSIS or nothing for each of HIDDEN, in
    /// order, none of which a string is inside. What measures rows reads no
    /// face or cursor.
    fn without(&self, hidden: &[Hidden], ellipsis: &str) -> Self {
        let mut out = Self::default();
        let mut runs = hidden.iter().peekable();
        for s in &self.segments {
            let shown = &self.text[s.display..s.display + s.len];
            if s.string { out.push(shown, s.buffer, true); continue; }
            let mut at = s.buffer;
            while let Some(run) = runs.next_if(|run| run.bytes.start < s.buffer + s.len) {
                out.push(&shown[at - s.buffer..run.bytes.start - s.buffer], at, false);
                if run.ellipsis { out.push(ellipsis, run.bytes.end, true); }
                at = run.bytes.end;
            }
            out.push(&shown[at - s.buffer..], at, false);
        }
        out
    }
    fn push(&mut self, shown: &str, buffer: usize, string: bool) {
        if shown.is_empty() { return; }
        self.segments.push(Segment { display: self.text.len(), buffer, len: shown.len(), string });
        self.text.push_str(shown);
    }
}

impl Vm {
    /// BUFFER's TEXT as MINI's rows are counted: with its overlay strings, and
    /// without what MINI hides, as the elements it draws leave that out.
    pub(super) fn measured_text(&mut self, mini: Value, buffer: Value, text: &str) -> Result<Spliced> {
        // Text without elements of its own is drawn as its characters, those
        // an overlay hides among them (`window_text_in`).
        if self.char_property_absent(buffer, Key::INVISIBLE.symbol(), 0..text.len()) || !self.text_shows_elements(buffer, &(0..text.len())) {
            return self.splice_overlay_strings(mini, buffer, text);
        }
        // `buffer-invisibility-spec' is the buffer's own.
        self.with_window_buffer(mini, |vm, _| {
            let hidden = vm.hidden_stretches(mini, buffer)?;
            let strings = vm.overlay_strings_placed(mini, buffer, |vm, overlay, bytes, at| vm.string_beside(&hidden, overlay, &bytes, at))?;
            let ellipsis = Leaf::new(vm).ellipsis_text().map_err(fault_text)?;
            Ok(vm.splice_strings(strings, text)?.without(&hidden, &ellipsis))
        })
    }

    /// What MINI hides of BUFFER, the current buffer, in order. It steps
    /// where a property can change, never by character.
    fn hidden_stretches(&mut self, mini: Value, buffer: Value) -> Result<Vec<Hidden>> {
        let keys = self.deciding_keys(Key::INVISIBLE.symbol())?;
        let byte = |vm: &Self, pos| Ok::<_, String>(vm.shown_text(buffer)?.byte_of_char(CharOffset::from_position(pos).ok_or("index out of range")?)?.0);
        let b = self.shown_text(buffer)?;
        let mut at = b.accessible().start.0;
        let mut pos = b.char_of_byte(b.accessible().start)?.position();
        let end = b.char_of_byte(b.accessible().end)?.position();
        let mut hidden = vec![];
        while pos < end {
            self.native_poll_text()?;
            let (value, overlay) = self.char_property_at_byte(buffer, at, Key::INVISIBLE.symbol(), Some(mini))?;
            let kind = Leaf::new(self).invisible_kind(value).map_err(fault_text)?;
            let start = at;
            if kind == 0 {
                pos = self.next_keys_change(buffer, (pos, end), &keys)?;
                at = byte(self, pos)?;
                continue;
            }
            let (next, ellipsis) = Leaf::new(self).skip_hidden(buffer, mini, (pos, end), kind == 2).map_err(fault_text)?;
            (pos, at) = (next, byte(self, next)?);
            hidden.push(Hidden { bytes: start..at, by_overlay: overlay != Value::NIL, ellipsis });
        }
        Ok(hidden)
    }

    /// Where OVERLAY's string at AT, an end of its BYTES, shows beside HIDDEN,
    /// or None inside a stretch. At a stretch's start it shows where text
    /// hides that; an invisible overlay shows both strings at its end.
    fn string_beside(&mut self, hidden: &[Hidden], overlay: Value, bytes: &Range<usize>, at: usize) -> Result<Option<usize>> {
        let next = hidden.partition_point(|run| run.bytes.end <= at);
        let Some(run) = hidden.get(next).filter(|run| run.bytes.start <= at) else { return Ok(Some(at)) };
        if at == bytes.start && bytes.end == run.bytes.end {
            let value = self.overlay_property(overlay, Key::INVISIBLE.symbol())?;
            if Leaf::new(self).invisible_kind(value).map_err(fault_text)? != 0 { return Ok(Some(bytes.end)); }
        }
        Ok((at == run.bytes.start && !run.by_overlay).then_some(at))
    }
}
