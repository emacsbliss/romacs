//! The room a box keeps free around its text (`:pad`, `:gap`): what its plist
//! says, and whether text has any.
use super::{Key, MEMBERS, NESTED, Result, ShownText, Value, Vm};
use crate::known::Known;
use romacs_display_protocol::px;
use romacs_layout_input::Sides;
use std::cell::Cell;
use std::ops::Range;

/// The last two boxes a question found to keep no room. A box is on many runs
/// of its text, by itself and around the boxes in it: it is looked at once.
// CELL(Passing): On the stack of one question, asked under a shared borrow of the
// VM: no collection runs before it is gone.
pub(super) type Without = Cell<[Value; 2]>;

impl Vm {
    /// A tiled run has one column count, so its enclosing boxes apply
    /// throughout. Read the room at its first character, including a
    /// window overlay, without resolving paint faces or walking the run.
    pub(in crate::display) fn enclosing_sides(&mut self, window: Value, buffer: Value, at: usize) -> Result<Sides> {
        if self.boxless(buffer) || !self.boxes_keep_room(window, buffer)? { return Ok(Sides::default()); }
        let mut reader = self.block_reader(window, buffer)?;
        reader.part = super::Part::Room;
        let value = self.block_value(&reader, at)?;
        self.note_read(value);
        let levels: Vec<_> = self.block_specs(value).into_iter().filter_map(|spec| self.block_level(spec, None).look).collect();
        Ok(romacs_layout_input::Rooms::enclosing(&levels))
    }

    /// Whether boxes in BUFFER's text keep room in WINDOW: where rows have
    /// `line-spacing` too, so in no terminal, minibuffer or batch session.
    pub(super) fn boxes_keep_room(&self, window: Value, buffer: Value) -> Result<bool> {
        Ok(self.ui.window_system_open() && !self.window(window)?.mini && self.terminal_binding_for_buffer(buffer).is_none())
    }

    /// Whether some text or overlay of BUFFER has a box at all.
    pub(crate) fn holds_boxes(&self, buffer: Value) -> bool {
        let key = Key::ROMACS_BLOCK;
        let own = self.shown_text(buffer).is_ok_and(|text| text.store().props().has_prop_key(crate::store_val::store_key(key)));
        own || self.keys_overlay_mask(buffer, &[key]) != 0
    }

    /// Whether nothing in BUFFER can give its text a box, told from what the
    /// store sums up: every question of a text that is not plain asks.
    pub(super) fn boxless(&self, buffer: Value) -> bool {
        let keys = [Key::ROMACS_BLOCK, Key::CATEGORY];
        let mask = romacs_store::props::keys_mask(&keys.map(crate::store_val::store_key));
        let (aliases, defaults) = self.textget_variables_in(buffer);
        let named = self.annotation_aliases(aliases, Key::ROMACS_BLOCK.symbol()).is_ok_and(|mut names| names.next().is_none());
        named && defaults == Value::NIL && self.keys_overlay_mask(buffer, &keys) == 0
            && self.shown_text(buffer).is_ok_and(|text| text.store().props().summary_mask() & mask == 0)
    }

    /// Whether some box on the text SPANS of BUFFER may keep room in WINDOW.
    /// Asked for every question of a text with boxes, so it reads the values
    /// where they are, and looks at none for what hides it.
    pub(crate) fn keeps_room(&self, window: Value, buffer: Value, spans: &[Range<usize>]) -> Result<bool> {
        if !self.boxes_keep_room(window, buffer)? { return Ok(false); }
        let text = self.text(buffer)?;
        if !text.multibyte() { return Ok(self.holds_boxes(buffer)); }
        let key = Key::ROMACS_BLOCK.symbol();
        let without = Cell::new([Value::NIL; 2]);
        let deciding = self.deciding_keys(key)?;
        let mask = self.keys_overlay_mask(buffer, &deciding);
        if mask != 0 {
            for span in spans {
                let on = self.overlay_values_in(buffer, span.clone(), key, window, mask)?;
                if on.into_iter().any(|(value, _)| self.asks_room(value, &without)) { return Ok(true); }
            }
        }
        let runs = text.prop_store().props();
        let asks = |from: Key, value| {
            if from == Key::CATEGORY { self.annotation_base(&[(from, value)][..], key).is_some_and(|value| self.asks_room(value, &without)) } else { self.asks_room(value, &without) }
        };
        let asked = deciding.into_iter().any(|from| {
            let none = |prop: Option<&romacs_store::props::Prop<_>>| prop.is_none_or(|prop| !asks(from, self.store_pool.resolve(&prop.value)));
            spans.iter().any(|span| runs.prop_unlike_by(romacs_store::Dir::Forward, span.clone(), crate::store_val::store_key(from), none).is_some())
        });
        Ok(asked || self.asks_room(self.conses().find_plist_value(self.textget_variables_in(buffer).1, |name| name == key)?, &without))
    }

    /// Whether a box VALUE lists gives a `:pad` or a `:gap`, and does not
    /// move, as what does keeps neither. Nothing is copied: a question asks
    /// this of every box in its text, but WITHOUT those that it just found to
    /// keep none.
    pub(super) fn asks_room(&self, value: Value, without: &Without) -> bool {
        let [pad, gap] = [Known::KeyPad, Known::KeyGap].map(|name| Value::reference(self.known_captured(name) + 1, 7));
        let gives = |spec| {
            let [last, before] = without.get();
            if spec == last || spec == before { return false; }
            let mut plist = self.cons_pair_if(spec).map_or(Value::NIL, |(_, plist)| plist);
            for _ in 0..2 * MEMBERS.len() {
                let Some((name, rest)) = self.cons_pair_if(plist) else { break };
                let Some((value, rest)) = self.cons_pair_if(rest) else { break };
                if (name == pad || name == gap) && value != Value::NIL { return self.motion(spec).is_none(); }
                plist = rest;
            }
            without.set([spec, last]);
            false
        };
        match self.cons_pair_if(value) {
            Some((car, _)) if car == Key::ROMACS_BLOCK.symbol() => gives(value),
            Some(_) => self.list_prefix(value).take(NESTED).any(gives),
            None => false,
        }
    }

    /// VALUE as the pixels at a box's sides: `N`, `(H . V)` or `(LEFT TOP
    /// RIGHT BOTTOM)`.
    pub(in crate::display) fn block_sides(&self, value: Value) -> Option<Sides> {
        let size = |value| self.number_value(value).filter(|size| (0.0..=f64::from(u16::MAX)).contains(size)).and_then(|size| u16::try_from(px::truncate64(size)).ok());
        let sides = |[left, top, right, bottom]: [Value; 4]| Some(Sides { left: size(left)?, top: size(top)?, right: size(right)?, bottom: size(bottom)? });
        let Some((h, v)) = self.cons_pair_if(value) else { return sides([value; 4]) };
        if self.cons_pair_if(v).is_none() { return sides([h, v, h, v]); }
        sides(self.list_values(value).ok()?.try_into().ok()?)
    }
}

/// The spans of the buffer that SHOWN's text shows, less what a fold hides:
/// two that stand near each other as one.
pub(super) fn seen(shown: &ShownText) -> Vec<Range<usize>> {
    const NEAR: usize = 512;
    let Some(segments) = shown.segments.as_deref() else { return vec![shown.range.clone()] };
    let mut spans: Vec<Range<usize>> = vec![];
    for segment in segments {
        // A string is shown at the character it stands at.
        let end = (segment.buffer + if segment.string { 1 } else { segment.len }).min(shown.range.end);
        match spans.last_mut() {
            Some(last) if segment.buffer <= last.end + NEAR => last.end = last.end.max(end),
            _ => spans.push(segment.buffer..end),
        }
    }
    spans.retain(|span| !span.is_empty());
    spans
}
