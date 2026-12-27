//! A contiguous run of source lines becomes a sequence of display lines.
//! Only the published copy loses newlines, one byte for one byte. All
//! source ranks, including a seek from the end, come from the text store.
use super::{Result, ShownText, Value, Vm};
use crate::coordinates::{ByteOffset, CharOffset};
use crate::properties::Key;
use crate::store_val::store_key;
use crate::text::{Newlines, Text};
use romacs_layout_input::{Sides, Strip, StripShape};
use romacs_store::Dir::{Backward, Forward};
use std::ops::Range;

/// The last run in a window. Cache text positions only, reading the
/// tile plist, category properties and geometry afresh for each question.
#[derive(Clone, romacs_snapshot::Snapshot)]
pub(super) struct Source {
    bytes: Range<usize>,
    first: usize,
    category: Option<usize>,
    buffer: u64,
    shows: u64,
    modified: u64,
    bounds: Range<usize>,
}

struct Spec { min: u16, max: u16, gap: u16, pad: Sides, rows: u16 }

struct Run {
    source: Source,
    columns: u16,
    rows: u16,
    pad: Sides,
    gap: u16,
    lines: usize,
}

impl Run {
    fn end(&self, text: &Text, start: usize) -> usize {
        let n = usize::from(self.columns);
        let limit = self.source.bytes.end;
        let found = text.newlines_after(start, limit, n);
        found.last.filter(|_| found.count == n).map_or(limit, |lf| lf + 1)
    }

    fn start(&self, text: &Text, at: usize) -> usize {
        let limit = self.source.bytes.start;
        if self.columns == 1 { return crate::window::line_start(text, limit, at); }
        // Rank gives the column. Find just its preceding separators.
        // Asking for the absolute line's byte would also walk unrelated
        // newlines between the chunk boundary and this strip.
        let rank = text.store_text().line_of_byte(at) - self.source.first;
        let before = rank % usize::from(self.columns);
        let found = text.newlines_before(at, limit, before + 1);
        found.last.filter(|_| found.count > before).map_or(limit, |lf| lf + 1)
    }

    fn row_end(&self, text: &Text, at: usize) -> usize {
        if self.columns == 1 && text.newline_at(at) { return at + 1; }
        self.end(text, self.start(text, at))
    }
}

impl Vm {
    pub(crate) fn holds_tiles(&self, buffer: Value) -> bool {
        self.shown_text(buffer).is_ok_and(|b| b.store().props().has_prop_key(store_key(Key::ROMACS_TILES))) && self.ui.has_layout()
    }

    /// The run must start and finish at line boundaries. A partial
    /// property left by an edit does not annex unrelated characters.
    fn tile_source(&mut self, window: Value, buffer: Value, at: usize) -> Result<Option<(Source, Value)>> {
        // `showing` can borrow a window for another buffer without
        // changing its revision. The display id survives a moving GC.
        let buffer_id = self.assign_busy_buffer_id(buffer).ok_or("buffer required")?;
        let text = self.shown_text(buffer)?;
        let bounds = text.accessible().start.0..text.accessible().end.0;
        if !bounds.contains(&at) { return Ok(None); }
        let props = text.store().props();
        let key = store_key(Key::ROMACS_TILES);
        let Some(property) = props.at(at).and_then(|(set, _)| set.get(key)) else { return Ok(None) };
        let value = self.store_pool.resolve(&property.value);
        let modified = self.buffer_state(buffer)?.modiff;
        let w = self.window(window)?;
        let (id, shows) = (w.id, w.shows);
        if let Some(run) = self.display_state.tile_sources.get(&id)
            && run.buffer == buffer_id && run.shows == shows && run.modified == modified && run.bounds == bounds && run.bytes.contains(&at)
        {
            return Ok(Some((run.clone(), value)));
        }
        let start = props.single_prop_change(Backward, at + 1, bounds.start, key).0;
        let end = props.single_prop_change(Forward, at, bounds.end, key).0;
        if start > bounds.start && !text.newline_at(start - 1) || end < bounds.end && !text.newline_at(end - 1) {
            return Ok(None);
        }
        let first = text.line_of_byte(ByteOffset(start))?;
        let category = self.tile_category(buffer, start.saturating_sub(1).max(bounds.start)..end)?;
        let source = Source { bytes: start..end, first, category, bounds, buffer: buffer_id, shows, modified };
        self.display_state.tile_sources.insert(id, source.clone());
        Ok(Some((source, value)))
    }

    fn tile_run(&mut self, window: Value, buffer: Value, at: usize) -> Result<Option<Run>> {
        let Some((source, value)) = self.tile_source(window, buffer, at)? else { return Ok(None) };
        self.note_read(value);
        let Some(Spec { min, max, gap, pad, rows }) = self.tile_spec(value) else { return Ok(None) };
        if !self.tile_separators(window, buffer, &source)? { return Ok(None); }
        let table = self.window_faces(window)?;
        let [height, cell] = self.default_cell(&table);
        let line = height.max(1) + self.window_spacing(window, buffer)?.total();
        let body = self.window_body_size(window)?;
        let sides = self.enclosing_sides(window, buffer, source.bytes.start)?;
        let columns = StripShape::capacity(body.0, sides, cell, min, max, gap);
        let pixels = line.saturating_mul(rows.into()).saturating_add(u32::from(pad.top) + u32::from(pad.bottom));
        if pixels > body.1 || pixels.saturating_add(4 * line) > body.1 && pixels > self.window_text_body_height(window)? {
            return Ok(None);
        }
        Ok(Some(Run { source, columns, rows, pad, gap, lines: (pixels / line) as usize }))
    }

    /// If all text buttons use the same category, remember one position
    /// that carries it. Never retain the symbol or its mutable properties.
    fn tile_category(&mut self, buffer: Value, bytes: Range<usize>) -> Result<Option<usize>> {
        let key = store_key(Key::CATEGORY);
        let props = self.shown_text(buffer)?.store().props();
        let Some(first) = props.prop_unlike_by(Forward, bytes.clone(), key, |p| p.is_none()) else { return Ok(None) };
        let mut at = first;
        while at < bytes.end {
            self.native_poll_text()?;
            let props = self.shown_text(buffer)?.store().props();
            let category = props.at(first).and_then(|(set, _)| set.get(key));
            let end = bytes.end.min(at.saturating_add(65_536));
            let other = props.prop_unlike_by(Forward, at..end, key, |p| p.is_none_or(|v| category.is_some_and(|c| c.value == v.value)));
            if other.is_some() { return Ok(None); }
            at = end;
        }
        Ok(Some(first))
    }

    /// Decide for the whole run, including off-screen tiles, before
    /// either motion or publication starts counting lines as slots.
    fn tile_separators(&mut self, window: Value, buffer: Value, source: &Source) -> Result<bool> {
        // The newline before the first tile also separates two rows.
        // Include overlays ending there in the same indexed lookup.
        let first = source.bytes.start.saturating_sub(1).max(source.bounds.start);
        let bytes = first..source.bytes.end;
        if self.window(window)?.display_table != Value::NIL || self.display_table_shows(buffer)? { return Ok(false); }
        if self.tile_string_break(window, buffer, &bytes)? { return Ok(false); }
        let invisible = Key::INVISIBLE.symbol();
        let display = Key::DISPLAY.symbol();
        if source.category.is_none() && self.char_property_absent(buffer, invisible, bytes.clone())
            && self.char_property_absent(buffer, display, bytes.clone())
        {
            return Ok(true);
        }
        // A category (e.g. a text button) can supply either property.
        // Visit only boundaries of deciding keys, never every tile.
        let mut keys = self.deciding_keys(invisible)?;
        keys.extend(self.deciding_keys(display)?);
        let text = self.shown_text(buffer)?;
        if let Some(at) = source.category
            && self.keys_overlay_mask(buffer, &keys) == 0 && self.textget_variables().1 == Value::NIL
            && keys.iter().all(|&k| k == Key::CATEGORY || !text.store().props().has_prop_key(store_key(k)))
            && self.char_property_at_byte(buffer, at, display, Some(window))?.0 == Value::NIL
        {
            return Ok(!self.hides_at(window, buffer, at)?);
        }
        if !self.tile_boundary(window, buffer, source)? { return Ok(false); }
        let text = self.shown_text(buffer)?;
        let bytes = &source.bytes;
        let mut pos = text.char_of_byte(ByteOffset(bytes.start))?.position();
        let end = text.char_of_byte(ByteOffset(bytes.end))?.position();
        let mut at = bytes.start;
        while pos < end {
            self.native_poll_text()?;
            if self.hides_at(window, buffer, at)? { return Ok(false); }
            pos = self.next_keys_change(buffer, (pos, end), &keys)?;
            let next = self.shown_text(buffer)?.byte_of_char(CharOffset::from_position(pos).ok_or("invalid tile boundary")?)?.0;
            let value = self.char_property_at_byte(buffer, at, display, Some(window))?.0;
            if value != Value::NIL && self.changes_separator(buffer, at..next, value)? { return Ok(false); }
            at = next;
        }
        Ok(true)
    }

    /// Folding complete lines preserves a boundary. Hiding just the
    /// preceding newline joins the first tile to the previous text.
    fn tile_boundary(&mut self, window: Value, buffer: Value, source: &Source) -> Result<bool> {
        let mut at = source.bytes.start;
        while at > source.bounds.start {
            self.native_poll_text()?;
            if !self.shown_text(buffer)?.newline_at(at - 1)
                || self.char_property_at_byte(buffer, at - 1, Key::DISPLAY.symbol(), Some(window))?.0 != Value::NIL
            {
                return Ok(false);
            }
            if !self.hides_at(window, buffer, at - 1)? { break; }
            at = self.hidden_run_start(window, buffer, at - 1, source.bounds.start)?;
        }
        Ok(true)
    }

    fn tile_string_break(&mut self, window: Value, buffer: Value, bytes: &Range<usize>) -> Result<bool> {
        let strings = [Key::BEFORE_STRING, Key::AFTER_STRING];
        let mask = self.keys_overlay_mask(buffer, &strings);
        if mask == 0 { return Ok(false); }
        for key in strings {
            for (value, _) in self.overlay_values_in(buffer, bytes.clone(), key.symbol(), window, mask)? {
                self.native_poll_text()?;
                if let Some(string) = self.str_view(value) {
                    let newline = string.bytes.contains(&b'\n');
                    self.note_string(value);
                    if newline { return Ok(true); }
                }
            }
        }
        Ok(false)
    }

    fn changes_separator(&mut self, buffer: Value, bytes: Range<usize>, value: Value) -> Result<bool> {
        if let Some(string) = self.str_view(value) {
            let newline = string.bytes.contains(&b'\n');
            self.note_string(value);
            if newline { return Ok(true); }
        } else if let Some((head, _)) = self.cons_pair_if(value) {
            // Compound specs can substitute a string containing a newline.
            // Avoid a second display interpreter in the motion path.
            if !matches!(self.block_symbol(head), Some("image" | "space")) { return Ok(true); }
        } else if crate::prim::Leaf::new(self).is_vector(value) {
            return Ok(true);
        }
        let text = self.shown_text(buffer)?;
        let key = store_key(Key::ROMACS_TILE_BREAK);
        Ok(text.newline_after(bytes.start, bytes.end).is_some()
            || text.store().props().prop_unlike_by(Forward, bytes, key, |p| p.is_none()).is_some())
    }

    fn tile_spec(&self, value: Value) -> Option<Spec> {
        let mut plist = self.list_prefix(value).take(16);
        let mut spec = Spec { min: 0, max: u16::MAX, gap: 0, pad: Sides::default(), rows: 1 };
        let count = |v: Value| u16::try_from(v.integer_value()?).ok();
        while let Some(key) = plist.next() {
            let item = plist.next()?;
            match self.block_symbol(key)? {
                ":min" => spec.min = count(item)?,
                ":max" => spec.max = count(item)?,
                ":gap" => spec.gap = count(item)?,
                ":pad" => spec.pad = self.block_sides(item)?,
                ":rows" => spec.rows = count(item)?,
                _ => return None,
            }
        }
        (spec.min > 0 && spec.max > 0 && spec.rows > 0).then_some(spec)
    }

    #[inline]
    fn tile_at(&mut self, window: Value, buffer: Value, at: usize) -> Result<Option<Run>> {
        if !self.holds_tiles(buffer) || self.window(window)?.mini { return Ok(None); }
        self.tile_run(window, buffer, at)
    }

    pub(crate) fn tile_row(&mut self, window: Value, buffer: Value, at: usize) -> Result<Option<Range<usize>>> {
        let Some(run) = self.tile_at(window, buffer, at)? else { return Ok(None) };
        let text = self.shown_text(buffer)?;
        let start = run.start(text, at);
        Ok(Some(start..run.end(text, start)))
    }

    /// Edges for point commands, including text beyond the ellipsis.
    pub(crate) fn tile_line(&mut self, window: Value, at: usize) -> Result<Option<Range<usize>>> {
        let buffer = self.window(window)?.buffer;
        let Some(row) = self.tile_row(window, buffer, at)? else { return Ok(None) };
        let text = self.shown_text(buffer)?;
        let start = crate::window::line_start(text, row.start, at);
        let end = text.newline_after(at, row.end).unwrap_or(row.end);
        Ok(Some(start..end))
    }

    pub(crate) fn tile_row_start(&mut self, window: Value, buffer: Value, at: usize) -> Result<usize> {
        let Some(run) = self.tile_at(window, buffer, at)? else { return Ok(at) };
        Ok(run.start(self.shown_text(buffer)?, at))
    }

    /// END is exclusive and may already be after the last tile.
    pub(crate) fn tile_row_end(&mut self, window: Value, buffer: Value, end: usize) -> Result<usize> {
        if end == 0 { return Ok(end); }
        let Some(run) = self.tile_at(window, buffer, end - 1)? else { return Ok(end) };
        Ok(run.row_end(self.shown_text(buffer)?, end - 1))
    }
}

impl Vm {
    /// A viewport requests a height in ordinary rows. Consume whole
    /// strips by rank, without visiting the tiles above the window.
    fn tile_limit(&mut self, window: Value, buffer: Value, mut at: usize, mut rows: usize) -> Result<usize> {
        let end = self.shown_text(buffer)?.accessible().end.0;
        while at < end && rows > 0 {
            self.native_poll_text()?;
            let (limit, columns, cost) = if let Some(run) = self.tile_run(window, buffer, at)? {
                (run.source.bytes.end, usize::from(run.columns), run.lines)
            } else {
                let mut edge = next_change(self.shown_text(buffer)?, at, end);
                if !self.char_property_absent(buffer, Key::INVISIBLE.symbol(), at..edge) {
                    edge = self.hidden_run_end(window, buffer, at, edge)?;
                    if self.hides_at(window, buffer, at)? {
                        at = edge;
                        continue;
                    }
                }
                (edge, 1, 1)
            };
            let text = self.shown_text(buffer)?;
            let wanted = rows.div_ceil(cost).saturating_mul(columns);
            let found = text.newlines_after(at, limit, wanted);
            if found.count == wanted { return Ok(found.last.map_or(limit, |lf| lf + 1)); }
            rows = rows.saturating_sub(found.count.div_ceil(columns) * cost);
            at = limit;
        }
        Ok(at)
    }

    pub(super) fn expand_tiles(&mut self, window: Value, buffer: Value, question: &mut super::shown_rows::Question, rows: Option<usize>) -> Result<()> {
        // Most motion spans ask about two ends of the same run. Resolve
        // its properties and window geometry just once for both ends.
        let at = question.start_byte;
        let first = self.tile_run(window, buffer, at)?;
        let text = self.shown_text(buffer)?;
        let start = first.as_ref().map_or(at, |run| run.start(text, at));
        let from = if question.shown.start == at { start }
            else { self.tile_row_start(window, buffer, question.shown.start)? };
        let end = question.shown.end;
        let end = match rows {
            Some(n) => self.tile_limit(window, buffer, start, n)?,
            None if end <= from => end,
            None => match first.filter(|run| run.source.bytes.contains(&(end - 1))) {
                Some(run) => run.row_end(self.shown_text(buffer)?, end - 1),
                None => self.tile_row_end(window, buffer, end)?,
            },
        };
        let text = self.shown_text(buffer)?;
        question.shown = from..end;
        question.at_zv = end >= text.accessible().end.0;
        question.start_byte = start;
        question.start = text.char_of_byte(ByteOffset(start))?.position();
        // An element walk counts newlines, not strips.
        question.screen = None;
        Ok(())
    }

    pub(super) fn show_tiles(&mut self, window: Value, buffer: Value, shown: &mut ShownText) -> Result<()> {
        let Range { mut start, end } = shown.range;
        while start < end {
            self.native_poll_text()?;
            let Some(run) = self.tile_run(window, buffer, start)? else {
                start = next_change(self.shown_text(buffer)?, start, end);
                continue;
            };
            while start < run.source.bytes.end.min(end) {
                self.native_poll_text()?;
                let text = self.shown_text(buffer)?;
                let next = run.end(text, start);
                if next > end { break; }
                add_strip(text, shown, start..next, &run);
                start = next;
            }
            start = end.min(run.source.bytes.end);
        }
        let strips = &shown.strips;
        shown.text.extends.retain(|extend| {
            let at = strips.partition_point(|strip| strip.start <= extend.byte);
            at == 0 || {
                let strip = &strips[at - 1];
                strip.shape.tiles.last().and_then(|tile| tile.last()).is_none_or(|last| strip.start + last.end < extend.byte)
            }
        });
        Ok(())
    }
}

fn next_change(text: &Text, at: usize, end: usize) -> usize {
    text.store().props().single_prop_change(Forward, at, end, store_key(Key::ROMACS_TILES)).0
}

/// Cut a source line at runs of marked separators. Keep even an empty
/// title or note, and reserve unfilled bands in the strip shape.
fn bands(text: &Text, shown: &ShownText, line: Range<usize>, base: usize, rows: u16) -> Vec<Range<usize>> {
    let key = store_key(Key::ROMACS_TILE_BREAK);
    let props = text.store().props();
    let local = |byte| shown.display_byte(byte).saturating_sub(base);
    // An overlay string anchored to a separator comes before the
    // separator's own byte. Count it in the band on its left.
    let before = |byte| if byte < shown.range.end { local(byte + 1).saturating_sub(1) }
        else { shown.text.utf8.len().saturating_sub(base) };
    let mut at = line.start;
    let mut ranges = vec![];
    for _ in 1..rows {
        let cut = if props.at(at).is_some_and(|(set, _)| set.get(key).is_some()) { at }
            else { props.single_prop_change(Forward, at, line.end, key).0 };
        if cut >= line.end { break; }
        ranges.push(local(at)..before(cut));
        at = props.single_prop_change(Forward, cut, line.end, key).0;
    }
    ranges.push(local(at)..before(line.end));
    ranges
}

fn add_strip(text: &Text, shown: &mut ShownText, span: Range<usize>, run: &Run) {
    let start = shown.display_byte(span.start);
    let mut tiles = vec![];
    let mut at = span.start;
    while at < span.end {
        let end = text.newline_after(at, span.end).unwrap_or(span.end);
        tiles.push(bands(text, shown, at..end, start, run.rows));
        at = end + 1;
    }
    let below = if span.end < run.source.bytes.end { run.gap } else { 0 };
    let shape = StripShape { columns: run.columns, rows: run.rows, pad: run.pad, gap: run.gap, below, tiles };
    let bytes = shown.text.utf8.as_bytes();
    if start > 0 && bytes.get(start - 1) != Some(&b'\n') { return; }
    let Some(last) = shape.tiles.last().and_then(|tile| tile.last()) else { return };
    let end = start + last.end;
    if end < bytes.len() && bytes[end] != b'\n' { return; }
    let line = &shown.text.utf8[start..end];
    if !shape.fits(line) || line.bytes().filter(|&b| b == b'\n').count() != shape.tiles.len() - 1 { return; }
    for tile in &shape.tiles[1..] {
        let Some(lf) = (start + tile[0].start).checked_sub(1) else { return };
        if shown.text.utf8.as_bytes().get(lf) != Some(&b'\n') { return; }
    }
    for tile in &shape.tiles[1..] {
        let lf = start + tile[0].start - 1;
        shown.text.utf8.replace_range(lf..=lf, " ");
    }
    shown.strips.push(Strip { start, shape: shape.into() });
}

/// A long line with a tile has the same bytes and text revision as
/// its source, but it no longer has the source's row geometry.
#[cfg(test)]
#[test]
fn tiled_long_lines_cannot_lend_their_publication_to_motion() {
    use romacs_layout_input::Query;
    let mut vm = Vm::new();
    vm.set_gc_stress(0);
    vm.set_frame_geometry(800, 600, 20, 10).unwrap();
    vm.eval_source_raw(r#"(progn (setq truncate-lines nil truncate-partial-width-windows nil)
        (insert (make-string 5000 ?a) "\n") (goto-char 1))"#).unwrap();
    let win = vm.selected_window_value().unwrap();
    let size = vm.window_body_size(win).unwrap();
    let id = vm.snapshot_window(win, size.0, size.1).unwrap().id;
    let table = vm.window_faces(win).unwrap();
    let lends = |vm: &mut Vm| vm.motion_publication(win, size, Some(&table), Query::XOf { pos: 0 }).unwrap().is_some();
    assert!(lends(&mut vm));
    let snap = std::sync::Arc::make_mut(vm.display_state.previous.get_mut(&id).unwrap());
    assert!(snap.blocks.is_empty());
    let shape = StripShape { columns: 1, rows: 1, gap: 0, below: 0, pad: Sides::default(), tiles: vec![std::iter::once(0..5000).collect()] };
    snap.strips.push(Strip { start: 0, shape: shape.into() });
    assert!(!lends(&mut vm));
}
