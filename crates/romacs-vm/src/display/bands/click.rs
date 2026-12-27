//! A click reads the last accepted window publication. Its Lisp properties
//! stay rooted in the VM even when the host reuses the same glyphs.
use super::{Arc, ByteMap, Ranged, Result, Value, Vm, mode_line};
use crate::{coordinates::text_count, prim::Fault};
use romacs_display_protocol::px;
use romacs_layout_input::{FaceHandle, Stretch, TextSlice, WindowSnapshot, bands::line::cells};

pub(super) struct Source {
    pub(super) text: String,
    pub(super) runs: Ranged<String>,
    pub(super) props: Ranged<mode_line::Projected>,
    pub(super) base: String,
    pub(super) map: ByteMap,
}

pub(in crate::display) struct Targets {
    header: Option<Arc<Source>>,
    mode: Option<Arc<Source>>,
}

/// Only the live VM holds these handles. A copied display starts with
/// no shown windows, and world capture requires no targets (`laid_empty`).
#[derive(Default, romacs_snapshot::Snapshot)]
pub(in crate::display) enum Clicks {
    #[default]
    Empty,
    #[snapshot(at_rest)]
    Pending(Targets),
    #[snapshot(at_rest)]
    Painted(Targets),
}

impl romacs_snapshot::Disarm for Clicks {
    fn disarmed(&self, _: &mut romacs_snapshot::Copier) -> Self { Self::Empty }
}

impl Clicks {
    pub(super) fn pending(header: Option<Arc<Source>>, mode: Option<Arc<Source>>) -> Self {
        if header.is_none() && mode.is_none() { return Self::Empty; }
        Self::Pending(Targets { header, mode })
    }

    pub(in crate::display) fn painted(&mut self) {
        *self = match std::mem::take(self) {
            Self::Pending(targets) => Self::Painted(targets),
            other => other,
        };
    }
}

impl Source {
    fn index(&self, byte: usize) -> usize {
        if self.map.is_empty() { return self.text[..byte].chars().count(); }
        // All the displayed bytes of an escape belong to its one source
        // character. Collapsed bytes share the next character's boundary.
        self.map.partition_point(|&(_, shown)| shown <= byte).saturating_sub(1)
    }
}

fn hit_byte(window: &WindowSnapshot, text: &TextSlice, face: FaceHandle, stretches: &[Stretch], advances: &[f32], x: f64) -> Option<usize> {
    let (left, right) = window.chrome.insets();
    if x < 0.0 || x >= f64::from(left + window.width + right) { return None; }
    let mut at = 0.0;
    for (cell, &width) in cells(&window.faces, text, face, stretches).zip(advances) {
        at += cell.advance(at, px::of(left), width);
        if x < f64::from(at) { return Some(cell.byte); }
    }
    None
}

impl Vm {
    /// Release Lisp roots tied to the old display before replacing it or
    /// capturing a world.
    pub(crate) fn forget_display_bands(&mut self) {
        self.pane_headers = crate::display::HeaderParts::default();
        for shown in self.display_state.shown.values_mut() { shown.band.clicks = Clicks::default(); }
    }

    fn line_string_at(&mut self, window: Value, header: bool, x: f64) -> Result<Value> {
        let w = self.window(window)?;
        let Some(shown) = self.display_state.shown.get(&w.id) else { return Ok(Value::NIL) };
        let Clicks::Painted(clicks) = &shown.band.clicks else { return Ok(Value::NIL) };
        if w.shows != shown.view_generation { return Ok(Value::NIL); }
        let Some(snapshot) = self.display_state.previous.get(&w.id).cloned() else { return Ok(Value::NIL) };
        let (source, text, face, stretches) = if header {
            (&clicks.header, &snapshot.header_line, snapshot.header_line_face, &snapshot.band_stretches.header_line)
        } else {
            (&clicks.mode, &snapshot.mode_line, snapshot.mode_line_face, &snapshot.band_stretches.mode_line)
        };
        let (Some(source), Some(text)) = (source.clone(), text) else { return Ok(Value::NIL) };
        let advances = self.band_advances(&snapshot.faces, face, text)?;
        let Some(byte) = hit_byte(&snapshot, text, face, stretches, &advances, x) else { return Ok(Value::NIL) };
        let index = Value::integer(text_count(source.index(byte)))?;
        let base = self.intern(&source.base);
        let string = self.mode_line_string(&source.text, &source.runs, &source.props, base)?;
        Ok(self.alloc_cons(string, index))
    }
}

impl crate::window::Windows<'_> {
    pub(crate) fn line_string_at(&mut self, window: Value, header: bool, x: Value) -> std::result::Result<Value, Fault> {
        let window = self.live(window)?;
        let x = self.vm.number_value(x).ok_or_else(|| Fault::Wrong("numberp", x))?;
        self.vm.line_string_at(window, header, x).map_err(Fault::Error)
    }
}
