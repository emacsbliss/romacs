//! Assemble a window publication and its VM-side click data, including
//! when the window reuses its text and only the bands are expanded.
use super::{Arc, Result, ShownKey, Value, Vm, WindowSnapshot, shown_rows};
use crate::display::{Bands, ShownText, WindowFaces, bands::{BandSlices, Clicks}};
use romacs_layout_input::{FaceHandle, Faces};

/// A reused window's bands as painted (`Vm::fresh_bands`): their text,
/// stretches and faces, and its table's list where that has grown past
/// its last publication's.
pub(super) struct FreshBands {
    slices: BandSlices,
    header_line_rule: Option<[u8; 3]>,
    mode_line_face: FaceHandle,
    header_line_face: FaceHandle,
    grown: Option<Faces>,
}

impl FreshBands {
    /// SNAPSHOT, a reused window's last publication, painting these bands.
    pub(super) fn apply(self, snapshot: &mut Arc<WindowSnapshot>) -> Clicks {
        let BandSlices { mode_line, header_line, band_stretches, clicks } = self.slices;
        if self.grown.is_none() && mode_line == snapshot.mode_line && header_line == snapshot.header_line
            && band_stretches == snapshot.band_stretches && self.header_line_rule == snapshot.header_line_rule
            && self.mode_line_face == snapshot.mode_line_face && self.header_line_face == snapshot.header_line_face {
            return clicks;
        }
        let snapshot = Arc::make_mut(snapshot);
        (snapshot.mode_line, snapshot.header_line, snapshot.band_stretches, snapshot.header_line_rule) = (mode_line, header_line, band_stretches, self.header_line_rule);
        (snapshot.mode_line_face, snapshot.header_line_face) = (self.mode_line_face, self.header_line_face);
        if let Some(faces) = self.grown { snapshot.faces = faces; }
        clicks
    }
}

impl Vm {
    /// Assemble a `WindowSnapshot` from its converted `ShownText` and expanded
    /// `Bands`; runs no Lisp.
    pub(super) fn assemble_window_snapshot(
        &mut self,
        root: usize,
        (width, height): (u32, u32),
        mut shown: ShownText,
        bands: Bands,
        (band_face, header_face): (&str, &str),
    ) -> Result<(bool, u64, Option<shown_rows::Published>, WindowSnapshot, Clicks)> {
        let window = self.var(root);
        let w = self.window(window)?;
        let (id, buffer) = (w.id, w.buffer);
        let bidi = self.shown_bidi(window, buffer, &shown)?;
        let line_numbers = self.line_numbers(window, &shown)?;
        self.display_state.bases.insert(id, shown.base);
        match shown.segments.take() {
            Some(segments) => { self.display_state.segments.insert(id, segments); }
            None => { self.display_state.segments.remove(&id); }
        }
        let ShownText { text, start_byte, point_byte, faces, base: _, range, at_zv, table, merged: _, segments: _, stretches, images, indicators, wrap_flips, prefixes, strips, blocks, films, marks, region: _ } = shown;
        let BandSlices { mode_line, header_line, band_stretches, clicks } = self.band_slices(root, &table, bands, band_face, header_face)?;
        let header_line_rule = self.header_line_rule(window, &table, header_line.is_some())?;
        // Before FACES is published: what it asks for is realised as it asks.
        let mut chrome = self.text_chrome(window, &table, range.start, at_zv)?;
        chrome.indicators.rows = indicators;
        let snapshot = WindowSnapshot {
            bidi,
            id, width, height, start_byte, point_byte,
            buffer_version: self.display_state.version,
            text: text.into(),
            mode_line,
            mode_line_face: self.named(self.face_table(&table), band_face).ok_or("mode-line face required")?,
            header_line,
            header_line_face: self.named(self.face_table(&table), header_face).ok_or("header-line face required")?,
            vscroll_px: self.window(window)?.vscroll_px,
            hscroll: self.window_hscroll_px(window, buffer)?,
            faces: faces.published(self.face_table(&table)),
            tab_width: self.buffer_tab_width(buffer)?,
            wrap: self.window_line_wrap(window, buffer)?,
            spacing: self.window_spacing(window, buffer)?,
            cursor_off: self.window(window)?.cursor_off,
            cursor: self.window_cursor_kinds(window, buffer)?,
            stretches, images, wrap_flips, prefixes, strips, blocks, films, line_numbers, chrome,
            underline_rules: self.buffer_underline_rules(buffer),
            band_stretches, header_line_rule,
        };
        Ok((at_zv, table.id(), marks, snapshot, clicks))
    }
    /// The bands of the window in ROOT expanded again over its last full
    /// snapshot's record KEY, as reuse paints them (`reuse_shown`), with
    /// the faces they ask for; None when their Lisp changed what the window
    /// shows or what the record rests on, so a full redisplay is due.
    pub(super) fn fresh_bands(&mut self, root: usize, slot: usize, width: u32, height: u32, key: &ShownKey) -> Result<Option<FreshBands>> {
        let id = self.window(self.var(root))?.id;
        let Some(old) = self.display_state.previous.get(&id) else { return Ok(None) };
        let bands = if old.mode_line.is_none() && old.header_line.is_none() && self.window_band_formats(self.var(root))? == [Value::NIL; 2] {
            Bands::default()
        } else {
            // Band Lisp can collect, invalidate the publication or change what the window shows.
            let version = self.display_state.version;
            let bands = self.redisplay_and_build_mode_line(root, slot, height, false)?;
            if self.gc.stats.collections != key.collections || self.display_state.version != version
                || !self.display_state.previous.contains_key(&id) || self.shown_key(self.var(root), width, height)? != *key {
                return Ok(None);
            }
            bands
        };
        let window = self.var(root);
        let (face, header_face) = (self.mode_line_face_name(window)?, self.header_line_face_name(window)?);
        let table = self.window_faces(window)?;
        // A remapping changes the table with no change of face: the
        // reused text's handles index the table it was published with.
        if self.display_state.shown.get(&id).map(|shown| shown.table) != Some(table.id()) { return Ok(None); }
        let slices = self.band_slices(root, &table, bands, &face, &header_face)?;
        let header_line_rule = self.header_line_rule(window, &table, slices.header_line.is_some())?;
        let ft = self.face_table(&table);
        let mode_line_face = self.named(ft, &face).ok_or("mode-line face required")?;
        let header_line_face = self.named(ft, &header_face).ok_or("header-line face required")?;
        // The bands may have asked for faces the published list predates.
        let grown = self.display_state.previous.get(&id).filter(|p| ft.len() > p.faces.len())
            .map(|p| WindowFaces { default: p.faces[0].clone() }.published(ft));
        Ok(Some(FreshBands { slices, header_line_rule, mode_line_face, header_line_face, grown }))
    }
}
