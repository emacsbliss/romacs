//! The host layout hook (ledger/divergences VM2-WTPS1). Within a measuring
//! primitive, the VM hands the host one window's display input, owned
//! text and faces, and the host answers with the geometry its own layout
//! gives that input, presenting nothing. No Lisp runs in the host.
use crate::{Value, Vm};
use romacs_core::window_geometry::CellSize;
use romacs_layout_input::{Columns, FrameSnapshot, MeasureInput, Measured, Query, Reply, TextView, WindowCtx, WindowEnd};

/// The embedder's layout, asked synchronously. A host that lays out in
/// character cells (a batch session's) counts a character's COLUMNS by
/// the VM's width rule, given with each question.
pub trait LayoutHost {
    /// Measure INPUT without presenting it.
    ///
    /// # Errors
    ///
    /// Returns an error if font resolution or layout fails.
    fn measure(&mut self, input: &MeasureInput, columns: &dyn Columns) -> Result<Measured, String>;
    /// The advance of each of INPUT's characters as the host paints a
    /// band of them (a pane header): each character on its own, no cluster
    /// composed. A host whose bands lay out as its `measure` answers keeps
    /// this default.
    ///
    /// # Errors
    ///
    /// Returns an error if font resolution or layout fails.
    fn measure_band(&mut self, input: &MeasureInput, columns: &dyn Columns) -> Result<Vec<f32>, String> {
        Ok(self.measure(input, columns)?.glyphs.iter().map(|g| romacs_display_protocol::px::of(g.0)).collect())
    }
    /// The frame's character cell in FACE, its default face: its line height
    /// and column width. None from a host whose cell no face changes.
    ///
    /// # Errors
    ///
    /// Returns an error if font resolution or layout fails.
    fn frame_cell(&mut self, _face: &romacs_layout_input::Face) -> Result<Option<(u32, u32)>, String> { Ok(None) }
    /// What painting FRAME would report, presenting nothing.
    ///
    /// # Errors
    ///
    /// Returns an error if font resolution or layout fails.
    fn lay_out(&mut self, frame: &FrameSnapshot, columns: &dyn Columns) -> Result<Vec<WindowEnd>, String>;
    /// Answer pure layout QUERY over VIEW and CTX without building a snapshot.
    ///
    /// # Errors
    ///
    /// Returns an error if font resolution or layout fails.
    fn query(&mut self, view: &dyn TextView, ctx: &WindowCtx<'_>, columns: &dyn Columns, query: Query) -> Result<Reply, String>;
}

impl Vm {
    /// Attach (Some) or detach (None) the host layout. While attached, a
    /// window the host has laid out is measured with it.
    pub fn set_layout_host(&mut self, host: Option<Box<dyn LayoutHost>>) {
        let host = host.map(|host| Box::new(crate::host_calls::Counted(host)) as Box<dyn LayoutHost>);
        self.ui.set(host, |ui| &mut ui.layout_host);
    }
    /// Whether this session redisplays: a layout host is attached and it
    /// is not a batch session, whose layout answers questions but which
    /// never redisplays (GNU's `noninteractive`).
    pub(crate) fn redisplays(&mut self) -> bool {
        let slot = self.slot("noninteractive");
        self.ui.has_layout() && self.variable_value(slot).is_ok_and(|v| matches!(v, Value::NIL | Value::UNBOUND))
    }
    /// A layout host can borrow text and faces, so its stop probe owns
    /// only the signal. Non-quittable calls inherit the redisplay probe.
    pub(crate) fn layout_call<T>(&self, call: impl FnOnce(&mut dyn LayoutHost) -> crate::Result<T>) -> crate::Result<Option<T>> {
        let run = || self.ui.with_layout(call).transpose();
        let stop = self.native_stop();
        if stop.armed() {
            romacs_layout_input::cancel::with_probe(move || stop.due(), run)
        } else {
            run()
        }
    }

    /// Measure the canonical character again where faces changed since the
    /// last redisplay: a default face of another size makes every column
    /// another width, a page's among them, with no resize of the window. One
    /// the windows have no room for is left until the faces or a native
    /// window's size change.
    pub(crate) fn follow_default_face(&mut self) -> crate::Result<()> {
        let (revision, last) = (self.display_state.face_revision, self.window_state.measured);
        if !self.ui.has_layout() || last.is_some_and(|(at, _)| at == Some(revision)) { return Ok(()); }
        let face = self.display_default_face()?;
        // Unmeasured, its cell stays until the next redisplay asks again.
        let Ok(Some(Some(cell))) = self.layout_call(|host| host.frame_cell(&face)) else { return Ok(()) };
        let taken = match last {
            Some((_, last)) if last != cell && !self.set_canonical_cell(CellSize { line: cell.0, column: cell.1 })? => last,
            _ => cell,
        };
        self.window_state.measured = Some((Some(revision), taken));
        Ok(())
    }

    /// Convert a stop to the caller's Lisp escape after the host and the
    /// borrowed view have been released. A redisplay stop remains a retry.
    pub(crate) fn layout_result<T>(&mut self, result: crate::Result<T>) -> crate::Result<T> {
        if result.is_err() { self.native_poll_text()?; }
        result
    }

    /// INPUT's host geometry; an error when no host is attached.
    pub(crate) fn host_layout(&mut self, input: &MeasureInput) -> crate::Result<Measured> {
        let columns = self.width_rule()?;
        let result = self.layout_call(|host| host.measure(input, &columns));
        let measured = self.layout_result(result)?.ok_or("no layout host")?;
        if measured.glyphs.len() != input.text.utf8.chars().count() || measured.ascents.len() != measured.glyphs.len() || measured.fallback.len() != measured.glyphs.len() || measured.face_ascents.len() != measured.face_heights.len() || measured.face_heights.len() != input.faces.len() {
            return Err("layout host answered for other input".into());
        }
        Ok(measured)
    }
    /// INPUT's advances as the host paints a band of it (`LayoutHost::measure_band`).
    pub(crate) fn host_band_advances(&mut self, input: &MeasureInput) -> crate::Result<Vec<f32>> {
        let columns = self.width_rule()?;
        let result = self.layout_call(|host| host.measure_band(input, &columns));
        let advances = self.layout_result(result)?.ok_or("no layout host")?;
        if advances.len() != input.text.utf8.chars().count() { return Err("layout host answered for other input".into()); }
        Ok(advances)
    }
    /// What painting FRAME, one window showing BUFFER, would report for it.
    pub(crate) fn host_lay_out(&mut self, frame: &FrameSnapshot, buffer: Value) -> crate::Result<WindowEnd> {
        let columns = self.buffer_width_rule(buffer)?;
        let result = self.layout_call(|host| host.lay_out(frame, &columns));
        let ends = self.layout_result(result)?.ok_or("no layout host")?;
        ends.into_iter().next().ok_or_else(|| "layout host laid out no window".into())
    }
}
