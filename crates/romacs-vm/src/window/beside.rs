//! What a buffer asks to have beside its text in a particular window.
use crate::{Result, Value, Vm, known::Known};
use romacs_core::window_geometry::{Asks, Sides};

impl Vm {
    /// What stands beside V's text if the window were WIDTH wide.
    pub(crate) fn window_sides_at(&mut self, v: Value, width: u32) -> Result<Sides> {
        let own = self.own_sides(v)?;
        let w = self.window(v)?;
        if !w.live() || w.mini || !self.ui.window_system_open() { return Ok(own); }
        let buffer = w.buffer;
        let page = self.page_columns(buffer)?;
        let digits = self.line_number_digits(v, buffer)?;
        if page.is_none() && digits.is_none() { return Ok(own); }
        let (column, numbers) = if let Some(digits) = digits {
            let (column, digit) = self.number_columns(v, buffer)?;
            (column, digits.saturating_mul(digit).saturating_add(column))
        } else { (self.buffer_column(v, buffer)?, 0) };
        let page = self.page_width(v, width, page, column)?;
        Ok(own.beside(width, Asks { page, numbers, least: column.saturating_mul(12) }))
    }

    /// The most pixels V, WIDTH wide and showing BUFFER, gives its lines.
    pub(crate) fn measure_showing(&mut self, v: Value, buffer: Value, width: u32) -> Result<Option<u32>> {
        if self.window(v)?.mini || !self.ui.window_system_open() { return Ok(None); }
        let Some(page) = self.page_columns(buffer)? else { return Ok(None) };
        let column = self.buffer_column(v, buffer)?;
        self.page_width(v, width, Some(page), column)
    }

    /// Beside another window, even a page fills its window, as in a child frame, which is sized to its text.
    fn page_width(&self, v: Value, width: u32, page: Option<u32>, column: u32) -> Result<Option<u32>> {
        let frame = self.frame(self.window(v)?.frame)?;
        if frame.parent != Value::NIL || width < self.window(frame.root)?.width { return Ok(None); }
        Ok(page.map(|n| n.saturating_mul(column)))
    }

    pub(crate) fn page_columns(&mut self, buffer: Value) -> Result<Option<u32>> {
        let slot = self.known_slot(Known::RomacsMeasure);
        Ok(self.value_in_buffer_or_nil(slot, buffer)?.integer_value().and_then(|n| u32::try_from(n).ok()).filter(|&n| n > 0))
    }

    /// A remapping of the default face can depend on V's parameters.
    fn buffer_column(&mut self, v: Value, buffer: Value) -> Result<u32> {
        let slot = self.known_slot(Known::FaceRemappingAlist);
        let remapping = self.value_in_buffer_or_nil(slot, buffer)?;
        let default = self.known_symbol(Known::Default);
        if self.assq_cdr(default, remapping).is_none() {
            return Ok(self.window_state.column);
        }
        let table = self.display_faces_for(v, buffer)?;
        Ok(self.default_cell(&table)[1])
    }

    /// The last accessible line fixes the width throughout a scroll.
    fn line_number_digits(&mut self, v: Value, buffer: Value) -> Result<Option<u32>> {
        let slot = self.known_slot(Known::DisplayLineNumbers);
        if self.value_in_buffer_or_nil(slot, buffer)? == Value::NIL || self.frame(self.window(v)?.frame)?.parent != Value::NIL { return Ok(None); }
        let slot = self.known_slot(Known::DisplayLineNumbersWidth);
        let least = self.value_in_buffer_or_nil(slot, buffer)?.integer_value().and_then(|n| u32::try_from(n).ok()).map_or(3, |n| n.clamp(1, 12));
        let text = self.text(buffer)?;
        let range = text.accessible();
        let lines = text.line_of_byte(range.end)? - text.line_of_byte(range.start)? + 1;
        Ok(Some(least.max(lines.ilog10() + 1)))
    }
}
