//! What a window's line numbers count (`display-line-numbers`). They stand
//! beside its text (`window_geometry::Asks`), so no conversion, motion or
//! width reads them, and layout paints them once it has the rows.
use super::ShownText;
use crate::{Result, Value, Vm, coordinates::{ByteOffset, CharOffset, text_count}, known::Known};
use romacs_layout_input::{Count, FaceHandle, LineNumbers};

impl Vm {
    /// WINDOW's line numbers beside SHOWN's rows.
    pub(super) fn line_numbers(&mut self, window: Value, shown: &ShownText) -> Result<Option<LineNumbers>> {
        let sides = self.window_sides(window)?;
        if sides.numbers == 0 { return Ok(None); }
        let gap = sides.number_gap(self.default_cell(&shown.table)[1]);
        let fringe = if sides.fringes_outside_margins { 0 } else { sides.fringes[0] };
        let beside = sides.margins[0] - sides.room[0] + fringe + gap;
        let buffer = self.window(window)?.buffer;
        let width = if self.page_columns(buffer)?.is_some() { 0 } else { sides.numbers.saturating_sub(gap) };
        let table = self.face_table(&shown.table);
        let face = self.named(table, "line-number").unwrap_or(FaceHandle(0));
        let current = self.named(table, "line-number-current-line").unwrap_or(face);
        let mode = self.buffer_known(buffer, Known::DisplayLineNumbers)?;
        let count = if mode == Value::TRUE { Count::Lines { starts: self.numbered_lines(buffer, shown)?, from: None } } else {
            let from = self.point_number(window, buffer)?;
            if self.moves_by_lines(buffer)? { Count::Lines { starts: self.numbered_lines(buffer, shown)?, from: Some(from) } } else { Count::Rows(from) }
        };
        Ok(Some(LineNumbers { beside, width, face, current, count }))
    }

    /// Whether `line-move` goes by BUFFER's lines, not its rows.
    fn moves_by_lines(&mut self, buffer: Value) -> Result<bool> {
        Ok(self.buffer_known(buffer, Known::LineMoveVisual)? == Value::NIL || self.buffer_known(buffer, Known::GoalColumn)? != Value::NIL)
    }

    /// The number of each line SHOWN starts, by its byte there. The empty
    /// line after a buffer's last newline has none. A newline in a string
    /// shown there starts no line of BUFFER's.
    fn numbered_lines(&self, buffer: Value, shown: &ShownText) -> Result<Vec<(usize, i64)>> {
        let text = self.shown_text(buffer)?;
        let first = text.line_of_byte(text.accessible().start)?;
        let utf8 = &shown.text.utf8;
        let mut lines = vec![];
        for at in std::iter::once(0).chain(memchr::memchr_iter(b'\n', utf8.as_bytes()).filter(|&at| !shown.of_string(at)).map(|at| at + 1)) {
            romacs_layout_input::cancel::check()?;
            if at == utf8.len() && shown.at_zv { break; }
            let number = text_count(text.line_of_byte(ByteOffset(shown.buffer_byte(at)))? - first) + 1;
            lines.push((at, number));
        }
        Ok(lines)
    }

    /// What WINDOW's own line shows where the others are counted from it.
    pub(super) fn point_number(&mut self, window: Value, buffer: Value) -> Result<i64> {
        if self.buffer_known(buffer, Known::DisplayLineNumbersCurrentAbsolute)? == Value::NIL { return Ok(0); }
        let point = self.window_point_value(window)?.as_integer()?;
        let text = self.shown_text(buffer)?;
        let at = text.byte_of_char(CharOffset::from_position(point).ok_or("index out of range")?)?;
        Ok(text_count(text.line_of_byte(at)? - text.line_of_byte(text.accessible().start)?) + 1)
    }
}
