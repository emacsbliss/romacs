//! What a window's line numbers count (`display-line-numbers`). They stand
//! beside its text (`window_geometry::Asks`), so no conversion, motion or
//! width reads them, and layout paints them once it has the rows.
use super::ShownText;
use crate::{Result, Value, Vm, coordinates::{ByteOffset, CharOffset, text_count}, known::Known};
use romacs_layout_input::{Count, FaceHandle, FaceRun, LineNumbers};

impl Vm {
    /// WINDOW's line numbers beside SHOWN's rows.
    pub(super) fn line_numbers(&mut self, window: Value, shown: &ShownText) -> Result<Option<LineNumbers>> {
        let sides = self.window_sides(window)?;
        if sides.numbers == 0 { return Ok(None); }
        let buffer = self.window(window)?.buffer;
        let ground = self.page_columns(buffer)?.is_none();
        let beside = self.default_cell(&shown.table)[1];
        let [face, current] = self.number_faces(&shown.table);
        let mode = self.buffer_known(buffer, Known::DisplayLineNumbers)?;
        let mut count = if mode == self.known_symbol(Known::Visual) || (mode != Value::TRUE && !self.moves_by_lines(buffer)?) {
            Count::Rows(0)
        } else {
            Count::Lines { starts: self.numbered_lines(buffer, shown)?, point: 0, from: (mode != Value::TRUE).then_some(0) }
        };
        self.place_number(window, buffer, shown.point_byte, &mut count)?;
        Ok(Some(LineNumbers { beside, width: sides.numbers, ground, face, current, count }))
    }

    fn number_faces(&self, table: &super::TableRef) -> [FaceHandle; 2] {
        let table = self.face_table(table);
        let face = self.named(table, "line-number").unwrap_or_default();
        [face, self.named(table, "line-number-current-line").unwrap_or(face)]
    }

    /// The window's text column and the widest digit it paints in either
    /// number face. A change to either face retires the table's metrics.
    pub(crate) fn number_columns(&mut self, window: Value, buffer: Value) -> Result<(u32, u32)> {
        let table = self.display_faces_for(window, buffer)?;
        let column = self.default_cell(&table)[1];
        let Some(mut cells) = self.face_table(&table).cell.get() else { return Ok((column, column)) };
        if let Some(digit) = cells.digit { return Ok((column, digit)); }
        let [ordinary, current] = self.number_faces(&table);
        let faces = self.face_table(&table);
        let palette = vec![faces.face(FaceHandle(0)), faces.face(ordinary), faces.face(current)];
        let runs = vec![FaceRun { bytes: 0..10, face: FaceHandle(1) },
                        FaceRun { bytes: 10..20, face: FaceHandle(2) }];
        let input = self.measure_input(palette.into(), "0123456789".repeat(2), runs)?;
        let advances = self.host_band_advances(&input)?;
        let digit = romacs_display_protocol::px::extent(advances.into_iter().fold(0.0, f32::max).ceil()).max(1);
        cells.digit = Some(digit);
        self.face_table(&table).cell.set(Some(cells));
        Ok((column, digit))
    }

    /// Whether `line-move` goes by BUFFER's lines, not its rows.
    fn moves_by_lines(&mut self, buffer: Value) -> Result<bool> {
        Ok(self.buffer_known(buffer, Known::LineMoveVisual)? == Value::NIL || self.buffer_known(buffer, Known::GoalColumn)? != Value::NIL)
    }

    /// The number of each line SHOWN starts, by its byte there. A newline
    /// in a display string starts no line of BUFFER's.
    fn numbered_lines(&self, buffer: Value, shown: &ShownText) -> Result<Vec<(usize, i64)>> {
        let text = self.shown_text(buffer)?;
        let first = text.line_of_byte(text.accessible().start)?;
        let utf8 = &shown.text.utf8;
        let mut lines = vec![];
        for at in std::iter::once(0).chain(memchr::memchr_iter(b'\n', utf8.as_bytes()).filter(|&at| !shown.of_string(at)).map(|at| at + 1)) {
            romacs_layout_input::cancel::check()?;
            let number = text_count(text.line_of_byte(ByteOffset(shown.buffer_byte(at)))? - first) + 1;
            lines.push((at, number));
        }
        Ok(lines)
    }

    /// Place point on the published lines, on a fresh build and on reuse.
    /// Only layout knows where the visual rows break.
    pub(super) fn place_number(&mut self, window: Value, buffer: Value, byte: usize, count: &mut Count) -> Result<()> {
        let from = match count {
            Count::Lines { starts, point, from } => {
                *point = starts.partition_point(|line| line.0 <= byte).saturating_sub(1);
                let Some(from) = from else { return Ok(()) };
                from
            }
            Count::Rows(from) => from,
        };
        *from = if self.buffer_known(buffer, Known::DisplayLineNumbersCurrentAbsolute)? == Value::NIL { 0 }
            else { self.point_number(window, buffer)? };
        Ok(())
    }

    fn point_number(&mut self, window: Value, buffer: Value) -> Result<i64> {
        let point = self.window_point_value(window)?.as_integer()?;
        let text = self.shown_text(buffer)?;
        let at = text.byte_of_char(CharOffset::from_position(point).ok_or("index out of range")?)?;
        Ok(text_count(text.line_of_byte(at)? - text.line_of_byte(text.accessible().start)?) + 1)
    }
}
