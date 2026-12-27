//! Reverse-order clock reads over the same heading spans as headline queries.
#![forbid(unsafe_code)]

use super::super::window::LARGE_SECTION_BYTES;
use super::{ByteCharMapper, Fault, Leaf, R, Value, read_byte_slice};
use crate::org::OrgPoll;
use crate::org::clock::{ClockTime, intervals};

impl Leaf<'_> {
    pub(crate) fn org_clock_lines(&mut self, config: Value) -> R<Value> {
        let buffer = self.org_multibyte_buffer()?;
        let cfg = self.org_decode_config(config, false)?;
        let (beg, end, text, len) = self.org_query_bounds(buffer, Value::NIL, Value::NIL)?;
        let (headings, _) = self.org_collect_heading_chunk(buffer, beg..end, len, None)?;
        let mut mapper = ByteCharMapper::new(&text);
        let stop = self.vm.native_stop();
        let mut poll = OrgPoll::new(Some(&stop));
        let mut lines = Value::NIL;
        for heading in headings {
            poll.tick().map_err(|_| self.org_handle_interrupted())?;
            let pos = Value::integer(mapper.char_of_byte(heading.beg)).map_err(Fault::Error)?;
            let entry = self.cons(pos, Value::NIL);
            lines = self.cons(entry, lines);
            // Leave partial and unusually large sections to the local reader.
            let start = heading.line_end + 1;
            let limit = heading.next_heading_beg.unwrap_or(len);
            if limit > end || start >= limit || limit - start > LARGE_SECTION_BYTES {
                continue;
            }
            let body = match read_byte_slice(&text, start..limit, Some(&stop)) {
                Ok(body) => body,
                Err(error) => {
                    self.vm.native_poll()?;
                    return Err(error);
                }
            };
            let clocks = intervals(&body, &cfg.org, &mut poll).map_err(|_| self.org_handle_interrupted())?;
            for clock in clocks {
                poll.tick().map_err(|_| self.org_handle_interrupted())?;
                let pos = Value::integer(mapper.char_of_byte(start + clock.position)).map_err(Fault::Error)?;
                let from = self.org_clock_time(clock.start)?;
                let to = self.org_clock_time(clock.end)?;
                let entry = self.list(&[pos, from, to]);
                lines = self.cons(entry, lines);
            }
        }
        Ok(lines)
    }

    fn org_clock_time(&mut self, parts: ClockTime) -> R<Value> {
        let [minute, hour, day, month, year] = parts.map(|n| Value::integer(n).map_err(Fault::Error));
        Ok(self.list(&[
            Value::integer(0).map_err(Fault::Error)?, minute?, hour?, day?, month?, year?,
            Value::NIL, Value::integer(-1).map_err(Fault::Error)?, Value::NIL,
        ]))
    }
}
