//! The plain calendar dates understood by the planning index and clock reader.
#![forbid(unsafe_code)]

use super::elements::skip_indent;
use crate::posix_tz::{civil_from_days, days_from_civil};

pub(super) fn plain_day(stamp: &[u8]) -> Option<u32> {
    let PlainDate { days, .. } = plain_date(stamp)?;
    // Calendar absolute day of the Unix epoch is 719163.
    u32::try_from(days + 719_163).ok()
}

pub(super) struct PlainDate {
    days: i64,
    pub(super) date: [i64; 3],
    pub(super) time: Option<(i64, i64)>,
}

pub(super) fn plain_date(stamp: &[u8]) -> Option<PlainDate> {
    fn number(bytes: &[u8]) -> Option<i64> {
        if !bytes.iter().all(u8::is_ascii_digit) {
            return None;
        }
        std::str::from_utf8(bytes).ok()?.parse().ok()
    }
    let (date, rest) = stamp.split_at_checked(10)?;
    if date[4] != b'-' || date[7] != b'-' {
        return None;
    }
    let year = number(&date[..4])?;
    let month = number(&date[5..7])?;
    let day = number(&date[8..])?;
    let rest = &rest[skip_indent(rest)..];
    let weekday = rest.iter().take_while(|c| c.is_ascii_alphabetic()).count();
    let time = &rest[weekday..];
    let time = &time[skip_indent(time)..];
    let hm = match time {
        [] => None,
        [_, _, b':', _, _] => {
            let (hour, minute) = (number(&time[..2])?, number(&time[3..])?);
            if hour >= 24 || minute >= 60 {
                return None;
            }
            Some((hour, minute))
        }
        _ => return None,
    };
    let days = days_from_civil(year, month, day);
    if year < 1000 || civil_from_days(days) != (year, month, day) {
        return None;
    }
    Some(PlainDate { days, date: [year, month, day], time: hm })
}
