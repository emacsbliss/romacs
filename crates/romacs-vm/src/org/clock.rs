//! Closed clock intervals that can be read without constructing Lisp elements.
#![forbid(unsafe_code)]

use super::elements::{Element, ElementKind};
use super::list_rows::child_elements;
use super::scanner::{RangeStart, parse_section_elements};
use super::scanner_cache::ScanCache;
use super::stamp::plain_date;
use super::{Config, OrgInterrupted, OrgPoll};

/// Minute through year, in the order expected by encode-time.
pub(crate) type ClockTime = [i64; 5];

pub(crate) struct Interval {
    pub(crate) position: usize,
    pub(crate) start: ClockTime,
    pub(crate) end: ClockTime,
}

/// Only direct clocks and clocks immediately inside a drawer. The caller
/// still visits every regexp hit, asking Lisp about any omitted position.
pub(crate) fn intervals(
    body: &[u8], cfg: &Config, poll: &mut OrgPoll<'_>,
) -> Result<Vec<Interval>, OrgInterrupted> {
    let mut found = Vec::new();
    if memchr::memmem::find(body, b"CLOCK:").is_none() {
        return Ok(found);
    }
    let mut cache = ScanCache::default();
    for elem in parse_section_elements(body, 0, RangeStart::Headline, cfg, &mut cache, poll)? {
        poll.tick()?;
        if matches!(elem.kind, ElementKind::Drawer { .. }) {
            for child in child_elements(&elem, body, 0, cfg, &mut cache, poll)? {
                poll.tick()?;
                found.extend(interval(&child, body));
            }
        } else {
            found.extend(interval(&elem, body));
        }
    }
    if cache.is_handed_over() {
        found.clear();
    }
    Ok(found)
}

fn interval(elem: &Element, body: &[u8]) -> Option<Interval> {
    let ElementKind::Clock { timestamp: Some(range), duration: Some(_), .. } = &elem.kind else {
        return None;
    };
    let stamps = std::str::from_utf8(&body[range.clone()]).ok()?;
    let (start, end) = stamps.strip_prefix('[')?.strip_suffix(']')?.split_once("]--[")?;
    Some(Interval { position: elem.post_affiliated, start: clock_time(start)?, end: clock_time(end)? })
}

fn clock_time(stamp: &str) -> Option<ClockTime> {
    // org-parse-time-string requires spaces before the weekday and time.
    let bytes = stamp.as_bytes();
    if bytes.get(10) != Some(&b' ') || bytes.get(bytes.len().checked_sub(6)?) != Some(&b' ') || stamp.contains('\t') {
        return None;
    }
    let parts = plain_date(bytes)?;
    let [year, month, day] = parts.date;
    let (hour, minute) = parts.time?;
    Some([minute, hour, day, month, year])
}
