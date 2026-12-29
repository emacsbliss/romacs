//! Non-collecting character-set motion in current-buffer character coordinates.
use super::{Fault, Leaf, Value, data};
use super::casing::CaseReader;

/// Characters between two looks at the quit probe.
const POLL: usize = super::quit_poll::POLL_STEPS as usize;
/// Characters checked directly before materializing a syntax/unibyte bitmask.
const MASK_THRESHOLD: usize = 160;
use crate::coordinates::{CharOffset, text_count};
use crate::regexp::VmSyntax;
use romacs_regex::Facts;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Case {
    Upper,
    Lower,
    Both,
}

struct CharacterSet {
    negate: bool,
    /// Sorted, disjoint non-ASCII ranges (`start >= 128`).
    ranges: Vec<(u32, u32)>,
    /// The ISO C `[:NAME:]` classes, as the regex engine's class bits,
    /// but for [:upper:] and [:lower:], which read the case tables.
    classes: u32,
    case: Option<Case>,
    multibyte: bool,
    /// Literal ASCII range bits (before negation), covering `0..128`.
    ascii_ranges: u128,
    /// Precomputed 128-bit ASCII membership mask (negation applied) when no
    /// case table and no syntax-table ASCII class (`[:space:]`, `[:word:]`) applies.
    ascii: Option<u128>,
}

/// Bitmask of ASCII `0..128` for syntax-independent POSIX classes, or `None`
/// for classes whose ASCII membership depends on the buffer syntax table.
const fn ascii_class_bits(name: &str) -> Option<u128> {
    const fn below(n: u32) -> u128 {
        if n >= 128 { u128::MAX } else { (1u128 << n) - 1 }
    }
    const fn span(lo: u32, hi: u32) -> u128 {
        below(hi + 1) & !below(lo)
    }
    const DIGIT: u128 = span(b'0' as u32, b'9' as u32);
    const ALPHA: u128 = span(b'A' as u32, b'Z' as u32) | span(b'a' as u32, b'z' as u32);
    const PUNCT: u128 = span(0x21, 0x2f) | span(0x3a, 0x40) | span(0x5b, 0x60) | span(0x7b, 0x7e);
    const XDIGIT: u128 = DIGIT | span(b'A' as u32, b'F' as u32) | span(b'a' as u32, b'f' as u32);
    match name.as_bytes() {
        b"alnum" => Some(ALPHA | DIGIT),
        b"alpha" => Some(ALPHA),
        b"blank" => Some((1u128 << b' ') | (1u128 << b'\t')),
        b"cntrl" => Some(span(0, 0x1f)),
        b"digit" => Some(DIGIT),
        b"graph" => Some(span(0x21, 0x7e)),
        b"print" => Some(span(0x20, 0x7e)),
        b"punct" => Some(PUNCT),
        b"xdigit" => Some(XDIGIT),
        b"ascii" | b"unibyte" => Some(u128::MAX),
        b"nonascii" | b"multibyte" => Some(0),
        _ => None,
    }
}

/// `re_wctype_parse` at CHARS: the class bits, optional static ASCII mask, and
/// characters spanned by a `[:NAME:]`, or None when no `:]` closes a `[:`.
fn iso_class(cx: &mut Leaf<'_>, chars: &[u32], unclosed: &mut bool) -> Result<Option<(u32, Option<u128>, usize)>, Fault> {
    if *unclosed || chars.len() < 4 || chars[..2] != [u32::from(b'['), u32::from(b':')] { return Ok(None); }
    let mut steps = crate::quit::Steps::default();
    for (i, pair) in chars[2..].windows(2).enumerate() {
        if steps.tick() { cx.native_poll()?; }
        if pair != [u32::from(b':'), u32::from(b']')] { continue; }
        let mut name = String::new();
        for &c in &chars[2..2 + i] {
            if steps.tick() { cx.native_poll()?; }
            if let Some(ch) = char::from_u32(c) { name.push(ch); }
        }
        let ascii = ascii_class_bits(&name);
        return romacs_regex::char_class_bit(&name)
            .map(|bit| Some((bit, ascii, i + 4)))
            .ok_or_else(|| Fault::Error("Invalid ISO C character class".into()));
    }
    *unclosed = true;
    Ok(None)
}

fn normalize_ranges(cx: &mut Leaf<'_>, ranges: &mut Vec<(u32, u32)>) -> Result<(), Fault> {
    if ranges.len() <= 1 { return Ok(()); }
    if ranges.len() <= POLL {
        ranges.sort_unstable_by_key(|&(start, _)| start);
    } else {
        crate::prim::prims::leaf_sequences::sort_polled(cx, ranges, POLL, |_, a, b| a.0.cmp(&b.0))?;
    }
    let mut write = 0usize;
    let mut steps = crate::quit::Steps::default();
    for read in 1..ranges.len() {
        if steps.tick() { cx.native_poll()?; }
        let (start, end) = ranges[read];
        if start <= ranges[write].1.saturating_add(1) {
            ranges[write].1 = ranges[write].1.max(end);
        } else {
            write += 1;
            ranges[write] = (start, end);
        }
    }
    ranges.truncate(write + 1);
    Ok(())
}

impl CharacterSet {
    fn parse(cx: &mut Leaf<'_>, string: Value) -> Result<Self, Fault> {
        let view = cx.string_view_from(string, 0)?;
        let (len, multibyte) = (view.chars, view.multibyte);
        if len <= 64 && view.bytes.len() == len {
            let mut stack = [0u32; 64];
            for (slot, &b) in stack.iter_mut().zip(view.bytes) {
                *slot = u32::from(b);
            }
            return Self::ranges(cx, &stack[..len], multibyte);
        }
        let mut chars = Vec::with_capacity(len);
        while chars.len() < len {
            if !chars.is_empty() { cx.native_poll()?; }
            let view = cx.string_view_from(string, chars.len())?;
            chars.extend(view.chars().take(POLL));
        }
        Self::ranges(cx, &chars, multibyte)
    }

    fn ranges(cx: &mut Leaf<'_>, chars: &[u32], multibyte: bool) -> Result<Self, Fault> {
        let negate = chars.first() == Some(&u32::from(b'^'));
        let mut at = usize::from(negate);
        let mut ranges = Vec::new();
        let (mut classes, mut case, mut unclosed) = (0u32, None, false);
        let (mut ascii_ranges, mut class_ascii, mut ascii_syntax) = (0u128, 0u128, false);
        let mut steps = crate::quit::Steps::default();
        while at < chars.len() {
            if steps.tick() { cx.native_poll()?; }
            if let Some((bit, static_ascii, used)) = iso_class(cx, &chars[at..], &mut unclosed)? {
                at += used;
                let kind = if Some(bit) == romacs_regex::char_class_bit("upper") { Case::Upper }
                    else if Some(bit) == romacs_regex::char_class_bit("lower") { Case::Lower }
                    else {
                        classes |= bit;
                        match static_ascii { Some(m) => class_ascii |= m, None => ascii_syntax = true }
                        continue;
                    };
                case = Some(if case.is_none_or(|old| old == kind) { kind } else { Case::Both });
                continue;
            }
            let (start, end) = parse_range(chars, &mut at);
            if start <= end {
                if start < 128 {
                    let below = |n: u32| if n >= 128 { u128::MAX } else { (1u128 << n) - 1 };
                    ascii_ranges |= below(end.saturating_add(1)) & !below(start);
                }
                if end >= 128 { ranges.push((start.max(128), end)); }
            }
        }
        normalize_ranges(cx, &mut ranges)?;
        let combined = ascii_ranges | class_ascii;
        let ascii = (case.is_none() && !ascii_syntax).then_some(if negate { !combined } else { combined });
        Ok(Self { negate, ranges, classes, case, multibyte, ascii_ranges, ascii })
    }

    #[inline]
    fn in_non_ascii_ranges(&self, code: u32, buffer_multibyte: bool) -> bool {
        if self.ranges.is_empty() { return false; }
        let comparable = if self.multibyte == buffer_multibyte {
            Some(code)
        } else if buffer_multibyte {
            code.checked_sub(crate::lstring::BYTE8_OFFSET).filter(|&c| (128..=255).contains(&c))
        } else {
            Some(code + crate::lstring::BYTE8_OFFSET)
        };
        comparable.is_some_and(|c| {
            let i = self.ranges.partition_point(|&(_, end)| end < c);
            self.ranges.get(i).is_some_and(|&(start, _)| start <= c)
        })
    }

    /// FACTS has the buffer's table, present when the set has classes; CASE
    /// holds the downcase and upcase readers when the set has [:upper:] or [:lower:].
    fn contains(&self, code: u32, buffer_multibyte: bool, facts: Option<&Facts<'_, VmSyntax<'_>>>,
                case: Option<&[CaseReader<'_>; 2]>) -> std::result::Result<bool, Fault> {
        if let Some(facts) = facts && romacs_regex::char_in_classes(code, self.classes, || facts.class(0, code)) {
            return Ok(!self.negate);
        }
        if let (Some(kind), Some([downcase, upcase])) = (self.case, case) {
            let upper = downcase.of(code)? != code;
            if (kind != Case::Lower && upper) || (kind != Case::Upper && !upper && upcase.of(code)? != code) {
                return Ok(!self.negate);
            }
        }
        let in_range = if code < 128 { (self.ascii_ranges >> code) & 1 == 1 } else { self.in_non_ascii_ranges(code, buffer_multibyte) };
        Ok(in_range != self.negate)
    }
}

fn parse_range(chars: &[u32], at: &mut usize) -> (u32, u32) {
    let mut start = chars[*at];
    *at += 1;
    if start == u32::from(b'\\') {
        if *at == chars.len() { return (1, 0); }
        start = chars[*at];
        *at += 1;
    }
    let mut end = start;
    if *at + 1 < chars.len() && chars[*at] == u32::from(b'-') {
        end = chars[*at + 1];
        *at += 2;
        if end == u32::from(b'\\') && *at < chars.len() {
            end = chars[*at];
            *at += 1;
        }
    }
    (start, end)
}

/// Build the 128-bit ASCII mask when `set.case.is_none()` and `set.classes`
/// reads the syntax table (`[:space:]` / `[:word:]`).
fn build_ascii_mask(set: &CharacterSet, facts: &Facts<'_, VmSyntax<'_>>) -> u128 {
    let mut bits = set.ascii_ranges;
    for code in 0u32..128 {
        if (bits >> code) & 1 == 0
            && romacs_regex::char_in_classes(code, set.classes, || facts.class(0, code))
        {
            bits |= 1u128 << code;
        }
    }
    if set.negate { !bits } else { bits }
}

/// Build the 256-bit unibyte membership mask when `set.case.is_none()`.
fn build_unibyte_mask(set: &CharacterSet, facts: Option<&Facts<'_, VmSyntax<'_>>>) -> [u128; 2] {
    let low = match (set.ascii, facts) {
        (Some(mask), _) => mask,
        (None, Some(f)) => build_ascii_mask(set, f),
        (None, None) => if set.negate { !set.ascii_ranges } else { set.ascii_ranges },
    };
    if set.classes == 0 && set.ranges.is_empty() {
        return [low, if set.negate { u128::MAX } else { 0 }];
    }
    let mut high = 0u128;
    for byte in 128u32..256 {
        let in_class = facts.is_some_and(|f| romacs_regex::char_in_classes(byte, set.classes, || f.class(0, byte)));
        if (in_class || set.in_non_ascii_ranges(byte, false)) != set.negate {
            high |= 1u128 << (byte - 128);
        }
    }
    [low, high]
}

fn unibyte_chunk(buffer: &crate::bytes::ByteBuffer, at: usize, limit: usize, forward: bool) -> &[u8] {
    if forward {
        let c = buffer.chunk_from(at);
        &c[..c.len().min(limit - at)]
    } else {
        let (c, _) = buffer.chunk_before(at);
        &c[c.len().saturating_sub(at - limit)..]
    }
}

struct ScanTables<'a> {
    facts: Option<&'a Facts<'a, VmSyntax<'a>>>,
    case: Option<&'a [CaseReader<'a>; 2]>,
}

/// Advance AT across unibyte BUFFER up to LIMIT while bytes match SET; returns
/// true when a non-matching byte or EOF stopped the scan.
fn skip_unibyte(
    buffer: &crate::bytes::ByteBuffer,
    set: &CharacterSet,
    tables: &ScanTables<'_>,
    mask_cache: &mut Option<[u128; 2]>,
    at: &mut usize,
    limit: usize,
    forward: bool,
) -> std::result::Result<bool, Fault> {
    if mask_cache.is_none() && set.case.is_none() && set.classes == 0 && set.ranges.is_empty() {
        *mask_cache = Some(build_unibyte_mask(set, tables.facts));
    }
    let mut checked = 0usize;
    while *at != limit {
        let chunk = unibyte_chunk(buffer, *at, limit, forward);
        if chunk.is_empty() { return Ok(true); }
        if let Some(mask) = *mask_cache {
            let taken = |b: &u8| (mask[usize::from(*b >> 7)] >> (*b & 127)) & 1 == 1;
            let run = if forward { chunk.iter().take_while(|b| taken(b)).count() }
                else { chunk.iter().rev().take_while(|b| taken(b)).count() };
            if forward { *at += run; } else { *at -= run; }
            if run < chunk.len() { return Ok(true); }
            continue;
        }
        let step = if set.case.is_none() {
            chunk.len().min(MASK_THRESHOLD.saturating_sub(checked).max(1))
        } else {
            chunk.len()
        };
        let slice = if forward { &chunk[..step] } else { &chunk[chunk.len() - step..] };
        let mut iter = slice.iter();
        while let Some(&byte) = if forward { iter.next() } else { iter.next_back() } {
            if !set.contains(u32::from(byte), false, tables.facts, tables.case)? { return Ok(true); }
            if forward { *at += 1; } else { *at -= 1; }
            checked += 1;
        }
        if set.case.is_none() && checked >= MASK_THRESHOLD {
            *mask_cache = Some(build_unibyte_mask(set, tables.facts));
        }
    }
    Ok(false)
}

fn skip_ascii_bytes(buffer: &crate::annotations::AnnotatedBuffer, ascii: u128, at: &mut usize, limit: usize, forward: bool) -> Result<(), Fault> {
    let taken = |b: &u8| *b < 0x80 && (ascii >> b) & 1 == 1;
    let mut byte = buffer.byte_of_char(CharOffset(*at)).map_err(Fault::Error)?.0;
    while *at != limit {
        let (run, whole) = if forward {
            let chunk = buffer.chunk_from(byte);
            let chunk = &chunk[..chunk.len().min(limit - *at)];
            (chunk.iter().take_while(|b| taken(b)).count(), chunk.len())
        } else {
            let (chunk, _) = buffer.chunk_before(byte);
            let chunk = &chunk[chunk.len().saturating_sub(*at - limit)..];
            (chunk.iter().rev().take_while(|b| taken(b)).count(), chunk.len())
        };
        if forward { *at += run; byte += run; } else { *at -= run; byte -= run; }
        if run < whole || whole == 0 { break; }
    }
    Ok(())
}

/// Skip the multibyte portion of one poll interval, using bytes for ASCII runs.
fn skip_multibyte(
    buffer: &crate::annotations::AnnotatedBuffer,
    set: &CharacterSet,
    tables: &ScanTables<'_>,
    ascii_cache: &mut Option<u128>,
    at: &mut usize,
    limit: usize,
    forward: bool,
) -> std::result::Result<bool, Fault> {
    loop {
        if let Some(ascii) = *ascii_cache {
            skip_ascii_bytes(buffer, ascii, at, limit, forward)?;
        }
        if *at == limit { return Ok(false); }
        let store = buffer.store_text();
        let mut cursor = buffer.body().cursor_mut();
        let mut checked = 0usize;
        let can_build = ascii_cache.is_none() && set.case.is_none() && tables.facts.is_some();
        while *at != limit {
            let character = if forward { *at } else { *at - 1 };
            let Some(code) = cursor.char_at_char(store, character) else { return Ok(true); };
            let matched = if let Some(ascii) = *ascii_cache && code < 128 {
                (ascii >> code) & 1 == 1
            } else {
                set.contains(code, true, tables.facts, tables.case)?
            };
            if !matched { return Ok(true); }
            if forward { *at += 1; } else { *at -= 1; }
            if can_build {
                checked += 1;
                if checked == MASK_THRESHOLD { break; }
            }
        }
        if *at == limit { return Ok(false); }
        if let Some(facts) = tables.facts {
            *ascii_cache = Some(build_ascii_mask(set, facts));
        }
    }
}

impl Leaf<'_> {
    pub fn skip_characters(&mut self, string: Value, limit: Value, forward: bool) -> super::super::Out {
        let set = CharacterSet::parse(self, string)?;
        let limit = if limit == Value::NIL { None } else { Some(self.fix_position(limit)?) };
        let source = if set.classes != 0 { Some(self.vm.word_motion_syntax()?) } else { None };
        let tables = if set.case.is_some() { Some([self.case_table(true)?, self.case_table(false)?]) } else { None };
        let index = self.vm.buffer_index().map_err(Fault::Error)?;
        let (point, low, high) = self.point_extent()?;
        let offset = |position| CharOffset::from_position(position)
            .ok_or_else(|| Fault::Error("invalid buffer position".into()));
        let start = offset(point)?.0;
        let bound = offset(limit.unwrap_or(if forward { high } else { low }).clamp(low, high))?.0;
        let mut at = start;
        let mut ascii_cache = set.ascii;
        let mut unibyte_cache = None;
        loop {
            let syntax = source.map(|source| VmSyntax::new(self.vm, source));
            let facts = syntax.as_ref().map(Facts::new);
            let case = tables.map(|tables| tables.map(|table| table.reader(self.vm)));
            let scan_tables = ScanTables { facts: facts.as_ref(), case: case.as_ref() };
            let past = |at: usize| if forward { at >= bound } else { at <= bound };
            let mut ended = past(at);
            while !ended {
                let limit = if forward { bound.min(at + POLL) } else { bound.max(at.saturating_sub(POLL)) };
                match &self.vm.objects[index] {
                    data::Object::Buffer(buffer) => {
                        ended = skip_multibyte(buffer, &set, &scan_tables, &mut ascii_cache, &mut at, limit, forward)?;
                    }
                    data::Object::ByteBuffer(buffer) => {
                        ended = skip_unibyte(buffer, &set, &scan_tables, &mut unibyte_cache, &mut at, limit, forward)?;
                    }
                    _ => unreachable!("checked above"),
                }
                ended |= past(at);
                if !ended && self.vm.native_stop_due() { break; }
            }
            if ended { break; }
            self.native_poll()?;
        }
        let point = self.vm.text_at(index).map_err(Fault::Error)?.byte_of_char(CharOffset(at)).map_err(Fault::Error)?;
        self.vm.put_point(index, point)?;
        Value::integer(text_count(at) - text_count(start)).map_err(Fault::Error)
    }
}

#[cfg(test)]
mod tests {
    use super::ascii_class_bits;
    use crate::{QuitSignal, Value, Vm};

    #[test]
    fn static_ascii_class_masks_match_regex_engine_for_all_ascii() {
        for name in ["alnum", "alpha", "blank", "cntrl", "digit", "graph", "print", "punct", "xdigit", "ascii", "unibyte", "nonascii", "multibyte"] {
            let bit = romacs_regex::char_class_bit(name).unwrap();
            let mask = ascii_class_bits(name).unwrap();
            for code in 0u32..128 {
                let expected = romacs_regex::char_in_classes(code, bit, || romacs_regex::SyntaxClass::Punctuation);
                assert_eq!((mask >> code) & 1 == 1, expected, "{name} at {code}");
            }
        }
        assert!(ascii_class_bits("space").is_none());
        assert!(ascii_class_bits("word").is_none());
    }

    #[test]
    fn skip_chars_respects_syntax_unibyte_ranges_and_never_probes_unreached_case_entries() {
        let mut vm = Vm::new();
        vm.install_lisp_prelude().unwrap();
        // Syntax table modification for [:word:] and [:space:] in both directions and long runs (> MASK_THRESHOLD).
        let res = vm.eval_source_raw(r#"(with-temp-buffer
            (let ((st (copy-syntax-table)))
              (modify-syntax-entry ?_ "w" st)
              (modify-syntax-entry ?~ " " st)
              (set-syntax-table st)
              (insert (make-string 200 ?~) (make-string 200 ?_) "!")
              (goto-char 1)
              (list (skip-chars-forward "[:space:]")
                    (skip-chars-forward "[:word:]")
                    (skip-chars-backward "[:word:]")
                    (skip-chars-backward "[:space:]"))))"#).unwrap();
        assert_eq!(vm.display(res).unwrap(), "(200 200 -200 -200)");
        // Unibyte buffer with classes (static & case-dependent), negation, raw high bytes, and both directions.
        let uni = vm.eval_source_raw(r#"(with-temp-buffer
            (set-buffer-multibyte nil)
            (insert (make-string 200 ?a) (unibyte-string 130 131 132) "!")
            (goto-char 1)
            (list (skip-chars-forward "[:alnum:]")
                  (skip-chars-forward (unibyte-string 130 131 132))
                  (skip-chars-backward "^a")
                  (skip-chars-backward "[:lower:]")))"#).unwrap();
        assert_eq!(vm.display(uni).unwrap(), "(200 3 -3 -200)");
        // Malformed case-table entry at unreached char ?Z (90) must NOT error when scanning "abc" (multi & uni).
        let safe_case = vm.eval_source_raw(r#"(let ((ct (copy-sequence (standard-case-table))))
            (aset ct ?Z #x400000)
            (list
              (with-temp-buffer (set-case-table ct) (insert "abc") (goto-char 1) (skip-chars-forward "[:upper:]"))
              (with-temp-buffer (set-buffer-multibyte nil) (set-case-table ct) (insert "abc") (goto-char 1) (skip-chars-forward "[:upper:]"))
              (with-temp-buffer (set-case-table ct) (insert "Z") (goto-char 1) (condition-case e (skip-chars-forward "[:upper:]") (error (car e))))))"#).unwrap();
        assert_eq!(vm.display(safe_case).unwrap(), "(0 0 wrong-type-argument)");
        // Quit polling interrupts long skip before moving point.
        let signal = std::sync::Arc::new(QuitSignal::new());
        vm.share_quit_signal(signal.clone());
        vm.enter_busy();
        let spec = vm.eval_source_raw(r#"(progn (set-buffer (get-buffer-create "r4-skip-quit")) (erase-buffer) (insert (make-string 20000 ?a)) (goto-char 1) "[:alnum:]")"#).unwrap();
        let quit = vm.eval_source_raw("'quit").unwrap();
        assert!(signal.interrupt());
        let outcome = super::Leaf::new(&mut vm).quittable(|cx| cx.skip_characters(spec, Value::NIL, true));
        assert!(matches!(outcome, Err(super::Fault::Signal(cond, _)) if cond == quit));
        assert_eq!(vm.eval_source_raw("(point)").unwrap(), Value::expect_fixnum(1));
        // Quit during normalize_ranges on large unsorted non-ASCII range vector leaves point unchanged (R4-F2).
        let mut big_ranges: Vec<(u32, u32)> = (0..10_000u32).rev().map(|i| (0x4e00 + i * 2, 0x4e00 + i * 2)).collect();
        assert!(signal.interrupt());
        let norm = super::Leaf::new(&mut vm).quittable(|cx| super::normalize_ranges(cx, &mut big_ranges));
        assert!(matches!(norm, Err(super::Fault::Signal(cond, _)) if cond == quit));
        assert_eq!(vm.eval_source_raw("(point)").unwrap(), Value::expect_fixnum(1));
    }

    #[test]
    fn skip_chars_short_class_runs_avoid_mask_overhead() {
        let mut vm = Vm::new();
        vm.install_lisp_prelude().unwrap();
        let mut measure = |multibyte: bool, spec: &str, ch: char, len: usize| {
            let setup = format!(
                "(progn (set-buffer (get-buffer-create \"r4-short-skip\")) \
                   (erase-buffer) (set-buffer-multibyte {}) (insert (make-string {len} ?{ch}) \"!\"))",
                if multibyte { "t" } else { "nil" },
            );
            vm.eval_source_raw(&setup).unwrap();
            let loop_form = format!("(dotimes (_ 1500) (goto-char 1) (skip-chars-forward \"{spec}\"))");
            (0..5).map(|_| {
                let started = std::time::Instant::now();
                vm.eval_source_raw(&loop_form).unwrap();
                started.elapsed()
            }).min().unwrap()
        };
        for (mb, spec, ch) in [(true, "[:space:]", ' '), (true, "[:word:]", 'a'), (false, "[:word:]", 'a')] {
            let short = measure(mb, spec, ch, 4);
            let mid = measure(mb, spec, ch, 16);
            assert!(mid < short * 3, "mb={mb} {spec}: 4-char={short:?}, 16-char={mid:?}");
        }
    }
}
