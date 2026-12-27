//! ansi-color.el consumes CSI only. The terminal's vte parser supplies the
//! parameters, but its terminal attributes (e.g. double underline for 21,
//! ignoring unknown codes) differ from the library's cumulative faces.
use super::{Fault, Leaf, Out, Value, checked_fixnum};
use crate::data;
use crate::quit::Steps;
use romacs_regex::{CompiledPattern, Search, Stop, Window};
use std::collections::HashMap;
use std::ops::Range;

type R<T> = Result<T, Fault>;

#[derive(Clone, Copy, Default, PartialEq, Eq, Hash)]
struct Style {
    basic: u8,
    fg: Option<u32>,
    bg: Option<u32>,
}

impl Style {
    fn apply(&mut self, code: u32, codes: &mut impl Iterator<Item = u32>) {
        match code {
            1..=7 => self.basic |= 1 << code,
            21..=25 | 27 => {
                self.basic &= !(1 << (code - 20));
                self.basic &= !match code { 22 => 2, 25 => 64, _ => 1 };
            }
            30..=49 | 90..=109 => {
                let color = match code % 10 {
                    8 => extended(codes),
                    9 => None,
                    n => Some(n + if code >= 90 { 8 } else { 0 }),
                };
                if code % 10 == 8 && color.is_none() {
                    *self = Self::default();
                } else if matches!(code / 10, 3 | 9) {
                    self.fg = color;
                } else {
                    self.bg = color;
                }
            }
            _ => *self = Self::default(),
        }
    }

    fn read(cx: &mut Leaf<'_>, state: Value) -> R<Self> {
        if state == Value::NIL { return Ok(Self::default()); }
        let fields = cx.list_elements(state)?;
        let [bits, fg, bg] = fields[..] else { return Err(Fault::Error("Invalid ANSI face vector".into())); };
        let bits = cx.bool_vector_ref(bits)?;
        if bits.len != 8 { return Err(Fault::Error("Expected eight ANSI face bits".into())); }
        let color = |v: Value| v.integer_value().and_then(|n| u32::try_from(n).ok());
        Ok(Self { basic: bits.bytes[0], fg: color(fg), bg: color(bg) })
    }

    fn value(self, cx: &mut Leaf<'_>) -> Value {
        let bits = cx.bool_vector_from(data::BoolVector { len: 8, bytes: vec![self.basic] });
        let color = |c: Option<u32>| c.map_or(Value::NIL, Value::expect_fixnum);
        cx.list(&[bits, color(self.fg), color(self.bg)])
    }
}

fn extended(codes: &mut impl Iterator<Item = u32>) -> Option<u32> {
    match codes.next()? {
        5 => codes.next().filter(|n| *n < 256),
        2 => {
            let (r, g, b) = (codes.next()?, codes.next()?, codes.next()?);
            let rgb = r.checked_mul(65536)?.checked_add(g.checked_mul(256)?)?.checked_add(b)?;
            if rgb <= 0x00ff_ffff { Some(rgb + 256) } else { None }
        }
        _ => None,
    }
}

// vte may accept controls inside CSI, skip invalid sequences, or consume
// other terminal protocols. Only accept a direct dispatch for one plain
// CSI. Cap speculative input so malformed strings cannot cost a long look
// ahead for every ESC. ansi-color.el's regexps decide everything else.
struct Dispatch {
    style: Style,
    done: bool,
}

impl vte::Perform for Dispatch {
    fn terminated(&self) -> bool { self.done }

    fn csi_dispatch(&mut self, params: &vte::Params, extra: &[u8], ignore: bool, action: char) {
        // A private mode switch still gets stripped. Private SGR needs
        // ansi-color's parameter regexp, since vte discards the prefix.
        if action != 'm' { self.done = true; return; }
        if ignore || !extra.is_empty() { return; }
        // ansi-color takes only the digits immediately before each ';' or 'm'.
        let codes = || params.iter().filter_map(|p| p.last().copied());
        if codes().any(|n| n == u16::MAX) { return; }
        let mut codes = codes().map(u32::from);
        while let Some(code) = codes.next() { self.style.apply(code, &mut codes); }
        self.done = true;
    }
}

fn ordinary(bytes: &[u8], style: Style) -> Option<(usize, Style)> {
    let mut event = Dispatch { style, done: false };
    let n = vte::Parser::new().advance_until_terminated(&mut event, &bytes[..bytes.len().min(128)]);
    let last = if bytes[n - 1] == b'm' { b';' } else { b'?' };
    (event.done && bytes[2..n - 1].iter().all(|b| (b'0'..=last).contains(b)))
        .then_some((n, event.style))
}

fn pattern(cx: &mut Leaf<'_>, value: Value) -> R<CompiledPattern> {
    let bytes = cx.string_bytes(value)?;
    romacs_regex::regex_compile_lisp(&romacs_regex::EmacsStr::unibyte(&bytes), false)
        .map_err(|e| Fault::Error(e.message))
}

fn find(cx: &mut Leaf<'_>, search: &mut Search, re: &CompiledPattern, text: &[u8], start: usize)
    -> R<Option<Range<usize>>> {
    loop {
        let stop = cx.native_stop();
        let window = Window { text, stop: text.len(), more: false, base: 0, facts: None, mark: 0, quit: &|| stop.due() };
        search.renew();
        match search.find(re, window, start, text.len()) {
            Ok(Some(m)) if m.end <= m.start => return Err(Fault::Error("Empty ANSI match".into())),
            Ok(found) => return Ok(found.map(|m| m.start..m.end)),
            Err(Stop::Quit) => cx.native_poll()?,
            Err(Stop::GaveUp(message)) => return Err(Fault::Error(message.into())),
            Err(Stop::More(_)) => return Err(Fault::Error("Incomplete ANSI search".into())),
        }
    }
}

// Private/intermediate bytes and parameters outside vte's bounded storage
// still use ansi-color-parameter-regexp, just like ansi-color-parse-sequence.
fn unusual(cx: &mut Leaf<'_>, regexp: Value, seq: &[u8], style: &mut Style) -> R<()> {
    let re = pattern(cx, regexp)?;
    let mut search = Search::default();
    let mut codes = Vec::new();
    let mut at = 0;
    while let Some(range) = find(cx, &mut search, &re, seq, at)? {
        at = range.end;
        let digits = &seq[range.start..at - 1];
        codes.push(if digits.is_empty() { 0 } else {
            str::from_utf8(digits).ok().and_then(|s| s.parse().ok()).unwrap_or(u32::MAX)
        });
        if codes.len().is_multiple_of(1024) { cx.native_poll()?; }
    }
    let mut codes = codes.into_iter();
    let mut steps = Steps::default();
    while let Some(code) = codes.next() {
        if steps.tick() { cx.native_poll()?; }
        style.apply(code, &mut codes);
    }
    Ok(())
}

#[derive(Default)]
struct Chunk {
    spans: Vec<Value>,
    styles: HashMap<Style, usize>,
    indices: Vec<Value>,
    text: Vec<u8>,
    props: data::StringProperties,
}

impl Chunk {
    fn remember(&mut self, style: Style) {
        let next = self.styles.len();
        self.indices.push(Value::expect_fixnum(*self.styles.entry(style).or_insert(next)));
    }

    fn copy(&mut self, cx: &Leaf<'_>, source: Value, bytes: &[u8], range: Range<usize>) {
        if let Some(props) = cx.concat_part(source).and_then(|part| part.properties).filter(|p| !p.is_empty()) {
            self.props.append_at(self.text.len(), &props.slice(range.clone()));
        }
        self.text.extend_from_slice(&bytes[range]);
    }

    fn result(self, cx: &mut Leaf<'_>, make_text: bool, multibyte: bool, tail: usize) -> Out {
        let mut states = vec![Value::NIL; self.styles.len()];
        let mut steps = Steps::default();
        for (style, index) in self.styles {
            if steps.tick() { cx.native_poll()?; }
            states[index] = style.value(cx);
        }
        let text = if make_text {
            let mut s = data::LispString::from_bytes(self.text, multibyte);
            s.properties = self.props.into_for_len(s.bytes().len());
            cx.concat_result(s)
        } else { Value::NIL };
        let spans = cx.vector_from(self.spans);
        let indices = cx.vector_from(self.indices);
        let states = cx.vector_from(states);
        Ok(cx.vector(&[text, spans, indices, states, checked_fixnum(tail)?]))
    }
}

struct Scanner {
    sequences: Value,
    parameters: Value,
    fallback: Option<CompiledPattern>,
    style: Style,
    tail: usize,
}

impl Scanner {
    fn next(&mut self, cx: &mut Leaf<'_>, bytes: &[u8], start: usize) -> R<Option<Range<usize>>> {
        let mut at = start;
        for chunk in bytes[start..].chunks(crate::quit::KERNEL_CHUNK) {
            for offset in memchr::memchr_iter(27, chunk) {
                let pos = at + offset;
                let rest = &bytes[pos..];
                // OSC, charset switches and other non-CSI bytes are text.
                if rest.len() > 1 && rest[1] != b'[' { continue; }
                if rest.len() == 1 || (rest.len() <= 128 && rest[2..].iter().all(|b| (b'0'..=b'?').contains(b))) {
                    self.tail = rest.len();
                    return Ok(None);
                }
                if let Some((len, style)) = ordinary(rest, self.style) {
                    self.style = style;
                    return Ok(Some(pos..pos + len));
                }
                return self.compatible(cx, bytes, pos);
            }
            at += chunk.len();
            if chunk.len() == crate::quit::KERNEL_CHUNK { cx.native_poll()?; }
        }
        Ok(None)
    }

    fn compatible(&mut self, cx: &mut Leaf<'_>, bytes: &[u8], at: usize) -> R<Option<Range<usize>>> {
        if self.fallback.is_none() { self.fallback = Some(pattern(cx, self.sequences)?); }
        let Some(re) = &self.fallback else { return Ok(None) };
        let mut search = Search::default();
        let Some(range) = find(cx, &mut search, re, bytes, at)? else { return Ok(None) };
        let seq = &bytes[range.clone()];
        if !seq.is_ascii() { return Err(Fault::Error("Non-ASCII CSI".into())); }
        if search.groups().nth(1).flatten().is_none() {
            self.tail = seq.len();
            return Ok(None);
        }
        if seq.last() == Some(&b'm') { unusual(cx, self.parameters, seq, &mut self.style)?; }
        Ok(Some(range))
    }
}

// Return [TEXT SPANS INDICES STATES TAIL]. With a numeric ORIGIN, SPANS
// are (begin end point) triples as each deletion leaves the region. With
// nil ORIGIN, TEXT is the stripped string and offsets start at zero.
// INDICES names the state before each escape and after the last. TAIL is
// the length of the unfinished sequence, still present for face application.
defsubr! { name = "romacs--ansi-color", gnu = "romacs:ansi-color", effect = Pure,
fn romacs_ansi_color(cx, string: Value, state: Value, origin: Value, preserve: Value, sequences: Value, parameters: Value) {
    cx.quittable(|cx| {
        let source = cx.string_view(string)?;
        let bytes = source.bytes();
        let multi = source.is_multibyte();
        let mut scan = Scanner { sequences, parameters, style: Style::read(cx, state)?, fallback: None, tail: 0 };
        let mut chunk = Chunk::default();
        let mut at = 0;
        let mut pos = origin.index_value().unwrap_or(0);
        let mut steps = Steps::default();
        if state != Value::NIL { chunk.remember(scan.style); }
        while let Some(range) = scan.next(cx, bytes, at)? {
            if steps.tick() { cx.native_poll()?; }
            pos += data::LispString::encoding(&bytes[at..range.start], multi).0;
            let end = checked_fixnum(pos + range.len())?;
            chunk.spans.extend([checked_fixnum(pos)?, end, end]);
            if origin == Value::NIL { chunk.copy(cx, string, bytes, at..range.start); }
            if preserve != Value::NIL { pos += range.len(); }
            at = range.end;
            if state != Value::NIL { chunk.remember(scan.style); }
        }
        if origin == Value::NIL { chunk.copy(cx, string, bytes, at..bytes.len()); }
        chunk.result(cx, origin == Value::NIL, multi, scan.tail)
    })
}}
