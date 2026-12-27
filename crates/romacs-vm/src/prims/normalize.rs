//! Unicode normalization for plain strings. Raw characters separate runs.
use super::{Fault, Value};
use crate::lstring::{StrView, char_string};
use crate::quit::{NativeStop, Steps};
use icu_normalizer::{ComposingNormalizerBorrowed as Compose, DecomposingNormalizerBorrowed as Decompose};

enum Form {
    Compose(Compose<'static>),
    Decompose(Decompose<'static>),
}

enum Fallback {
    Poll,
    Tables,
}

// ICU4X 2.3 has Unicode 17. These are precisely the characters added in
// UnicodeData 18 with nonzero combining class or compatibility decomposition.
// Drop this guard once the pinned normalizer covers Unicode 18.
fn needs_tables(code: u32, compatibility: bool) -> bool {
    matches!(code, 0x05c8..=0x05c9 | 0x1ade..=0x1adf | 0x1aec..=0x1af0 |
        0x10ecb..=0x10ecf | 0x10ef0..=0x10ef9 | 0x1d127..=0x1d128 |
        0x1d250..=0x1d252 | 0x1d25b..=0x1d25c | 0x1d25f | 0x1d280..=0x1d281)
        || compatibility && matches!(code, 0x0558 | 0x058b..=0x058c | 0x209d..=0x209f |
            0x107bb..=0x107bf | 0x1b123..=0x1b126 | 0x1d6a6 | 0x1df95 | 0x1dfcd..=0x1dfff)
}

// Return a fresh multibyte STRING normalized to FORM (NFC, NFD, NFKC or NFKD).
// Return nil when Lisp must handle text properties or newer Unicode data.
defsubr! { name = "romacs--normalize-string", gnu = "romacs:unicode", effect = Pure,
fn romacs_normalize_string(cx, string: Value, form: Value) {
    let (form, compatibility) = match cx.symbol_name(form)?.as_str() {
        "NFC" => (Form::Compose(Compose::new_nfc()), false),
        "NFD" => (Form::Decompose(Decompose::new_nfd()), false),
        "NFKC" => (Form::Compose(Compose::new_nfkc()), true),
        "NFKD" => (Form::Decompose(Decompose::new_nfkd()), true),
        _ => return Err(Fault::Error("Unknown Unicode normalization form".into())),
    };
    let part = cx.concat_part(string).ok_or_else(|| Fault::Wrong("stringp", string))?;
    if part.properties.is_some_and(|p| !p.is_empty()) { return Ok(Value::NIL); }
    if !part.multibyte { return super::str::widen_string(cx, string); }
    cx.quittable(|cx| {
        let mut stop = cx.native_stop();
        loop {
            let view = cx.string_ref(string).ok_or_else(|| Fault::Wrong("stringp", string))?;
            match normalize(view, &form, compatibility, &stop) {
                Ok(out) => return Ok(cx.make_multibyte_string(out.bytes, out.chars, out.utf8)),
                Err(Fallback::Tables) => return Ok(Value::NIL),
                Err(Fallback::Poll) => cx.native_poll()?,
            }
            stop = NativeStop::never();
        }
    })
}}

struct Output {
    bytes: Vec<u8>,
    chars: usize,
    utf8: bool,
}

impl Output {
    fn append(&mut self, iter: impl Iterator<Item = char>, stop: &NativeStop) -> Result<(), Fallback> {
        let mut steps = Steps::default();
        for ch in iter {
            if steps.tick() && stop.due() { return Err(Fallback::Poll); }
            self.bytes.extend_from_slice(ch.encode_utf8(&mut [0; 4]).as_bytes());
            self.chars += 1;
        }
        Ok(())
    }
}

fn normalize(view: StrView<'_>, form: &Form, compatibility: bool, stop: &NativeStop) -> Result<Output, Fallback> {
    let mut out = Output { bytes: Vec::with_capacity(view.bytes().len()), chars: 0, utf8: true };
    let mut input = view.chars();
    let mut steps = Steps::default();
    loop {
        // ICU can read an entire combining sequence before yielding anything.
        let mut raw = Ok(None);
        let run = input.by_ref().map_while(|code| {
            if steps.tick() && stop.due() {
                raw = Err(Fallback::Poll);
                return None;
            }
            if code >= 0x0558 && needs_tables(code, compatibility) {
                raw = Err(Fallback::Tables);
                return None;
            }
            let ch = char::from_u32(code);
            if ch.is_none() { raw = Ok(Some(code)); }
            ch
        }).fuse();
        match form {
            Form::Compose(n) => out.append(n.normalize_iter(run), stop)?,
            Form::Decompose(n) => out.append(n.normalize_iter(run), stop)?,
        }
        let Some(code) = raw? else { return Ok(out); };
        let mut encoded = [0; 5];
        let width = char_string(code, &mut encoded);
        out.bytes.extend_from_slice(&encoded[..width]);
        out.chars += 1;
        out.utf8 = false;
    }
}
