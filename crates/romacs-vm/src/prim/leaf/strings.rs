//! Lisp string views, construction and mutation. Borrowed views stay inside the leaf.
use super::{Fault, Leaf, Value, Vm, data};
use crate::prim::Out;

/// The encoding facts and annotations a concat source already holds.
pub(crate) struct ConcatPart<'a> {
    pub(crate) bytes: &'a [u8],
    pub(crate) chars: usize,
    pub(crate) multibyte: bool,
    // False for an octet vector whose bytes have no stored ASCII flag.
    pub(crate) ascii: bool,
    pub(crate) utf8: bool,
    pub(crate) properties: Option<&'a data::StringProperties>,
}

impl Leaf<'_> {
    pub fn string(&mut self, text: &str) -> Value {
        self.vm
            .allocate_object(data::Object::String(Box::new(data::LispString::new(text))))
    }

    /// Whether `string_view`, `string_bytes` and the other text readers
    /// accept V, with nothing copied and no error built: `is_string`, and
    /// for an executable-image string, its pages readable and its text
    /// valid.
    pub fn is_readable_string(&self, v: Value) -> bool {
        self.vm.str_view(v).is_some()
    }
    /// String V's text, borrowed: nothing copied, None for a value that
    /// is no readable string (`is_readable_string`).
    #[inline]
    pub(crate) fn string_ref(&self, v: Value) -> Option<crate::lstring::StrView<'_>> {
        self.vm.str_view(v)
    }
    pub fn string_view(
        &self,
        v: Value,
    ) -> std::result::Result<crate::lstring::OwnedStr, Fault> {
        self.vm
            .str_view(v)
            .map(crate::lstring::OwnedStr::copy)
            .ok_or_else(|| Fault::Wrong("stringp", v))
    }
    /// String V's text from character FROM on, through its own cursor
    /// (`Vm::str_view_from`), borrowed.
    pub(crate) fn string_view_from(&self, v: Value, from: usize) -> std::result::Result<crate::lstring::StrView<'_>, Fault> {
        self.vm.str_view_from(v, from).ok_or_else(|| Fault::Wrong("stringp", v))
    }
    /// String V's length in characters and whether it is multibyte, with
    /// nothing copied.
    pub(crate) fn string_shape(&self, v: Value) -> std::result::Result<(usize, bool), Fault> {
        self.vm.str_view(v).map(|view| (view.chars, view.multibyte)).ok_or_else(|| Fault::Wrong("stringp", v))
    }
    /// The character at index N of string V, read through the string's
    /// own cursor (`Vm::str_view_from`), with nothing copied; None past
    /// the end.
    pub(crate) fn string_char(&self, v: Value, n: usize) -> std::result::Result<Option<u32>, Fault> {
        Ok(self.vm.str_view_from(v, n).ok_or_else(|| Fault::Wrong("stringp", v))?.chars().next())
    }
    /// GNU string-lessp's order, compared in place: a symbol orders by
    /// its name, a string by its characters.
    pub(crate) fn string_order(&self, a: Value, b: Value) -> std::result::Result<std::cmp::Ordering, Fault> {
        self.with_text(a, |a| self.with_text(b, |b| a.chars().cmp(b.chars())))?
    }
    /// Compare long prefixes by character, including when one side is
    /// unibyte. Release the two views before raising the quit.
    pub(crate) fn string_order_polled(&mut self, a: Value, b: Value) -> std::result::Result<std::cmp::Ordering, Fault> {
        use std::cmp::Ordering;
        const PART: usize = 1 << 14;
        let order = self.with_text(a, |x| self.with_text(b, |y| {
            let common = x.len().min(y.len());
            if common <= PART { return Some(x.chars().cmp(y.chars())); }
            // For two strings with one byte per character, byte order
            // is character order, even across ASCII and unibyte text.
            if x.len() == x.bytes.len() && y.len() == y.bytes.len() {
                for start in (0..common).step_by(PART) {
                    if start != 0 && self.vm.native_stop_due() { return None; }
                    let end = common.min(start + PART);
                    let order = x.bytes[start..end].cmp(&y.bytes[start..end]);
                    if order != Ordering::Equal { return Some(order); }
                }
                return Some(x.len().cmp(&y.len()));
            }
            let (mut left, mut right) = (x.chars(), y.chars());
            for start in (0..common).step_by(PART) {
                if start != 0 && self.vm.native_stop_due() { return None; }
                let order = left.by_ref().take(PART).cmp(right.by_ref().take(PART));
                if order != Ordering::Equal { return Some(order); }
            }
            Some(x.len().cmp(&y.len()))
        }))??;
        if let Some(order) = order { return Ok(order); }
        self.native_poll()?;
        self.string_order(a, b)
    }
    /// GNU string-equal's test (fns.c:339) on V and W as text, a symbol by
    /// its name: the same character count, byte count and bytes, read in
    /// place, with nothing copied but an escaped symbol name's decoding.
    pub(crate) fn string_equal(&self, v: Value, w: Value) -> std::result::Result<bool, Fault> {
        self.with_text(v, |a| self.with_text(w, |b| (a.chars, a.bytes) == (b.chars, b.bytes)))?
    }
    /// F of V's text, read where it lies: a symbol's name as `symbol-name`
    /// gives it (`read_symbol_name`), or a string's.
    pub(crate) fn with_text<R>(&self, v: Value, f: impl FnOnce(crate::lstring::StrView<'_>) -> R) -> std::result::Result<R, Fault> {
        // A string first: the common case, and no symbol is one.
        if let Some(view) = self.vm.str_view(v) { return Ok(f(view)); }
        match self.symbol_key(v) {
            Some(key) => Ok(self.read_symbol_name(v, key, f)),
            None => Err(Fault::Wrong("stringp", v)),
        }
    }

    pub fn make_string(&mut self, bytes: impl Into<data::StrBytes>, multibyte: bool) -> Value {
        self.vm.make_lisp_string(bytes, multibyte)
    }
    pub fn make_multibyte_string(&mut self, bytes: impl Into<data::StrBytes>, chars: usize, utf8: bool) -> Value {
        self.vm.make_multibyte_lisp_string(bytes, chars, utf8)
    }
    pub fn byte_string(&mut self, bytes: &[u8]) -> Value {
        self.vm.byte_string(bytes)
    }
    /// Owned Unicode text; non-ASCII unibyte data requires `string_bytes`.
    pub fn string_text(&self, v: Value) -> std::result::Result<String, Fault> {
        self.vm
            .str_view(v)
            .ok_or_else(|| Fault::Wrong("stringp", v))?
            .as_str()
            .map(str::to_owned)
            .ok_or_else(|| Fault::NotUnicode(v))
    }
    /// Owned storage bytes (UTF-8 for multibyte strings, raw for unibyte).
    pub fn string_bytes(&self, v: Value) -> std::result::Result<Vec<u8>, Fault> {
        self.vm
            .str_view(v)
            .map(|view| view.bytes().to_vec())
            .ok_or_else(|| Fault::Wrong("stringp", v))
    }
    /// GNU `fetch_string_char_advance` at byte offset AT of the string V
    /// as it is NOW, without copying it: the raw byte on unibyte storage,
    /// `STRING_CHAR` on multibyte. Returns the code and its byte width, or
    /// None when V is no longer a string or AT is not the start of a
    /// whole character in it. A caller that saved AT across Lisp gets
    /// None, never a panic, if that Lisp changed the string's bytes.
    pub fn string_char_at(&self, v: Value, at: usize) -> Option<(u32, usize)> {
        let view = self.vm.str_view(v)?;
        let bytes = view.bytes().get(at..).filter(|b| !b.is_empty())?;
        if !view.is_multibyte() {
            return Some((u32::from(bytes[0]), 1));
        }
        let width = match bytes[0] {
            0x00..=0x7f => 1,
            0xc0..=0xdf => 2,
            0xe0..=0xef => 3,
            0xf0..=0xf7 => 4,
            0xf8 => 5,
            _ => return None,
        };
        let whole = bytes.get(..width)?;
        whole[1..].iter().all(|b| b & 0xc0 == 0x80).then(|| crate::lstring::string_char(whole))
    }
    pub(crate) fn concat_part(&self, value: Value) -> Option<ConcatPart<'_>> {
        match self.vm.object_if(value) {
            Some(data::Object::String(s) | data::Object::RawString(s)) => Some(ConcatPart {
                bytes: s.bytes(), chars: s.len(), multibyte: s.is_multibyte(),
                ascii: s.is_ascii(), utf8: s.is_utf8(), properties: Some(&s.properties),
            }),
            Some(data::Object::Bytes(bytes)) => Some(ConcatPart {
                bytes, chars: bytes.len(), multibyte: false, ascii: false, utf8: false, properties: None,
            }),
            None => self.vm.str_view(value).map(|view| ConcatPart {
                bytes: view.bytes(), chars: view.len(), multibyte: view.is_multibyte(),
                ascii: !view.is_multibyte(), utf8: true, properties: None,
            }),
            _ => None,
        }
    }
    pub(crate) fn concat_stop_due(&self) -> bool {
        self.vm.own_stop_due()
    }
    pub(crate) fn concat_result(&mut self, string: data::LispString) -> Value {
        let object = string.into_concat_object(self.vm);
        self.vm.allocate_object(object)
    }

    pub fn concat_ascii(&mut self, args: &[Value]) -> Option<Value> {
        if args.len() <= crate::prim::LEAF_ARGUMENTS && let Some(string) = self.inline_ascii(args) {
            return Some(self.concat_result(string));
        }
        self.concat_ascii_joined::<false>(args, None).unwrap_or_else(|_| unreachable!())
    }

    /// Plain strings that fit in the result's inline storage need neither a
    /// sizing pass nor property assembly. Decline before spilling to the heap.
    fn inline_ascii(&self, args: &[Value]) -> Option<data::LispString> {
        let mut bytes = data::StrBytes::new();
        let mut multibyte = false;
        for &arg in args {
            let (data::Object::String(s) | data::Object::RawString(s)) = self.vm.objects.private_slot(arg)? else {
                return None;
            };
            if !s.is_ascii() || !s.properties.is_absent() || s.bytes().len() > data::INLINE_BYTES - bytes.len() {
                return None;
            }
            multibyte |= s.is_multibyte();
            bytes.extend_from_slice(s.bytes());
        }
        Some(data::LispString::from_ascii(bytes, multibyte))
    }

    /// Join ASCII parts, or return None to use concat's general path.
    /// The result-list caller can stop while assembling its long output.
    pub fn concat_ascii_joined<const POLL: bool>(&mut self, args: &[Value], separator: Option<Value>)
        -> std::result::Result<Option<Value>, Fault> {
        use crate::quit::{KERNEL_CHUNK, POLL_STEPS};
        let part = |value| self.concat_part(value).filter(|part| part.ascii)
            .map(|part| (part.bytes, part.properties, part.multibyte));
        let separator = match separator {
            Some(value) => {
                let Some(separator) = part(value) else { return Ok(None); };
                separator
            }
            None => (&[][..], None, false),
        };
        let mut multibyte = args.len() > 1 && separator.2;
        let mut size = separator.0.len().saturating_mul(args.len().saturating_sub(1));
        for (index, &arg) in args.iter().enumerate() {
            if POLL && index != 0 && index.is_multiple_of(POLL_STEPS as usize) && self.vm.own_stop_due() {
                self.quittable(Self::native_poll)?;
                return Ok(None);
            }
            let Some((text, _, multi)) = part(arg) else { return Ok(None); };
            multibyte |= multi;
            size = size.saturating_add(text.len());
        }
        let mut bytes = data::StrBytes::with_capacity(size);
        let mut properties = data::StringProperties::default();
        let mut append = |(text, props, _): (&[u8], Option<&data::StringProperties>, bool)| {
            if let Some(props) = props.filter(|props| !props.is_empty()) { properties.append_at(bytes.len(), props); }
            if POLL && text.len() > KERNEL_CHUNK {
                for (index, chunk) in text.chunks(KERNEL_CHUNK).enumerate() {
                    if index != 0 && self.vm.own_stop_due() { return false; }
                    bytes.extend_from_slice(chunk);
                }
            } else {
                bytes.extend_from_slice(text);
            }
            true
        };
        for (index, &arg) in args.iter().enumerate() {
            if index > 0 && ((POLL && index.is_multiple_of(POLL_STEPS as usize) && self.vm.own_stop_due())
                || !append(separator))
                || !append(part(arg).expect("validated ASCII argument"))
            {
                self.quittable(Self::native_poll)?;
                return Ok(None);
            }
        }
        let mut string = data::LispString::from_ascii(bytes, multibyte);
        let len = string.bytes().len();
        string.properties = properties.into_for_len(len);
        Ok(Some(self.concat_result(string)))
    }

    pub fn clear_string(&mut self, value: Value) -> std::result::Result<Value, Fault> {
        if Vm::image_value(value) { return Err(self.read_only(value)); }
        self.vm.display_state.string_written(value);
        let bytes = self.string_ref(value).ok_or_else(|| Fault::Wrong("stringp", value))?.bytes.len();
        // The old text is wiped where it lies, not only replaced.
        let i = self.writable_object(value)?;
        let entry = self.vm.objects.unlogged_entry_mut(i);
        match entry {
            data::Object::String(string) | data::Object::RawString(string) => string.wipe(),
            data::Object::Bytes(old) => zeroize::Zeroize::zeroize(old),
            _ => {}
        }
        *entry = data::Object::Bytes(vec![0; bytes]);
        Ok(Value::NIL)
    }

    pub fn fill_string(&mut self, value: Value, code: u32) -> std::result::Result<Value, Fault> {
        if Vm::image_value(value) { return Err(self.read_only(value)); }
        let view = self.string_ref(value).ok_or_else(|| Fault::Wrong("stringp", value))?;
        let mut encoded = [0; 5];
        let width = if view.multibyte {
            crate::lstring::char_string(code, &mut encoded)
        } else {
            encoded[0] = crate::lstring::low_byte(code);
            1
        };
        if view.chars.checked_mul(width) != Some(view.bytes.len()) {
            return Err(Fault::Error("Attempt to change byte length of a string".into()));
        }
        let count = view.chars;
        if matches!(self.vm.object_if(value), Some(data::Object::Bytes(_))) {
            let bytes = self.quittable(|cx| {
                cx.unless_stopped(|stop| repeat_fill_bytes(&encoded[..1], count, stop))?
            })?;
            self.vm.display_state.string_written(value);
            if let data::Object::Bytes(old) = self.object_mut(value)? { *old = bytes; }
            return Ok(value);
        }
        let (multibyte, rebuild_props) = match self.vm.object_if(value) {
            Some(data::Object::String(s) | data::Object::RawString(s)) => {
                (s.is_multibyte(), s.is_multibyte() && !s.properties.is_empty() && !(s.is_ascii() && width == 1))
            }
            _ => return Err(Fault::Wrong("stringp", value)),
        };
        let (bytes, new_props) = self.quittable(|cx| {
            let new_props = if rebuild_props { Some(cx.rebuild_filled_properties_polled(value, width)?) } else { None };
            let bytes = cx.unless_stopped(|stop| repeat_fill_bytes(&encoded[..width], count, stop))??;
            Ok((bytes, new_props))
        })?;
        self.vm.display_state.string_written(value);
        let old = self.object_mut(value)?;
        let (data::Object::String(s) | data::Object::RawString(s)) = old else {
            return Err(Fault::Wrong("stringp", value));
        };
        let mut string = if multibyte {
            let utf8 = count == 0 || std::str::from_utf8(&encoded[..width]).is_ok();
            data::LispString::from_multibyte(bytes, count, utf8)
        } else if count == 0 || encoded[0] < 128 {
            data::LispString::from_ascii(bytes, false)
        } else {
            data::LispString::from_bytes(bytes, false)
        };
        string.properties = new_props.unwrap_or_else(|| std::mem::take(&mut s.properties));
        *old = data::string_object(string);
        Ok(value)
    }

    /// GNU editfns.c Fpropertize: `Fcopy_sequence (STRING)` (bytes,
    /// multibyteness and existing text properties), then
    /// `Fadd_text_properties` over the whole copy, one property at a time
    /// in PROPERTIES order. A key already present keeps its place (its
    /// stamp) and takes the new value; a new key goes first, as
    /// textprop.c `add_properties` prepends it.
    pub fn propertized_copy(
        &mut self,
        string: Value,
        properties: &[(crate::properties::Key, Value)],
    ) -> std::result::Result<Value, Fault> {
        let view = self.string_ref(string).ok_or_else(|| Fault::Wrong("stringp", string))?;
        let mut copy = data::LispString::from_bytes(data::StrBytes::from_slice(view.bytes), view.multibyte);
        if let Some(data::Object::String(s) | data::Object::RawString(s)) = self.vm.object_if(string) {
            copy.properties = s.properties.clone();
        }
        let len = copy.bytes().len();
        if len > 0 && !properties.is_empty() {
            let uninterned = properties.iter().any(|(k, _)| self.vm.is_uninterned_key(*k));
            let pairs: Vec<_> = properties.iter().map(|&(k, v)| (crate::store_val::store_key(k), self.vm.intern_store_val(v), romacs_store::Typed::None)).collect();
            copy.properties.put_pairs(len, 0..len, &pairs, uninterned);
        }
        let object = self.vm.string_object(copy);
        Ok(self.vm.allocate_object(object))
    }

    fn rebuild_filled_properties_polled(&mut self, value: Value, width: usize) -> std::result::Result<data::StringProperties, Fault> {
        let mut stop = self.native_stop();
        loop {
            let built = match self.vm.object_if(value) {
                Some(data::Object::String(s) | data::Object::RawString(s)) => rebuild_filled_properties(s, width, &stop),
                _ => return Err(Fault::Wrong("stringp", value)),
            };
            if let Some(props) = built { return Ok(props); }
            self.native_poll()?;
            stop = crate::quit::NativeStop::never();
        }
    }

    /// A copy of STRING's characters before TO, already validated.
    pub(crate) fn string_prefix(&mut self, string: Value, to: usize) -> Out {
        let Some(source @ (data::ArraySource::String(_) | data::ArraySource::Plain(_))) = self.vm.array_source(string) else {
            return Err(Fault::Wrong("arrayp", string));
        };
        let copied = source.copy(0..to);
        let result = self.vm.copied(copied);
        Ok(self.vm.allocate_object(result))
    }
}

/// Rebuild property runs from immutable OLD with periodic quit checks so a
/// quit leaves the original string and its properties untouched.
fn rebuild_filled_properties(
    old: &data::LispString,
    width: usize,
    stop: &crate::quit::NativeStop,
) -> Option<data::StringProperties> {
    let bytes = old.bytes();
    let uninterned = old.properties.has_uninterned_key();
    let mut runs = old.properties.runs().runs();
    let empty = romacs_store::PropSet::default();
    let mut current = (0usize, &empty);
    let mut rebuilt = Vec::with_capacity(old.properties.runs().count());
    let (mut at, mut next_poll) = (0usize, crate::quit::KERNEL_CHUNK);
    while at < bytes.len() {
        while current.0 <= at {
            current = runs.next().map_or((usize::MAX, &empty), |(len, set)| (current.0 + len, set));
        }
        let mut span = 0usize;
        while at < bytes.len() && at < current.0 {
            if at >= next_poll {
                next_poll = at + crate::quit::KERNEL_CHUNK;
                if stop.due() { return None; }
            }
            at += crate::lstring::string_char(&bytes[at..]).1;
            span += width;
        }
        rebuilt.push((span, current.1.clone()));
    }
    let rebuilt = romacs_store::Runs::from_runs(rebuilt);
    if rebuilt.props_is_empty() {
        let mut cleared = old.properties.clone();
        cleared.set_props(bytes.len(), 0..bytes.len(), empty, uninterned);
        return Some(cleared);
    }
    Some(data::StringProperties::from_runs(rebuilt, uninterned))
}

fn repeat_fill_bytes(
    unit: &[u8],
    count: usize,
    stop: &crate::quit::NativeStop,
) -> Option<std::result::Result<Vec<u8>, Fault>> {
    let Some(total) = count.checked_mul(unit.len()) else {
        return Some(Err(Fault::Error("Memory exhausted".into())));
    };
    if total == 0 {
        return Some(Ok(Vec::new()));
    }
    let mut out = Vec::new();
    if out.try_reserve_exact(total).is_err() {
        return Some(Err(Fault::Error("Memory exhausted".into())));
    }
    let chunk_chars = (crate::quit::KERNEL_CHUNK / unit.len()).max(1);
    if unit.len() == 1 {
        let mut rem = total;
        while rem > 0 {
            let n = rem.min(crate::quit::KERNEL_CHUNK);
            out.resize(out.len() + n, unit[0]);
            rem -= n;
            if rem > 0 && stop.due() { return None; }
        }
    } else if count <= chunk_chars {
        out.extend_from_slice(unit);
        while out.len() < total {
            let take = out.len().min(total - out.len());
            out.extend_from_within(..take);
        }
    } else {
        let chunk = unit.repeat(chunk_chars);
        let mut rem = count;
        while rem >= chunk_chars {
            out.extend_from_slice(&chunk);
            rem -= chunk_chars;
            if rem > 0 && stop.due() { return None; }
        }
        if rem > 0 {
            out.extend_from_slice(&chunk[..rem * unit.len()]);
        }
    }
    Some(Ok(out))
}

#[cfg(test)]
mod fill_tests {
    use super::{Fault, Leaf};
    use crate::{QuitSignal, Value, Vm, data};

    #[test]
    fn fillarray_preserves_properties_uninterned_flags_identity_and_invalidation() {
        let mut vm = Vm::new();
        let out = vm.eval_source_raw(
            r#"(let* ((s (copy-sequence "a€b€c€"))
                      (k (make-symbol "u"))
                      (alias s))
                 (put-text-property 0 1 k 'p0 s)
                 (put-text-property 1 2 k 'p1 s)
                 (put-text-property 2 4 k 'p2 s)
                 (put-text-property 4 6 k 'p3 s)
                 (let ((res (fillarray s ?é)))
                   (list (eq res alias)
                         (equal res "éééééé")
                         (get-text-property 0 k res)
                         (get-text-property 1 k res)
                         (get-text-property 2 k res)
                         (get-text-property 3 k res)
                         (get-text-property 4 k res)
                         (get-text-property 5 k res))))"#,
        ).unwrap();
        assert_eq!(vm.display(out).unwrap(), "(t t p0 p1 p2 p2 p3 p3)");
        let val = vm.eval_source_raw(
            r#"(let ((s (copy-sequence "a€")) (k (make-symbol "u")))
                 (put-text-property 1 2 k 1 s) (fillarray s ?é) s)"#,
        ).unwrap();
        let data::Object::String(s) = vm.object(val).unwrap() else { panic!("expected String") };
        assert!(s.properties.has_uninterned_key());
        assert!(s.properties.has_intervals());
        let cleared = vm.eval_source_raw(
            r#"(let ((s (copy-sequence "a€")))
                 (put-text-property 0 2 'a 1 s)
                 (remove-text-properties 0 2 '(a nil) s)
                 (fillarray s ?é) s)"#,
        ).unwrap();
        let data::Object::String(c) = vm.object(cleared).unwrap() else { panic!("expected String") };
        assert!(c.properties.has_intervals());
        let err = vm.eval_source_raw(
            r#"(condition-case e (fillarray (copy-sequence "a€") ?a) (error (car e)))"#,
        ).unwrap();
        assert_eq!(vm.display(err).unwrap(), "error");
        let _ = Value::NIL;
    }

    #[test]
    fn fill_string_quit_leaves_string_and_properties_untouched() {
        let mut vm = Vm::new();
        let signal = std::sync::Arc::new(QuitSignal::new());
        vm.share_quit_signal(signal.clone());
        vm.enter_busy();
        let s = vm.eval_source_raw(
            r"(let ((s (make-string 50000 ?λ))) (put-text-property 0 1 'face 'a s) (setq r4-q s) s)",
        ).unwrap();
        let quit = vm.eval_source_raw("'quit").unwrap();
        assert!(signal.interrupt());
        let outcome = Leaf::new(&mut vm).fill_string(s, u32::from('é'));
        assert!(matches!(outcome, Err(Fault::Signal(cond, _)) if cond == quit));
        let check = vm.eval_source_raw(
            "(list (= (aref r4-q 0) ?λ) (= (aref r4-q 49999) ?λ) (get-text-property 0 'face r4-q))",
        ).unwrap();
        assert_eq!(vm.display(check).unwrap(), "(t t a)");
        // Quit during large raw-byte multibyte fill (#x3fffff) leaves original untouched (R4-F5).
        let raw_s = vm.eval_source_raw("(let ((s (make-string 50000 ?λ))) (setq r4-rq s) s)").unwrap();
        assert!(signal.interrupt());
        let outcome = Leaf::new(&mut vm).fill_string(raw_s, 0x3f_ffff);
        assert!(matches!(outcome, Err(Fault::Signal(cond, _)) if cond == quit));
        assert_eq!(vm.eval_source_raw("(= (aref r4-rq 0) ?λ)").unwrap(), Value::TRUE);
        // Quit during large Object::Bytes unibyte fill leaves original bytes untouched.
        let byte_s = vm.allocate_object(data::Object::Bytes(vec![0x80; 50_000]));
        assert!(signal.interrupt());
        let outcome = Leaf::new(&mut vm).fill_string(byte_s, 0x41);
        assert!(matches!(outcome, Err(Fault::Signal(cond, _)) if cond == quit));
        let data::Object::Bytes(b) = vm.object(byte_s).unwrap() else { panic!("expected Bytes") };
        assert_eq!((b[0], b[49_999]), (0x80, 0x80));
    }

    #[test]
    fn fill_string_raw_byte_and_utf8_metadata_match_without_rescan() {
        let mut vm = Vm::new();
        // Raw-byte fill (#x3fffff, 2 bytes in multibyte) produces RawString with is_utf8() == false.
        let raw = vm.eval_source_raw("(let ((s (make-string 20000 ?λ))) (fillarray s #x3fffff) s)").unwrap();
        let data::Object::RawString(rs) = vm.object(raw).unwrap() else { panic!("expected RawString") };
        assert_eq!(rs.len(), 20_000);
        assert!(rs.is_multibyte());
        assert!(!rs.is_utf8());
        let chars = vm.eval_source_raw("(let ((s (make-string 20000 ?λ))) (fillarray s #x3fffff) (list (aref s 0) (aref s 19999)))").unwrap();
        assert_eq!(vm.display(chars).unwrap(), "(4194303 4194303)");
        // Valid UTF-8 fill (?é) produces String with is_utf8() == true.
        let utf8 = vm.eval_source_raw("(let ((s (make-string 20000 ?λ))) (fillarray s ?é) s)").unwrap();
        let data::Object::String(us) = vm.object(utf8).unwrap() else { panic!("expected String") };
        assert_eq!(us.len(), 20_000);
        assert!(us.is_multibyte());
        assert!(us.is_utf8());
    }
}
