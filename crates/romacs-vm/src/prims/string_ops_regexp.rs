//! Native `replace-regexp-in-string` core (`romacs--replace-regexp-in-string`)
//! behind `lisp/elisp/subr.el`.
use super::string_ops::{
    PieceBuilder, char_to_byte, find_literal_matches, is_plain_ascii_literal, run_string_match,
    slice_bytes, string_props,
};
use super::{Fault, Leaf, Out, Value};
use crate::lstring::{BYTE8_OFFSET, StrView};
use crate::quit::Steps;
use std::ops::Range;

const INVALID_BACKSLASH: &str = "Invalid use of `\\' in replacement text";

#[derive(Clone, Copy)]
enum RepPiece {
    Literal(usize, usize),
    Whole,
    Group(usize),
}

fn invalid_backslash_fault(cx: &mut Leaf<'_>) -> Fault {
    let template = cx.string(INVALID_BACKSLASH);
    match cx.format_message(template, &[]) {
        Ok(text) => {
            let data = cx.cons(text, Value::NIL);
            Fault::Signal(cx.intern("error"), data)
        }
        Err(fault) => fault,
    }
}

fn parse_rep_template(cx: &mut Leaf<'_>, rep: Value) -> Result<Vec<RepPiece>, Fault> {
    let bytes = cx.string_ref(rep).ok_or_else(|| Fault::Wrong("stringp", rep))?.bytes.to_vec();
    let mut pieces = Vec::new();
    let mut last = 0usize;
    let mut i = 0usize;
    while i < bytes.len() {
        if bytes[i] != b'\\' { i += 1; continue; }
        let Some(&next) = bytes.get(i + 1) else { return Err(invalid_backslash_fault(cx)); };
        match next {
            b'?' => { i += 2; }
            b'\\' => {
                pieces.push(RepPiece::Literal(last, i + 1));
                i += 2;
                last = i;
            }
            b'&' => {
                if last < i { pieces.push(RepPiece::Literal(last, i)); }
                pieces.push(RepPiece::Whole);
                i += 2;
                last = i;
            }
            b'1'..=b'9' => {
                if last < i { pieces.push(RepPiece::Literal(last, i)); }
                pieces.push(RepPiece::Group(usize::from(next - b'0')));
                i += 2;
                last = i;
            }
            _ => return Err(invalid_backslash_fault(cx)),
        }
    }
    if last < bytes.len() { pieces.push(RepPiece::Literal(last, bytes.len())); }
    Ok(pieces)
}

struct CaseClassifier {
    // Bit 0: word syntax; Bit 1: uppercase; Bit 2: lowercase.
    ascii: [u8; 128],
}

impl CaseClassifier {
    fn new(cx: &mut Leaf<'_>) -> Result<Self, Fault> {
        let codes: Vec<u32> = (0u32..128).collect();
        let defaults: Vec<u8> = codes.iter().map(|&c| {
            match romacs_regex::standard_syntax_class_for_code(c) {
                romacs_regex::SyntaxClass::Word => 1,
                romacs_regex::SyntaxClass::Symbol => 2,
                _ => 0,
            }
        }).collect();
        let words = cx.casing_word_flags(&codes, &defaults)?;
        let downcased = cx.case_mapping_characters(&codes, true)?;
        let upcased = cx.case_mapping_characters(&codes, false)?;
        let mut ascii = [0u8; 128];
        for i in 0..128 {
            let c = u32::try_from(i).unwrap_or(0);
            let mut bits = u8::from(words[i]);
            if downcased[i] != c { bits |= 2; }
            if upcased[i] != c { bits |= 4; }
            ascii[i] = bits;
        }
        Ok(Self { ascii })
    }

    fn classify_ascii(&self, bytes: &[u8]) -> u8 {
        let mut prev_word = (self.ascii[usize::from(b'\n')] & 1) != 0;
        let (mut lowercase, mut uppercase, mut multiletter, mut nonupper_init) = (false, false, false, false);
        for &b in bytes {
            let bits = self.ascii[usize::from(b)];
            let upper = (bits & 2) != 0;
            if !upper && (bits & 4) != 0 {
                lowercase = true;
                if prev_word { multiletter = true; } else { nonupper_init = true; }
            } else if upper {
                uppercase = true;
                if prev_word { multiletter = true; }
            } else if !prev_word {
                nonupper_init = true;
            }
            prev_word = (bits & 1) != 0;
        }
        if !lowercase && multiletter { 1 }
        else if !nonupper_init && multiletter { 2 }
        else { u8::from(!nonupper_init && uppercase) }
    }

    fn classify_direct(cx: &mut Leaf<'_>, bytes: &[u8], multibyte: bool) -> Result<u8, Fault> {
        if bytes.is_empty() { return Ok(0); }
        let matched: Vec<u32> = StrView { bytes, chars: 0, multibyte }.chars().collect();
        let mut raw_codes = Vec::with_capacity(matched.len() + 1);
        raw_codes.push(u32::from(b'\n'));
        raw_codes.extend_from_slice(&matched);
        let defaults: Vec<u8> = raw_codes.iter().map(|&c| {
            match romacs_regex::standard_syntax_class_for_code(c) {
                romacs_regex::SyntaxClass::Word => 1,
                romacs_regex::SyntaxClass::Symbol => 2,
                _ => 0,
            }
        }).collect();
        let words = cx.casing_word_flags(&raw_codes, &defaults)?;
        let mapped: Vec<u32> = matched.iter().map(|&c| {
            if !multibyte && c >= 128 { c + BYTE8_OFFSET } else { c }
        }).collect();
        let (downcased, upcased) = (cx.case_mapping_characters(&mapped, true)?, cx.case_mapping_characters(&mapped, false)?);
        let (mut lowercase, mut uppercase, mut multiletter, mut nonupper_init) = (false, false, false, false);
        for (i, &code) in mapped.iter().enumerate() {
            let prev_word = words[i];
            let upper = downcased[i] != code;
            if !upper && upcased[i] != code {
                lowercase = true;
                if prev_word { multiletter = true; } else { nonupper_init = true; }
            } else if upper {
                uppercase = true;
                if prev_word { multiletter = true; }
            } else if !prev_word {
                nonupper_init = true;
            }
        }
        Ok(if !lowercase && multiletter { 1 }
           else if !nonupper_init && multiletter { 2 }
           else { u8::from(!nonupper_init && uppercase) })
    }

    fn classify(&self, cx: &mut Leaf<'_>, bytes: &[u8], multibyte: bool) -> Result<u8, Fault> {
        if bytes.is_ascii() { return Ok(self.classify_ascii(bytes)); }
        Self::classify_direct(cx, bytes, multibyte)
    }
}

const CASE_TABLE_THRESHOLD: u8 = 4;

struct ReplaceState {
    string: Value,
    rep: Value,
    in_multibyte: bool,
    rep_multibyte: bool,
    in_bytes_len: usize,
    in_plain: bool,
    literal: bool,
    fixedcase: bool,
    need_case: bool,
    case_hits: u8,
    template: Option<Vec<RepPiece>>,
    classifier: Option<CaseClassifier>,
    cached_up: Option<Value>,
    cached_init: Option<Value>,
}

impl ReplaceState {
    fn prepare_on_first_match(&mut self, cx: &mut Leaf<'_>) -> Result<bool, Fault> {
        let rep_has_bs = cx.string_ref(self.rep).is_some_and(|v| v.bytes.contains(&b'\\'));
        let rep_contributes = if !self.literal && rep_has_bs {
            let tpl = parse_rep_template(cx, self.rep)?;
            let has_lit = tpl.iter().any(|p| matches!(p, RepPiece::Literal(a, b) if a < b));
            self.template = Some(tpl);
            self.rep_multibyte && has_lit
        } else {
            self.literal = true;
            self.rep_multibyte
        };
        self.need_case = !self.fixedcase && cx.string_ref(self.rep).is_some_and(|v| v.chars != 0);
        Ok(self.in_multibyte || rep_contributes)
    }

    fn case_action_for(&mut self, cx: &mut Leaf<'_>, sub_bytes: Range<usize>) -> Result<u8, Fault> {
        if !self.need_case { return Ok(0); }
        let slice = cx.string_ref(self.string)
            .ok_or_else(|| Fault::Wrong("stringp", self.string))?
            .bytes[sub_bytes].to_vec();
        if let Some(ref cls) = self.classifier {
            return cls.classify(cx, &slice, self.in_multibyte);
        }
        if self.case_hits < CASE_TABLE_THRESHOLD {
            self.case_hits += 1;
            return CaseClassifier::classify_direct(cx, &slice, self.in_multibyte);
        }
        if slice.is_ascii() {
            let cls = CaseClassifier::new(cx)?;
            let action = cls.classify_ascii(&slice);
            self.classifier = Some(cls);
            return Ok(action);
        }
        CaseClassifier::classify_direct(cx, &slice, self.in_multibyte)
    }

    fn emit_literal_cased(&mut self, cx: &mut Leaf<'_>, out: &mut PieceBuilder, action: u8) -> Result<(), Fault> {
        let val = match action {
            1 => {
                if let Some(v) = self.cached_up { v } else {
                    let v = cx.case_convert(self.rep, false)?;
                    self.cached_up = Some(v);
                    v
                }
            }
            2 => {
                if let Some(v) = self.cached_init { v } else {
                    let v = super::capitalize::capitalized(cx, self.rep, true)?;
                    self.cached_init = Some(v);
                    v
                }
            }
            _ => self.rep,
        };
        out.append_value(cx, val)
    }

    fn emit_template_pieces(
        &self,
        cx: &Leaf<'_>,
        dst: &mut PieceBuilder,
        sub_bytes: &Range<usize>,
        groups: &[Option<(usize, usize)>],
    ) -> Result<(), Fault> {
        let Some(ref tpl) = self.template else { return Ok(()); };
        let in_v = cx.string_ref(self.string).ok_or_else(|| Fault::Wrong("stringp", self.string))?;
        let rep_v = cx.string_ref(self.rep).ok_or_else(|| Fault::Wrong("stringp", self.rep))?;
        let in_p = string_props(cx, self.string);
        let rep_p = string_props(cx, self.rep);
        for &piece in tpl {
            match piece {
                RepPiece::Literal(a, b) => dst.append_slice(rep_v.bytes, rep_v.multibyte, rep_p, a..b),
                RepPiece::Whole => dst.append_slice(in_v.bytes, in_v.multibyte, in_p, sub_bytes.clone()),
                RepPiece::Group(n) => {
                    if let Some(&(ga, gb)) = groups.get(n).and_then(Option::as_ref) {
                        let ba = char_to_byte(cx, self.string, ga, self.in_bytes_len, self.in_plain);
                        let bb = char_to_byte(cx, self.string, gb, self.in_bytes_len, self.in_plain);
                        dst.append_slice(in_v.bytes, in_v.multibyte, in_p, ba..bb);
                    }
                }
            }
        }
        Ok(())
    }

    fn emit_replacement(
        &mut self,
        cx: &mut Leaf<'_>,
        out: &mut PieceBuilder,
        sub_bytes: Range<usize>,
        groups: &[Option<(usize, usize)>],
    ) -> Result<(), Fault> {
        let action = self.case_action_for(cx, sub_bytes.clone())?;
        if self.literal {
            return self.emit_literal_cased(cx, out, action);
        }
        if action == 0 {
            return self.emit_template_pieces(cx, out, &sub_bytes, groups);
        }
        let (mut uses_in, mut has_lit) = (false, false);
        if let Some(ref tpl) = self.template {
            for &piece in tpl {
                match piece {
                    RepPiece::Literal(a, b) if a < b => has_lit = true,
                    RepPiece::Whole if !sub_bytes.is_empty() => uses_in = true,
                    RepPiece::Group(n)
                        if groups.get(n).and_then(Option::as_ref).is_some_and(|&(a, b)| a < b) =>
                    {
                        uses_in = true;
                    }
                    _ => {}
                }
            }
        }
        let mid_multi = (self.in_multibyte && uses_in) || (self.rep_multibyte && has_lit);
        let mut mid = PieceBuilder::new(32, mid_multi);
        self.emit_template_pieces(cx, &mut mid, &sub_bytes, groups)?;
        let mid_val = mid.finish(cx);
        let cased = if action == 1 { cx.case_convert(mid_val, false)? }
            else { super::capitalize::capitalized(cx, mid_val, true)? };
        out.append_value(cx, cased)
    }
}

fn resolve_subexp(cx: &mut Leaf<'_>, subexp: Value) -> Result<(usize, usize), Fault> {
    let count = cx.vm_mut().mutator.regexp.groups.len();
    let sub = if subexp == Value::NIL {
        0
    } else {
        let n = cx.bigint_value(subexp).ok_or_else(|| Fault::Wrong("integerp", subexp))?;
        let last = Value::integer(count.saturating_sub(1)).map_err(Fault::Error)?;
        usize::try_from(n).ok().filter(|&i| i < count)
            .ok_or_else(|| Fault::Range3(subexp, Value::expect_fixnum(0), last))?
    };
    let Some(range) = cx.match_group(sub) else {
        let cond = cx.intern("error");
        let msg = cx.string("replace-match subexpression does not exist");
        let data = cx.list(&[msg, subexp]);
        return Err(Fault::Signal(cond, data));
    };
    Ok(range)
}

fn replace_regexp_literal(
    cx: &mut Leaf<'_>,
    state: &mut ReplaceState,
    pat_bytes: &[u8],
    start_char: usize,
) -> Out {
    let start_byte = char_to_byte(cx, state.string, start_char, state.in_bytes_len, state.in_plain);
    let matches = find_literal_matches(cx, state.string, pat_bytes, start_byte)?;
    if matches.is_empty() {
        return slice_bytes(cx, state.string, start_byte..state.in_bytes_len);
    }
    let out_multibyte = state.prepare_on_first_match(cx)?;
    let mut out = PieceBuilder::new(state.in_bytes_len - start_byte, out_multibyte);
    let pat_len = pat_bytes.len();
    let mut cur = start_byte;
    let mut steps = Steps::default();
    for at in matches {
        if steps.tick() { cx.native_poll()?; }
        {
            let in_v = cx.string_ref(state.string).ok_or_else(|| Fault::Wrong("stringp", state.string))?;
            let in_p = string_props(cx, state.string);
            out.append_slice(in_v.bytes, in_v.multibyte, in_p, cur..at);
        }
        state.emit_replacement(cx, &mut out, at..at + pat_len, &[])?;
        cur = at + pat_len;
    }
    let in_v = cx.string_ref(state.string).ok_or_else(|| Fault::Wrong("stringp", state.string))?;
    let in_p = string_props(cx, state.string);
    out.append_slice(in_v.bytes, in_v.multibyte, in_p, cur..state.in_bytes_len);
    Ok(out.finish(cx))
}

fn replace_regexp_general(
    cx: &mut Leaf<'_>,
    state: &mut ReplaceState,
    regexp: Value,
    subexp: Value,
    start_char: usize,
    len: usize,
) -> Out {
    let mut cur = start_char;
    let mut out: Option<PieceBuilder> = None;
    let mut steps = Steps::default();
    while cur < len {
        if steps.tick() { cx.native_poll()?; }
        let Some((mb, me)) = run_string_match(cx, regexp, state.string, cur)? else { break };
        let me_adv = if me == mb { (mb + 1).min(len) } else { me };
        let (sub_start, sub_end) = resolve_subexp(cx, subexp)?;
        let builder = if let Some(b) = out.as_mut() {
            b
        } else {
            let multi = state.prepare_on_first_match(cx)?;
            out.insert(PieceBuilder::new(state.in_bytes_len, multi))
        };
        let cur_b = char_to_byte(cx, state.string, cur, state.in_bytes_len, state.in_plain);
        let sub_a = char_to_byte(cx, state.string, sub_start, state.in_bytes_len, state.in_plain);
        let sub_b = char_to_byte(cx, state.string, sub_end, state.in_bytes_len, state.in_plain);
        let adv_b = char_to_byte(cx, state.string, me_adv, state.in_bytes_len, state.in_plain);
        {
            let in_v = cx.string_ref(state.string).ok_or_else(|| Fault::Wrong("stringp", state.string))?;
            let in_p = string_props(cx, state.string);
            builder.append_slice(in_v.bytes, in_v.multibyte, in_p, cur_b..sub_a);
        }
        let groups = if state.literal { Vec::new() } else { cx.vm_mut().mutator.regexp.groups.clone() };
        state.emit_replacement(cx, builder, sub_a..sub_b, &groups)?;
        {
            let in_v = cx.string_ref(state.string).ok_or_else(|| Fault::Wrong("stringp", state.string))?;
            let in_p = string_props(cx, state.string);
            builder.append_slice(in_v.bytes, in_v.multibyte, in_p, sub_b..adv_b);
        }
        cur = me_adv;
    }
    let Some(mut builder) = out else {
        return cx.substring(state.string, Value::expect_fixnum(start_char), Value::expect_fixnum(len));
    };
    let cur_b = char_to_byte(cx, state.string, cur, state.in_bytes_len, state.in_plain);
    let in_v = cx.string_ref(state.string).ok_or_else(|| Fault::Wrong("stringp", state.string))?;
    let in_p = string_props(cx, state.string);
    builder.append_slice(in_v.bytes, in_v.multibyte, in_p, cur_b..state.in_bytes_len);
    Ok(builder.finish(cx))
}

fn normalize_replace_start(string: Value, start: Value, len: usize) -> Result<usize, Fault> {
    if start == Value::NIL { return Ok(0); }
    let n = start.integer_value().ok_or_else(|| Fault::Wrong("integerp", start))?;
    if n < 0 {
        let adjusted = i64::try_from(len).map_err(|_| Fault::Range(string, start))? + n;
        usize::try_from(adjusted).map_err(|_| Fault::Range(string, start))
    } else {
        let idx = usize::try_from(n).map_err(|_| Fault::Range3(string, start, Value::expect_fixnum(len)))?;
        if idx > len { return Err(Fault::Range3(string, start, Value::expect_fixnum(len))); }
        Ok(idx)
    }
}

// Replace all matches for REGEXP with string REP in STRING.
// Native core of `replace-regexp-in-string' (subr.el) when REP is a string:
// saves and restores match data even on error or quit.
defsubr! { name = "romacs--replace-regexp-in-string", gnu = "romacs:string-ops", effect = Global,
#[expect(clippy::too_many_arguments, reason = "a fixed-arity primitive: its parameters are its Lisp arguments")]
fn romacs_replace_regexp_in_string(
    cx, regexp: Value, rep: Value, string: Value;
    optional fixedcase: Value, literal: Value, subexp: Value, start: Value
) {
    let (len, in_multibyte, in_bytes_len, in_plain) = {
        let v = cx.string_ref(string).ok_or_else(|| Fault::Wrong("stringp", string))?;
        (v.chars, v.multibyte, v.bytes.len(), !v.multibyte || v.bytes.len() == v.chars)
    };
    let (_, rep_multibyte) = cx.string_shape(rep)?;
    let start_char = normalize_replace_start(string, start, len)?;
    if start_char == len {
        return Ok(cx.make_string(Vec::new(), in_multibyte));
    }
    let match_buf_slot = cx.vm_mut().slot("#:vm2-match-buffer");
    let saved_buf = cx.vm_mut().var(match_buf_slot);
    let saved_id = cx.match_data_save(saved_buf)?;
    let inhibit_slot = cx.vm_mut().slot("inhibit-changing-match-data");
    let saved_inhibit = cx.vm_mut().var(inhibit_slot);
    if saved_inhibit != Value::NIL { cx.vm_mut().set_var(inhibit_slot, Value::NIL); }
    let mut state = ReplaceState {
        string, rep, in_multibyte, rep_multibyte, in_bytes_len, in_plain,
        literal: literal != Value::NIL, fixedcase: fixedcase != Value::NIL,
        need_case: false, case_hits: 0,
        template: None, classifier: None, cached_up: None, cached_init: None,
    };
    let result = cx.quittable(|cx| {
        if subexp == Value::NIL && is_plain_ascii_literal(cx, regexp)? {
            let pat = cx.string_ref(regexp).ok_or_else(|| Fault::Wrong("stringp", regexp))?.bytes.to_vec();
            replace_regexp_literal(cx, &mut state, &pat, start_char)
        } else {
            replace_regexp_general(cx, &mut state, regexp, subexp, start_char, len)
        }
    });
    if saved_inhibit != Value::NIL { cx.vm_mut().set_var(inhibit_slot, saved_inhibit); }
    let restore = cx.match_data_restore(saved_id, saved_buf);
    match result {
        Ok(val) => { restore?; Ok(val) }
        Err(err) => { let _ = restore; Err(err) }
    }
}}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Vm;
    use std::sync::Arc;

    fn eval(source: &str) -> String {
        let mut vm = Vm::new();
        vm.set_collection_floor(1);
        let value = vm.eval_source_raw(&format!("(prin1-to-string {source})")).expect("eval");
        let Ok(text) = crate::prim::Leaf::new(&mut vm).string_text(value) else { panic!("printed string") };
        text
    }

    #[test]
    fn replace_regexp_in_string_empty_start_case_subexp_and_save_match_data() {
        assert_eq!(
            eval(r#"(progn
                      (string-match "k" "xkz")
                      (list
                       (romacs--replace-regexp-in-string "" "x" "ab")
                       (romacs--replace-regexp-in-string "a" "X" "ababa" nil nil nil 2)
                       (romacs--replace-regexp-in-string "[" "X" "abc" nil nil nil 3)
                       (condition-case e (romacs--replace-regexp-in-string "a" "X" "abc" nil nil nil 4) (error e))
                       (romacs--replace-regexp-in-string "\\(foo\\).*\\'" "bar" " foo foo" nil nil 1)
                       (romacs--replace-regexp-in-string "foo" "bar" "FOO Foo foo")
                       (romacs--replace-regexp-in-string "\\(a\\)b" "<\\&-\\1-\\\\>" "zab!" t nil)
                       (condition-case e (romacs--replace-regexp-in-string "a" "\\x" "a") (error (car e)))
                       (match-data t)))"#),
            r#"("xaxb" "XbX" "" (args-out-of-range "abc" 4 3) " bar foo" "BAR Bar bar" "z<ab-a-\\>!" error (1 2))"#
        );
    }

    #[test]
    fn one_hit_default_replace_regexp_defers_case_table_until_threshold() {
        let mut vm = Vm::new();
        let mut cx = crate::prim::Leaf::new(&mut vm);
        let string = cx.string("foo-bar baz");
        let rep = cx.string("_");
        let mut state = ReplaceState {
            string, rep, in_multibyte: false, rep_multibyte: false,
            in_bytes_len: 11, in_plain: true, literal: false, fixedcase: false,
            need_case: false, case_hits: 0, template: None, classifier: None,
            cached_up: None, cached_init: None,
        };
        assert!(matches!(state.prepare_on_first_match(&mut cx), Ok(false)));
        assert!(state.classifier.is_none(), "must not build 128-entry CaseClassifier on match #1");
        assert!(matches!(state.case_action_for(&mut cx, 3..4), Ok(0)));
        assert!(state.classifier.is_none(), "1-hit default call must skip 128-entry table build");
        for _ in 0..CASE_TABLE_THRESHOLD {
            assert!(state.case_action_for(&mut cx, 0..3).is_ok());
        }
        assert!(state.classifier.is_some(), "repeated ASCII hits should lazily build CaseClassifier");
    }

    #[test]
    fn quit_reachable_in_large_replace_regexp() {
        let mut vm = Vm::new();
        let signal = Arc::new(crate::quit::QuitSignal::new());
        vm.share_quit_signal(signal.clone());
        vm.enter_busy();
        let (re, rep, big) = {
            let mut cx = crate::prim::Leaf::new(&mut vm);
            (cx.string("a"), cx.string("b"), cx.string(&"a".repeat(200_000)))
        };
        let quit_sym = vm.intern("quit");
        assert!(signal.interrupt());
        let res = romacs_replace_regexp_in_string(
            &mut crate::prim::Leaf::new(&mut vm),
            re, rep, big, Value::NIL, Value::NIL, Value::NIL, Value::NIL,
        );
        assert!(matches!(res, Err(crate::prim::Fault::Signal(c, _)) if c == quit_sym), "expected quit directly from primitive loop");
    }
}
