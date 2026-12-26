//! `define-glow`'s keys (lisp/ui/romacs-glow.el), held to romacs-motion's
//! limits, and the clock a light that ends starts on.
use super::{Fault, Leaf, Value};
use crate::Vm;
use romacs_display_protocol::frame_time::observe_platform_now;
use romacs_motion::{Glow, MAX_KEYS};
use std::time::Duration;

type Keys = Vec<(f64, f64)>;

/// The glow of COMPILED, what `glow_compile` made: none for anything else.
pub(crate) fn read(vm: &Vm, compiled: Value) -> Option<Glow> {
    // Any Lisp can put anything there: read no more than a glow can have.
    let (parts, Value::NIL) = vm.conses().take_list::<Value>(compiled, 2 + MAX_KEYS).ok()? else { return None };
    let (&ms, keys) = parts.split_first()?;
    let keys = keys.iter().map(|&key| {
        let (when, level) = vm.cons_pair_if(key)?;
        Some((vm.number_value(when)?, vm.number_value(level)?))
    }).collect::<Option<Keys>>()?;
    Glow::new(Duration::from_millis(u64::try_from(ms.integer_value()?).ok()?), &keys).ok()
}

fn refused(why: impl std::fmt::Display) -> Fault { Fault::Error(format!("Bad glow: {why}")) }

/// The keys of LIST, each `(WHEN LEVEL)`.
fn keys(cx: &mut Leaf<'_>, list: Value) -> Result<Keys, Fault> {
    let (mut keys, mut tail) = (vec![], list);
    while let Some((key, rest)) = cx.pair(tail) {
        if keys.len() == MAX_KEYS { return Err(refused(format_args!("it has more than {MAX_KEYS} keys"))); }
        let pair = cx.pair(key).and_then(|(when, rest)| Some((when, cx.pair(rest).filter(|(_, end)| *end == Value::NIL)?.0)));
        let (when, level) = pair.ok_or_else(|| refused(format_args!("key {} is not (WHEN LEVEL)", keys.len())))?;
        keys.push((cx.number(when)?.to_f64(), cx.number(level)?.to_f64()));
        tail = rest;
    }
    if tail == Value::NIL { Ok(keys) } else { Err(Fault::Wrong("listp", tail)) }
}

// The glow of MS milliseconds with KEYS, each (WHEN LEVEL): a list of its
// own, (MS (WHEN . LEVEL)...). Signals `error' if romacs-motion takes none.
defsubr! { name = "romacs--glow-compile", gnu = "romacs:glow", effect = Pure,
fn glow_compile(cx, ms: Value, keys: Value) {
    let length = ms.integer_value().and_then(|ms| u64::try_from(ms).ok()).ok_or_else(|| Fault::Wrong("natnump", ms))?;
    let keys = self::keys(cx, keys)?;
    Glow::new(Duration::from_millis(length), &keys).map_err(refused)?;
    let mut glow = vec![ms];
    for (when, level) in keys {
        let (when, level) = (cx.float(when), cx.float(level));
        glow.push(cx.cons(when, level));
    }
    Ok(cx.list(&glow))
}}

// The display's clock in milliseconds: when a light that ends begins.
defsubr! { name = "romacs-motion-now", gnu = "romacs:glow", effect = Reads,
fn motion_now(_cx) { Value::integer(u64::try_from(observe_platform_now().on_clock().as_millis()).unwrap_or(u64::MAX)).map_err(Fault::Error) }}
