//! Lisp frame sizing. Only the fitting step can run Lisp.
use crate::prim::{Fault, Leaf, ReadCall, land};
use super::{Value, frame::char_size};

defsubr! { name = "set-frame-size", gnu = "frame.c:4621", effect = Global,
fn set_frame_size(call, frame: Value, width: Value, height: Value; optional pixelwise: Value) -> Reader {
    resize(call, [true, true])
}}
defsubr! { name = "set-frame-width", gnu = "frame.c:4592", effect = Global,
fn set_frame_width(call, frame: Value, width: Value; optional pretend: Value, pixelwise: Value) -> Reader {
    resize(call, [true, false])
}}
defsubr! { name = "set-frame-height", gnu = "frame.c:4563", effect = Global,
fn set_frame_height(call, frame: Value, height: Value; optional pretend: Value, pixelwise: Value) -> Reader {
    resize(call, [false, true])
}}

fn resize(call: ReadCall<'_, '_, '_, '_>, axes: [bool; 2]) -> bool {
    let ReadCall { m, gc, start, argc, out, .. } = call;
    let request = m.leaf((start, argc, out, axes), |vm, (start, argc, out, axes)| {
        let args = std::array::from_fn(|i| if i < argc { vm.mutator.stack[start + i] } else { Value::NIL });
        let pretend = axes != [true, true] && args[2] != Value::NIL;
        match parse(&mut Leaf::new(vm), args, axes, pretend) {
            Ok(request) => Ok((request, pretend)),
            Err(error) => { land(vm, out, Err(error)); Err(()) }
        }
    });
    let Ok((request, pretend)) = request else { return true };
    let result = request.map_or(Ok(()), |size| crate::threaded::resize(m, gc, size, pretend));
    m.leaf((out, result), |vm, (out, result)| land(vm, out, result.map(|()| Value::NIL).map_err(Fault::Error)))
}

fn parse(cx: &mut Leaf<'_>, args: [Value; 4], [wide, high]: [bool; 2], pretend: bool)
    -> Result<Option<crate::threaded::Resize>, Fault> {
    let frame = cx.windows().decode_live_frame(args[0])?;
    let child = cx.windows().is_child_frame(frame)?;
    let mut pixels = |v: Value, horizontal| {
        let n = v.integer_value().ok_or_else(|| Fault::Wrong("fixnump", v))?;
        if child && n <= 0 { return Ok(0); }
        let unit = if args[3] == Value::NIL { char_size(cx, horizontal)? } else { 1 };
        u32::try_from(n).ok().and_then(|n| n.checked_mul(unit)).filter(|n| *n > 0)
            .ok_or_else(|| Fault::Range(v, Value::NIL))
    };
    let width = wide.then(|| pixels(args[1], true)).transpose()?;
    let height = high.then(|| pixels(args[1 + usize::from(wide)], false)).transpose()?;
    cx.windows().request_size(frame, width, height, pretend)
}
