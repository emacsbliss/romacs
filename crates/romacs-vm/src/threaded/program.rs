//! Lowering and storage of compiled functions, call sites and inline bodies.
use super::{
    CallKind, Code, Engine, Imm, Op, Primitive, Result, Value, Vm, WINDOW, code, lower, prim,
    sealed, visit_code,
};
use super::inst::NO_SITE;

const _: () = assert!(usize::BITS == 64, "EntryCache packs inline slot in high 32 bits of simple_arity");

/// Bit shift for a sparse `inline_bodies` slot (+ 1) packed into `EntryCache::simple_arity`.
pub(super) const INLINE_SHIFT: u32 = 32;
/// Mask for the unwrapped arity in `EntryCache::simple_arity`.
pub(super) const INLINE_ARITY_MASK: usize = u32::MAX as usize;
/// Upper bound on sparse inline slots so packed `simple_arity` stays below all
/// entry-kind sentinels (`SYMBOL_LEAF_ENTRY`, `LEAF_ENTRY`, `GENERATED_ENTRY`,
/// `PRIMITIVE_ENTRY`, `GENERAL_ENTRY`).
const MAX_INLINE_SLOTS: usize = 0x3fff_fffe;

#[derive(Clone, Copy)]
pub(super) enum EntryTarget {
    None,
    /// A lowered closure function id.
    Lowered(usize),
    /// A site-eligible generated primitive leaf body.
    Leaf(prim::LeafBody),
    /// A legacy primitive's descriptor, at a site that calls one.
    Primitive(&'static crate::prim_call::CallDesc),
}
#[derive(Clone, Copy)]
pub(super) struct EntryCache {
    // Nonzero for a direct call of a closure or primitive its symbol's cell
    // holds (`direct_site_version`), or a closure cached at a generic
    // (`Op::Call`/`Op::MapCall`) site (with TARGET set when remembered through
    // its symbol by `remember_symbol`).
    pub(super) world_version: u64,
    pub(super) target: Value,
    pub(super) simple_arity: usize,
    pub(super) cached: EntryTarget,
}

impl EntryCache {
    pub(super) const fn empty() -> Self {
        Self {
            world_version: 0,
            target: Value::UNBOUND,
            simple_arity: usize::MAX,
            cached: EntryTarget::None,
        }
    }
    /// The sparse `inline_bodies` slot owned by this site, if any.
    #[inline]
    pub(super) fn inline_index(&self) -> Option<usize> {
        if !matches!(self.cached, EntryTarget::Lowered(_)) || self.simple_arity == usize::MAX {
            return None;
        }
        let encoded = self.simple_arity >> INLINE_SHIFT;
        (encoded != 0).then_some(encoded - 1)
    }
    /// Pack a closure's simple arity with its sparse `inline_bodies` index.
    #[inline]
    pub(super) fn pack_inline(arity: usize, index: usize) -> usize {
        debug_assert!(arity <= INLINE_ARITY_MASK && index < MAX_INLINE_SLOTS);
        ((index + 1) << INLINE_SHIFT) | arity
    }
    /// A `Lowered` entry's unwrapped `simple_arity` (stripped of any inline slot).
    #[inline]
    pub(super) fn lowered_arity(&self) -> usize {
        if self.simple_arity == usize::MAX {
            usize::MAX
        } else {
            self.simple_arity & INLINE_ARITY_MASK
        }
    }
    #[inline]
    fn set_inline_index(&mut self, index: usize) {
        self.simple_arity = Self::pack_inline(self.simple_arity & INLINE_ARITY_MASK, index);
    }
}

// A deliberately narrow expression language, not copied IR. Operands contain
// only argument indices or immediate scalars, never an untraced heap Value.
#[derive(Clone, Copy)]
pub(super) enum InlineOperand {
    Argument(usize),
    Immediate(Imm),
}
#[derive(Clone, Copy)]
pub(super) struct InlineBody {
    pub(super) primitive: Option<Primitive>,
    pub(super) left: InlineOperand,
    pub(super) right: InlineOperand,
    /// Owning call site in `entries`, kept in sync across swap-remove and compaction.
    pub(super) site: u32,
}

fn inline_primitive(vm: &Vm, slot: usize, argc: usize, sealed: bool) -> Option<Primitive> {
    let target = if sealed { sealed::target(&vm.symbol_names[slot], argc)? } else { vm.slots[slot].function };
    let primitive = prim::legacy(target)?;
    let arity = match primitive {
        Primitive::Inc | Primitive::Dec | Primitive::Null => 1,
        Primitive::Add | Primitive::Sub | Primitive::Mul | Primitive::Less | Primitive::Equal | Primitive::Eq => 2,
        _ => return None,
    };
    (argc == arity && (sealed || !vm.is_macro(slot))).then_some(primitive)
}

// Recognize at most three setup/primitive ops and a return. One pure primitive
// is enough for the call-floor workload. Reject all other effects/regions and
// all intermediate results; this keeps bailout completely side-effect free.
#[cold]
#[inline(never)]
pub(super) fn inline_body(vm: &Vm, function: usize) -> Option<InlineBody> {
    let f = &vm.functions[function];
    if f.pending.is_some() || f.captures != 0 || f.rest || f.required != f.arity || f.code.len() > 8 {
        return None;
    }
    let mut operands = vec![None; f.regs];
    for (n, operand) in operands.iter_mut().take(f.arity).enumerate() {
        *operand = Some(InlineOperand::Argument(n));
    }
    let mut result = None;
    for (index, op) in f.code.iter().enumerate() {
        match *op {
            Op::Const(dst, value) if !matches!(result, Some((reg, _)) if reg == dst) => {
                operands[dst] = Some(InlineOperand::Immediate(Imm::literal(value)?));
            }
            Op::Move(dst, src) => match &mut result {
                Some((reg, _)) if *reg == src => *reg = dst,
                Some((reg, _)) if *reg == dst => return None,
                _ => operands[dst] = operands[src],
            },
            Op::Direct(dst, slot, start, argc)
            | Op::Sealed(dst, slot, start, argc) if result.is_none() => {
                let primitive = inline_primitive(vm, slot, argc, matches!(*op, Op::Sealed(..)))?;
                let body = InlineBody {
                    primitive: Some(primitive),
                    left: operands[start]?,
                    right: if argc == 2 { operands[start + 1]? } else { InlineOperand::Immediate(Imm::NIL) },
                    site: NO_SITE,
                };
                result = Some((dst, body));
                operands[dst] = None;
            }
            Op::Return(src) if index + 1 == f.code.len() => {
                return match result {
                    Some((reg, body)) => (reg == src).then_some(body),
                    None => Some(InlineBody {
                        primitive: None,
                        left: operands[src]?,
                        right: InlineOperand::Immediate(Imm::NIL),
                        site: NO_SITE,
                    }),
                };
            }
            _ => return None,
        }
    }
    None
}

impl InlineBody {
    // No allocation, collection, Lisp call or caller-register write here. Type
    // and overflow misses restart the unchanged generic activation instead of
    // inventing a second numeric/error implementation.
    // Keep numeric fallbacks and their temporary error values outside the
    // dispatch handler, so LLVM can emit a sibling call to the next opcode.
    #[inline(never)]
    /// The body on the call's ARGS, POSITIONED the flag `eq` widens; None,
    /// the generic call, for an argument it does not have.
    pub(super) fn evaluate(&self, args: &[Value], positioned: bool) -> Option<Value> {
        let read = |operand| match operand {
            InlineOperand::Argument(n) => args.get(n).copied(),
            InlineOperand::Immediate(value) => Some(value.get()),
        };
        let left = read(self.left)?;
        let Some(primitive) = self.primitive else {
            return Some(left);
        };
        let right = read(self.right)?;
        if primitive == Primitive::Null {
            return Some(Value::from_bool(left == Value::NIL));
        }
        if primitive == Primitive::Eq {
            let equal = left == right;
            return (equal || !(positioned && crate::symbols::with_pos::may_be_positioned(left, right)))
                .then_some(Value::from_bool(equal));
        }
        let a = left.integer_value()?;
        let b = if matches!(primitive, Primitive::Inc | Primitive::Dec) { 1 } else { right.integer_value()? };
        match primitive {
            Primitive::Inc | Primitive::Add => Value::fixnum(a.checked_add(b)?),
            Primitive::Dec | Primitive::Sub => Value::fixnum(a.checked_sub(b)?),
            Primitive::Mul => Value::fixnum(a.checked_mul(b)?),
            Primitive::Less => Some(Value::from_bool(a < b)),
            Primitive::Equal => Some(Value::from_bool(a == b)),
            _ => unreachable!("inline recognizer primitive whitelist"),
        }
    }
}
/// Release any sparse `InlineBody` owned by SITE, swap-removing the tail entry
/// and fixing up the moved owner's packed index in `entries`.
#[inline(never)]
pub(super) fn clear_inline(
    entries: &mut [EntryCache],
    inline_bodies: &mut Vec<Option<InlineBody>>,
    site: usize,
) {
    let Some(idx) = entries[site].inline_index() else {
        return;
    };
    entries[site].simple_arity &= INLINE_ARITY_MASK;
    let _ = inline_bodies.swap_remove(idx);
    if let Some(Some(moved)) = inline_bodies.get(idx) {
        let owner = moved.site as usize;
        debug_assert_ne!(owner, site, "moved inline body cannot belong to cleared site");
        debug_assert_eq!(entries[owner].inline_index(), Some(inline_bodies.len()));
        entries[owner].set_inline_index(idx);
    }
}
/// Store or clear SITE's sparse `InlineBody`, returning the `simple_arity`
/// word to store in `entries[site]`.
pub(super) fn set_inline_body(
    entries: &mut [EntryCache],
    inline_bodies: &mut Vec<Option<InlineBody>>,
    site: usize,
    simple_arity: usize,
    body: Option<InlineBody>,
) -> usize {
    let Some(mut body) = body else {
        clear_inline(entries, inline_bodies, site);
        return simple_arity;
    };
    if simple_arity > INLINE_ARITY_MASK {
        clear_inline(entries, inline_bodies, site);
        return simple_arity;
    }
    body.site = code::narrow(site);
    if let Some(idx) = entries[site].inline_index() {
        inline_bodies[idx] = Some(body);
        return EntryCache::pack_inline(simple_arity, idx);
    }
    if inline_bodies.len() >= MAX_INLINE_SLOTS {
        return simple_arity;
    }
    let idx = inline_bodies.len();
    inline_bodies.push(Some(body));
    EntryCache::pack_inline(simple_arity, idx)
}
/// Drop function ID's lowering from CODE, its call sites free for reuse.
fn drop_lowering(code: &mut [Code], entries: &mut [EntryCache], inline_bodies: &mut Vec<Option<InlineBody>>, free_entries: &mut Vec<usize>, id: usize) {
    if let Some(code) = code.get_mut(id) {
        for inst in std::mem::replace(code, Code::none()).iter() {
            if inst.site == NO_SITE {
                continue;
            }
            let site = inst.site as usize;
            clear_inline(entries, inline_bodies, site);
            entries[site] = EntryCache::empty();
            free_entries.push(site);
        }
    }
}
/// The request entries a continuation of E released (`prims/eval.rs`),
/// freed now: E ran them, and its lowering of each goes first, before an id
/// is free for the next request to reuse.
#[cold]
pub(super) fn release_requests(e: &mut Engine<'_>) {
    while let Some(id) = e.vm.request_code.released.pop() {
        drop_lowering(&mut e.code, &mut e.entries, &mut e.inline_bodies, &mut e.free_entries, id);
        e.vm.release_request_entry(id);
    }
}
/// The call sites a forgotten program keeps room for (`forget_code`).
pub(super) const SPARE_SITES: usize = 1 << 14;
/// Private lowering is appended once and GC-forwarded in place. Retain it across externally
/// submitted forms instead of relowering the complete retained world per eval.
#[derive(Default)]
pub(crate) struct Program {
    pub(super) code: Vec<Code>,
    pub(super) entries: Vec<EntryCache>,
    pub(super) inline_bodies: Vec<Option<InlineBody>>,
    pub(super) free_entries: Vec<usize>,
    // Idle storage is not part of the GC root set: NIL above `dirty`, and
    // all NIL after a collection (`clear_registers`).
    pub(super) registers: Vec<Value>,
    /// How many of `registers`' first slots may still hold what the last run
    /// wrote; NIL above. Untraced, so cleared before every collection
    /// (`clear_registers`): what they hold is valid until then.
    pub(super) dirty: usize,
}
impl Program {
    /// Whether it holds no lowered code: no instruction, whose handlers are
    /// function pointers, and no entry cache, which points into the code.
    pub(crate) fn holds_nothing(&self) -> bool {
        self.code.is_empty() && self.entries.is_empty() && self.inline_bodies.is_empty()
    }
    #[cfg(test)]
    pub(crate) fn code_is_empty(&self) -> bool {
        self.code.iter().all(Code::is_none)
            && self.entries.len() == self.free_entries.len()
            && self.inline_bodies.is_empty()
    }
    /// NIL above `dirty`, as idle registers always are; below it, what the
    /// last run left, until the next collection.
    #[cfg(test)]
    pub(crate) fn at_rest(&self) -> bool {
        self.registers[self.dirty.min(self.registers.len())..].iter().all(|&v| v == Value::NIL)
    }
    /// All NIL, as a collection leaves idle registers (`clear_registers`).
    #[cfg(test)]
    pub(crate) fn cleared(&self) -> bool {
        self.dirty == 0 && self.registers.iter().all(|&v| v == Value::NIL)
    }
    /// NIL over the slots the last run left (`dirty`): before a collection,
    /// which does not trace an idle program's registers and may move what
    /// they hold. WHOLE checks all of the file above `dirty`, not a window.
    pub(crate) fn clear_registers(&mut self, whole: bool) {
        let end = self.dirty.min(self.registers.len());
        // Above `dirty` the file holds NIL: a write its run did not count
        // would survive the collection here, stale. Checked over a window
        // in every build (collections are cold), the whole file under verify.
        let to = if whole { self.registers.len() } else { (end + WINDOW).min(self.registers.len()) };
        assert!(self.registers[end..to].iter().all(|&v| v == Value::NIL), "an idle register file holds a value above its run's extent");
        self.registers[..end].fill(Value::NIL);
        self.dirty = 0;
    }
    /// Drop the lowered code an idle program caches; it is lowered again on
    /// first use. The per-site tables keep room for `SPARE_SITES` at most, so a
    /// peak (a nested load's millions of call sites) leaves no capacity
    /// behind, while an ordinary nested run reuses its room; `code` is
    /// bounded by the function count and keeps its own. Nothing points into
    /// it: no engine runs this program.
    pub(crate) fn forget_code(&mut self) {
        self.code.clear();
        self.entries.clear();
        self.entries.shrink_to(SPARE_SITES);
        self.inline_bodies.clear();
        self.inline_bodies.shrink_to(SPARE_SITES);
        self.free_entries.clear();
        self.free_entries.shrink_to(SPARE_SITES);
    }
    pub(crate) fn code_len(&self) -> usize {
        self.code.iter().map(|code| code.len()).sum()
    }
    #[cfg(test)]
    pub(crate) fn sites(&self) -> usize {
        self.entries.len()
    }
    /// Make the entry cache of function ID's first call instruction name TARGET,
    /// which no call does when TARGET is a heap entry: whether ID has
    /// lowered code with a call site here.
    #[cfg(test)]
    pub(crate) fn plant_entry(&mut self, id: usize, target: Value) -> bool {
        let Some(site) = self.code.get(id).and_then(|code| {
            code.iter().find_map(|inst| (inst.site != NO_SITE).then_some(inst.site as usize))
        }) else {
            return false;
        };
        self.entries[site].target = target;
        true
    }
    /// What function ID's lowered code holds, each instruction read on a copy,
    /// and the functions its entry caches enter: for verify's reference
    /// marker (`gc_check.rs`), apart from `trace_function`.
    pub(crate) fn lowered_values(&self, id: usize, value: &mut impl FnMut(Value), function: &mut impl FnMut(usize)) {
        for (inst, cold) in self.code.get(id).into_iter().flat_map(Code::each) {
            let mut copy = *cold;
            copy.visit_values(&mut |v| value(*v));
            if inst.site != NO_SITE {
                let entry = self.entries[inst.site as usize];
                value(entry.target);
                if let EntryTarget::Lowered(callee) = entry.cached {
                    function(callee);
                }
            }
        }
    }
    pub(crate) fn trace_function(
        &self,
        id: usize,
        values: &mut Vec<Value>,
        functions: &mut Vec<usize>,
    ) {
        let Some(code) = self.code.get(id) else {
            return;
        };
        for (inst, cold) in code.each() {
            let mut copy = *cold;
            copy.visit_values(&mut |v| values.push(*v));
            if inst.site != NO_SITE {
                let entry = self.entries[inst.site as usize];
                values.push(entry.target);
                if let EntryTarget::Lowered(callee) = entry.cached {
                    functions.push(callee);
                }
            }
        }
    }
    /// The functions that the call sites of those OF picks last entered,
    /// each to CALLEE.
    pub(crate) fn entered(&self, of: impl Fn(usize) -> bool, mut callee: impl FnMut(usize)) {
        let lowered = self.code.iter().enumerate().filter(|&(id, code)| !code.is_none() && of(id));
        for inst in lowered.flat_map(|(_, code)| code.iter()) {
            if inst.site != NO_SITE
                && let EntryTarget::Lowered(function) = self.entries[inst.site as usize].cached
            {
                callee(function);
            }
        }
    }
    pub(crate) fn release_entry(&mut self, id: usize) {
        drop_lowering(&mut self.code, &mut self.entries, &mut self.inline_bodies, &mut self.free_entries, id);
    }
    /// Drop the code of every function MARKS leaves out, its sites free for
    /// reuse: the work follows what died, not what lives. Past half free
    /// the site tables close up, so a peak is not kept and the cost of
    /// closing them amortises over the sites freed.
    pub(crate) fn retire_code(&mut self, marks: &[bool]) {
        for (id, &live) in marks[..self.code.len()].iter().enumerate() {
            // Writing an empty slot would dirty a forked worker's pages.
            if !live && !self.code[id].is_none() {
                self.release_entry(id);
            }
        }
        if self.free_entries.len() > (self.entries.len() - self.free_entries.len()).max(SPARE_SITES) {
            self.close_sites();
        }
    }
    /// Renumber the live sites densely, leaving none free.
    pub(super) fn close_sites(&mut self) {
        let old = std::mem::take(&mut self.entries);
        self.free_entries = Vec::new();
        let mut live_inlines = 0usize;
        for site in self.code.iter_mut().flat_map(Code::sites_mut) {
            let entry = old[*site as usize];
            let new_site = code::narrow(self.entries.len());
            if let Some(idx) = entry.inline_index()
                && let Some(body) = self.inline_bodies[idx].as_mut()
            {
                body.site = new_site;
                live_inlines += 1;
            }
            *site = new_site;
            self.entries.push(entry);
        }
        debug_assert_eq!(live_inlines, self.inline_bodies.len(), "inline_bodies has unowned slots");
        self.inline_bodies.shrink_to(self.inline_bodies.len().max(SPARE_SITES));
    }
    pub(crate) fn visit_values(&mut self, visit: &mut impl FnMut(&mut Value)) {
        visit_code(&mut self.code, visit);
        for entry in &mut self.entries {
            visit(&mut entry.target);
        }
    }
}

/// Whether FUNCTION is lowered in this run, now if it was not; else the run
/// fails.
#[inline]
pub(super) fn ensure_lowered(en: &mut Engine<'_>, function: usize) -> bool {
    !en.code.get(function).is_none_or(Code::is_none) || lower_now(en, function)
}
/// `ensure_lowered`'s lowering.  Out of line: the error a caller would hold
/// has a stack address and drop glue, which can turn the caller's dispatch
/// from a jump into a call.
#[cold]
#[inline(never)]
fn lower_now(en: &mut Engine<'_>, function: usize) -> bool {
    let lowered = lower_function(
        en.vm,
        &mut en.code,
        &mut en.entries,
        &mut en.inline_bodies,
        &mut en.free_entries,
        function,
    );
    if let Err(error) = lowered {
        en.fatal_image_failure = true;
        en.error = Some(error);
        return false;
    }
    true
}

pub(super) fn lower_function(
    vm: &mut Vm,
    code: &mut Vec<Code>,
    entries: &mut Vec<EntryCache>,
    _inline_bodies: &mut [Option<InlineBody>],
    free_entries: &mut Vec<usize>,
    id: usize,
) -> Result<()> {
    // A variable watcher can compile functions while this engine is
    // suspended at a write, with no resize after it.
    if id >= code.len() { code.resize_with(vm.functions.len().max(id + 1), Code::none); }
    if code[id].is_none() {
        vm.functions.materialize_pending(id, vm.slots.len())?;
        let function = &vm.functions[id];
        let ops = &function.code;
        // One more for the terminator: building the code moves nothing.
        let mut body = Vec::with_capacity(ops.len() + 1);
        body.extend(ops.iter().map(|&op| {
                // Validation installs the typed handlers and wraps a `&rest`
                // reader (`code::validate`).
                let mut inst = lower(vm, op);
                if code::call_kind(&op) != CallKind::None {
                    let entry = EntryCache::empty();
                    if let Some(site) = free_entries.pop() {
                        entries[site] = entry;
                        inst.site = site;
                    } else {
                        inst.site = entries.len();
                        entries.push(entry);
                    }
                }
                inst
            }));
        code[id] = code::validate(function, body)
            .map_err(|refusal| format!("invalid lowered code in function {id}: {refusal}"))?;
    }
    Ok(())
}
