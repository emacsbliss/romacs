use super::*;
use super::inst::NO_SITE;
use super::program::{EntryTarget, InlineOperand, SPARE_SITES, set_inline_body};
use super::unwind::cold_exit_control;

#[test]
fn frame_is_40_bytes_without_drop() {
    assert_eq!(std::mem::size_of::<Frame>(), 40);
    assert!(!std::mem::needs_drop::<Frame>());
}

#[test]
fn entry_cache_is_40_bytes_without_drop() {
    assert_eq!(std::mem::size_of::<EntryCache>(), 40);
    assert!(!std::mem::needs_drop::<EntryCache>());
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn hot_handlers_are_fetch_aligned() {
    for &(name, handler) in audited::TYPED_HANDLERS {
        assert_eq!((handler as usize) % 64, 0, "{name} must start on a cache line");
    }
}

/// Two instructions to a 64-byte line, none across one: what dispatch
/// reads is the handler and its operands, the rest is `inst::Cold`'s.
#[test]
fn inst_is_32_bytes() {
    assert_eq!(std::mem::size_of::<Inst>(), 32);
    assert_eq!(std::mem::align_of::<Inst>(), 32);
}

/// Rows left to the primitive, on purpose: each does its work in the
/// buffer, in text or by allocating, so a kernel saves little of a call.
/// A new row needs a kernel or a place here.
const GENERIC_BYTE_OPS: &[&str] = &[
    "current-column", "widen", "end-of-line", "forward-line", "set-buffer",
    "forward-word", "char-syntax", "nreverse", "skip-chars-forward", "skip-chars-backward", "set",
    "fset", "substring", "move-marker", "set-marker", "upcase",
    "downcase", "string=", "string<", "string-equal", "string-lessp", "elt", "rplaca", "rplacd",
    "buffer-substring", "delete-region", "narrow-to-region", "concat", "indent-to-column",
    "indent-to", "cdr-safe", "not",
];

#[test]
fn every_sealed_row_has_a_kernel_or_is_named_generic() {
    for (name, min, max) in crate::sealed::rows() {
        if GENERIC_BYTE_OPS.contains(&name) {
            continue;
        }
        let covered = (min..=max.min(3)).any(|argc| {
            code::kernel(crate::sealed::target(name, argc).expect("a row's own count"), argc).is_some()
        });
        assert!(covered, "{name} has no kernel and is not named generic");
    }
}

#[test]
fn inline_side_table_tracks_release_and_compaction() {
    let vm = Vm::new();
    let mut program = Program::default();
    let base_entry = EntryCache {
        world_version: 1,
        target: Value::UNBOUND,
        simple_arity: 0,
        cached: EntryTarget::Lowered(0),
    };
    let mut instructions = Vec::new();
    for site in 0..3 {
        let mut call_inst = lower(&vm, Op::Direct(0, 0, 0, 0));
        call_inst.site = site;
        instructions.push(call_inst);
        // Non-call instructions keep NO_SITE and allocate no entry slot.
        instructions.push(lower(&vm, Op::Return(0)));
        program.entries.push(base_entry);
        let body = (site != 1).then(|| InlineBody {
            primitive: None,
            left: InlineOperand::Immediate(Imm::literal(Value::expect_fixnum(10 + site)).unwrap()),
            right: InlineOperand::Immediate(Imm::NIL),
            site: NO_SITE,
        });
        let packed = set_inline_body(&mut program.entries, &mut program.inline_bodies, site, 0, body);
        program.entries[site].simple_arity = packed;
    }
    assert_eq!(program.inline_bodies.len(), 2, "only inlined call sites occupy inline_bodies");
    program.code.push(Code::for_test(instructions[..4].to_vec()));
    program.code.push(Code::for_test(instructions[4..].to_vec()));
    program.retire_code(&[false, true]);
    assert_eq!(program.inline_bodies.len(), 1, "dead inline body swap-removed on release");
    assert_eq!(program.free_entries, [0, 1], "only dead call sites returned to free list");
    assert_eq!(program.entries.len(), 3, "retiring keeps the sites where they are");
    assert_eq!(program.code[1][0].site, 2);
    assert_eq!(program.code[1][1].site, NO_SITE);
    assert_eq!(program.entries[2].inline_index(), Some(0));
    program.close_sites();
    assert_eq!(program.entries.len(), 1);
    assert_eq!(program.inline_bodies.len(), 1);
    assert_eq!(program.code[1][0].site, 0);
    assert_eq!(program.code[1][1].site, NO_SITE);
    assert_eq!(program.entries[0].inline_index(), Some(0));
    assert_eq!(program.inline_bodies[0].unwrap().site, 0);
    assert!(program.free_entries.is_empty());
    // Immediate-only descriptor evaluation never dereferences the argument pointer.
    assert_eq!(
        program.inline_bodies[0].unwrap().evaluate(&[], false),
        Some(Value::integer(12).unwrap())
    );
    // Past half free, retiring closes the tables and keeps no free list.
    let dead = 3 * SPARE_SITES;
    let mut body = vec![instructions[0]; dead];
    for (site, inst) in body.iter_mut().enumerate() {
        inst.site = site + 1;
    }
    program.code.insert(0, Code::for_test(body));
    program.entries.resize(dead + 1, base_entry);
    program.retire_code(&[false, true, true]);
    assert_eq!(program.entries.len(), 1);
    assert_eq!(program.inline_bodies.len(), 1);
    assert_eq!(program.inline_bodies[0].unwrap().site, 0);
    assert_eq!(program.free_entries.capacity(), 0);
}

#[test]
fn non_call_instructions_receive_no_site_and_allocate_no_entry_cache() {
    let mut vm = Vm::new();
    vm.eval_source_raw(
        "(defun ns-helper (x) (cons x x))
         (defun ns-run (flag a b)
           (let ((x 1) (y 2) (z 3))
             (if flag (setq x a) (setq y b))
             (while (< x 5) (setq x (1+ x)))
             (ns-helper (+ x y z))))
         (ns-run t 1 2)",
    )
    .unwrap();
    let closure = vm.slots[vm.names["ns-run"]].function;
    let id = vm.current_code(vm.closures[closure.payload()].function);
    let exec = &vm.mutator_rest.execution;
    let code = &exec.code[id];
    let mut calls = 0usize;
    let mut non_calls = 0usize;
    for inst in code.iter() {
        if inst.call_kind() == CallKind::None {
            non_calls += 1;
            assert_eq!(inst.site, NO_SITE, "non-call instruction allocated an entry-cache site");
        } else {
            calls += 1;
            assert_ne!(inst.site, NO_SITE, "call instruction missing entry-cache site");
            assert!((inst.site as usize) < exec.entries.len());
        }
    }
    assert!(calls > 0 && non_calls > calls, "expected more non-calls ({non_calls}) than calls ({calls})");
    let total_calls: usize = exec
        .code
        .iter()
        .flat_map(|c| c.iter())
        .filter(|i| i.call_kind() != CallKind::None)
        .count();
    let live_entries = exec.entries.len() - exec.free_entries.len();
    assert_eq!(live_entries, total_calls, "only call instructions may hold live entry-cache slots");
    assert!(live_entries < exec.code_len(), "non-call instructions must not inflate entry-cache slots");
    assert!(exec.inline_bodies.is_empty(), "non-inlined calls must allocate zero inline_bodies");
}

#[test]
fn sparse_inline_lifecycle_insert_overwrite_release_and_gc() {
    let mut vm = Vm::new();
    vm.set_gc_moving(true);
    vm.set_gc_verify(true);
    vm.eval_source_raw(
        "(defun sp-a (x) (1+ x))
         (defun sp-b (x) (1- x))
         (defun sp-big (x) (cons x (list x x)))
         (defun sp-call-a (x) (sp-a x))
         (defun sp-call-b (x) (sp-b x))
         (defun sp-call-big (x) (sp-big x))",
    )
    .unwrap();
    assert_eq!(vm.eval_source_raw("(sp-call-a 10)").unwrap().integer_value(), Some(11));
    assert_eq!(vm.eval_source_raw("(sp-call-a 10)").unwrap().integer_value(), Some(11));
    assert_eq!(vm.eval_source_raw("(sp-call-b 10)").unwrap().integer_value(), Some(9));
    assert_eq!(vm.eval_source_raw("(sp-call-b 10)").unwrap().integer_value(), Some(9));
    let big = vm.eval_source_raw("(sp-call-big 1)").unwrap();
    assert_eq!(vm.display(big).unwrap(), "(1 1 1)");
    assert!(vm.test_stats.inline_hits >= 2, "both trivial callees must inline");
    assert_eq!(vm.mutator_rest.execution.inline_bodies.len(), 2, "only the 2 inlined sites occupy inline_bodies");
    // Overwriting sp-a with a primitive clears its sparse inline slot via swap-remove
    // while keeping sp-b's moved inline body valid.
    vm.eval_source_raw("(fset 'sp-a 'list)").unwrap();
    let list_res = vm.eval_source_raw("(sp-call-a 7)").unwrap();
    assert_eq!(vm.display(list_res).unwrap(), "(7)");
    assert_eq!(vm.mutator_rest.execution.inline_bodies.len(), 1);
    // `fset` bumped `world_version`: first call refreshes the stamp in place (no
    // second inline slot allocated), second call hits the moved inline body.
    assert_eq!(vm.eval_source_raw("(sp-call-b 20)").unwrap().integer_value(), Some(19));
    assert_eq!(vm.mutator_rest.execution.inline_bodies.len(), 1);
    let hits_before = vm.test_stats.inline_hits;
    assert_eq!(vm.eval_source_raw("(sp-call-b 20)").unwrap().integer_value(), Some(19));
    assert!(vm.test_stats.inline_hits > hits_before, "surviving inline body must hit after swap-remove");
    // Retiring a compiled top-level form drops its inline slot via GC without
    // changing `world_version`, leaving sp-call-b's warm inline body immediately hot.
    assert_eq!(
        vm.eval_source_raw("(let ((i 0) (r 0)) (while (< i 2) (setq r (sp-b i) i (1+ i))) r)")
            .unwrap()
            .integer_value(),
        Some(0)
    );
    assert_eq!(vm.mutator_rest.execution.inline_bodies.len(), 2);
    vm.clear_source_cache();
    vm.collect(&mut []);
    assert_eq!(vm.mutator_rest.execution.inline_bodies.len(), 1);
    let hits_before = vm.test_stats.inline_hits;
    assert_eq!(vm.eval_source_raw("(sp-call-b 21)").unwrap().integer_value(), Some(20));
    assert!(vm.test_stats.inline_hits > hits_before, "warm inline body must stay hot after retiring another form");
    // Drop sp-call-b and collect: its inline body is released and its site freed for reuse.
    vm.eval_source_raw("(fmakunbound 'sp-call-b)").unwrap();
    vm.clear_source_cache();
    vm.collect(&mut []);
    assert_eq!(vm.mutator_rest.execution.inline_bodies.len(), 0);
    let free_before = vm.mutator_rest.execution.free_entries.len();
    assert!(free_before > 0, "retired function must return its call sites to free_entries");
    assert_eq!(
        vm.eval_source_raw("(defun sp-reuse (x) (sp-b x)) (sp-reuse 5) (sp-reuse 6)").unwrap().integer_value(),
        Some(5)
    );
    assert_eq!(vm.mutator_rest.execution.inline_bodies.len(), 1);
    vm.collect(&mut []);
}

#[test]
fn specialized_sealed_kernel_fallback_uses_valid_site() {
    let mut vm = Vm::new();
    vm.eval_source_raw(
        "(defun sf-inc (x) (1+ x))
         (defun sf-add (x y) (+ x y))
         (defun sf-car (x) (condition-case e (car x) (wrong-type-argument (car e))))",
    )
    .unwrap();
    // Trigger specialized Op::Sealed kernel fallbacks (`audited::sealed` -> `t_sealed_call` -> `invoke_prim`):
    // fixnum overflow to bignum and non-cons `car`, twice each (cold fill + warm IC hit).
    for _ in 0..2 {
        let inc = vm.eval_source_raw("(sf-inc most-positive-fixnum)").unwrap();
        let add = vm.eval_source_raw("(sf-add most-positive-fixnum 1)").unwrap();
        assert_eq!(vm.display(inc).unwrap(), vm.display(add).unwrap());
        let err = vm.eval_source_raw("(sf-car 42)").unwrap();
        assert_eq!(vm.display(err).unwrap(), "wrong-type-argument");
    }
    for name in ["sf-inc", "sf-add", "sf-car"] {
        let closure = vm.slots[vm.names[name]].function;
        let id = vm.current_code(vm.closures[closure.payload()].function);
        let sealed_sites: Vec<u32> = vm.mutator_rest.execution.code[id]
            .iter()
            .filter(|i| i.call_kind() == CallKind::Sealed)
            .map(|i| i.site)
            .collect();
        assert!(!sealed_sites.is_empty(), "{name} must have a sealed call");
        assert!(sealed_sites.iter().all(|&s| s != NO_SITE), "{name} sealed call missing site");
    }
}

#[test]
fn forgotten_code_keeps_no_room_from_its_peak() {
    let mut program = Program::default();
    program.entries.reserve(SPARE_SITES * 64);
    program.inline_bodies.reserve(SPARE_SITES * 64);
    program.free_entries.reserve(SPARE_SITES * 64);
    program.forget_code();
    assert!(program.entries.capacity() <= SPARE_SITES && program.inline_bodies.capacity() <= SPARE_SITES
        && program.free_entries.capacity() <= SPARE_SITES);
}

fn empty_engine(vm: &mut Vm) -> Engine<'_> {
    Engine { function: 0, budget: 0, ..Engine::empty(vm, 0) }
}

#[test]
fn malformed_callee_region_ops_cannot_consume_caller_controls() {
    for (op, kind, diagnostic) in [
        (
            Op::PopHandlers(1),
            ControlKind::Catch(Value::TRUE),
            "invalid image handler depth",
        ),
        (
            Op::LeaveProtect(0),
            ControlKind::Protect { end: 0 },
            "invalid image protect depth",
        ),
        (
            Op::ResumeExit,
            ControlKind::Resume {
                exit: Escape::Normal(Value::TRUE),
                diagnostic: None,
                marks: crate::mutator::QuitMarks::default(),
            },
            "invalid image resume depth",
        ),
    ] {
        let mut vm = Vm::new();
        vm.mutator.stack.grow(1);
        let mut e = empty_engine(&mut vm);
        e.regs = e.vm.mutator.stack.as_mut_ptr();
        e.controls.push(Control {
            kind,
            dest: 0,
            target: 0,
            dynamic: 0,
            registry: None,
        });
        e.controls_base = 1;
        assert_eq!(cold_exit_control(&mut e, op).err().as_deref(), Some(diagnostic));
        assert_eq!(e.controls.len(), 1, "callee consumed caller control");
    }
}

#[test]
fn normal_escape_cannot_cross_activation_floor() {
    let mut vm = Vm::new();
    let code = vec![lower(&vm, Op::Return(0))];
    let mut regs = [Value::NIL];
    let mut e = empty_engine(&mut vm);
    e.code.push(Code::for_test(code));
    e.regs = regs.as_mut_ptr();
    e.controls.push(Control {
        kind: ControlKind::Protect { end: 0 },
        dest: 0,
        target: 0,
        dynamic: 0,
        registry: None,
    });
    e.controls_base = 1;
    e.escape = Some(Escape::Normal(Value::TRUE));
    // A test's routing keeps no Value across it.
    assert!(routed(Eng::lend(&mut e, lend::test_gc())).is_none());
    assert_eq!(e.error.as_deref(), Some("invalid image protect depth"));
    assert_eq!(e.controls.len(), 1);
}

/// Four suspended caller controls below the active signal cleanup.
fn suspended_caller(vm: &mut Vm, tag: Value, payload: Value, conditions: Value) -> Engine<'_> {
    let control = |kind| Control { kind, dest: 0, target: 0, dynamic: 0, registry: None };
    let resume = |exit| control(ControlKind::Resume {
        exit,
        diagnostic: None,
        marks: crate::mutator::QuitMarks::default(),
    });
    Engine {
        controls: vec![
            resume(Escape::Throw(tag, payload)),
            control(ControlKind::Catch(tag)),
            control(ControlKind::Condition(conditions)),
            resume(Escape::Normal(payload)),
            resume(Escape::Signal(conditions, payload)),
        ],
        controls_base: 4,
        ..empty_engine(vm)
    }
}

#[test]
fn suspended_caller_regions_are_exclusive_forwarded_roots() {
    let mut vm = Vm::new();
    vm.set_gc_moving(true);
    for _ in 0..20 {
        vm.conses.push((Value::NIL, Value::NIL));
    }
    let tag = vm.list_value(&[Value::integer(17).unwrap()]);
    let payload = vm.list_value(&[Value::integer(42).unwrap()]);
    let conditions = vm.list_value(&[Value::integer(73).unwrap()]);
    let mut e = suspended_caller(&mut vm, tag, payload, conditions);
    let mut roots = vec![];
    e.visit_values(&mut |v| roots.push(*v));
    assert_eq!(
        roots.len(),
        7,
        "each live handler Value must be traced once"
    );
    e.vm.collect(&mut roots);
    let mut forwarded = roots.into_iter();
    e.visit_values(&mut |v| *v = forwarded.next().unwrap());
    let ControlKind::Resume {
        exit: Escape::Throw(new_tag, new_payload),
        ..
    } = &e.controls[0].kind
    else {
        panic!("lost suspended exit")
    };
    assert_ne!(*new_tag, tag);
    assert_ne!(*new_payload, payload);
    assert_eq!(e.vm.display(*new_tag).unwrap(), "(17)");
    assert_eq!(e.vm.display(*new_payload).unwrap(), "(42)");
    assert_eq!(e.vm.heap_stats().collections, 1);
    assert_eq!(e.vm.heap_stats().reclaimed, 20);
    let mut after = Vec::new();
    e.visit_values(&mut |v| after.push(*v));
    assert_eq!(after.len(), 7);
    for (value, expected) in after
        .iter()
        .zip(["(17)", "(42)", "(17)", "(73)", "(42)", "(73)", "(42)"])
    {
        assert_eq!(e.vm.display(*value).unwrap(), expected);
    }
    for value in after {
        assert!(
            ![tag, payload, conditions].contains(&value),
            "handler Value did not move"
        );
    }
}
