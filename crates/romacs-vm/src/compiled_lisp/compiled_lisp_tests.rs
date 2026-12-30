//! A unit's encoding round trip: each form compiled, encoded, decoded
//! into the same VM and run gives what the form gives.
use super::*;
use crate::NameSet;
use std::cell::RefCell;

#[path = "compiled_lisp_gnu_tests.rs"]
mod gnu;

struct Encoded {
    bytes: Arc<Vec<u8>>,
    slots: Arc<Vec<usize>>,
}

fn encoded(vm: &mut Vm, form: &str) -> Encoded {
    let datum = vm.eval_source_raw(form).unwrap();
    let form = vm.expansion_form(datum, 0).unwrap();
    let mut names = unit::Names::default();
    let bytes = vm.compile_unit(&form, NameSet::default(), &mut names).unwrap();
    let slots = Arc::new(names.names.iter().map(|n| vm.slot(n)).collect::<Vec<usize>>());
    let bytes = Arc::new(bytes);
    Encoded { bytes, slots }
}

impl Encoded {
    fn install(&self, vm: &mut Vm) -> usize {
        let mut reader = codec::Reader::new(&self.bytes);
        let unit = unit::Install { bytes: &self.bytes, slots: &self.slots, specials: &RefCell::default() };
        let entry = unit.unit(vm, &mut reader).unwrap();
        assert!(reader.done());
        entry
    }
}

/// FORM's value through a unit, displayed.
fn through_unit(vm: &mut Vm, form: &str) -> String {
    let entry = installed(vm, form);
    let value = vm.execute_raw(entry).unwrap();
    vm.release_request_entry(entry);
    vm.display(value).unwrap()
}

/// The bytes FORM's unit charges as it installs (materializes its
/// constants), its reading and compiling excluded.
fn install_charge(vm: &mut Vm, form: &str) -> u64 {
    let unit = encoded(vm, form);
    let before = vm.allocation.allocated;
    let entry = unit.install(vm);
    let charged = vm.allocation.allocated - before;
    vm.release_request_entry(entry);
    charged
}

#[test]
fn units_round_trip() {
    let mut vm = Vm::new();
    vm.eval_source("(setq unit-test-fn (let ((k 1)) (lambda (x) (+ x k))))").unwrap();
    for (form, expected) in [
        // A closure over a mutable variable: a captured cell.
        ("'(let ((c (let ((n 0)) (lambda () (setq n (1+ n)))))) (funcall c) (funcall c))", "2"),
        // Equal constants of one function are coalesced, as bytecomp does.
        ("'(let ((a '(x)) (b '(x))) (eq a b))", "t"),
        // Shared and circular structure survives.
        ("'(let ((l '#1=(a . #1#))) (eq l (cdr l)))", "t"),
        ("'(let ((l '(#1=#:g #1#))) (and (eq (car l) (car (cdr l))) (not (eq (car l) (intern \"g\")))))", "t"),
        ("'(get-text-property 1 'face #(\"abc\" 0 3 (face bold)))", "bold"),
        ("'(let ((v [1 2.5 \"s\"])) (and (= (aref v 1) 2.5) (equal (aref v 2) \"s\")))", "t"),
        // A function constant, as an inlined defsubst's frozen copy is.
        ("(list 'funcall (list 'quote unit-test-fn) 41)", "42"),
    ] {
        assert_eq!(through_unit(&mut vm, form), expected, "{form}");
    }
}

#[test]
fn capture_names_survive_a_unit_and_pending_decode() {
    let mut vm = Vm::new();
    let form = "'(let ((f (let ((body-var 4) (spec-var 5) (unused 6))
                       (lambda () (interactive (list spec-var)) body-var))))
                   (list (aref f 2) (funcall f) (aref f 2)))";
    assert_eq!(through_unit(&mut vm, form),
               "(((body-var . 4) (spec-var . 5)) 4 ((body-var . 4) (spec-var . 5)))");
    let special = "'(let ((value 40))
        (defvar unit-local-special)
        (let ((f (lambda () (let ((unit-local-special value))
                              (symbol-value 'unit-local-special)))))
          (list (aref f 2) (funcall f) (aref f 2))))";
    assert_eq!(through_unit(&mut vm, special),
               "(((value . 40) unit-local-special) 40 ((value . 40) unit-local-special))");
}

/// A function a unit installs is a compiled function to `type-of` and the
/// predicates, before its first call decodes its body and after, and so is
/// a closure its code makes, but not GNU byte code; a function compiled from
/// source stays interpreted (romacs#364, VM2-BYTECODE1).
#[test]
fn a_units_functions_are_compiled_functions() {
    let mut vm = Vm::new();
    through_unit(&mut vm, "'(defalias 'unit-kind-f (lambda (n) (lambda (x) (+ x n))))");
    vm.eval_source("(defalias 'unit-kinds (lambda (f) (list (type-of f) (cl-type-of f) (byte-code-function-p f) (interpreted-function-p f))))").unwrap();
    let kinds = |vm: &mut Vm, f: &str| vm.eval_source(&format!("(unit-kinds {f})")).unwrap().display().unwrap();
    let compiled = "(compiled-closure compiled-closure nil nil)";
    assert_eq!(kinds(&mut vm, "(symbol-function 'unit-kind-f)"), compiled, "before its first call");
    assert_eq!(kinds(&mut vm, "(unit-kind-f 1)"), compiled, "a closure it makes");
    assert_eq!(kinds(&mut vm, "(symbol-function 'unit-kind-f)"), compiled, "after its first call");
    assert_eq!(kinds(&mut vm, "(symbol-function 'unit-kinds)"), "(interpreted-function interpreted-function nil t)");
    // Its code is Romacs's, not a bytecode string; slot 2 is its environment.
    let slots = "(let ((f (unit-kind-f 4))) (list (condition-case e (aref f 1) (error (car e))) (aref f 2) (prin1-to-string f)))";
    assert_eq!(vm.eval_source(slots).unwrap().display().unwrap(), r##"(wrong-type-argument ((n . 4)) "#<compiled-closure>")"##);
}

/// A closure constant a unit could not rebuild whole is refused, so its
/// file loads as source: a command, whose spec lives in the VM's table,
/// and a capture whose lexical pair Lisp holds from slot 2.
#[test]
fn closure_constants_with_outside_relations_are_refused() {
    let mut vm = Vm::new();
    vm.eval_source("(setq unit-command (let ((k 1)) (lambda () (interactive) k))
                          unit-counter (let ((n 0)) (lambda () (setq n (1+ n))))
                          unit-plain (let ((m 0)) (lambda () (setq m (1+ m))))
                          unit-pair (assq 'n (aref unit-counter 2)))").unwrap();
    for (constant, why) in [("unit-command", "interactive closure"), ("unit-counter", "lexical pair")] {
        let datum = vm.eval_source_raw(&format!("(list 'funcall (list 'quote {constant}))")).unwrap();
        let form = vm.expansion_form(datum, 0).unwrap();
        let mut names = unit::Names::default();
        let refused = vm.compile_unit(&form, NameSet::default(), &mut names).expect_err(why);
        // A refusal by design: the walk keeps the file as source, not as an error.
        assert!(refused.starts_with(unit::UNSERIALISABLE) && refused.contains(why), "{refused}");
    }
    assert_eq!(through_unit(&mut vm, "(list 'funcall (list 'quote unit-plain))"), "1");
}

/// A string with a text property keyed by an uninterned symbol, as an
/// `eval-when-compile` may return one, is refused by design: the walk keeps
/// its file as source, not as an error.
#[test]
fn a_string_keyed_by_an_uninterned_property_is_refused_by_design() {
    let mut vm = Vm::new();
    vm.eval_source("(setq unit-keyed (propertize \"a\" (make-symbol \"key\") 1))").unwrap();
    let datum = vm.eval_source_raw("(list 'length (list 'quote unit-keyed))").unwrap();
    let form = vm.expansion_form(datum, 0).unwrap();
    let mut names = unit::Names::default();
    let refused = vm.compile_unit(&form, NameSet::default(), &mut names).expect_err("an uninterned key");
    assert!(refused.starts_with(unit::UNSERIALISABLE) && refused.contains("not interned"), "{refused}");
}

/// A char-table constant round-trips: its subtype, default, parent, extra
/// slots and own values, the default not baked into them, so
/// `map-char-table` sees what the original holds.
#[test]
fn char_tables_round_trip() {
    let mut vm = Vm::new();
    vm.eval_source("(put 'unit-test-ct 'char-table-extra-slots 2)").unwrap();
    vm.eval_source("(setq unit-test-parent (make-char-table 'unit-test-ct 'from-parent))").unwrap();
    vm.eval_source("(setq unit-test-table (let ((c (make-char-table 'unit-test-ct)))
      (set-char-table-range c '(?a . ?z) 'low) (aset c ?é \"e\") (aset c #x1F600 '(face . 1))
      (set-char-table-range c nil 'dflt) (set-char-table-extra-slot c 1 'extra)
      (set-char-table-parent c unit-test-parent) c))").unwrap();
    let probe = "(list (aref c ?b) (aref c ?é) (aref c #x1F600) (aref c ?A) (char-table-subtype c)
                       (char-table-extra-slot c 0) (char-table-extra-slot c 1) (char-table-range c nil)
                       (aref (char-table-parent c) ?A)
                       (let ((n 0)) (map-char-table (lambda (_k _v) (setq n (1+ n))) c) n))";
    let expected = vm.eval_source_raw(&format!("(let ((c unit-test-table)) {probe})")).unwrap();
    let expected = vm.display(expected).unwrap();
    assert_eq!(through_unit(&mut vm, &format!("`(let ((c ',unit-test-table)) {probe})")), expected);
    assert!(expected.starts_with("(low \"e\" (face . 1) dflt unit-test-ct nil extra dflt from-parent "), "{expected}");
}

/// Char-tables are mutable: two equal ones stay two through a unit, one
/// stays one. A table runs cannot keep is not stored: a literal whose
/// ASCII slot is not its root's, and one whose parent is no char-table.
#[test]
fn char_tables_keep_identity_and_refuse_what_runs_cannot_keep() {
    let mut vm = Vm::new();
    vm.eval_source("(setq unit-test-a (make-char-table 'unit-test-ct) unit-test-b (make-char-table 'unit-test-ct))").unwrap();
    assert_eq!(through_unit(&mut vm, "`(let ((x ',unit-test-a) (y ',unit-test-b) (z ',unit-test-a)) (list (equal x y) (eq x y) (eq x z)))"),
               "(t nil t)");
    let slots = " nil".repeat(64);
    for (literal, why) in [(format!("#^[nil nil test 7{slots}]"), "ASCII slot"), (format!("#^[nil 5 test nil{slots}]"), "parent")] {
        let datum = vm.eval_source_raw(&format!("(list 'quote (car (read-from-string {literal:?})))")).unwrap();
        let form = vm.expansion_form(datum, 0).unwrap();
        let mut names = unit::Names::default();
        let refused = vm.compile_unit(&form, NameSet::default(), &mut names).expect_err(why);
        assert!(refused.contains("cannot be serialised") && refused.contains(why), "{refused}");
    }
}

/// A closure constant materialized from a unit is charged its captures,
/// which are filled in after the funnel made it empty: a constant closing
/// over nine variables costs eight Values more than one closing over one.
#[test]
fn materialized_closures_charge_their_captures() {
    let mut vm = Vm::new();
    vm.eval_source("(setq unit-one (let ((a 1)) (lambda () a)) unit-nine (let ((a 1) (b 2) (c 3) (d 4) (e 5) (f 6) (g 7) (h 8) (i 9)) (lambda () (list a b c d e f g h i))))").unwrap();
    let one = install_charge(&mut vm, "(list 'functionp (list 'quote unit-one))");
    let nine = install_charge(&mut vm, "(list 'functionp (list 'quote unit-nine))");
    assert_eq!(nine, one + 8 * 8, "nine captures charged {nine}, one {one}");
}

/// A propertized string constant materialized from a unit is charged its
/// property runs, which are put after the funnel made it plain.
#[test]
fn materialized_strings_charge_their_properties() {
    let mut vm = Vm::new();
    let plain = install_charge(&mut vm, "'(length \"abcdef\")");
    let runs = install_charge(&mut vm, "'(length #(\"abcdef\" 0 2 (face bold) 2 4 (face italic) 4 6 (face bold)))");
    assert!(runs > plain + 3 * 8, "runs charged {runs}, plain {plain}");
}

/// A body left pending at install keeps its constants through a
/// collection that moves them, and decodes against the moved ones.
#[test]
fn pending_bodies_survive_a_moving_collection() {
    let mut vm = Vm::new();
    vm.set_gc_moving(true);
    let unit = encoded(&mut vm, "'(lambda () (list '(q \"r\") [x 2.5] (make-symbol \"g\")))");
    // Garbage below what the unit allocates, so the collection moves it.
    vm.eval_source("(dotimes (i 2000) (list i (vector i)))").unwrap();
    let entry = unit.install(&mut vm);
    let closure = vm.execute_raw(entry).unwrap();
    let child = vm.closures[closure.index(4).unwrap()].function;
    assert!(vm.functions[child].pending.is_some(), "the closure's body is still pending");
    let slot = vm.slot("t-pending-closure");
    vm.set_var(slot, closure);
    let held = |vm: &Vm| vm.functions[child].pending.as_ref().unwrap().values.clone();
    let before = held(&vm);
    vm.collect(&mut []);
    assert!(vm.functions[child].pending.is_some(), "a collection does not decode it");
    assert_ne!(held(&vm), before, "the collection moved the body's constants");
    assert_eq!(vm.eval_source("(funcall t-pending-closure)").unwrap().display().unwrap(), "((q \"r\") [x 2.5] g)");
    assert!(vm.functions[child].pending.is_none(), "the first call decoded it");
}

/// FORM installed as a unit in VM, its entry not yet run.
fn installed(vm: &mut Vm, form: &str) -> usize {
    encoded(vm, form).install(vm)
}

/// An entry released before its first call (its run failed first) drops
/// its pending body: a moving collection then has nothing stale to rewrite.
#[test]
fn an_entry_released_before_its_first_call_drops_its_body() {
    let mut vm = Vm::new();
    vm.eval_source("(dotimes (i 2000) (list i (vector i)))").unwrap();
    let entry = installed(&mut vm, "'(list '(q \"r\") [x 2.5] (car '(1)))");
    assert!(vm.functions[entry].pending.is_some());
    vm.release_request_entry(entry);
    assert!(vm.functions[entry].pending.is_none());
    vm.eval_source("(dotimes (i 2000) (list i (vector i)))").unwrap();
    vm.collect(&mut []);
}

#[test]
fn damaged_artifacts_are_deleted_on_lookup() {
    let base = std::env::var_os("CARGO_TARGET_DIR").map_or_else(
        || std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../target"), std::path::PathBuf::from);
    let store = base.join(format!("compiled-lisp-unit-{}", std::process::id()));
    std::fs::create_dir_all(&store).unwrap();
    let key = [7; 32];
    let (bytes, inputs) = store::encode(&store::Status::Compiled, "/x.el", &[], &[], &[]);
    let path = store::publish(&store, &key, &inputs, &bytes).unwrap();
    assert!(store::lookup(&store, &key, |_| true).is_some_and(|(found, _)| found == path));
    let mut damaged = bytes.clone();
    *damaged.last_mut().unwrap() ^= 1;
    std::fs::write(&path, damaged).unwrap();
    assert!(store::lookup(&store, &key, |_| true).is_none());
    assert!(!path.exists());
    std::fs::remove_dir_all(&store).unwrap();
}

/// A file of the installation's tree is named relative to it, in a key and
/// in an artifact's observed inputs, and only a whole component of the
/// tree's path counts: so a copy of the tree elsewhere names it alike, and
/// a check puts the tree it runs in back.
#[test]
fn files_of_the_tree_are_named_relative_to_it() {
    let root = Path::new("/opt/romacs");
    assert_eq!(store::rooted_path(Some(root), Path::new("/opt/romacs/lisp/subr.el")), "\0/lisp/subr.el");
    assert_eq!(store::rooted_path(Some(root), Path::new("/opt/romacs-2/lisp/subr.el")), "/opt/romacs-2/lisp/subr.el");
    assert_eq!(store::rooted_path(None, Path::new("/opt/romacs/lisp/subr.el")), "/opt/romacs/lisp/subr.el");
    let record = serde_json::json!({"kind": "probe", "path": "/opt/romacs/etc/charsets", "probe": "access 4",
                                    "result": ["/opt/romacs", "/opt/romacsy/x", 3]});
    let kept = store::rooted(&record, Some(root));
    assert_eq!(kept["path"], "\0/etc/charsets");
    assert_eq!(kept["result"][0], "\0");
    assert_eq!(kept["result"][1], "/opt/romacsy/x");
    assert_eq!(store::unrooted(&kept, Some(Path::new("/srv/tree")))["path"], "/srv/tree/etc/charsets");
    assert_eq!(store::unrooted(&kept, Some(root)), record);
    assert_eq!(store::rooted(&record, None), record);
}

/// A unit that captured a path of the tree binds its artifact to that tree,
/// so a copy elsewhere compiles its own; one that captured none serves any.
#[test]
fn a_unit_holding_the_trees_path_binds_its_artifact_to_the_tree() {
    let root = Path::new("/opt/romacs");
    assert!(store::root_record(Some(root), [b"(defconst x 1)".as_slice()].into_iter()).is_none());
    let bound = store::root_record(Some(root), [b"..".as_slice(), b"\x05/opt/romacs/lisp/erc/erc.el".as_slice()].into_iter()).unwrap();
    assert_eq!((bound["kind"].as_str(), bound["path"].as_str()), (Some("root"), Some("/opt/romacs")));
    assert!(store::root_record(None, [b"/opt/romacs".as_slice()].into_iter()).is_none());
    // A symbol interned from the path is in the name table, which is scanned as the units are.
    let names = ["car".to_owned(), "/opt/romacs/lisp/x.el".to_owned()];
    assert!(store::root_record(Some(root), names.iter().map(String::as_bytes)).is_some());
}

/// A copy of the tree keys its files alike; a file outside it keys by its
/// path, a user's package as any.
#[test]
fn a_copy_of_the_tree_keys_alike() {
    let digest = [3; 32];
    let a = store::key("env", Some(Path::new("/a/tree")), Path::new("/a/tree/lisp/x.el"), &digest);
    let b = store::key("env", Some(Path::new("/b/c/tree")), Path::new("/b/c/tree/lisp/x.el"), &digest);
    assert_eq!(a, b);
    let outside = store::key("env", Some(Path::new("/a/tree")), Path::new("/home/u/pkg/x.el"), &digest);
    assert_ne!(a, outside);
    assert_ne!(a, store::key("other env", Some(Path::new("/a/tree")), Path::new("/a/tree/lisp/x.el"), &digest));
}

/// A private store directory for one test, named NAME.
fn test_store(name: &str) -> PathBuf {
    let base = std::env::var_os("CARGO_TARGET_DIR").map_or_else(
        || std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../target"), std::path::PathBuf::from);
    let store = base.join(format!("compiled-lisp-{name}-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&store);
    std::fs::create_dir_all(&store).unwrap();
    store
}

/// Publish an artifact for key N of about SIZE bytes.
fn publish_sized(store: &Path, n: u32, size: usize) -> PathBuf {
    let mut key = [0; 32];
    key[..4].copy_from_slice(&n.to_le_bytes());
    let units = [(0, 0, 0, 1, vec![key[0]; size])];
    let (bytes, inputs) = store::encode(&store::Status::Compiled, &format!("/f{n}.el"), &[], &[], &units);
    store::publish(store, &key, &inputs, &bytes).unwrap()
}

#[test]
fn a_failed_compile_is_told_from_a_refused_one() {
    let store = test_store("status");
    for status in [store::Status::Source("no-byte-compile".into()), store::Status::Error("line 3: void".into())] {
        let (bytes, inputs) = store::encode(&status, "/x.el", &[], &[], &[]);
        let path = store::publish(&store, &[1; 32], &inputs, &bytes).unwrap();
        let read = store::open(&path).unwrap().status;
        assert!(match (&status, &read) {
            (store::Status::Source(a), store::Status::Source(b)) | (store::Status::Error(a), store::Status::Error(b)) => a == b,
            _ => false,
        });
    }
    std::fs::remove_dir_all(&store).unwrap();
}

/// A tree's maintenance keeps every artifact the tree stands for, even
/// over the budget, and evicts only the others, least recently used first.
#[test]
fn pruning_never_evicts_what_it_is_told_to_keep() {
    let store = test_store("keep");
    let paths: Vec<PathBuf> = (0..6).map(|n| publish_sized(&store, n, 4096)).collect();
    for (n, path) in paths.iter().enumerate() {
        store::note_use(&store, path, Path::new(&format!("/f{n}.el")));
    }
    let keep: std::collections::HashSet<PathBuf> = paths[..3].iter().cloned().collect();
    // A budget the kept three alone exceed.
    let removed = store::prune(&store, 4096, &keep).unwrap();
    assert!(paths[..3].iter().all(|p| p.exists()), "a kept artifact was evicted");
    assert!(paths[3..].iter().all(|p| !p.exists()), "an artifact over the budget survived");
    assert_eq!(removed.len(), 3);
    std::fs::remove_dir_all(&store).unwrap();
}

/// Use-log lines from concurrent writers all land (one append each), and
/// none is written while maintenance holds the store.
#[test]
fn use_log_appends_and_yields_to_maintenance() {
    let store = test_store("uselog");
    let path = publish_sized(&store, 1, 16);
    std::thread::scope(|scope| {
        for _ in 0..8 {
            scope.spawn(|| for _ in 0..200 { store::note_use(&store, &path, Path::new("/f1.el")); });
        }
    });
    let log = store::generation(&store).join("use.log");
    assert_eq!(std::fs::read_to_string(&log).unwrap().lines().count(), 1600);
    let maintenance = store::lock(&store, crate::host::Flock::Exclusive).unwrap();
    store::note_use(&store, &path, Path::new("/f1.el"));
    drop(maintenance);
    assert_eq!(std::fs::read_to_string(&log).unwrap().lines().count(), 1600);
    std::fs::remove_dir_all(&store).unwrap();
}

/// Scaling probe: publishing one artifact costs the same into a store of
/// 100 artifacts as into one of 1000 (a tree's compiles publish without
/// pruning; its maintenance runs once). Measured in this thread's
/// instructions; a machine without the counter fails, never passes
/// unmeasured.
// Linux's: it counts instructions with perf_event_open.
#[cfg(target_os = "linux")]
#[test]
fn publication_into_a_growing_store_is_constant() {
    let store = test_store("scaling");
    let cost = |from: u32| {
        let before = host::thread_instructions().expect("an instruction counter");
        for n in from..from + 50 {
            publish_sized(&store, n, 64);
        }
        host::thread_instructions().unwrap() - before
    };
    for n in 0..100 { publish_sized(&store, 1_000_000 + n, 64); }
    let small = cost(0);
    for n in 100..1000 { publish_sized(&store, 1_000_000 + n, 64); }
    let large = cost(10_000);
    assert!(2 * u128::from(large) < 3 * u128::from(small), "publication cost grew with the store: {small} -> {large}");
    std::fs::remove_dir_all(&store).unwrap();
}

/// A tree's JOBS compile at once: four items, four workers, each holding
/// its item until all four are in hand.
#[test]
fn tree_workers_overlap() {
    use std::sync::atomic::{AtomicUsize, Ordering};
    let (active, most) = (AtomicUsize::new(0), AtomicUsize::new(0));
    let done = tree::pool((0..4).collect(), 4, |_| {
        let now = active.fetch_add(1, Ordering::SeqCst) + 1;
        most.fetch_max(now, Ordering::SeqCst);
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
        while most.load(Ordering::SeqCst) < 4 && std::time::Instant::now() < deadline {
            std::thread::sleep(std::time::Duration::from_millis(1));
        }
        active.fetch_sub(1, Ordering::SeqCst);
    });
    assert_eq!(done.len(), 4);
    assert_eq!(most.load(Ordering::SeqCst), 4, "the workers ran one at a time");
}

/// A tree's compile decides a file whose artifact holds without a compile
/// process, on the `load-path` a compile process searches, and leaves to a
/// process what does not hold or what it cannot tell.
#[test]
fn a_tree_decides_held_artifacts_itself() {
    let store = test_store("held");
    let lib = store.join("lib");
    std::fs::create_dir_all(&lib).unwrap();
    let source = lib.join("a.el");
    std::fs::write(&source, "(require 'b)\n").unwrap();
    std::fs::write(lib.join("b.el"), "(provide 'b)\n").unwrap();
    let configured = Configured {
        config: Config { compiler: vec![], environment: vec![], inherited: &[], defer_misses: false, store: store.clone(),
                         identity: Box::new(|| Ok("env".into())), runtime: vec![], root: None },
        chain: String::new(), trace: false, no_prune: false, record: None, nested: false, scratch: store.join("tmp"),
        identity: identity::Identity::new(),
    };
    // A's artifact, published as its compile would, having resolved NAME.
    let publish = |name: &str| {
        let digest = store::source_digest(&store, &source).unwrap();
        let key = store::key("env", None, &source, &digest);
        let record = json!({"kind": "resolved", "name": name, "nosuffix": false, "path": lib.join("b.el").to_string_lossy()});
        let (bytes, inputs) = store::encode(&store::Status::Compiled, &source.to_string_lossy(), &[record], &[], &[]);
        store::publish(&store, &key, &inputs, &bytes).unwrap()
    };
    let load_path = [lib.to_string_lossy().into_owned()];
    let held = |load_path: &[String]| match tree::held(&configured, &source, load_path) {
        Some(tree::Outcome::Published { artifact, held: true, status: store::Status::Compiled }) => Some(artifact),
        _ => None,
    };
    let published = publish("b");
    assert_eq!(held(&load_path), Some(published.clone()), "held on the load-path it was compiled on");
    assert_eq!(held(&[store.join("elsewhere").to_string_lossy().into_owned()]), None, "B resolves nowhere");
    // A second b.el in a directory searched first shadows the one A was
    // compiled against: the tree's process leaves A to a compile process.
    let first = store.join("first");
    std::fs::create_dir_all(&first).unwrap();
    std::fs::write(first.join("b.el"), "(provide 'b)\n").unwrap();
    assert_eq!(held(&[first.to_string_lossy().into_owned(), load_path[0].clone()]), None, "B is shadowed");
    assert_eq!(held(&load_path), Some(published.clone()), "and holds again where it was resolved");
    std::fs::remove_file(&published).unwrap();
    publish("~/b");
    assert_eq!(held(&load_path), None, "a name under ~ is the compile process's to resolve");
    publish("b");
    std::fs::write(&source, "(require 'b) ; changed\n").unwrap();
    assert_eq!(held(&load_path), None, "a changed source compiles again");
    std::fs::remove_dir_all(&store).unwrap();
}

/// A compile process's record names its artifact in the store both
/// processes share, says whether it held already, and keeps the
/// `load-path` searched; a file outside the store has none.
#[test]
fn a_compile_record_round_trips_through_its_text() {
    use std::os::unix::ffi::OsStrExt;
    let store = Path::new(std::ffi::OsStr::from_bytes(b"/home/u\xff/store"));
    let record = Record { artifact: store.join("0123456789abcdef/ab12/cd34.rlc"), held: true,
                          load_path: vec!["/a/lisp".into(), "/b/site-lisp".into()] };
    let text = record.text(store).unwrap();
    assert_eq!(Record::read(text.as_bytes(), store), Some(record));
    let outside = Record { artifact: PathBuf::from("/elsewhere/a.rlc"), held: false, load_path: vec![] };
    assert_eq!(outside.text(store), None);
    assert_eq!(Record::read(b"romacs-compiled: /s/a.rlc", store), None);
}

/// A compile process that cannot start leaves no record file behind.
#[test]
fn a_compile_that_does_not_start_leaves_no_record() {
    let store = test_store("no-start");
    let scratch = store.join("scratch");
    std::fs::create_dir_all(&scratch).unwrap();
    let configured = Configured {
        config: Config { compiler: vec![], environment: vec![], inherited: &[], defer_misses: false, store: store.clone(),
                         identity: Box::new(|| Err(NoIdentity::Pending)), runtime: vec![], root: None },
        chain: String::new(), trace: false, no_prune: false, record: None, nested: false, scratch: scratch.clone(),
        identity: identity::Identity::new(),
    };
    assert_eq!(run_compile(&configured, store.join("no-such-program").into(), vec![], vec![]), None);
    assert_eq!(std::fs::read_dir(&scratch).unwrap().count(), 0, "a record file was left in {}", scratch.display());
}

/// A compile process whose file failed to compile exits with
/// `COMPILE_FAILED_EXIT`, its record written: the process that started it
/// takes that record as a published artifact's (the file loads as source),
/// and any other failing exit as no record (romacs#406).
#[test]
fn a_compile_that_failed_still_gives_its_record() {
    let store = test_store("failed-exit");
    let scratch = store.join("scratch");
    std::fs::create_dir_all(&scratch).unwrap();
    let configured = Configured {
        config: Config { compiler: vec![], environment: vec![], inherited: &[], defer_misses: false, store: store.clone(),
                         identity: Box::new(|| Err(NoIdentity::Pending)), runtime: vec![], root: None },
        chain: String::new(), trace: false, no_prune: false, record: None, nested: false, scratch,
        identity: identity::Identity::new(),
    };
    let exits = |code: i32| {
        let script = format!("printf '{{\"artifact\":\"a.rlc\",\"held\":false,\"load_path\":[]}}' > \"$ROMACS_COMPILE_RECORD\"; exit {code}");
        run_compile(&configured, "/bin/sh".into(), vec!["-c".into(), script.into()], vec![])
    };
    let failed = exits(COMPILE_FAILED_EXIT).expect("a failed compile's record");
    assert_eq!((failed.artifact, failed.held), (store.join("a.rlc"), false));
    assert!(exits(0).is_some());
    assert_eq!(exits(1), None);
}

/// The temporary directory a compile's record is made in is absolute, as
/// the compile process works in another directory; /tmp without one.
#[test]
fn the_scratch_directory_is_absolute() {
    let relative = scratch_dir(Some("tmp".into()));
    assert!(relative.is_absolute() && relative.ends_with("tmp"), "{}", relative.display());
    assert_eq!(scratch_dir(None), Path::new("/tmp"));
    assert_eq!(scratch_dir(Some("".into())), Path::new("/tmp"));
}

/// A process over STORE that may compile (a compiler is named), a compile
/// process another started when NESTED, whose embedder answers IDENTITY.
fn may_compile_with(store: &Path, nested: bool,
                    identity: impl Fn() -> std::result::Result<String, NoIdentity> + Send + Sync + 'static) -> Configured {
    Configured {
        config: Config { compiler: vec!["/bin/false".into()], environment: vec![], inherited: &[], defer_misses: false,
                         store: store.to_owned(), identity: Box::new(identity), runtime: vec![], root: None },
        chain: String::new(), trace: false, no_prune: false, record: None, nested, scratch: store.join("tmp"),
        identity: identity::Identity::new(),
    }
}

/// A process whose compile world cannot be made (a store path through a
/// symlink, say) compiles nothing, and asks its embedder no more.
#[test]
fn no_compile_world_to_be_had_compiles_nothing() {
    let asked = Arc::new(std::sync::atomic::AtomicUsize::new(0));
    let counter = asked.clone();
    let configured = may_compile_with(&test_store("unavailable"), false, move || {
        counter.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        Err(NoIdentity::Unavailable("a symlink".into()))
    });
    assert!(configured.may_compile(), "nothing asked yet");
    assert_eq!((configured.identity(), configured.identity()), (None, None));
    assert!(!configured.may_compile());
    assert_eq!(configured.identity.unavailable(), Some("a symlink"));
    assert_eq!(asked.load(std::sync::atomic::Ordering::Relaxed), 1, "asked again once it was unavailable");
}

/// A compile process another started, which booted on its compile world
/// and restored none, starts no nested one: that would boot from source and
/// restore none either. A session with none yet compiles, which makes one,
/// and so does a compile process no other started (by hand, or an install's
/// compile stage, in an empty store): it booted on no compile world.
#[test]
fn a_compile_process_without_its_compile_world_compiles_nothing() {
    let store = test_store("pending");
    let compile_process = may_compile_with(&store, true, || Err(NoIdentity::Pending));
    assert_eq!(compile_process.identity(), None);
    assert!(!compile_process.may_compile() && compile_process.stopped());
    let session = may_compile_with(&store, false, || Err(NoIdentity::Pending));
    assert_eq!(session.identity(), None);
    assert!(session.may_compile() && !session.stopped(), "a session's first compile makes the compile world");
    // Its own file on its chain from the start (`configure`), started by no
    // other process.
    let by_hand = Configured { chain: "/tree/lisp/file.el\n".into(), ..may_compile_with(&store, false, || Err(NoIdentity::Pending)) };
    assert_eq!(by_hand.identity(), None);
    assert!(by_hand.may_compile() && !by_hand.stopped(), "an install's compile stage made no compile world");
    let restored = may_compile_with(&store, true, || Ok("env".into()));
    assert_eq!(restored.identity(), Some("env"));
    assert!(restored.may_compile());
}

/// A compile process that found no compile world, in a process with none
/// either, pauses its compiles, longer each time, as the world store backs
/// off a failed build: the process tries again later, and never stops for
/// good. A compile killed (at its deadline, say), or one that compiled
/// while this process's identity stayed pending (its world gone stale
/// meanwhile), pauses nothing; one that made the world gives the identity.
#[test]
fn a_compile_that_found_no_compile_world_pauses_compiling() {
    use std::os::unix::process::ExitStatusExt;
    let exited = |code: i32| Some(std::process::ExitStatus::from_raw(code << 8));
    let store = test_store("found-none");
    let pending = may_compile_with(&store, false, || Err(NoIdentity::Pending));
    pending.after_compile(None);
    pending.after_compile(Some(std::process::ExitStatus::from_raw(libc::SIGKILL)));
    pending.after_compile(exited(0));
    pending.after_compile(exited(1));
    assert!(pending.may_compile(), "a compile that said nothing of the world paused compiling");
    pending.after_compile(exited(NO_COMPILE_WORLD_EXIT));
    assert!(!pending.may_compile() && !pending.stopped(), "paused, not stopped");
    assert!(pending.identity.unavailable().is_none());
    assert_eq!([pending.identity.pause(), pending.identity.pause(), pending.identity.pause()], [600, 3600, 3600]);
    let made = Arc::new(std::sync::atomic::AtomicBool::new(false));
    let world = made.clone();
    let built = may_compile_with(&store, false, move || {
        if world.load(std::sync::atomic::Ordering::Relaxed) { Ok("env".into()) } else { Err(NoIdentity::Pending) }
    });
    assert_eq!(built.identity(), None);
    made.store(true, std::sync::atomic::Ordering::Relaxed);
    built.after_compile(exited(NO_COMPILE_WORLD_EXIT));
    assert!(built.may_compile() && !built.identity.paused());
    assert_eq!(built.identity(), Some("env"));
}

#[test]
fn constant_coalescing_handles_properties_identity_and_cycles() {
    let mut vm = Vm::new();
    assert_eq!(
        through_unit(
            &mut vm,
            r#"'(let ((a #("abc" 0 3 (face bold)))
                       (b #("abc" 0 3 (face italic)))
                       (c #("abc" 0 3 (face bold)))
                       (d #("abc" 0 3 (face italic))))
                   (list (eq a c) (eq b d) (not (eq a b))
                         (get-text-property 0 'face a)
                         (get-text-property 0 'face b)))"#
        ),
        "(t t t bold italic)"
    );
    vm.eval_source("(setq unit-shared-obj (list 'shared 1 2))").unwrap();
    let repeated_same = "(let ((x unit-shared-obj)) (list 'let (list (list 'a (list 'quote x)) (list 'b (list 'quote x)) (list 'c (list 'quote x))) '(and (eq a b) (eq b c) (equal a '(shared 1 2)))))";
    assert_eq!(through_unit(&mut vm, repeated_same), "t");
    assert_eq!(
        through_unit(
            &mut vm,
            "'(let ((a '#1=(x . #1#)) (b '#2=(x . #2#)) (c '#3=(y . #3#)))
                (list (eq a b) (not (eq a c)) (eq a (cdr a)) (eq c (cdr c)) (car a) (car c)))"
        ),
        "(t t t t x y)"
    );
}

#[test]
fn constant_coalescing_promotes_small_to_hashed_with_collisions() {
    let mut vm = Vm::new();
    // Vectors differing past SXHASH_MAX_LEN (7) collide in public_sxhash.
    let v8 = vm.read_source_raw("[1 2 3 4 5 6 7 8]").unwrap().unwrap().0;
    let v9 = vm.read_source_raw("[1 2 3 4 5 6 7 9]").unwrap().unwrap().0;
    assert_eq!(vm.public_sxhash::<false>(v8), vm.public_sxhash::<false>(v9));
    // All 10 padding constants are returned live so none are DCE'd and
    // SMALL_CONSTANTS (8) -> Hashed promotion actually runs.
    let form = r#"'(let ((p0 '(0)) (p1 '(1)) (p2 '(2)) (p3 '(3))
                         (p4 '(4)) (p5 '(5)) (p6 '(6)) (p7 '(7))
                         (p8 '(8)) (p9 '(9))
                         (p0-after '(0)) (p7-after '(7))
                         (a [1 2 3 4 5 6 7 8]) (b [1 2 3 4 5 6 7 9])
                         (c [1 2 3 4 5 6 7 8]) (d [1 2 3 4 5 6 7 9])
                         (q1 #("dup" 0 3 (face bold))) (q2 #("dup" 0 3 (face italic)))
                         (q3 #("dup" 0 3 (face bold))) (q4 #("dup" 0 3 (face italic))))
                     (list (eq p0 p0-after) (eq p7 p7-after)
                           (eq a c) (eq b d) (not (eq a b)) (aref a 7) (aref b 7)
                           (eq q1 q3) (eq q2 q4) (not (eq q1 q2))
                           (get-text-property 0 'face q1) (get-text-property 0 'face q2)
                           (list p0 p1 p2 p3 p4 p5 p6 p7 p8 p9)))"#;
    assert_eq!(
        through_unit(&mut vm, form),
        "(t t t t t 8 9 t t t bold italic ((0) (1) (2) (3) (4) (5) (6) (7) (8) (9)))"
    );
}

#[test]
fn compiled_unit_round_trips_cyclic_shared_dag() {
    let mut vm = Vm::new();
    let mut dag = vm.read_source_raw("#1=(t . #1#)").unwrap().unwrap().0;
    for _ in 0..22 {
        dag = vm.list_value(&[dag, dag]);
    }
    let quote = vm.intern("quote");
    let let_sym = vm.intern("let");
    let d_sym = vm.intern("d");
    let eq_sym = vm.intern("eq");
    let head_fn = vm.intern("car");
    let tail_fn = vm.intern("cdr");
    let quoted_dag = vm.list_value(&[quote, dag]);
    let d_bind = vm.list_value(&[d_sym, quoted_dag]);
    let bind = vm.list_value(&[d_bind]);
    let first_branch = vm.list_value(&[head_fn, d_sym]);
    let rest_branch = vm.list_value(&[tail_fn, d_sym]);
    let second_branch = vm.list_value(&[head_fn, rest_branch]);
    let check = vm.list_value(&[eq_sym, first_branch, second_branch]);
    let datum = vm.list_value(&[let_sym, bind, check]);
    let form = vm.expansion_form(datum, 0).unwrap();
    let mut names = unit::Names::default();
    let bytes = Arc::new(vm.compile_unit(&form, NameSet::default(), &mut names).unwrap());
    assert!(bytes.len() < 2048, "shared DAG unit should stay compact, got {} bytes", bytes.len());
    let slots = Arc::new(names.names.iter().map(|n| vm.slot(n)).collect::<Vec<usize>>());
    let mut reader = codec::Reader::new(&bytes);
    let install = unit::Install { bytes: &bytes, slots: &slots, specials: &RefCell::default() };
    let entry = install.unit(&mut vm, &mut reader).unwrap();
    assert!(reader.done());
    vm.install_lisp_prelude_raw().unwrap();
    let result = vm.execute_raw(entry).unwrap();
    vm.release_request_entry(entry);
    assert_eq!(vm.display(result).unwrap(), "t");
}

#[test]
fn compiled_unit_bounds_hashing_for_shared_record_constants() {
    let mut vm = Vm::new();
    vm.install_lisp_prelude_raw().unwrap();
    let tag = vm.intern("rec");
    let build_dag = |vm: &mut Vm, size: usize, idx: i64| {
        let s = vm.allocate_object(crate::data::string_object(
            crate::data::LispString::from_ascii(vec![b'x'; size], true),
        ));
        let b = vm.bigint(num_bigint::BigInt::from_bytes_le(num_bigint::Sign::Plus, &vec![0xefu8; size]));
        let inner = vm.allocate_object(crate::data::Object::Vector(vec![s, b, s, b, s, b, s]));
        let outer = vm.allocate_object(crate::data::Object::Vector(vec![inner; 7]));
        let mut fields = vec![tag, Value::expect_fixnum(idx)];
        fields.extend(std::iter::repeat_n(outer, 5));
        vm.allocate_record(fields).unwrap()
    };
    let small_rec = build_dag(&mut vm, 64, 0);
    let huge_rec = build_dag(&mut vm, 131_072, 1);
    assert!(unit::constant_hash_counted(&vm, huge_rec).1 <= 64);
    let bench = |rec: Value| (0..3).map(|_| {
        let started = std::time::Instant::now();
        for _ in 0..400 { std::hint::black_box(unit::constant_hash_counted(&vm, rec)); }
        started.elapsed()
    }).min().unwrap();
    let (small_t, huge_t) = (bench(small_rec), bench(huge_rec));
    assert!(huge_t < small_t * 10, "constant_hash scaled with payload size: 64B={small_t:?}, 128KiB={huge_t:?}");
    let quote = vm.intern("quote");
    let mut args = vec![vm.intern("list")];
    for i in 0..48i64 {
        let rec = build_dag(&mut vm, 8192, i);
        args.push(vm.list_value(&[quote, rec]));
    }
    let datum = vm.list_value(&args);
    let form = vm.expansion_form(datum, 0).unwrap();
    let mut names = unit::Names::default();
    let bytes = Arc::new(vm.compile_unit(&form, NameSet::default(), &mut names).unwrap());
    let slots = Arc::new(names.names.iter().map(|n| vm.slot(n)).collect::<Vec<usize>>());
    let mut reader = codec::Reader::new(&bytes);
    let install = unit::Install { bytes: &bytes, slots: &slots, specials: &RefCell::default() };
    let entry = install.unit(&mut vm, &mut reader).unwrap();
    assert!(reader.done());
    let (mut count, mut tail) = (0usize, vm.execute_raw(entry).unwrap());
    vm.release_request_entry(entry);
    while let Some((_, cdr)) = vm.cons_pair_if(tail) { count += 1; tail = cdr; }
    assert_eq!((count, tail), (48, Value::NIL));
}

#[test]
fn constant_hash_coalesces_positioned_and_bare_symbols_across_budget_boundary() {
    let mut vm = Vm::new();
    vm.install_lisp_prelude_raw().unwrap();
    vm.eval_source_raw("(setq symbols-with-pos-enabled t)").unwrap();
    let sym = vm.intern("sym-at-boundary");
    let pos_sym = vm.allocate_object(crate::data::Object::SymbolWithPos(sym, Value::expect_fixnum(1)));
    let bare_vec = vm.allocate_object(crate::data::Object::Vector(vec![sym; 8]));
    let pos_vec = vm.allocate_object(crate::data::Object::Vector(vec![pos_sym; 8]));
    let tag = vm.intern("rec");
    let mut plain_fields = vec![tag];
    plain_fields.extend(std::iter::repeat_n(bare_vec, 6));
    let mut marked_fields = vec![tag];
    marked_fields.extend(std::iter::repeat_n(pos_vec, 6));
    let plain_record = vm.allocate_record(plain_fields).unwrap();
    let marked_record = vm.allocate_record(marked_fields).unwrap();
    assert!(vm.equal_including_properties(plain_record, marked_record).unwrap_or(false));
    assert_eq!(
        unit::constant_hash_counted(&vm, plain_record),
        unit::constant_hash_counted(&vm, marked_record),
    );
    let quote = vm.intern("quote");
    let list_sym = vm.intern("list");
    let mut args = vec![list_sym];
    for i in 0..9i64 {
        let pad = vm.allocate_record(vec![tag, Value::expect_fixnum(i)]).unwrap();
        args.push(vm.list_value(&[quote, pad]));
    }
    args.push(vm.list_value(&[quote, plain_record]));
    args.push(vm.list_value(&[quote, marked_record]));
    let datum = vm.list_value(&args);
    let form = vm.expansion_form(datum, 0).unwrap();
    let mut names = unit::Names::default();
    let bytes = vm.compile_unit(&form, NameSet::default(), &mut names).unwrap();
    assert!(!bytes.is_empty());
}

#[test]
fn constant_hash_coalesces_positioned_nil_cons_tail() {
    let mut vm = Vm::new();
    vm.install_lisp_prelude_raw().unwrap();
    vm.eval_source_raw("(setq symbols-with-pos-enabled t)").unwrap();
    let tag = vm.intern("rec");
    let pos_nil = vm.allocate_object(crate::data::Object::SymbolWithPos(Value::NIL, Value::expect_fixnum(10)));
    let bare_pair = vm.alloc_cons(Value::expect_fixnum(7), Value::NIL);
    let pos_pair = vm.alloc_cons(Value::expect_fixnum(7), pos_nil);
    let plain_rec = vm.allocate_record(vec![tag, bare_pair]).unwrap();
    let marked_rec = vm.allocate_record(vec![tag, pos_pair]).unwrap();
    assert!(vm.equal_including_properties(plain_rec, marked_rec).unwrap_or(false));
    assert_eq!(unit::constant_hash_counted(&vm, plain_rec), unit::constant_hash_counted(&vm, marked_rec));
    let quote = vm.intern("quote");
    let mut args = vec![vm.intern("list")];
    for i in 0..9i64 {
        let pad = vm.allocate_record(vec![tag, Value::expect_fixnum(i)]).unwrap();
        args.push(vm.list_value(&[quote, pad]));
    }
    args.push(vm.list_value(&[quote, plain_rec]));
    args.push(vm.list_value(&[quote, marked_rec]));
    let datum = vm.list_value(&args);
    let form = vm.expansion_form(datum, 0).unwrap();
    let mut names = unit::Names::default();
    let bytes = vm.compile_unit(&form, NameSet::default(), &mut names).unwrap();
    assert!(!bytes.is_empty());
}
