//! A native window's new size on real windows: window.el divides it, and one
//! too small for them clips the frame.
use crate::{InputEvent, test_world::{Boot, editor}};
use romacs_vm::{HostEvent, HostFrame, HostInput, Vm, WindowEnd};
use std::{cell::RefCell, rc::Rc};

/// A display that gives every top-level frame a window of its own, and what
/// the next read finds.
#[derive(Default)]
struct Windows(Rc<RefCell<Option<HostEvent>>>, Option<u64>);

impl HostInput for Windows {
    fn event_frame(&mut self) -> Option<u64> { self.1 }
    fn top_level_frames(&mut self) -> bool { true }
    fn input_pending(&mut self) -> bool { false }
    fn redisplay(&mut self, _: HostFrame<'_>) -> Result<Vec<WindowEnd>, String> { Ok(Vec::new()) }
    fn next_event(&mut self, _: Option<std::time::Duration>) -> Result<HostEvent, String> {
        Ok(self.0.take().unwrap_or_else(|| { self.1 = None; HostEvent::Timeout }))
    }
}

/// A session on a display, without which a window centres no page.
fn session() -> Vm {
    let mut vm = editor(Boot::LOADUP.frame, "resize");
    vm.set_display_host(Some(Box::new(romacs_vm_gui::fonts::Display::new().unwrap())));
    assert!(vm.open_display());
    vm.set_host_input(Some(Box::new(Windows::default())));
    vm.eval_source(PROBE).unwrap();
    vm
}

/// The root under test, once FORM has made its windows from one that shows a
/// new buffer.
fn arranged(vm: &mut Vm, form: &str) -> u64 {
    vm.eval_source(&format!("(progn (setq tested (selected-frame)) (delete-other-windows)
        (switch-to-buffer (generate-new-buffer \"case\")) {form})")).unwrap();
    u64::try_from(vm.eval_source("(frame-id tested)").unwrap().as_integer().unwrap()).unwrap()
}

/// ROOT's native window is WIDTH by HEIGHT, and it is drawn at what it is by then.
fn resized(vm: &mut Vm, root: u64, (width, height): (u32, u32)) {
    let event = InputEvent::WindowResize { version: super::SizeVersion::default(), width, height, scale_factor: 1.0, emacs_frame_id: root };
    let mut host = crate::prompt::Shared::default();
    host.roots.opened(root, super::SizeVersion::default());
    super::window_event(vm, &event, root, &RefCell::new(host)).unwrap();
    drawn(vm, root);
}

fn drawn(vm: &mut Vm, root: u64) {
    let (width, height) = vm.host_size(root).unwrap();
    vm.frame_snapshot_of(root, width, height).unwrap();
}

/// What `(probe)` says of the frame under test: what its windows take, and
/// each one's edges and room beside its text.
fn probe(vm: &mut Vm) -> String {
    vm.eval_source("(prin1-to-string (probe))").unwrap().display().unwrap()
}

fn holds(vm: &mut Vm, form: &str) -> bool { !vm.eval_source(form).unwrap().is_nil() }

const PROBE: &str = "(progn (defvar tested (selected-frame))
  (defun probe ()
    (list (window-pixel-width (frame-root-window tested))
          (+ (window-pixel-height (frame-root-window tested)) (window-pixel-height (minibuffer-window tested)))
          (mapcar (lambda (w) (list (window-pixel-edges w) (romacs--window-room w t))) (window-list tested t))))
  (defun fixed-below (pixels)
    (with-selected-frame tested
      (set-window-buffer (setq fixed (split-window nil (- pixels) 'below t)) (get-buffer-create \"fixed\"))
      (with-current-buffer \"fixed\" (setq window-size-fixed 'height))
      (setq height (window-pixel-height fixed))))
  (defun fixed-kept () (= (window-pixel-height fixed) height))
  (defun roomy ()
    (let ((ok t))
      (dolist (w (window-list tested t) ok)
        (unless (and (>= (window-pixel-height w) (frame-char-height)) (>= (window-pixel-width w) (* 2 (frame-char-width))))
          (setq ok nil))))))";

/// What it tests, its windows, too small a size, and whether that clips the
/// width and the height.
type Case = (&'static str, &'static str, (u32, u32), [bool; 2]);
const TOO_SMALL: [Case; 5] = [
    ("four stacked", "(dotimes (_ 3) (split-window nil -150 'below t))", (300, 90), [false, true]),
    ("four side by side", "(dotimes (_ 3) (split-window nil -200 'right t))", (70, 500), [true, false]),
    ("a centred page", "(setq-local romacs-measure 40)", (10, 30), [true, true]),
    ("one of a fixed height", "(progn (split-window) (setq window-size-fixed 'height) (set-window-buffer (next-window) \"*scratch*\"))", (1000, 200), [false, true]),
    ("another frame", "(progn (setq tested (romacs--create-frame nil)) (with-selected-frame tested (split-window) (split-window)))", (500, 60), [false, true]),
];

/// The windows keep what they had along the axis they do not fit, take the
/// other, and have their exact sizes back at the size before.
#[test]
fn a_size_too_small_for_the_windows_clips_them_and_gives_their_sizes_back() {
    let mut vm = session();
    for (what, windows, (width, height), clips) in TOO_SMALL {
        let root = arranged(&mut vm, windows);
        resized(&mut vm, root, (1200, 800));
        let before = probe(&mut vm);
        assert_eq!(holds(&mut vm, "(< 0 (window-measure-room))"), what == "a centred page", "{before}");
        resized(&mut vm, root, (width, height));
        let laid_out = [if clips[0] { 1200 } else { width }, if clips[1] { 800 } else { height }];
        assert!(probe(&mut vm).starts_with(&format!("\"({} {} ", laid_out[0], laid_out[1])), "{what}: {}", probe(&mut vm));
        assert_eq!(vm.host_size(root), Some((width, height)), "{what}");
        assert!(holds(&mut vm, "(roomy)"), "{what}: {}", probe(&mut vm));
        resized(&mut vm, root, (1200, 800));
        assert_eq!(probe(&mut vm), before, "{what}");
    }
}

/// A window with a height of its own keeps it, in the selected frame as in
/// another, while the frame has the room.
#[test]
fn a_fixed_window_keeps_its_height_as_its_frame_shrinks_and_grows() {
    let mut vm = session();
    for other in [false, true] {
        let root = arranged(&mut vm, if other { "(setq tested (romacs--create-frame nil))" } else { "nil" });
        resized(&mut vm, root, (1000, 1000));
        vm.eval_source("(fixed-below 240)").unwrap();
        for height in [1000, 600, 320, 1000] {
            resized(&mut vm, root, (1000, height));
            assert!(holds(&mut vm, "(fixed-kept)"), "other frame {other}, {height} high: {}", probe(&mut vm));
        }
    }
}

/// A native window that changes again while window.el resizes its windows:
/// the later size stands, and the windows are resized for it alone.
#[test]
fn a_resize_during_another_stands() {
    let mut vm = session();
    let next = Rc::new(RefCell::new(None));
    vm.set_host_input(Some(Box::new(Windows(next.clone(), None))));
    let root = arranged(&mut vm, "nil");
    resized(&mut vm, root, (1000, 900));
    vm.eval_source("(progn (fixed-below 300) (setq resize-mini-windows nil)
        (advice-add 'window--fit-root-window :before (lambda (&rest _) (when reads (setq reads nil) (setq read (read-event nil nil 0.1))))))").unwrap();
    for grown in [0, 60] {
        vm.eval_source(&format!("(progn (window--resize-mini-window (minibuffer-window) {grown}) (setq reads t))")).unwrap();
        let before = probe(&mut vm);
        next.replace(Some(HostEvent::Resize { stamp: 0, width: 1000, height: 730, scale: 1.0 }));
        resized(&mut vm, root, (1000, 600));
        assert_eq!(vm.root_size(root), Some((1000, 730)), "{grown}: {}", probe(&mut vm));
        resized(&mut vm, root, (1000, 900));
        assert_eq!(probe(&mut vm), before, "mini-window grown by {grown}");
    }
}

/// A docked mini-window that grew gives its room back before the windows are
/// clipped, and takes none for good.
#[test]
fn a_fixed_window_has_its_height_back_under_a_tall_mini_window() {
    let mut vm = session();
    let root = arranged(&mut vm, "nil");
    resized(&mut vm, root, (1000, 800));
    vm.eval_source("(progn (fixed-below 256) (setq resize-mini-windows nil) (window--resize-mini-window (minibuffer-window) 300))").unwrap();
    let before = probe(&mut vm);
    for (height, laid_out) in [(150, 800), (500, 500), (150, 500), (800, 800)] {
        resized(&mut vm, root, (1000, height));
        assert_eq!(vm.root_size(root), Some((1000, laid_out)), "{height}: {}", probe(&mut vm));
    }
    assert_eq!(probe(&mut vm), before);
    vm.eval_source("(window--resize-mini-window (minibuffer-window) -300)").unwrap();
    assert!(holds(&mut vm, "(fixed-kept)"), "{}", probe(&mut vm));
}

/// A clipped frame has its native window's size at the redisplay after its
/// windows fit it, whatever made them fit.
#[test]
fn a_clipped_frame_is_fit_once_its_windows_do() {
    let mut vm = session();
    let min_margins = "(let ((window (split-window nil -300 'right t)))
        (set-window-parameter (selected-window) 'min-margins (setq margins (cons 20 20)))
        (set-window-buffer window (get-buffer-create \"kept\"))
        (with-current-buffer \"kept\" (setq window-size-fixed 'width)))";
    for (windows, small, fits) in [
        (min_margins, (500, 800), "(progn (setcar margins 0) (setcdr margins 0))"),
        ("(fixed-below 300)", (1000, 200), "(with-current-buffer \"fixed\" (setq window-size-fixed nil))"),
    ] {
        let root = arranged(&mut vm, windows);
        resized(&mut vm, root, (1000, 800));
        resized(&mut vm, root, small);
        assert_eq!(vm.root_size(root), Some((1000, 800)), "{windows}: {}", probe(&mut vm));
        vm.eval_source(fits).unwrap();
        drawn(&mut vm, root);
        assert_eq!(vm.root_size(root), Some(small), "{fits}: {}", probe(&mut vm));
    }
}

/// What Lisp sets on a window fails no redisplay, however wrong. window.el
/// says so once, and is asked again at another size, and back at this one.
#[test]
fn a_window_s_wrong_parameter_fails_no_redisplay() {
    let mut vm = session();
    vm.eval_source("(advice-add 'window--fit-root-window :before (lambda (&rest _) (setq asked (1+ asked))))").unwrap();
    for wrong in ["t", "(cons (window-buffer fixed) 5)"] {
        vm.eval_source("(setq asked 0)").unwrap();
        let root = arranged(&mut vm, "nil");
        resized(&mut vm, root, (1000, 800));
        vm.eval_source(&format!("(progn (fixed-below 300) (set-window-parameter fixed 'window-preserved-size {wrong}) (setq asked 0))")).unwrap();
        resized(&mut vm, root, (1000, 200));
        for _ in 0..3 {
            vm.eval_source("(insert \"text\\n\")").unwrap();
            drawn(&mut vm, root);
        }
        assert!(holds(&mut vm, "(string-prefix-p \"Error resizing the windows: (wrong-type-argument\" (current-message))"), "{wrong}");
        assert_eq!((vm.root_size(root), vm.eval_source("asked").unwrap().as_integer()), (Some((1000, 800)), Ok(1)), "{wrong}");
        resized(&mut vm, root, (1000, 210));
        assert_eq!(vm.eval_source("asked").unwrap().as_integer(), Ok(2), "{wrong}");
        resized(&mut vm, root, (1000, 800));
        resized(&mut vm, root, (1000, 210));
        assert_eq!(vm.eval_source("asked").unwrap().as_integer(), Ok(3), "{wrong}: back at the size it failed at");
        vm.eval_source("(progn (with-current-buffer \"fixed\" (setq window-size-fixed nil)) (window-layout-transpose (frame-root-window tested)))").unwrap();
        drawn(&mut vm, root);
        assert_eq!(vm.eval_source("asked").unwrap().as_integer(), Ok(4), "{wrong}: its windows combine the other way");
    }
}

/// What changes while a frame is clipped is told once.
#[test]
fn what_changes_in_a_clipped_frame_is_told_once() {
    let mut vm = session();
    let root = arranged(&mut vm, "nil");
    resized(&mut vm, root, (1000, 800));
    vm.eval_source("(fixed-below 300)").unwrap();
    resized(&mut vm, root, (1000, 200));
    assert_eq!(vm.root_size(root), Some((1000, 800)));
    // Its native window changes as its windows change places: each hook is
    // run once for both, and for either alone.
    vm.eval_source("(progn (require 'window-x) (setq told nil)
        (dolist (hook '(window-size-change-functions window-state-change-functions window-configuration-change-hook window-state-change-hook))
          (set-default hook (list (lambda (&rest _) (push hook told)))))
        (romacs--run-window-change-functions))").unwrap();
    for (height, flips, hooks) in [(180, true, 4), (170, false, 4), (170, true, 3), (170, false, 0)] {
        vm.eval_source(&format!("(progn (setq told nil) (when {} (window-layout-flip-topdown (frame-root-window tested))))", if flips { "t" } else { "nil" })).unwrap();
        resized(&mut vm, root, (1000, height));
        let told = vm.eval_source("(prin1-to-string (progn (romacs--run-window-change-functions) (list (length told) (length (delete-dups (copy-sequence told))) (and (memq 'window-size-change-functions told) t))))").unwrap().display().unwrap();
        assert_eq!(told, format!("\"({hooks} {hooks} {})\"", if hooks == 4 { "t" } else { "nil" }), "{height}, flipped: {flips}");
        assert_eq!(vm.root_size(root), Some((1000, 800)));
    }
}

#[test]
fn frame_setters_keep_fixed_windows_and_nested_real_requests() {
    let mut vm = session();
    let root = arranged(&mut vm, "(progn (set-frame-size nil 1000 800 t) (fixed-below 240))");
    vm.eval_source("(set-frame-height nil 650 nil t)").unwrap();
    let size = vm.host_size(root);
    let asked = vm.native_roots()[0].asked;
    assert!(holds(&mut vm, "(fixed-kept)"));
    vm.eval_source("(set-frame-height nil 900 t t)").unwrap();
    assert_eq!(vm.root_size(root).unwrap().1, 900);
    assert_eq!(vm.host_size(root), size);
    assert_eq!(vm.native_roots()[0].asked, asked);
    drawn(&mut vm, root);
    assert_eq!(vm.root_size(root), size);
    assert!(holds(&mut vm, "(fixed-kept)"));
    vm.eval_source("(progn (setq nest t)
        (advice-add 'window--fit-root-window :before
          (lambda (&rest _) (when nest (setq nest nil) (garbage-collect) (set-frame-height nil 730 nil t))))
        (set-frame-height nil 850 t t))").unwrap();
    assert_eq!(vm.host_size(root).unwrap().1, 730);
    assert_eq!(vm.root_size(root), vm.host_size(root));
}

#[test]
fn frame_setters_invert_chrome_and_reject_overflow_atomically() {
    let mut vm = session();
    let root = arranged(&mut vm, "(setq tested (romacs--create-frame
        '((visibility . nil) (internal-border-width . 5) (left-fringe . 7) (right-fringe . 9) (tab-bar-lines . 1))))");
    vm.eval_source("(progn (set-frame-width tested 700 nil t) (set-frame-height tested 500 nil t))").unwrap();
    assert!(holds(&mut vm, "(and (not (eq tested (selected-frame))) (= (frame-text-width tested) 700)
        (= (frame-text-height tested) 500) (not (frame-visible-p tested)))"));
    let before = vm.native_roots();
    assert!(vm.host_size(root).unwrap().0 >= 710);
    for form in ["(set-frame-size tested 600 4294967295 t)", "(set-frame-width tested 4294967295)",
                 "(set-frame-size tested -1 30)"] {
        assert!(vm.eval_source(form).is_err());
        assert_eq!(vm.native_roots(), before);
    }
    vm.eval_source("(progn (set-frame-width tested 65536 nil t) (make-frame-visible tested))").unwrap();
    assert!(holds(&mut vm, "(and (frame-visible-p tested) (= (frame-text-width tested) 65536))"));
}

fn deliver(vm: &mut Vm, shared: &RefCell<crate::prompt::Shared>, event: InputEvent, prompt: bool) {
    if prompt {
        shared.borrow_mut().pending.push_back(event);
        let got = crate::prompt::next_event(shared, &crossbeam_channel::never(), None,
            &crossbeam_channel::never(), Some(std::time::Duration::ZERO), &[]).unwrap();
        vm.set_host_input(Some(Box::new(Windows(Rc::new(RefCell::new(Some(got))), shared.borrow().event_frame))));
        vm.eval_source("(romacs--read-host-event)").unwrap();
    } else {
        super::window_event(vm, &event, crate::native::event_root(&event).unwrap(), shared).unwrap();
    }
}

fn admission(prompt: bool) {
    use super::SizeVersion;
    let mut vm = Vm::new();
    vm.set_frame_geometry(900, 600, 20, 10).unwrap();
    vm.eval_source("(set-frame-size nil 800 600 t)").unwrap();
    let id = vm.selected_root_id();
    let shared = RefCell::new(crate::prompt::Shared::default());
    let version = SizeVersion { window: 4, stamp: 1 };
    shared.borrow_mut().roots.opened(id, version);
    let mut check = |window, stamp, width, scale_factor, expected, scale| {
        let event = InputEvent::WindowResize { version: SizeVersion { window, stamp },
            width, height: 600, scale_factor, emacs_frame_id: id };
        deliver(&mut vm, &shared, event, prompt);
        assert_eq!(vm.host_size(id).unwrap().0, expected);
        assert!(!vm.set_root_scale(id, scale));
    };
    check(4, 0, 900, 2.0, 800, 2.0);
    check(4, 1, 810, 1.0, 810, 1.0);
    shared.borrow_mut().roots.opened(id, SizeVersion { window: 5, ..version });
    check(4, 1, 990, 3.0, 810, 1.0);
    check(5, 1, 820, 2.0, 820, 2.0);
    // Deletion can precede reconciliation. A surviving native window
    // cannot resize the selected frame in place of its deleted owner.
    vm.set_host_input(Some(Box::new(Windows::default())));
    vm.eval_source("(setq doomed (romacs--create-frame nil))").unwrap();
    let deleted = vm.native_roots()[0].id;
    vm.eval_source("(delete-frame doomed)").unwrap();
    shared.borrow_mut().roots.opened(deleted, version);
    let late = InputEvent::WindowResize { version, width: 900, height: 700, scale_factor: 3.0, emacs_frame_id: deleted };
    deliver(&mut vm, &shared, late, prompt);
    assert_eq!(vm.host_size(id), Some((820, 600)));
}

#[test]
fn loop_resize_admission() { admission(false); }

#[test]
fn prompt_resize_admission() { admission(true); }

#[test]
fn frame_size_follows_the_opening_server_root() {
    use super::SizeVersion;
    use crate::prompt::{Shared, ServerWindow, ServerState};
    let mut shared = Shared { server: Some(ServerWindow { state: ServerState::Hidden, title: String::new() }), ..Shared::default() };
    let version = SizeVersion { window: 7, stamp: 3 };
    let event = |emacs_frame_id| InputEvent::WindowResize { version, width: 900, height: 600, scale_factor: 1.0, emacs_frame_id };
    assert!(!shared.current_window(&event(2)));
    let (tx, ready) = crossbeam_channel::bounded(1);
    shared.open_server(2, ready, version);
    assert!(!shared.current_window(&event(1)));
    assert!(shared.current_window(&event(2)));
    tx.send(Ok(())).unwrap();
    assert!(shared.poll_server());
    assert!(shared.current_window(&event(2)));
    assert!(!shared.current_window(&event(1)));
}

#[test]
fn frame_setters_survive_the_prompt_pre_redisplay_hook() {
    struct Paint;
    impl HostInput for Paint {
        fn input_pending(&mut self) -> bool { false }
        fn redisplay(&mut self, paint: HostFrame<'_>) -> Result<Vec<WindowEnd>, String> {
            let root = &paint.roots.unwrap()[0];
            let (version, axes) = super::Window::default().size_request(root).unwrap();
            assert_eq!((version.stamp, axes), (1, [Some(1400), None]));
            assert_eq!(paint.frame.width, 1400);
            Ok(Vec::new())
        }
        fn next_event(&mut self, _: Option<std::time::Duration>) -> Result<HostEvent, String> {
            Ok(HostEvent::Timeout)
        }
    }
    let mut vm = Vm::new();
    vm.install_lisp_prelude().unwrap();
    vm.set_frame_geometry(800, 600, 20, 10).unwrap();
    vm.set_host_input(Some(Box::new(Paint)));
    vm.eval_source("(progn (setq pre-redisplay-function
        (lambda (_) (setq pre-redisplay-function nil) (set-frame-width nil 140)))
        (romacs--read-host-event))").unwrap();
    assert_eq!(vm.host_size(vm.selected_root_id()), Some((1400, 600)));
}

#[test]
fn frame_setters_reject_unrepresentable_split_sizes_before_either_axis_changes() {
    let mut vm = session();
    let root = arranged(&mut vm, "(split-window-right)");
    let layout = vm.root_size(root);
    let before = vm.native_roots();
    for form in ["(set-frame-size nil 2147483648 700 t)", "(set-frame-size nil 900 2147483648 t)",
                 "(set-frame-size nil 2147483647 700 t)"] {
        let rejected = vm.eval_source(form).is_err();
        assert_eq!(vm.native_roots(), before);
        assert!(rejected);
        assert_eq!(vm.root_size(root), layout);
    }
}

#[test]
fn frame_setters_normalize_nonpositive_child_requests() {
    let mut vm = Vm::new();
    vm.set_frame_geometry(800, 600, 20, 10).unwrap();
    let parent = vm.native_roots();
    vm.eval_source("(setq child (romacs--create-frame (list (cons 'parent-frame (selected-frame)))))").unwrap();
    vm.eval_source("(set-frame-size child 30 6)").unwrap();
    assert!(holds(&mut vm, "(and (= (frame-text-width child) 300) (= (frame-text-height child) 120))"));
    vm.eval_source("(progn (set-frame-width child 200 t t) (set-frame-height child 5 t))").unwrap();
    assert!(vm.eval_source("(set-frame-size child 150 2147483648 t)").is_err());
    assert!(holds(&mut vm, "(and (= (frame-text-width child) 200) (= (frame-text-height child) 100))"));
    for form in ["(set-frame-size child 0 0 t)", "(set-frame-width child -1)", "(set-frame-height child -1)"] {
        vm.eval_source(form).unwrap();
        assert!(holds(&mut vm, "(and (= (frame-text-width child) 20) (= (frame-text-height child) 20))"));
    }
    assert_eq!(vm.native_roots(), parent);
}

#[test]
fn frame_setters_pretend_preserves_fixed_height_under_a_grown_minibuffer() {
    let mut vm = session();
    let root = arranged(&mut vm, "(progn (set-frame-size nil 1000 800 t) (fixed-below 256)
        (setq resize-mini-windows nil) (window--resize-mini-window (minibuffer-window) 300))");
    let before = vm.native_roots();
    for height in [900, 900, 800] {
        vm.eval_source(&format!("(set-frame-height nil {height} t t)")).unwrap();
        assert_eq!(vm.native_roots(), before);
        assert_eq!(vm.root_size(root).unwrap().1, height);
    }
    vm.eval_source("(window--resize-mini-window (minibuffer-window) -300)").unwrap();
    assert!(holds(&mut vm, "(fixed-kept)"), "{}", probe(&mut vm));
}

#[test]
fn frame_setters_reconcile_separate_axes_and_same_turn_show_once() {
    let mut vm = Vm::new();
    vm.set_frame_geometry(800, 600, 20, 10).unwrap();
    vm.set_host_input(Some(Box::new(Windows::default())));
    assert!(vm.initial_root_only());
    let mut roots = super::Roots::default();
    roots.bootstrap();
    let window = roots.windows.get_mut(&vm.selected_root_id()).unwrap();
    for (form, expected) in [
        ("(set-frame-width nil 90)", [Some(900), None]),
        ("(set-frame-height nil 25)", [None, Some(500)]),
        ("(progn (make-frame-invisible nil t) (set-frame-width nil 70) (make-frame-visible))", [Some(700), None]),
    ] {
        vm.eval_source(form).unwrap();
        assert!(!vm.initial_root_only());
        let root = &vm.native_roots()[0];
        assert!(root.visible);
        let (version, axes) = window.size_request(root).unwrap();
        assert_eq!(axes, expected);
        window.version = version;
        assert_eq!(window.size_request(root), None);
    }
}
