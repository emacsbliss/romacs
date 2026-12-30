//! Top-level frames in the `--loadup` GUI's Lisp, over a host that shows
//! more than one: frame.el's `make-frame` makes one, `other-frame` and
//! `delete-frame` move between them, and Romacs's layers (romacs-layer.el,
//! romacs-complete.el) are child frames of the selected frame's top-level
//! frame, never one left over another.
#[path = "support/output.rs"]
mod output;
use output::printed;
#[path = "support/evaluator.rs"]
mod evaluator;
use evaluator::on_evaluator;
use romacs_vm::{CommandEvent, HostEvent, HostFrame, HostInput, Vm};
use crate::test_world::session_with;

/// A display of any number of top-level frames, never asked for input.
struct Display;

impl HostInput for Display {
    fn input_pending(&mut self) -> bool { false }
    fn redisplay(&mut self, _: HostFrame) -> Result<Vec<romacs_vm::WindowEnd>, String> { Ok(vec![]) }
    fn next_event(&mut self, _: Option<std::time::Duration>) -> Result<HostEvent, String> { Err("no input".into()) }
    fn top_level_frames(&mut self) -> bool { true }
}

/// A window system that answers nothing about fonts.
struct Pgtk;

impl romacs_vm::DisplayHost for Pgtk {
    fn window_system(&self) -> &'static str { "pgtk" }
    fn display_name(&self) -> String { String::new() }
    fn list_fonts(&mut self, _: &romacs_vm::FontQuery) -> Vec<romacs_vm::FontEntity> { vec![] }
    fn font_families(&mut self) -> Vec<String> { vec![] }
    fn open_font(&mut self, _: &romacs_vm::FontEntity, _: i64) -> Option<romacs_vm::OpenedFont> { None }
    fn char_font(&mut self, _: &romacs_vm::FaceFont, _: char) -> Option<(romacs_vm::OpenedFont, u32)> { None }
}

fn on_loadup(test: impl FnOnce(&mut Vm) + Send + 'static) {
    on_evaluator(move || {
        // The session opens the display it finds attached, as the GUI's does.
        let (mut vm, _) = session_with((1280, 800, 20, 10), "frame-layers", |vm, _| vm.set_display_host(Some(Box::new(Pgtk))));
        vm.set_host_input(Some(Box::new(Display)));
        test(&mut vm);
    });
}

/// frame.el's commands over two top-level frames: `make-frame` makes one
/// without selecting it, `other-frame` selects it, `delete-frame` hands
/// the selection back.
#[test]
fn frame_commands_move_between_top_level_frames() {
    on_loadup(|vm| {
        assert_eq!(printed(vm, "(progn (setq F (selected-frame) G (make-frame '((name . \"two\")))) (list (length (seq-remove #'frame-parent (frame-list))) (eq (selected-frame) F) (frame-parent G)))"),
                   "(2 t nil)");
        assert_eq!(printed(vm, "(progn (other-frame 1) (eq (selected-frame) G))"), "t");
        assert_eq!(printed(vm, "(progn (delete-frame) (list (frame-live-p G) (eq (selected-frame) F) (length (seq-remove #'frame-parent (frame-list)))))"), "(nil t 1)");
    });
}

/// A buffer's layer is a child of the selected frame's top-level frame:
/// asked for over another frame, the one it had goes and a new one is made
/// there. Each root keeps its own completion host so an inactive root
/// cannot draw the same echo again in its bottom minibuffer line.
#[test]
fn layers_follow_the_selected_top_level_frame() {
    on_loadup(|vm| {
        vm.eval_source("(progn (require 'romacs-layer) (require 'romacs-complete)
            (setq F (selected-frame) G (make-frame '((name . \"two\")))
                  buf (get-buffer-create \" *layer-probe*\")
                  L1 (romacs-layer--frame buf)))").unwrap();
        assert_eq!(printed(vm, "(list (eq (frame-parent L1) F) (eq (romacs-layer--frame buf) L1))"), "(t t)");
        // Asked only for its size over the other, it stays where it is.
        assert_eq!(printed(vm, "(progn (make-frame-visible L1) (romacs-layer-text-size buf 40 5 G) (and (frame-live-p L1) (frame-visible-p L1) t))"), "t");
        // Hidden there, it is measured in the fonts of the one it is for.
        assert_eq!(printed(vm, "(progn (make-frame-invisible L1) (romacs-layer-text-size (buffer-name buf) 40 5 G) (eq (frame-parent (gethash buf romacs-layer--frames)) G))"), "t");
        assert_eq!(printed(vm, "(progn (select-frame G) (setq L2 (romacs-layer--frame buf)) (list (eq (frame-parent L2) G) (frame-live-p L1)))"),
                   "(t nil)");
        assert_eq!(printed(vm, "(progn (select-frame F) (setq C1 (romacs-complete--frame))
            (list (eq (frame-parent C1) F) (eq (romacs--minibuffer-host) C1)))"), "(t t)");
        assert_eq!(printed(vm, "(progn (select-frame G) (setq C2 (romacs-complete--frame))
            (list (eq (frame-parent C2) G) (not (eq C1 C2)) (eq (romacs--minibuffer-host) C2)
                  (progn (select-frame F) (eq (romacs--minibuffer-host) C1))
                  (eq (romacs-complete--frame) C1) (eq (frame-parent C1) F)))"), "(t t t t t t)");
        // What reports G's layers asks for G's host while F is selected.
        assert_eq!(printed(vm, "(progn (require 'romacs-floater) (require 'romacs-mcp-session)
            (set-frame-position C2 0 40) (make-frame-visible C1) (make-frame-visible C2)
            (list (eq (selected-frame) F) (romacs-chrome-bottom G)
                  (plist-get (romacs-floater-info C2) :minibuffer)
                  (mapcar (lambda (layer) (plist-get layer :minibuffer))
                          (seq-filter (lambda (layer) (memq (plist-get layer :frame) (list C1 C2))) (romacs-layers)))
                  (mapcar (lambda (layer) (gethash \"minibuffer\" layer))
                          (append (romacs-mcp-session--layers nil 1) nil))))"), "(t 40 t (t t) (t t))");
        assert_eq!(printed(vm, "(progn (romacs-complete-mode -1)
            (list (frame-live-p C1) (frame-live-p C2)
                  (romacs--minibuffer-host F) (romacs--minibuffer-host G)))"), "(nil nil nil nil)");
    });
}

/// What letting files go on a frame's window does is said over that frame,
/// though the user is in another, and hides there: once they leave, are let
/// go or are refused. It is over no pointer.
#[test]
fn the_label_of_dragged_files_is_over_the_frame_they_are_over() {
    on_loadup(|vm| {
        vm.eval_source("(progn (require 'romacs-popup) (setq F (selected-frame) G (make-frame '((name . \"two\"))) W (frame-root-window G))
            ;; This display has no fonts to measure.
            (fset 'string-pixel-width (lambda (string &rest _) (* 10 (string-width string))))
            (defalias 'romacs-drop-tell #'ignore)
            (setq hover (lambda (window) (romacs--drag-look (list window '(\"/a.txt\") 1 0)) (gethash (get-buffer romacs-drop--buffer) romacs-layer--frames))
                  over (lambda (window) (let ((label (funcall hover window))) (list (eq (frame-parent label) (window-frame window)) (frame-visible-p label)
                    (eq (selected-frame) F) (eq (frame-parameter label 'romacs-layer-anchor) window) (frame-parameter label 'romacs-layer-pointer-passthrough))))))").unwrap();
        assert_eq!(printed(vm, "(list (funcall over W) (funcall over (frame-root-window F)))"), "((t t t t t) (t t t t t))");
        for ends in ["(romacs--drag-look nil)", "(romacs-drop-let-go (list 1 W) t)", "(romacs-drop-let-go (list 1 W) nil)", "(romacs-drop-let-go '(1 changed) t)"] {
            assert_eq!(printed(vm, &format!("(let ((label (funcall hover W))) {ends} (list (frame-visible-p label) (eq (selected-frame) F)))")), "(nil t)", "{ends}");
        }
    });
}

/// What a field says beside its input has the room of its own minibuffer's
/// window, whichever frame changed or is selected: a toast that comes leaves
/// the hint as long, a split of another top-level frame leaves the note where
/// it is, as does a count that comes while that one is selected. A panel that
/// alone got another width has it drawn for that.
#[test]
fn a_field_is_drawn_for_its_own_window_whichever_frame_changed() {
    on_loadup(|vm| {
        vm.eval_source("(progn (require 'romacs-complete) (require 'romacs-ui-field-read)
            ;; This display has no fonts to measure, and nothing is read.
            (fset 'default-font-width #'frame-char-width)
            (fset 'minibuffer-prompt (lambda () \"> \"))
            (setq F (selected-frame) G (make-frame '((name . \"two\") (width . 60))) C (romacs-complete--frame) M (minibuffer-window))
            (set-frame-size C 900 40 t)
            (set-window-buffer M (get-buffer-create \" *field-probe*\"))
            (defun said ()
              (with-current-buffer (window-buffer M)
                (list (mapcar (lambda (o) (overlay-get o 'after-string)) romacs-ui-field--overlays)
                      (and romacs-ui-field--note (overlay-get romacs-ui-field--note 'after-string)))))
            (defun told (change)
              (romacs--run-window-change-functions)
              (setq runs 0)
              (eval change t)
              (romacs--run-window-change-functions)
              (said))
            (add-hook 'window-configuration-change-hook (lambda () (setq runs (1+ runs))))
            (with-current-buffer (window-buffer M)
              (setq romacs-ui-field--window M
                    romacs-ui-field--how (list :hint (lambda () (format \"room %d\" (romacs-ui-field-room)))
                                               :note (lambda () '(\"30 results\" . 20))))
              (romacs-ui-field--refit (selected-window))
              (romacs-ui-field--draw))
            (setq S (told nil)))").unwrap();
        assert_eq!(printed(vm, "(list (stringp (caar S)) (stringp (cadr S)))"), "(t t)");
        // A toast's frame, a split of G, a count while G is selected.
        assert_eq!(printed(vm, "(let ((same (lambda (now) (and (equal-including-properties S now) (eq (selected-frame) F)
                                                    (eq (selected-window) (frame-first-window F))))))
            (list (funcall same (told '(make-frame `((parent-frame . ,F) (minibuffer . ,M) (width . 5) (height . 1)))))
                  (funcall same (told '(split-window (frame-root-window G))))
                  (funcall same (progn (with-selected-frame G (with-current-buffer (window-buffer M) (romacs-ui-field-draw-note))) (said)))))"),
            "(t t t)");
        // The hook ran for the split, and drawing in it is no change of its own.
        assert_eq!(printed(vm, "(list (progn (told '(split-window (frame-root-window G))) runs) (progn (told nil) runs))"), "(1 0)");
        assert_eq!(printed(vm, "(let ((now (told '(set-frame-size C 700 40 t))))
            (list (substring-no-properties (caar now)) (stringp (cadr now)) (equal-including-properties (cadr S) (cadr now))))"), "(\"room 64\" t nil)");
    });
}

#[test]
fn windmove_down_ignores_the_inactive_hosted_minibuffer() {
    on_loadup(|vm| {
        vm.eval_source("(require 'romacs-complete)").unwrap();
        assert_eq!(printed(vm, r#"(progn
          (require 'windmove)
          (let* ((chat (selected-window))
                 (other (split-window-right))
                 (composer (split-window-below))
                 (windmove-wrap-around nil))
            (set-window-buffer other (get-buffer-create " *other*"))
            (set-window-buffer chat (get-buffer-create " *chat*"))
            (set-window-buffer composer (get-buffer-create " *composer*"))
            (when (fboundp 'romacs-complete--frame)
              (let ((host (romacs-complete--frame)))
                (set-frame-position host 0 (+ (window-pixel-top chat) (frame-char-height)))
                (set-frame-size host (window-pixel-width chat) (* 3 (frame-char-height)) t)))
            (select-window chat)
            (windmove-down -1)
            (eq (selected-window) composer)))"#), "t");
    });
}

#[test]
fn directional_lookup_finds_the_active_hosted_minibuffer_on_another_frame() {
    on_loadup(|vm| {
        assert_eq!(printed(vm, r#"(progn
          (require 'romacs-complete)
          (let* ((frame (selected-frame))
                 (source (selected-window))
                 (mini (minibuffer-window frame))
                 (other (make-frame '((minibuffer . t))))
                 (host (romacs-complete--frame))
                 (target (lambda () (window-in-direction 'below source nil -1 nil t)))
                 during)
            (set-frame-position host 0 (+ (window-pixel-top source) (frame-char-height)))
            (set-frame-size host (window-pixel-width source) (* 3 (frame-char-height)) t)
            (let ((unread-command-events (list 'return))
                  (minibuffer-setup-hook
                   (list (lambda ()
                           (with-selected-frame other
                             (setq during (list (eq (selected-frame) other)
                                                (not (eq (minibuffer-window) mini))
                                                (eq (active-minibuffer-window) mini)
                                                (eq (funcall target) mini))))))))
              (read-from-minibuffer "Prompt: "))
            (with-selected-frame other
              (list during (active-minibuffer-window) (funcall target)))))"#),
            "((t t t t) nil nil)");
    });
}

/// What floats over windows its native window clips shows whole: a prompt,
/// layers, and a toast that was there before, also when nothing but the
/// native window changed.
#[test]
fn what_floats_over_clipped_windows_stays_in_the_native_window() {
    on_loadup(|vm| {
        let root = vm.selected_root_id();
        let resized = |vm: &mut Vm, width, height| {
            vm.resize_root(root, width, height).unwrap();
            vm.frame_snapshot(width, height).unwrap();
        };
        resized(vm, 1200, 900);
        vm.eval_source(r#"(progn (select-window (split-window nil -520 'right t))
            (switch-to-buffer (generate-new-buffer "wide")) (setq window-size-fixed t)
            (defun floats ()
              (delq nil (mapcar (lambda (f) (and (frame-parent f) (frame-visible-p f)
                                                 (list (car (frame-position f)) (cdr (frame-position f)) (frame-pixel-width f) (frame-pixel-height f))))
                                (frame-list))))
            (defun outside (width height floats)
              (delq nil (mapcar (lambda (f) (and (or (> 0 (car f)) (> 0 (cadr f)) (> (+ (car f) (nth 2 f)) width) (> (+ (cadr f) (nth 3 f)) height)) f)) floats)))
            (require 'romacs-attach)
            (require 'which-key)
            (defun shown (kind)
              (let ((buffer (get-buffer-create "popup")))
                (with-current-buffer buffer (erase-buffer) (dotimes (_ 60) (insert (make-string 100 ?x) "\n")))
                (romacs-popup-show kind buffer)
                (prog1 (floats) (romacs-popup-hide buffer))))
            (defun viewed ()
              (setq romacs-attach--view (list :thing FILE :siblings nil :context nil :zoom 1.0))
              (romacs-attach--view-show)
              (prog1 (floats) (romacs-popup-hide romacs-attach--view-buffer)))
            (defun keyed ()
              (let ((map (make-sparse-keymap)) (which-key-popup-type 'custom)
                    (which-key-custom-show-popup-function #'romacs-popup-which-key-show)
                    (which-key-custom-hide-popup-function #'romacs-popup-which-key-hide)
                    (which-key-custom-popup-max-dimensions-function #'romacs-popup-which-key-max-dimensions))
                (dotimes (i 60) (define-key map (vector (+ ?A i)) (cons (format "a long command %d" i) #'ignore)))
                (which-key--create-buffer-and-show nil map nil "keys")
                (prog1 (floats) (which-key--hide-popup))))
            (defun prompted ()
              (catch 'placed
                (minibuffer-with-setup-hook
                    (:append (lambda () (run-hooks 'post-command-hook) (throw 'placed (floats))))
                  (completing-read "M-x " '("one" "two"))))))"#.replace("FILE", &format!("{:?}", concat!(env!("CARGO_MANIFEST_DIR"), "/src/main.rs"))).as_str()).unwrap();
        // Its message shows at the host's next pass, which this has none of.
        vm.eval_source("(defun asked ()
            (cl-letf (((symbol-function 'romacs-gui-echo) #'romacs-complete--message))
              (romacs-layer-toast-clear)
              (romacs-gui-confirm-quit)
              (prog1 (floats) (romacs-gui-answer-no))))").unwrap();
        let below = r#"(progn (delete-other-windows) (setq window-size-fixed nil) (select-window (split-window nil -500 'below t))
            (switch-to-buffer (generate-new-buffer "tall")) (setq window-size-fixed 'height))"#;
        for (windows, sizes, laid_out) in [("nil", vec![(280, 650), (240, 650), (240, 200)], [true, false]), (below, vec![(1200, 400), (1200, 200)], [false, true])] {
            resized(vm, 1200, 900);
            vm.eval_source(windows).unwrap();
            for (width, height) in sizes {
                vm.eval_source(r#"(romacs-layer-toast "a message")"#).unwrap();
                resized(vm, width, height);
                let (wide, high) = vm.root_size(root).unwrap();
                assert_eq!([wide > width, high > height], laid_out, "the axis it is clipped along");
                for (what, form) in [("a toast", "(floats)"), ("the question to quit", "(asked)"), ("a prompt", "(prompted)"),
                                     ("the attachment viewer", "(viewed)"), ("a drawer", "(shown 'drawer)"), ("which-key's page", "(keyed)"),
                                     ("a layer in the middle", "(progn (romacs-layer-show \"wide\" :position 'center :columns 10 :lines 2) (floats))"),
                                     ("one at the bottom", "(progn (romacs-layer-show \"wide\" :position 'bottom :lines 2) (prog1 (floats) (romacs-layer-hide \"wide\")))")] {
                    let floats = printed(vm, &format!("(let ((floats {form})) (list (length floats) (outside {width} {height} floats) floats))"));
                    // A question and a prompt put the toast away, so each shows alone.
                    assert!(floats.starts_with("(1 nil "), "{what} at {width}x{height}: {floats}");
                }
            }
        }
        // Where a toast goes, the question alone ends just past this edge.
        resized(vm, 1200, 100);
        let floats = printed(vm, "(let ((floats (asked))) (list (length floats) (outside 1200 100 floats) floats))");
        assert!(floats.starts_with("(1 nil "), "the question to quit at 1200x100: {floats}");
        what_was_shown_follows_the_native_window(vm, &resized, below);
        an_input_stays_in_sight(vm, &resized, below);
        a_part_of_a_page_is_cut_off_with_its_window(vm, &resized, below);
    });
}

/// A selected window of a fixed 520 pixels on the right, which a narrow native
/// window clips off.
const BESIDE: &str = "(progn (delete-other-windows) (setq window-size-fixed nil) (select-window (split-window nil -520 'right t))
    (switch-to-buffer (generate-new-buffer \"wide\")) (setq window-size-fixed t))";

/// What shows over a window as the native window comes to clip that, by its
/// height or width, is moved into it and laid out for what shows of the window,
/// and is back where it was as that grows again. A prefix's card goes and,
/// asked for again, fits.
fn what_was_shown_follows_the_native_window(vm: &mut Vm, resized: &dyn Fn(&mut Vm, u32, u32), below: &str) {
    vm.eval_source(r#"(progn (require 'romacs-input) (romacs-layer-toast-clear) (romacs-popup-hints-mode 1)
        (setq KEYS (define-keymap "n" #'next-line "p" #'previous-line "u" #'capitalize-region "v" #'downcase-region "w" #'upcase-region))
        (defun settle () (when romacs-popup--hints-scheduled (romacs-popup--hints-reconcile)))
        (defun whole (frame)
          (with-current-buffer (window-buffer (frame-root-window frame))
            (let ((lines (split-string (buffer-string) "\n")))
              (and (>= (frame-text-lines frame) (length lines))
                   (seq-every-p (lambda (line) (<= (string-width line) (frame-text-cols frame))) lines)))))
        (defun over (width height)
          (mapcar (lambda (f) (append (car (floats)) (list (null (outside width height (floats))) (whole f))))
                  (seq-filter #'frame-parent (visible-frame-list)))))"#).unwrap();
    let low = "(progn (delete-other-windows) (setq window-size-fixed nil) (split-window nil 100 'below t)
        (set-window-buffer (next-window) (generate-new-buffer \"tall\")) (with-current-buffer (window-buffer (next-window)) (setq window-size-fixed 'height)))";
    let hints = ("hints", "(progn (setq EXIT (set-transient-map KEYS t)) (romacs-popup--hints-show KEYS))", "nil", "(progn (funcall EXIT) (romacs-popup--hints-reconcile))");
    let card = ("a prefix's card", "(romacs-popup--card-render (kbd \"C-x r\") 0)", "(romacs-popup--card-render (kbd \"C-x r\") 0)", "(romacs-popup--card-hide)");
    let input = ("an input", "(progn (setq S (romacs-input-create :owner (current-buffer) :buffer (get-buffer-create \" *composer*\"))) (romacs-input-open S))",
                 "nil", "(romacs-input-destroy S)");
    let mut wrong = vec![];
    let (high, wide) = ([(1200, 400), (1200, 200)], [(280, 650), (240, 650)]);
    for (windows, sizes, (what, show, again, hide)) in [(below, high, hints), (BESIDE, wide, hints), (below, high, card), (BESIDE, wide, card), (low, high, card), (below, high, input), (BESIDE, wide, input)] {
        resized(vm, 1200, 900);
        vm.eval_source(windows).unwrap();
        resized(vm, 1200, 900);
        vm.eval_source(show).unwrap();
        let mut shown = |vm: &mut Vm, (width, height), again: &str| {
            resized(vm, width, height);
            let kept = printed(vm, &format!("(progn (settle) (seq-every-p (lambda (at) (nth 4 at)) (over {width} {height})))"));
            if kept != "t" { wrong.push(format!("{what} out of sight at {width}x{height}")); }
            printed(vm, &format!("(progn {again} (over {width} {height}))"))
        };
        let before = shown(vm, (1200, 900), again);
        let clipped = sizes.map(|size| (size, shown(vm, size, again)));
        let after = shown(vm, (1200, 900), again);
        wrong.extend(clipped.into_iter().filter(|(_, now)| !now.ends_with(" t t))")).map(|(size, now)| format!("{what} at {size:?}: {now}")));
        if after != before { wrong.push(format!("{what} back at {after}, was {before}")); }
        vm.eval_source(hide).unwrap();
    }
    resized(vm, 1200, 900);
    vm.eval_source(below).unwrap();
    resized(vm, 1200, 200);
    // The panel at the bottom asks for the rows it has room for.
    let rows = printed(vm, r#"(let ((romacs-complete-position 'bottom) (minibuffer-setup-hook (append minibuffer-setup-hook (list (lambda ()
            (run-hooks 'post-command-hook)
            (throw 'placed (list (romacs-complete--rows) (1- (frame-text-lines (romacs--minibuffer-host))))))))))
        (catch 'placed (completing-read "M-x " (mapcar #'number-to-string (number-sequence 1 30)))))"#);
    if rows.trim_matches(['(', ')']).split_once(' ').is_none_or(|(asked, shown)| asked != shown) { wrong.push(format!("the panel's rows, asked and shown: {rows}")); }
    assert_eq!(wrong, Vec::<String>::new());
}

/// An input whose window the native one clips off is whole in sight, typed in
/// or left for another window, and so is its pill. Each is in its place again
/// as the native window grows.
fn an_input_stays_in_sight(vm: &mut Vm, resized: &dyn Fn(&mut Vm, u32, u32), below: &str) {
    resized(vm, 1200, 900);
    vm.eval_source(below).unwrap();
    vm.eval_source(r#"(setq UPPER (frame-first-window) S (romacs-input-create :owner (current-buffer) :buffer (get-buffer-create " *typed*") :pill-fn (lambda () "a draft")))"#).unwrap();
    let after = |vm: &mut Vm, form: &str, height| {
        vm.eval_source(form).unwrap();
        resized(vm, 1200, height);
        printed(vm, &format!("(let ((floats (floats))) (list (length floats) (outside 1200 {height} floats) floats))"))
    };
    let typed = r#"(with-current-buffer " *typed*" (insert "x"))"#;
    let left = "(progn (select-frame-set-input-focus (window-frame UPPER)) (select-window UPPER))";
    for height in [400, 380] {
        for (what, show, steps) in [("an input", "(romacs-input-open S)", vec!["nil", typed, left]), ("its pill", "(romacs-input-hide S)", vec!["nil"])] {
            let before = after(vm, show, 900);
            for form in steps {
                let floats = after(vm, form, height);
                assert!(floats.starts_with("(1 nil "), "{what} at {height}, after {form}: {floats}");
            }
            assert_eq!(after(vm, "nil", 900), before, "{what}");
        }
    }
    vm.eval_source("(romacs-input-destroy S)").unwrap();
}

/// A layer put at pixels that names its window keeps its place in that, out of
/// the pane before it, and the width it asks for, also shown anew while the
/// native window clips it off and is narrower than that. One that names none is
/// kept in the native window, as wide as asked for or as its text.
fn a_part_of_a_page_is_cut_off_with_its_window(vm: &mut Vm, resized: &dyn Fn(&mut Vm, u32, u32), below: &str) {
    vm.eval_source(r#"(progn (with-current-buffer (get-buffer-create "part") (insert (make-string 60 ?x)))
        (defun corner () (seq-take (window-edges nil t nil t) 2))
        (defun part ()
          (let ((layer (car (floats))))
            (append (cl-mapcar #'- layer (corner)) (list (nth 2 layer) (outside (frame-native-width) (frame-native-height) (floats))))))
        (defun put (columns &rest parameters)
          (romacs-layer-hide "part")
          (romacs-layer-show "part" :position (cons 'pixel (cl-mapcar #'+ (corner) '(20 100))) :columns columns :lines 2 :parameters parameters)
          (part)))"#).unwrap();
    let anchored = "(put 40 (cons 'romacs-layer-anchor (selected-window)))";
    for (windows, (width, height)) in [(below, (1200, 380)), (BESIDE, (300, 900))] {
        resized(vm, 1200, 900);
        vm.eval_source(windows).unwrap();
        let before = printed(vm, anchored);
        assert!(before.starts_with("(20 100 ") && before.ends_with(" nil)"), "{before}");
        resized(vm, width, height);
        let clipped = printed(vm, anchored);
        assert!(clipped.starts_with(&before.replace("nil)", "((")), "not {before} in its window: {clipped}");
        resized(vm, 1200, 900);
        assert_eq!(printed(vm, "(part)"), before);
        resized(vm, width, height);
        for alone in ["(put 40)", "(put nil)"].map(|put| printed(vm, put)) {
            assert!(alone.ends_with(" nil)"), "not in the native window: {alone}");
        }
        vm.eval_source("(romacs-layer-hide \"part\")").unwrap();
    }
}

/// A display of top-level frames whose keyboard types KEYS, one command's
/// at a time (`Vm::host_command`).
struct Typed(std::collections::VecDeque<HostEvent>);

impl HostInput for Typed {
    fn input_pending(&mut self) -> bool { !self.0.is_empty() }
    fn redisplay(&mut self, _: HostFrame) -> Result<Vec<romacs_vm::WindowEnd>, String> { Ok(vec![]) }
    fn next_event(&mut self, _: Option<std::time::Duration>) -> Result<HostEvent, String> {
        self.0.pop_front().ok_or_else(|| "keys exhausted".into())
    }
    fn top_level_frames(&mut self) -> bool { true }
}

/// KEYS, characters, as the host's events.
fn chars(keys: &[i64]) -> Vec<CommandEvent> {
    keys.iter().map(|&c| CommandEvent::Character(c)).collect()
}

/// The event the GUI makes of the Return key (`native.rs`).
fn ret() -> CommandEvent { CommandEvent::Named("return".into()) }

/// Type KEYS, events, as one command, then lay the frame out as the
/// GUI does (which runs the window change functions): the command and
/// its signal's condition, whether the snapshot's selected window is a
/// root window, and the windows of the child frames it paints.
fn typed(vm: &mut Vm, keys: Vec<CommandEvent>) -> (String, bool, Vec<u64>) {
    let events = keys.into_iter().map(HostEvent::Key).collect();
    vm.set_host_input(Some(Box::new(Typed(events))));
    let outcome = vm.host_command().unwrap();
    vm.set_host_input(Some(Box::new(Display)));
    let snapshot = vm.frame_snapshot(1280, 800).unwrap();
    let ran = format!("{} {:?}", outcome.command.unwrap_or_default(), outcome.signal.map(|s| s.condition));
    let selected = snapshot.chrome.selected;
    let children = snapshot.children.iter().flat_map(|c| c.windows.iter().map(|w| w.snapshot.id)).collect();
    (ran, snapshot.windows.iter().any(|w| w.snapshot.id == selected), children)
}

/// The id of the window FORM returns, as it prints (`#<window ID ...>`).
fn window_id(vm: &mut Vm, form: &str) -> u64 {
    let shown = printed(vm, form);
    shown.trim_start_matches("#<window ").split([' ', '>']).next().and_then(|id| id.parse().ok())
        .unwrap_or_else(|| panic!("not a window: {shown}"))
}

const COMPOSE: &str = "(progn
  (require 'romacs-input) (require 'romacs-popup) (require 'romacs-complete)
  (setq fl-shown nil fl-hid nil)
  (add-hook 'romacs-floater-show-functions (lambda (_ kind) (push kind fl-shown)))
  (add-hook 'romacs-floater-hide-functions (lambda (_ buffer) (push (buffer-name buffer) fl-hid)))
  (defun fl-next () \"Next line.\" (interactive) (forward-line 1))
  (setq fl-menu-map (make-sparse-keymap))
  (define-key fl-menu-map \"n\" #'fl-next)
  (with-current-buffer (get-buffer-create \"fl-menu\")
    (insert \"one\\ntwo\\nthree\\n\") (goto-char (point-min)) (use-local-map fl-menu-map))
  (switch-to-buffer (get-buffer-create \"workspace\"))
  (insert \"workspace text\")
  (setq R (selected-frame) W (selected-window)
        S (romacs-input-create :owner (current-buffer) :buffer (get-buffer-create \" *composer*\")))
  t)";

/// Open the composer over the workspace window, focused, then the
/// key-taking drawer over it, as the agents' board opens over a chat.
const OPEN: &str = "(progn
  (romacs-input-open S W)
  (setq C (romacs-input-session-frame S))
  (romacs-popup-drawer-display-buffer (get-buffer \"fl-menu\") '((side . right)))
  (setq D (gethash (get-buffer \"fl-menu\") romacs-layer--frames))
  (list (eq (selected-window) (frame-root-window C)) (frame-visible-p C) (frame-visible-p D)
        (eq romacs-floater--keys-buffer (get-buffer \"fl-menu\"))))";

/// What the layers report of themselves: the input's kind, interaction
/// and anchor, the drawer's, and the completion layer's tags.
const INFO: &str = "(let ((c (romacs-floater-info C)) (d (romacs-floater-info D))
      (m (romacs-floater-info (romacs-complete--frame))))
  (list (mapcar (lambda (l) (plist-get l :kind)) (romacs-layers))
        (plist-get c :kind) (plist-get c :interaction) (eq (plist-get c :anchor) W)
        (plist-get d :kind) (plist-get d :interaction) (plist-get d :taking-keys)
        (plist-get m :kind) (plist-get m :interaction) fl-shown))";

/// The crash this guards: a focused input under a key-taking drawer, a
/// help key typed there.  `C-h c` keeps both up, the input selected;
/// `C-h ?` quit with `C-g` leaves the root frame shown; `C-h k` shows
/// `*Help*` in the workspace window, which hides the input and the drawer
/// through `romacs-floater-hide-frame` and leaves that window selected.
#[test]
fn help_keys_in_a_drawer_over_a_focused_input() {
    on_loadup(|vm| {
        vm.eval_source(COMPOSE).unwrap();
        assert_eq!(printed(vm, OPEN), "(t t t t)");
        assert_eq!(printed(vm, INFO), "((input drawer) input focusable t drawer transient t palette focusable (drawer input))");

        let composer = window_id(vm, "(frame-root-window C)");
        let (ran, _, children) = typed(vm, chars(&[8, 'c' as i64, 'n' as i64]));
        assert_eq!(ran, "describe-key-briefly None");
        assert!(children.contains(&composer), "{composer} not in {children:?}");
        assert_eq!(printed(vm, "(list (eq (selected-window) (frame-root-window C)) (romacs-floater-frame-shown-p C)
            (romacs-floater-frame-shown-p D) (eq romacs-floater--keys-buffer (get-buffer \"fl-menu\"))
            (romacs-input-session-open-p S) (current-message) fl-hid)"),
            "(t t t t t \"n runs the command fl-next\" nil)");

        assert_eq!(typed(vm, chars(&[8, '?' as i64, 7])).0, "help-for-help None");
        // Whether the input shows after depends on when the window change
        // functions run while the help screen waits: not asked here.
        assert_eq!(printed(vm, "(list (eq (selected-window) W) (frame-visible-p R) (buffer-name (window-buffer W))
            (romacs-floater-frame-shown-p D) romacs-floater--keys-buffer)"),
            "(t t \"workspace\" nil nil)");

        assert_eq!(printed(vm, OPEN), "(t t t t)");
        assert_eq!(typed(vm, chars(&[8, 'k' as i64, 'n' as i64])), ("describe-key None".into(), true, vec![]));
        assert_eq!(printed(vm, "(list (eq (selected-window) W) (eq (selected-frame) R) (frame-visible-p R)
            (buffer-name (window-buffer W)) (eq (current-buffer) (window-buffer W))
            (frame-visible-p C) (frame-visible-p D) romacs-floater--keys-buffer (romacs-input-session-open-p S) fl-hid)"),
            "(t t t \"*Help*\" t nil nil nil nil (\" *composer*\" \"fl-menu\" \"fl-menu\"))");
    });
}

/// A single-line read (`romacs-input-read-string`) and a session's pill
/// are layers of kind `input`: each runs `romacs-floater-show-functions`
/// as it shows anew and hides through `romacs-floater-hide-frame`, focus
/// back on the window the read was typed in or the session's owner's.
#[test]
fn reads_and_pills_show_and_hide_as_floaters() {
    on_loadup(|vm| {
        vm.eval_source(COMPOSE).unwrap();
        vm.eval_source("(progn (setq romacs-layer-glass t fl-read nil)
            (global-set-key (kbd \"C-c r\") (lambda () (interactive) (setq fl-read (romacs-input-read-string \"Name: \")))))").unwrap();
        let (ran, root, children) = typed(vm, [chars(&[3, 'r' as i64, 'a' as i64]), vec![ret()]].concat());
        assert_eq!((ran.ends_with("None"), root, children), (true, true, vec![]));
        assert_eq!(printed(vm, "(list fl-read fl-shown fl-hid (eq (selected-window) W) (eq (selected-frame) R))"),
                   "(\"a\" (input) (\" *romacs-input*\") t t)");

        assert_eq!(printed(vm, "(progn (setq fl-shown nil fl-hid nil)
            (setq P (romacs-input-create :owner (window-buffer W) :buffer (get-buffer-create \" *drafted*\")
                                         :pill-fn (lambda () \"Draft\")))
            (romacs-input-open P W)
            (list (eq (selected-frame) (romacs-input-session-frame P)) fl-shown))"), "(t (input))");
        assert_eq!(printed(vm, "(progn (romacs-input-hide P t)
            (let ((pill (romacs-floater-info (romacs-input-session-pill-frame P))))
              (list (eq (selected-window) W) (eq (selected-frame) R) fl-hid fl-shown
                    (plist-get pill :kind) (plist-get pill :interaction) (eq (plist-get pill :anchor) W)
                    (plist-get pill :visible))))"),
                   "(t t (\" *drafted*\") (input input) input passive t t)");
        // Opened again, the pill hides once, through the seam.
        assert_eq!(printed(vm, "(progn (setq fl-hid nil) (romacs-input-open P W)
            (list fl-hid (romacs-floater-frame-shown-p (romacs-input-session-pill-frame P))))"),
                   "((\" *romacs-input-pill*\") nil)");

        // The completion layer: shown for a minibuffer, it runs the show
        // functions with `palette', and hides once as the minibuffer exits.
        vm.eval_source("(progn (romacs-input-destroy P) (select-window W) (setq fl-shown nil fl-hid nil fl-read nil)
            (global-set-key (kbd \"C-c m\") (lambda () (interactive) (setq fl-read (read-from-minibuffer \"Name: \")))))").unwrap();
        typed(vm, [chars(&[3, 'm' as i64, 'a' as i64]), vec![ret()]].concat());
        assert_eq!(printed(vm, "(list fl-read romacs-complete-mode fl-shown (length fl-hid)
            (frame-visible-p romacs-complete--layer) (eq (selected-window) W))"),
                   "(\"a\" t (palette) 1 nil t)");
    });
}

/// The page under an open input ends at its top edge, however high its
/// draft: what hides it goes down to where the window's text ends. The tops
/// of a row showed in the strip between the two.
#[test]
fn no_page_shows_under_an_open_input() {
    on_loadup(|vm| {
        vm.eval_source(COMPOSE).unwrap();
        let end = printed(vm, "(nth 3 (window-edges W t nil t))").parse::<i64>().unwrap();
        let mut heights = vec![];
        for lines in [1, 5] {
            vm.eval_source(&format!(r#"(progn (with-current-buffer " *composer*" (erase-buffer) (insert (mapconcat #'identity (make-list {lines} "word") "\n")))
                (romacs-input-open S W))"#)).unwrap();
            let snapshot = vm.frame_snapshot(1280, 800).unwrap();
            let [input] = &snapshot.children[..] else { panic!("{} layers", snapshot.children.len()) };
            let [below, ..] = input.ground.expect("it hides the page");
            assert_eq!(i64::from(input.y) + i64::from(input.height + below), end, "{lines}");
            heights.push(input.height);
        }
        assert!(heights[0] < heights[1], "{heights:?}");
    });
}

/// A card on top of an input covers the page as the input does: a chat's
/// last words end above both. It is narrower by as much on each side, to the
/// pixel, in a window whose width is no whole number of columns too.
#[test]
fn a_card_on_top_of_an_input_covers_the_page_too() {
    on_loadup(|vm| {
        vm.eval_source(COMPOSE).unwrap();
        vm.eval_source("(progn (split-window W (+ 7 (/ (window-pixel-width W) 2)) 'right t)
            (with-current-buffer (get-buffer-create \" *card*\") (insert \"one\\ntwo\\n\")))").unwrap();
        let mut covered = |lines: u32| {
            printed(vm, &format!("(progn (with-current-buffer (romacs-input-session-buffer S) (setq romacs-input-above-lines {lines})) (romacs-input-open S W) (romacs-input-fit S t) (romacs-input--covered S))")).parse::<i64>().unwrap()
        };
        let (bare, carded) = (covered(0), covered(2));
        let card = printed(vm, "(romacs-input-above-height 2 R)").parse::<i64>().unwrap();
        assert_eq!(carded - bare, card);
        assert_eq!(printed(vm, "(let ((card (romacs-input-show-above S (get-buffer \" *card*\") 2)) (input (romacs-input-session-frame S)))
            (let ((inset (- (car (frame-position card)) (car (frame-position input)))))
              (list (> inset 0) (- (frame-pixel-width input) (frame-pixel-width card) (* 2 inset)) (> (mod (frame-pixel-width input) (frame-char-width R)) 0))))"),
            "(t 0 t)");
    });
}

/// A page with places on its left and context on its right, and a composer
/// focused over it. `fl-sides` runs the timers due, as an idle editor does,
/// then says what each side shows. `fl-state` is what a drawer may not
/// change: the page's edges, point and scroll, the focus, and a layer table
/// with no dead buffer in it.
const SIDES: &str = "(progn
  (require 'romacs-sides)
  ;; A fade ends when a test says so, however long its steps take.
  (setq fl-places [(\"One\" . 1) (\"Two\" . 11)] romacs-sides--fade 3600)
  (defun fl-page (name)
    (set-window-buffer W (get-buffer-create name))
    (with-selected-window W
      (erase-buffer)
      (insert \"One\\n\\ntext\\nTwo\\n\\ntext\") (goto-char 12)
      (setq-local romacs-measure 40)
      (romacs-sides-setup (lambda (&rest _) (list fl-places \"Context\"))))
    (fl-sides))
  (defun fl-side (buffer)
    (let ((frame (gethash buffer romacs-layer--frames)))
      (and frame (frame-visible-p frame)
           (with-current-buffer buffer (split-string (buffer-substring-no-properties 1 (point-max)) \"[^[:alpha:]]+\" t)))))
  (defun fl-sides (&optional fading)
    (dotimes (_ 3)
      (dolist (timer (copy-sequence timer-list))
        (when (or (time-less-p (timer--time timer) (time-add nil 0.2)) (unless fading (eq (timer--function timer) #'romacs-sides--faded)))
          (timer-event-handler timer))))
    (let ((view (cdr (assq W romacs-sides--views))))
      (list (fl-side (romacs-sides--view-left view)) (fl-side (romacs-sides--view-right view)))))
  (defun fl-ends () (seq-filter (lambda (timer) (eq (timer--function timer) #'romacs-sides--faded)) timer-list))
  (defun fl-state ()
    (list (window-edges W t nil t) (window-point W) (window-start W) (window-vscroll W t) (selected-window)
          (let ((view (cdr (assq W romacs-sides--views))))
            (mapcar (lambda (side) (frame-position (gethash side romacs-layer--frames)))
                    (list (romacs-sides--view-left view) (romacs-sides--view-right view))))
          (seq-every-p #'buffer-live-p (hash-table-keys romacs-layer--frames))))
  (defun fl-drawer (side &optional width name)
    (setq D (window-frame (romacs-popup-drawer-display-buffer (get-buffer-create (or name \"fl-menu\"))
                                                              `((side . ,side) (window-width . ,(or width 56))))))
    (fl-sides t))
  (fl-page \"page\")
  (romacs-input-open S W)
  (fl-sides))";

/// The centre owns the page. A drawer hides the side it is over, whichever
/// was made first, and the side comes back at its place as the page then is,
/// however the drawer goes. Nothing else changes.
#[test]
fn a_drawer_hides_only_the_side_it_is_over() {
    on_loadup(|vm| {
        vm.eval_source(COMPOSE).unwrap();
        assert_eq!(printed(vm, SIDES), "((\"One\" \"Two\") (\"Context\"))");
        vm.eval_source("(setq fl-was (fl-state))").unwrap();
        assert_eq!(printed(vm, "(fl-drawer 'left)"), "(nil (\"Context\"))");
        assert_eq!(printed(vm, "(progn (setq fl-places (vconcat fl-places [(\"Three\" . 13)]))
            (with-current-buffer \"page\" (romacs-sides-refresh)) (fl-sides))"), "(nil (\"Context\"))");
        // It fades out first. Not even an update of the page draws over what is left of it.
        assert_eq!(printed(vm, "(progn (romacs-popup-dismiss \"fl-menu\")
            (with-current-buffer \"page\" (romacs-sides-refresh)) (fl-sides t))"), "(nil (\"Context\"))");
        assert_eq!(printed(vm, "(fl-sides)"), "((\"One\" \"Two\" \"Three\") (\"Context\"))");
        // The side that is clear of it goes on with the page meanwhile.
        assert_eq!(printed(vm, "(progn (fl-drawer 'right) (setq fl-all fl-places fl-places (seq-take fl-places 2)) (romacs-popup-dismiss \"fl-menu\")
            (with-current-buffer \"page\" (romacs-sides-refresh)) (fl-sides t))"), "((\"One\" \"Two\") nil)");
        assert_eq!(printed(vm, "(progn (setq fl-places fl-all) (with-current-buffer \"page\" (romacs-sides-refresh)) (fl-sides))"), "((\"One\" \"Two\" \"Three\") (\"Context\"))");
        // A fade is timed from the end of the turn that hid the drawer, however long that took. The end of an earlier one ends no later one.
        assert_eq!(printed(vm, "(progn (fl-drawer 'left) (romacs-popup-dismiss \"fl-menu\")
            (list (fl-ends) (fl-sides t) (length (fl-ends))))"), "(nil (nil (\"Context\")) 1)");
        assert_eq!(printed(vm, "(let ((first (car (fl-ends)))) (fl-drawer 'left) (romacs-popup-dismiss \"fl-menu\") (fl-sides t)
            (timer-event-handler first) (list (fl-sides t) (length (fl-ends))))"), "((nil (\"Context\")) 1)");
        assert_eq!(printed(vm, "(fl-sides)"), "((\"One\" \"Two\" \"Three\") (\"Context\"))");
        // Another drawer, over sides now older than it, then the same again.
        for _ in 0..2 {
            assert_eq!(printed(vm, "(fl-drawer 'right)"), "((\"One\" \"Two\" \"Three\") nil)");
            assert_eq!(printed(vm, "(progn (romacs-popup-dismiss \"fl-menu\") (fl-sides))"), "((\"One\" \"Two\" \"Three\") (\"Context\"))");
        }
        // One opened as another goes makes its own room at once. The same one opened again elsewhere fades nowhere.
        for (between, name, left) in [("(romacs-popup-dismiss \"fl-menu\")", "fl-menu", "(\"One\" \"Two\" \"Three\")"), ("nil", "fl-other", "nil")] {
            assert_eq!(printed(vm, &format!("(progn (fl-drawer 'left) {between} (fl-drawer 'right nil \"{name}\"))")), format!("({left} nil)"));
            assert_eq!(printed(vm, "(fl-sides)"), "((\"One\" \"Two\" \"Three\") nil)");
            vm.eval_source(&format!("(romacs-popup-dismiss \"{name}\")")).unwrap();
        }
        // Closed again before the next picture, it does fade where it was last seen.
        assert_eq!(printed(vm, "(progn (fl-sides) (fl-drawer 'left) (romacs-popup-dismiss \"fl-menu\")
            (romacs-popup-drawer-display-buffer (get-buffer \"fl-menu\") '((side . right))) (romacs-popup-dismiss \"fl-menu\") (fl-sides t))"), "(nil nil)");
        assert_eq!(printed(vm, "(fl-sides)"), "((\"One\" \"Two\" \"Three\") (\"Context\"))");
        assert_eq!(printed(vm, "(progn (fl-sides) (equal fl-was (fl-state)))"), "t");
        // A page shown under an open drawer, whose buffer then dies.
        vm.eval_source("(fl-drawer 'left)").unwrap();
        assert_eq!(printed(vm, "(fl-page \"other\")"), "(nil (\"Context\"))");
        // Made last, its side is still under the drawer and the composer.
        let children = vm.frame_snapshot(1280, 800).unwrap().children;
        let context = window_id(vm, "(get-buffer-window (romacs-sides--view-right (cdr (assq W romacs-sides--views))) t)");
        assert_eq!(children[0].windows[0].snapshot.id, context);
        assert_eq!(printed(vm, "(progn (fl-sides) (kill-buffer \"fl-menu\") (fl-sides t))"), "(nil (\"Context\"))");
        assert_eq!(printed(vm, "(fl-sides)"), "((\"One\" \"Two\" \"Three\") (\"Context\"))");
        // One hidden long before leaves nothing to fade as it dies.
        assert_eq!(printed(vm, "(progn (fl-drawer 'left) (romacs-popup-dismiss \"fl-menu\") (fl-sides)
            (kill-buffer \"fl-menu\") (with-current-buffer \"other\" (romacs-sides-refresh)) (fl-sides t))"), "((\"One\" \"Two\" \"Three\") (\"Context\"))");
        assert_eq!(printed(vm, "(equal fl-was (fl-state))"), "t");
    });
}

/// A click on a side that is clear of a drawer counts at once as the drawer
/// goes, while it still fades. A release on a page that has changed since its
/// press does not, even on the same row, and whether the change is drawn yet
/// or only waits to be.
#[test]
fn a_click_beside_a_closing_drawer_counts_unless_the_page_changed() {
    on_loadup(|vm| {
        vm.eval_source(COMPOSE).unwrap();
        vm.eval_source(SIDES).unwrap();
        vm.eval_source("(defun fl-click (between)
            (set-window-point W 5) (with-current-buffer \"page\" (romacs-sides-refresh)) (fl-sides t)
            (let* ((side (romacs-sides--view-left (cdr (assq W romacs-sides--views)))) (window (get-buffer-window side t))
                   (at (with-current-buffer side (goto-char 1) (1- (search-forward \"Two\")))))
              (romacs-sides-click `(down-mouse-1 (,window ,at (0 . 0) 0)))
              (funcall between)
              (romacs-sides-click `(mouse-1 (,window ,at (0 . 0) 0)))
              (window-point W)))").unwrap();
        for gone in ["(romacs-popup-dismiss \"fl-menu\")", "(kill-buffer \"fl-menu\")"] {
            assert_eq!(printed(vm, &format!("(progn (fl-drawer 'right) {gone} (fl-click #'ignore))")), "11", "{gone}");
            // The fade ends between the press and the release, and no other timer runs.
            assert_eq!(printed(vm, "(list (length romacs-sides--fading) (fl-click (lambda () (mapc #'timer-event-handler (fl-ends)))) romacs-sides--fading)"), "(1 11 nil)", "{gone}");
            assert_eq!(printed(vm, "(fl-click (lambda () (with-current-buffer \"page\" (romacs-sides-refresh))))"), "5", "{gone}");
            assert_eq!(printed(vm, &format!("(progn (fl-drawer 'right) {gone} (fl-click (lambda () (setq fl-places (vconcat fl-places [(\"Three\" . 13)]))
                (with-current-buffer \"page\" (romacs-sides-refresh)) (mapc #'timer-event-handler (fl-ends)))))")), "5", "{gone}");
        }
    });
}

/// A page that fails to say what its sides hold leaves the others theirs.
#[test]
fn one_page_failing_leaves_the_sides_of_the_others() {
    on_loadup(|vm| {
        vm.eval_source(COMPOSE).unwrap();
        vm.eval_source(SIDES).unwrap();
        assert_eq!(printed(vm, "(let ((bad (split-window W nil 'below)))
            (with-current-buffer \"page\" (romacs-sides-setup (lambda (window _) (if (eq window bad) (error \"No\") (list fl-places \"Context\")))))
            (fl-sides) (setq fl-places (vconcat fl-places [(\"Three\" . 13)]))
            (mapc #'romacs-sides--queue (list W bad)) (fl-sides))"), "((\"One\" \"Two\" \"Three\") (\"Context\"))");
    });
}

/// As its frame is resized, a drawer keeps to its side at the width it was
/// asked for, where one opened then would be, and hears of its own new size.
/// The sides go by where it now is. Its keys, point and scroll stay. Nothing
/// follows the frame once the drawer has gone.
#[test]
fn a_drawer_follows_the_size_of_its_frame() {
    on_loadup(|vm| {
        vm.eval_source(COMPOSE).unwrap();
        vm.eval_source(SIDES).unwrap();
        vm.eval_source("(with-current-buffer \"fl-menu\"
            (save-excursion (goto-char (point-max)) (dotimes (_ 90) (insert \"line\\n\")))
            (add-hook 'window-size-change-functions (lambda (window) (setq fl-heard (window-pixel-width window))) nil t))").unwrap();
        for (width, columns, sides) in [("32", "32", ["((\"One\" \"Two\") (\"Context\"))", "((\"One\" \"Two\") nil)"]),
                                        ("0.3", "(floor (* 0.3 (frame-width R)))", ["((\"One\" \"Two\") nil)", "((\"One\" \"Two\") nil)"])] {
            vm.eval_source(&format!("(progn (fl-drawer 'right {width}) (setq DW (frame-root-window D))
                (set-window-start DW 200) (set-window-point DW 205) (set-window-hscroll DW 2))")).unwrap();
            for ((w, h), sides) in [(2200, 1200), (1280, 800)].into_iter().zip(sides) {
                // An update of the page already waits, and is applied before the drawer moves.
                vm.eval_source("(with-current-buffer \"page\" (romacs-sides-refresh))").unwrap();
                vm.set_frame_geometry(w, h, 20, 10).unwrap();
                vm.frame_snapshot(w, h).unwrap();
                assert_eq!(printed(vm, "(fl-sides)"), sides, "{width} at {w}");
                vm.frame_snapshot(w, h).unwrap();
                assert_eq!(printed(vm, "(list (frame-width D) (= fl-heard (window-pixel-width DW)) (window-start DW) (window-point DW) (window-hscroll DW)
                    (eq romacs-floater--keys-buffer (window-buffer DW)) (selected-window))"),
                    printed(vm, &format!("(list {columns} t 200 205 2 t (frame-root-window (romacs-input-session-frame S)))")), "{width} at {w}");
                assert_eq!(printed(vm, &format!("(equal (frame-edges D) (let ((other (get-buffer-create \"fl-other\")))
                    (prog1 (frame-edges (romacs-popup-show 'drawer other :anchor 'right
                                          :columns (romacs-popup--drawer-columns R {width})))
                      (romacs-popup-hide other))))")), "t", "{width} at {w}");
            }
            vm.eval_source("(romacs-popup-dismiss \"fl-menu\")").unwrap();
        }
        vm.set_frame_geometry(2200, 1200, 20, 10).unwrap();
        vm.frame_snapshot(2200, 1200).unwrap();
        assert_eq!(printed(vm, "(memq 'romacs-popup--drawers-follow (default-value 'window-size-change-functions))"), "nil");
    });
}
