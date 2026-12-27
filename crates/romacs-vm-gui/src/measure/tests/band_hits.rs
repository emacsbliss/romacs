//! Pointer positions against glyphs the host actually placed.
use super::*;

#[test]
fn zoomed_band_hits_the_painted_sort_button() {
    let mut h = windowed();
    h.eval(r#"(progn
      (require 'tabulated-list)
      (require 'face-remap)
      (delete-other-windows)
      (tabulated-list-mode)
      (set-window-margins nil 2)
      (setq-local tabulated-list-format [("Title" 18 t) ("Score" 10 t :right-align t)]
                  tabulated-list-padding 0 text-scale-remap-header-line t)
      (tabulated-list-init-header)
      (text-scale-set 2))"#);
    let paint = h.paint();
    let score = paint.glyphs.iter().filter(|g| g.5 == GlyphRowRole::HeaderLine)
        .skip_while(|g| g.0 != 'S').take(5).collect::<Vec<_>>();
    assert_eq!(score.iter().map(|g| g.0).collect::<String>(), "Score");
    let title = paint.glyphs.iter().find(|g| g.5 == GlyphRowRole::HeaderLine && g.0 == 'T').unwrap();
    assert!(title.1 > 1.0, "the margin must precede the first label");
    assert_eq!(h.eval(r"(let ((p (romacs--band-string-at
             (list (selected-window) 'header-line '(1 . 0)))))
          (and p (get-text-property (cdr p) 'keymap (car p)) (cdr p)))"), "nil");
    let gap = score[0].1.ceil() - 2.0;
    assert_eq!(h.eval(&format!(r"(let ((p (romacs--band-string-at
             (list (selected-window) 'header-line (cons {gap} 0)))))
          (and p (get-text-property (cdr p) 'keymap (car p))))")), "nil");
    for g in score {
        for x in [g.1.ceil(), (g.1 + g.3).ceil() - 1.0] {
            let hit = h.eval(&format!(r"(let ((p (romacs--band-string-at
                (list (selected-window) 'header-line (cons {x} 0)))))
              (and p (list (tabulated-list--clicked-column (list (selected-window) 'header-line nil 0 p))
                           (eq (get-text-property (cdr p) 'keymap (car p)) tabulated-list-sort-button-map)
                           (stringp (get-text-property (cdr p) 'help-echo (car p))))))"));
            assert_eq!(hit, r#"("Score" t t)"#, "glyph {g:?} at {x}");
        }
    }
}

#[test]
fn band_hits_track_replaced_properties_and_window_contents() {
    let mut h = windowed();
    h.eval(r#"(progn
      (switch-to-buffer (get-buffer-create "first publication"))
      (setq hit-count 0 hit-help "first" hit-map (make-sparse-keymap) painted-map hit-map)
      (setq-local mode-line-format
        '((:eval (progn (setq hit-count (1+ hit-count))
                        (propertize "Z" 'local-map hit-map 'help-echo hit-help))))))"#);
    let probe = r"(let ((p (romacs--band-string-at (list (selected-window) 'mode-line '(2 . 0)))))
      (and p (list (eq painted-map (get-text-property (cdr p) 'local-map (car p)))
                   (get-text-property (cdr p) 'help-echo (car p))
                   (= hit-count painted-count))))";
    h.vm.collect_garbage();
    let first = Rc::new(h.vm.frame_snapshot(h.width, h.height).unwrap());
    assert_eq!(h.eval(probe), "nil");
    let (_, ends) = h.engine.borrow_mut().layout_frame(&first, 1, None).unwrap();
    h.vm.display_apply_layout(&ends).unwrap();
    h.eval("(setq painted-count hit-count)");
    assert_eq!(h.eval(probe), r#"(t "first" t)"#);

    h.eval(r#"(setq hit-map (make-sparse-keymap) hit-help "second")"#);
    let next = h.vm.frame_snapshot(h.width, h.height).unwrap();
    assert!(std::sync::Arc::ptr_eq(&first.windows[0].snapshot, &next.windows[0].snapshot),
            "property changes should reuse the painted window");
    h.eval("(setq painted-count hit-count)");
    assert_eq!(h.eval(probe), r#"(t "first" t)"#);
    let mut invalid = ends.clone();
    invalid.last_mut().unwrap().id = u64::MAX;
    assert!(h.vm.display_apply_layout(&invalid).is_err());
    h.vm.collect_garbage();
    assert_eq!(h.eval(probe), r#"(t "first" t)"#);
    // Replaying the old layout alone cannot accept new properties, even
    // when the publications share the same window snapshot.
    h.vm.display_apply_layout(&ends).unwrap();
    assert_eq!(h.eval(probe), r#"(t "first" t)"#);
    h.vm.display_apply_kept_layout(&next, &ends).unwrap();
    h.eval("(setq painted-map hit-map)");
    h.vm.collect_garbage();
    assert_eq!(h.eval(probe), r#"(t "second" t)"#);
    h.eval(r#"(set-window-buffer nil (get-buffer-create "replacement"))"#);
    assert_eq!(h.eval(probe), "nil");
}

#[test]
fn band_hits_follow_boxes_controls_and_replaced_text_in_another_window() {
    let mut h = windowed();
    h.eval(r#"(progn
      (defface hosted-button '((t :box (:line-width 4 :color "red"))) "Button.")
      (setq-local face-remapping-alist '((header-line-inactive (:height 1.5) header-line-inactive)
                                         (header-line (:height 1.5) header-line)))
      (setq hit-window (selected-window))
      (set-window-parameter hit-window 'header-line-format
        (list "" "α\t" (propertize "gap" 'display '(space :width (40)))
              (propertize "X" 'face 'hosted-button) "Y"))
      (select-window (next-window)))"#);
    let paint = h.paint();
    let mut seen = String::new();
    for g in paint.glyphs.iter().filter(|g| g.5 == GlyphRowRole::HeaderLine && g.0 != '\t') {
        seen.push(g.0);
        let x = g.1.ceil();
        if g.0 == 'X' {
            let gap = x - 12.0;
            assert_eq!(h.eval(&format!("(cdr (romacs--band-string-at (list hit-window 'header-line (cons {gap} 0))))")), "2");
        }
        let expected = match g.0 { 'α' => 0, '^' | 'I' => 1, 'X' => 5, 'Y' => 6, c => panic!("unexpected {c}") };
        for at in [x, (g.1 + g.3).ceil() - 1.0] {
            let hit = h.eval(&format!("(cdr (romacs--band-string-at (list hit-window 'header-line (cons {at} 0))))"));
            assert_eq!(hit, expected.to_string(), "glyph {g:?} at {at}");
        }
    }
    assert_eq!(seen, "α^IXY");
}

#[test]
fn interrupted_layout_keeps_the_accepted_band_geometry_and_help() {
    use romacs_layout_input::cancel;
    let mut h = windowed();
    h.eval(r#"(setq-local mode-line-format
        (list "" (propertize " " 'display '(space :width (20))) (propertize "Z" 'help-echo "old")))"#);
    h.paint();
    let help = |h: &mut Hosted, x: i32| h.eval(&format!(r"(let ((p (romacs--band-string-at
            (list (selected-window) 'mode-line (cons {x} 0)))))
          (and p (get-text-property (cdr p) 'help-echo (car p))))"));
    assert_eq!(help(&mut h, 22), r#""old""#);

    h.eval(r#"(progn
      (setq-local mode-line-format
        (list "" (propertize " " 'display '(space :width (80))) (propertize "Z" 'help-echo "new")))
      (force-window-update (selected-window)))"#);
    let next = Rc::new(h.vm.frame_snapshot(h.width, h.height).unwrap());
    let result = cancel::with_probe(|| true, || h.engine.borrow_mut().layout_frame(&next, 2, None));
    assert_eq!(result.err().as_deref(), Some(cancel::STOPPED));
    h.vm.collect_garbage();
    assert_eq!(help(&mut h, 22), r#""old""#);
    assert_eq!(help(&mut h, 82), "nil");

    h.paint();
    assert_eq!(help(&mut h, 22), "nil");
    assert_eq!(help(&mut h, 82), r#""new""#);
    h.eval("(setq-local mode-line-format nil)");
    h.paint();
    assert_eq!(help(&mut h, 82), "nil");
}
