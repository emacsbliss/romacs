//! The region over a window's text. `Hosted::paint` compares each window
//! reused with the same text converted with the region merged into it.
use super::*;

const REGION: [u8; 3] = [0x10, 0x20, 0x30];

fn count(h: &mut Hosted, name: &str) -> u64 { h.eval(&format!("(cdr (assq '{name} (romacs--display-stats)))")).parse().unwrap() }

/// A window of TEXT, a Lisp form, with the region's background REGION.
fn with_text(text: &str) -> Hosted {
    let mut h = hosted();
    h.eval(&format!(r##"(progn
      (transient-mark-mode 1) (setq mode-line-format nil buffer-invisibility-spec t)
      (set-face-attribute 'region nil :background "#102030" :extend t)
      {text})"##));
    h
}

/// What each window shows in the region's background.
fn selected(h: &mut Hosted) -> Vec<String> {
    let frame = h.vm.frame_snapshot(h.width, h.height).unwrap();
    frame.windows[..2].iter().map(|window| {
        let shown = &window.snapshot;
        shown.text.face_runs.iter().filter(|run| shown.faces[run.face.0 as usize].background == REGION)
            .map(|run| &shown.text.utf8[run.bytes.clone()]).collect()
    }).collect()
}

/// Hidden, replaced and added text, a control character, wide and Greek
/// characters, and faces over and under the region: from any mark a move
/// to a character that shows converts nothing, and shows what a
/// conversion does.
#[test]
fn a_region_s_end_moves_over_text_of_every_kind_without_converting_it() {
    let mut h = with_text(r##"
      (insert "plain **bold** αβγ ώρα\n漢字 wide" 1 "\ttab 👍🏽 e\u0301\nshown as other\n\nlow line\nlast")
      (dolist (at '(7 13)) (put-text-property at (+ at 2) 'invisible t))
      (put-text-property 9 13 'face 'bold)
      (put-text-property 16 20 'face '(:background "#304050" :inverse-video t))
      (search-backward "other")
      (put-text-property (point) (+ (point) 5) 'display (propertize "OTHER\nWAY" 'face '(:background "#405060" :extend t)))
      (let ((strings (make-overlay 25 29)) (over (make-overlay 17 26)) (under (progn (search-forward "low") (make-overlay (pos-bol) (1+ (pos-eol))))))
        (overlay-put strings 'before-string "<<") (overlay-put strings 'after-string (propertize ">>" 'face 'bold))
        (overlay-put strings 'face 'italic)
        (overlay-put over 'face '(:background "#506070")) (overlay-put over 'priority 1)
        (overlay-put under 'face '(:background "#607080" :extend t)) (overlay-put under 'priority -50))"##);
    let end: usize = h.eval("(point-max)").parse().unwrap();
    for mark in [1, 8, 18, 27, end] {
        h.eval(&format!("(progn (goto-char 1) (push-mark {mark} t t))"));
        h.paint();
        for point in 1..end {
            let rebuilt = count(&mut h, "windows-rebuilt");
            h.eval(&format!("(goto-char {point})"));
            h.paint();
            let hidden = h.eval("(or (invisible-p (point)) (get-text-property (point) 'display))") != "nil";
            assert!(hidden || count(&mut h, "windows-rebuilt") == rebuilt, "mark {mark}, point {point}: the text was converted again");
        }
    }
    assert_eq!(selected(&mut h), ["t", ""], "from the text's end to its last character");
}

/// Two windows on one buffer: the selected one alone shows the region, to
/// its own point, though that is inside hidden markup.
#[test]
fn the_region_is_the_selected_window_s_to_its_own_point() {
    let mut h = with_text(r#"(insert "one **two** τρία 漢字\nfour\n")
      (put-text-property 5 7 'invisible t) (put-text-property 10 12 'invisible t)
      (goto-char 1) (set-window-buffer (next-window) (current-buffer)) (set-window-point (next-window) 17) (push-mark 1 t t)"#);
    for (point, shown) in [(3, "on"), (6, "one "), (9, "one tw"), (11, "one two"), (15, "one two τρ"), (19, "one two τρία 漢"), (3, "on")] {
        h.eval(&format!("(goto-char {point})"));
        h.paint();
        assert_eq!(selected(&mut h), [shown, ""], "point {point}");
    }
    h.eval("(select-window (next-window))");
    h.paint();
    assert_eq!(selected(&mut h), ["", "one two τρία"]);
    h.eval("(progn (goto-char 8) (deactivate-mark))");
    h.paint();
    assert_eq!(selected(&mut h), ["", ""]);
}

/// Which of the region and an overlay of its priority shows turns on
/// which covers the other, so on where the region ends.
#[test]
fn an_overlay_of_the_region_s_priority_shows_where_the_region_covers_it() {
    let mut h = with_text(r##"(insert "abcdefgh\n") (overlay-put (make-overlay 3 6) 'face '(:background "#506070"))
      (goto-char 1) (push-mark 1 t t)"##);
    for (point, shown) in [(2, "a"), (5, "abcd"), (8, "abfg"), (5, "abcd"), (1, "")] {
        h.eval(&format!("(goto-char {point})"));
        h.paint();
        assert_eq!(selected(&mut h)[0], shown, "point {point}");
    }
}
