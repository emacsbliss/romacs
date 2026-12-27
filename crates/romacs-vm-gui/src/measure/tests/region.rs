//! The region over a window's text. `Hosted::paint` compares each window
//! reused with the same text converted with the region merged into it.
use super::*;

const REGION: [u8; 3] = [0x10, 0x20, 0x30];

fn count(h: &mut Hosted, name: &str) -> u64 { h.eval(&format!("(cdr (assq '{name} (romacs--display-stats)))")).parse().unwrap() }

/// A window of TEXT, a Lisp form, with the region's background REGION.
/// No collection comes in the middle: after one every window is converted again.
fn with_text(text: &str) -> Hosted {
    let mut h = hosted();
    h.eval(&format!(r##"(progn
      (setq gc-cons-threshold most-positive-fixnum) (transient-mark-mode 1) (setq mode-line-format nil buffer-invisibility-spec t)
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

/// The first window's glyphs, but not the colour that a selected newline
/// gives the rest of its row.
fn text(h: &mut Hosted) -> Vec<(char, f32, f32, f32, f32, GlyphRowRole)> {
    let mut glyphs = h.paint().glyphs;
    glyphs.retain(|glyph| glyph.0 != '\t');
    glyphs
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
        for point in 1..=end {
            let rebuilt = count(&mut h, "windows-rebuilt");
            h.eval(&format!("(goto-char {point})"));
            h.paint();
            let hidden = h.eval("(or (invisible-p (point)) (get-text-property (point) 'display))") != "nil";
            assert!(hidden || count(&mut h, "windows-rebuilt") == rebuilt, "mark {mark}, point {point}: the text was converted again");
        }
    }
    assert_eq!(selected(&mut h), ["", ""], "from the text's end to itself");
}

/// Moving the region changes both its colour and the relative numbers,
/// without converting the text again, including a display string.
#[test]
fn the_region_moves_beside_numbers_without_rebuilding() {
    let mut h = with_text(r#"
      (insert "one\ntwo\nthree\nfour")
      (put-text-property 15 19 'display "IV")
      (goto-char 1) (push-mark 1 t t)
      (setq-local display-line-numbers 'relative line-move-visual t)"#);
    h.vm.set_display_host(Some(Box::new(crate::fonts::Display::new().unwrap())));
    assert!(h.vm.open_display());
    h.paint();
    let rebuilt = count(&mut h, "windows-rebuilt");
    for (point, shown) in [(9, "one\ntwo\n"), (5, "one\n"), (1, "")] {
        h.eval(&format!("(goto-char {point})"));
        let paint = h.paint();
        assert!(paint.glyphs.iter().any(|g| g.5 == GlyphRowRole::LineNumber));
        assert_eq!(selected(&mut h)[0], shown);
        assert_eq!(count(&mut h, "windows-rebuilt"), rebuilt, "point {point}");
    }
}

/// Light under the region, on a card and over a line with a mark in it: it
/// stays as the region comes, moves and goes, and no move converts the text.
#[test]
fn a_region_moves_over_light_and_leaves_it() {
    let mut h = with_text(r#"(put 'lit 'romacs-glow (romacs--glow-compile 100 '((0 1) (1 0))))
      (insert "above\n" (propertize "a card\nof two\n" 'romacs-block '(romacs-block :id c :face highlight :motion lit)) "changed line\nbelow\n")
      (overlay-put (make-overlay 21 33 nil t) 'romacs-block '(romacs-block :face highlight :motion (lit 0 60000)))
      (overlay-put (make-overlay 23 26) 'face 'underline) (goto-char 1)"#);
    let lights = |h: &mut Hosted| {
        let shown = h.vm.frame_snapshot(h.width, h.height).unwrap().windows[0].snapshot.clone();
        shown.blocks.iter().filter(|block| block.lit().is_some()).cloned().collect::<Vec<_>>()
    };
    h.paint();
    let lit = lights(&mut h);
    assert_eq!(lit.iter().map(|light| light.bytes.clone()).collect::<Vec<_>>(), [6..20, 20..32]);
    h.eval("(push-mark 1 t t)");
    h.paint();
    let rebuilt = count(&mut h, "windows-rebuilt");
    for point in [9, 24, 39, 22, 4] {
        h.eval(&format!("(goto-char {point})"));
        h.paint();
        assert_eq!(lights(&mut h), lit, "point {point}");
        assert_eq!(selected(&mut h)[0].chars().count(), point - 1, "point {point}");
    }
    assert_eq!(count(&mut h, "windows-rebuilt"), rebuilt, "a move converted the text again");
    h.eval("(deactivate-mark)");
    h.paint();
    assert_eq!(lights(&mut h), lit);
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
/// which covers the other, so on where the region ends; and a region can
/// swap two such overlays that cross. Flymake's marks do neither, nor
/// does a mark with no face, which shows nothing.
#[test]
fn an_overlay_of_the_region_s_priority_shows_where_the_region_covers_it() {
    let mut h = with_text(r##"(insert "abcdefgh\n") (overlay-put (make-overlay 3 6) 'face '(:background "#506070"))
      (goto-char 1) (push-mark 1 t t)"##);
    for (point, shown) in [(2, "a"), (5, "abcd"), (8, "abfg"), (5, "abcd"), (1, "")] {
        h.eval(&format!("(goto-char {point})"));
        h.paint();
        assert_eq!(selected(&mut h)[0], shown, "point {point}");
    }
    for (first, second, reused) in [
        ("(make-overlay 1 7) '(:underline \"#a00000\") '(nil . 45)", "(make-overlay 3 8) '(:underline \"#0000a0\") nil", false),
        ("(make-overlay 2 7) '(:underline \"#a00000\") '(nil . 45)", "(make-overlay 3 6) '(:underline \"#0000a0\") '(nil . 46)", true),
        ("(make-overlay 1 7) nil '(nil . 45)", "(make-overlay 3 8) '(:underline \"#0000a0\") nil", true),
    ] {
        h.eval(&format!(r"(progn (deactivate-mark) (remove-overlays)
          (dolist (mark (list (list {first}) (list {second})))
            (overlay-put (car mark) 'face (nth 1 mark)) (overlay-put (car mark) 'priority (nth 2 mark)))
          (goto-char 2) (push-mark 2 t t))"));
        h.paint();
        let rebuilt = count(&mut h, "windows-rebuilt");
        for point in [9, 5, 10, 4, 8, 3] {
            h.eval(&format!("(goto-char {point})"));
            h.paint();
        }
        assert_eq!(count(&mut h, "windows-rebuilt") == rebuilt, reused, "{first}, {second}");
    }
}

/// A region that covers an overlay is merged under it, so its face comes
/// after the overlay's own `default`: a height `default` is remapped to
/// still counts once.
#[test]
fn a_region_over_a_covered_overlay_leaves_its_remapped_height() {
    let mut h = with_text(r#"(insert "abcdef\n") (setq-local face-remapping-alist '((default (:height 1.5))))
      (let ((over (make-overlay 2 5))) (overlay-put over 'face '(bold default)) (overlay-put over 'priority '(nil . 101)))"#);
    let own = text(&mut h);
    h.eval("(progn (goto-char 1) (push-mark 1 t t))");
    for point in 2..=7 {
        h.eval(&format!("(goto-char {point})"));
        assert_eq!(text(&mut h), own, "point {point}");
    }
    assert_eq!(selected(&mut h)[0], "abcdef");
}

/// A face given as a string, the default face, a face's box and a chip lay
/// their text out as they do unselected, wherever that is asked, and show
/// the region's colour.
#[test]
fn text_takes_the_same_room_selected() {
    let mut h = with_text(r##"
      (insert "a" (propertize "BIG" 'face "hosted-big") "b\n" (propertize "W" 'display (propertize "WW" 'face "hosted-big")) "\n"
        (propertize "box" 'face '(:box (:line-width 3 :style released-button) :background "#405060")) (propertize "plain" 'face 'default) "\n"
        "on " (propertize "chip" 'romacs-block '(romacs-block :id c :face (:background "#304050") :extent inline :pad 5 :gap 7)) " and\n")"##);
    // Boxes keep room in a window system alone.
    h.vm.set_display_host(Some(Box::new(crate::fonts::Display::new().unwrap())));
    assert!(h.vm.open_display());
    let size = "(list (window-text-pixel-size) (progn (goto-char (point-max)) (posn-x-y (posn-at-point))))";
    let own = (text(&mut h), h.eval(size));
    let chip = own.0.iter().position(|glyph| glyph.0 == 'c').unwrap();
    let (before, first) = (own.0[chip - 1], own.0[chip]);
    let room = first.1 - before.1 - before.3;
    assert!((room - 12.0).abs() < 0.5, "the chip's gap and pad take {room} pixels");
    h.eval("(progn (goto-char 1) (push-mark 1 t t))");
    let end: usize = h.eval("(point-max)").parse().unwrap();
    for point in 2..=end {
        h.eval(&format!("(goto-char {point})"));
        assert_eq!(text(&mut h), own.0, "point {point}");
    }
    assert_eq!(h.eval(size), own.1);
    let shown = selected(&mut h);
    assert!(shown[0].contains("on chip and"), "{shown:?}");
}
