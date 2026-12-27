//! Line numbers and the space they take in a real window.
use super::*;
use romacs_display_protocol::{Color, FrameGlyphBuffer};

fn drawn(h: &mut Hosted) -> FrameGlyphBuffer {
    let snapshot = h.vm.frame_snapshot(h.width, h.height).unwrap();
    let (frame, ends) = h.engine.borrow_mut().layout_frame(&Rc::new(snapshot), 1, None).unwrap();
    h.vm.display_apply_layout(&ends).unwrap();
    frame
}

#[test]
fn end_of_buffer_lights_the_empty_last_line() {
    let mut h = beside();
    h.eval(r##"(progn (delete-other-windows) (erase-buffer) (insert "one\ntwo\nthree\nfour\n")
        (set-face-attribute 'line-number-current-line nil :foreground "#123456")
        (setq line-move-visual nil))"##);
    let results = ["t", "'relative", "'visual"].map(|mode| {
        h.eval(&format!("(progn (setq display-line-numbers {mode}) (goto-char 1))"));
        h.paint();
        h.eval("(end-of-buffer)");
        let frame = drawn(&mut h);
        let digits: Vec<_> = frame.glyph_list().iter().filter_map(|g| match g {
            FrameGlyph::Char { char, face_id, row_role: GlyphRowRole::LineNumber, .. } => Some((*char, *face_id)),
            _ => None,
        }).collect();
        let last_lit = digits.len() == 5 && digits[..4].iter().all(|d| d.1 == digits[0].1 && d.1 != digits[4].1);
        (digits.iter().map(|d| d.0).collect::<String>(), last_lit)
    });
    assert_eq!(results, ["12345", "43215", "43215"].map(|labels| (labels.to_owned(), true)));
}

#[test]
fn fitting_and_display_actions_leave_the_requested_text_columns() {
    let mut h = beside();
    h.eval(r#"(progn (delete-other-windows) (setq b (get-buffer-create "numbered"))
        (with-current-buffer b (insert (make-string 40 ?m) "\nshort\n" (make-string 40 ?w) "\n")
          (goto-char 1) (setq-local display-line-numbers t truncate-partial-width-windows nil))
        (setq w (split-window-right)) (set-window-buffer w b))"#);
    h.paint();
    let fit = h.eval("(let ((fit-window-to-buffer-horizontally t))
        (fit-window-to-buffer w) (list (window-body-width w) (with-selected-window w (count-screen-lines))))");
    let requested = h.eval("(progn (delete-other-windows)
        (window-body-width (display-buffer b '(display-buffer-in-direction (direction . right) (window-width . (body-columns . 50))))))");
    assert_eq!((fit.as_str(), requested.as_str()), ("(40 3)", "50"));
}

#[test]
fn large_number_faces_keep_the_leading_digit() {
    let mut h = beside();
    h.eval(r#"(progn (delete-other-windows) (erase-buffer) (insert (make-string 1276 ?\n) "end\nmore")
        (set-window-start nil (line-beginning-position 0)) (setq display-line-numbers t))"#);
    for face in ["line-number", "line-number-current-line"] {
        h.eval(&format!("(set-face-attribute '{face} nil :height 1.6)"));
        let frame = drawn(&mut h);
        let mut label = String::new();
        for glyph in &frame.glyph_list() {
            if let FrameGlyph::Char { char, x, clip_rect: Some(clip), row_role: GlyphRowRole::LineNumber, .. } = glyph {
                assert!(*x >= clip.x, "{face}: {char} starts at {x}, clipped at {}", clip.x);
                label.push(*char);
            }
        }
        assert_eq!(label, "12771278");
        h.eval(&format!("(set-face-attribute '{face} nil :height 'unspecified)"));
    }
}

#[test]
fn margins_and_fringes_stand_outside_the_numbers() {
    let mut h = beside();
    h.eval("(progn (delete-other-windows) (setq display-line-numbers t) (set-window-margins nil 30 30))");
    let paint = h.paint();
    let digit = paint.glyphs.iter().find(|g| g.5 == GlyphRowRole::LineNumber).unwrap();
    let text = paint.glyphs.iter().find(|g| g.5 == GlyphRowRole::Text).unwrap();
    assert!((text.1 - digit.1 - digit.3).abs() <= px::of(h.vm.canonical_cell().1));
    let x = 30 * h.vm.canonical_cell().1 + 2;
    assert_eq!(h.eval(&format!("(nth 1 (posn-at-x-y {x} 2 nil t))")), "left-fringe");
}

#[test]
fn one_number_strip_spans_wrapped_rows() {
    let mut h = beside();
    h.eval(r##"(progn (delete-other-windows) (erase-buffer) (insert (make-string 260 ?x) "\ny")
        (goto-char 1) (setq display-line-numbers t truncate-lines nil)
        (set-face-attribute 'line-number nil :background "#123456")
        (set-face-attribute 'line-number-current-line nil :background "#456789"))"##);
    let paint = h.paint();
    assert!(paint.rows.len() > 2);
    let frame = drawn(&mut h);
    let strips = |pixel| frame.glyph_list().iter().filter_map(|g| match g {
        FrameGlyph::Background { bounds, color } if *color == Color::from_pixel(pixel) => Some((px::truncate(bounds.y), px::truncate(bounds.height))),
        _ => None,
    }).collect::<Vec<_>>();
    let last = paint.rows.last().unwrap();
    assert_eq!(strips(0x12_34_56), [(0, px::truncate(last.y + last.height))]);
    assert_eq!(strips(0x45_67_89), [(0, px::truncate(paint.rows[0].height))]);
}
