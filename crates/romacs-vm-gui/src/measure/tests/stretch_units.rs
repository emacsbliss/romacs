//! Font and frame units in already displayed rows and bands.
use super::*;
use GlyphRowRole::{HeaderLine, Text};

fn edges(paint: &Paint, role: GlyphRowRole, ch: char) -> (i64, i64) {
    let glyph = paint.glyphs.iter().find(|g| g.5 == role && g.0 == ch)
        .unwrap_or_else(|| panic!("missing {ch} in {role:?}: {:?}", paint.glyphs));
    (px::truncate(glyph.1), px::truncate(glyph.1 + glyph.3))
}

fn scaled(h: &mut Hosted, zoom: i32) -> (Paint, i64) {
    h.eval(&format!("(text-scale-set {zoom})"));
    let paint = h.paint();
    let width: i64 = h.eval("(window-font-width)").parse().unwrap();
    let frame = h.eval("(frame-char-width)").parse::<i64>().unwrap();
    assert_eq!(width.cmp(&frame), zoom.cmp(&0));
    (paint, width)
}

#[test]
fn frame_columns_and_unscaled_headers_stay_fixed_when_text_grows() {
    let mut h = windowed();
    h.eval(r#"(progn (require 'face-remap)
      (set-face-attribute 'header-line nil :height (face-attribute 'default :height))
      (setq header-line-format (list "" (propertize " " 'display '(space :align-to (4 . width))) "A"
        (propertize " " 'display '(space :width (2 . width))) "B"
        (propertize " " 'display '(space :align-to 10)) "F")
        text-scale-remap-header-line nil)
      (insert (propertize " " 'display '(space :align-to 2)) "C"
              (propertize " " 'display '(space :align-to (6 . width))) "D\n"
              (propertize "E" 'line-prefix '(space :align-to (+ (17) (2 . width)))) "\n"
              (propertize "I" 'line-prefix '(space :width (3 . width)))))"#);
    let frame = h.eval("(frame-char-width)").parse::<i64>().unwrap();
    for zoom in [0, 2] {
        let (paint, width) = scaled(&mut h, zoom);
        assert_eq!(edges(&paint, HeaderLine, 'A').0, 4 * frame);
        assert_eq!(edges(&paint, HeaderLine, 'B').0, 7 * frame);
        assert_eq!(edges(&paint, HeaderLine, 'F').0, 10 * frame);
        assert_eq!(edges(&paint, Text, 'C').0, 2 * frame);
        assert_eq!(edges(&paint, Text, 'D').0, 6 * width);
        assert_eq!(edges(&paint, Text, 'E').0, 17 + 2 * width);
        assert_eq!(edges(&paint, Text, 'I').0, 3 * width);
    }
}

fn check_columns(paint: &Paint, width: i64) {
    let left = edges(paint, Text, 'Z').0;
    assert_eq!(edges(paint, HeaderLine, 'N').0, left);
    assert_eq!(edges(paint, HeaderLine, 'S').0, left + 12 * width);
    let end = edges(paint, Text, '2').1;
    assert_eq!(edges(paint, HeaderLine, 'e').1, end);
    assert_eq!(end, left + 17 * width);
    assert_eq!(edges(paint, HeaderLine, 'G').0, left + 18 * width);
    assert_eq!(edges(paint, Text, 'H').0, left + 18 * width);
}

fn table(printer: &str) {
    let mut h = windowed();
    h.eval(&format!(r#"(progn (require 'face-remap) (require 'romacs-list-rows-columns)
      (require 'romacs-pane-header)
      (delete-other-windows) (modify-frame-parameters nil '((left-fringe . 8)))
      {printer}
      (setq-local romacs-pane-header t)
      (split-window-below))"#));
    for style in ["none", "pill"] {
        h.eval(&format!("(modify-frame-parameters nil '((romacs-pane-header . {style})))"));
        assert_eq!(h.eval("(window-tab-line-height)") == "0", style == "none");
        for zoom in [0, 2, -1] {
            let (paint, width) = scaled(&mut h, zoom);
            check_columns(&paint, width);
            // Paint reports the top window, now with the inactive band's face.
            h.eval("(select-window (next-window))");
            check_columns(&h.paint(), width);
            h.eval("(select-window (next-window))");
        }
    }
}

#[test]
fn paged_columns_follow_live_zoom() {
    table(r#"(romacs-list-rows-table-mode)
      (setq romacs-list-rows-columns '(("Nick" 1 6 :gap 3) ("Score" 2 8 :align right) ("Group" 3 fill)))
      (romacs-list-rows-show (romacs-rows-sequence [[1 "Zoe" 12 "History"]]))"#);
}

#[test]
fn tabulated_columns_follow_live_zoom() {
    for native in ["t", "nil"] {
        table(&format!(r#"(tabulated-list-mode)
          (setq tabulated-list-format [("Nick" 6 t :pad-right 3) ("Score" 8 t :right-align t) ("Group" 8 nil)]
                tabulated-list-entries '((1 ["Zoe" "12" "History"])))
          (tabulated-list-init-header)
          (let ((tabulated-list--native {native})) (tabulated-list-print))"#));
    }
}
