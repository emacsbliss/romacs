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
