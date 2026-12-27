//! A page of `lisp/ui/romacs-page.el` as it is painted: where its boxes
//! stand round their words.
use super::*;
use romacs_display_protocol::frame_glyphs::TextBlock;

/// The glyphs of a window with the page, `(CHAR LEFT TOP RIGHT BOTTOM)`, and its boxes.
type Shown = (Vec<(char, [f32; 4])>, Vec<TextBlock>);

/// A page of more chips than are one line of its buffer, all in sight in the
/// frame's one window: it has lines of 64.
fn chips() -> Hosted {
    let mut h = hosted_with(Some((1212, 5600)));
    h.vm.set_display_host(Some(Box::new(crate::fonts::Display::new().unwrap())));
    assert!(h.vm.open_display());
    h.eval(r#"(progn (require 'romacs-page) (delete-other-windows) (romacs-page-mode)
      (setq mode-line-format nil romacs-page-draw-function (lambda ()
        (romacs-page-show (list (romacs-page-section 'tags nil 'chips
          (mapcar (lambda (n) (romacs-page-item n (format "x%dx" (mod (* n n n) 99991)) :note "xx")) (number-sequence 1 330)))))))
      (funcall romacs-page-draw-function))"#);
    h
}

/// What each window shows.
fn shown(h: &mut Hosted) -> Vec<Shown> {
    h.paint();
    let snapshot = h.vm.frame_snapshot(h.width, h.height).unwrap();
    let ids: Vec<_> = snapshot.windows.iter().map(|window| window.snapshot.id.cast_signed()).collect();
    let (frame, _) = h.engine.borrow_mut().layout_frame(&Rc::new(snapshot), 1, None).unwrap();
    let glyphs = |id| frame.glyph_list().iter().filter_map(|glyph| match glyph {
        FrameGlyph::Char { window_id, char, x, y, width, height, .. } if window_id.get() == id && *char != ' ' =>
            Some((*char, [*x, *y, x + width, y + height])),
        _ => None,
    }).collect();
    ids.into_iter().map(|id| (glyphs(id), frame.blocks.iter().filter(|block| block.window.get() == id).copied().collect()))
        .filter(|(_, blocks): &Shown| !blocks.is_empty()).collect()
}

/// What BLOCK keeps free around the words in it: left, top, right, bottom.
fn room(block: &TextBlock, glyphs: &[(char, [f32; 4])]) -> [f32; 4] {
    let b = block.bounds;
    let inside = glyphs.iter().map(|glyph| glyph.1).filter(|g| g[0] >= b.x && g[2] <= b.right() && g[1] >= b.y && g[3] <= b.bottom());
    let words = inside.reduce(|a, g| [a[0].min(g[0]), a[1].min(g[1]), a[2].max(g[2]), a[3].max(g[3])]).expect("words in every box");
    [words[0] - b.x, words[1] - b.y, b.right() - words[2], b.bottom() - words[3]]
}

/// Defects: room faked by characters, uneven or gone once the text is zoomed;
/// chips nearer to those beside them than to the next row's, or those of
/// the buffer's next line than of its own rows; a selection that moves a word
/// or is another box than the chip's.
#[test]
fn chips_have_the_scale_s_room_on_all_sides_selected_or_not() {
    let mut h = chips();
    for (arrange, zoom) in [("(ignore)", 0), ("(ignore)", 2), ("(split-window-right -70)", 0)] {
        h.eval(&format!("(progn {arrange} (text-scale-set {zoom}))"));
        let pixels = |h: &mut Hosted, form: &str| h.eval(form).parse::<f32>().unwrap();
        let (s, xs, gap) = (pixels(&mut h, "(romacs-ui-space 's)"), pixels(&mut h, "(romacs-ui-space 'xs)"), pixels(&mut h, "(romacs-ui-chip-gap)"));
        assert_eq!(zoom > 0, s > 8.0, "the spaces grow with the text");
        let mut first = None;
        for at in [1, 40, 65] {
            h.eval(&format!("(progn (romacs-page-goto 'tags {at}) (dolist (window (window-list)) (set-window-point window (point)) (set-window-start window 1)) (romacs-list-highlight))"));
            let windows = shown(&mut h);
            assert_eq!(windows.len(), if arrange == "(ignore)" { 1 } else { 2 });
            let still: Vec<_> = windows.into_iter().map(|(glyphs, blocks)| {
                // The selection is a box of its own over the chip's.
                let (selection, chips): (Vec<_>, Vec<_>) = blocks.into_iter().partition(|block| block.selected.is_some());
                let bounds: Vec<_> = chips.iter().map(|block| block.bounds).collect();
                assert_eq!(bounds.len(), 330, "{arrange} {zoom}: every chip is one piece");
                assert_eq!(selection.iter().map(|block| block.bounds).collect::<Vec<_>>(), [bounds[at - 1]], "{arrange} {zoom}: chip {at}");
                for block in &chips {
                    let room = room(block, &glyphs);
                    assert!(room.iter().zip([s, xs, s, xs]).all(|(is, due)| (is - due).abs() < 0.01), "{arrange} {zoom}: {room:?} in {block:?}");
                }
                for (a, b) in bounds.iter().zip(&bounds[1..]) {
                    let is = if a.y.to_bits() == b.y.to_bits() { b.x - a.right() } else { b.y - a.bottom() };
                    assert!((is - gap).abs() < 0.01, "{arrange} {zoom}: {is} between {a:?} and {b:?}");
                }
                (glyphs, bounds)
            }).collect();
            if let Some(first) = &first { assert_eq!(&still, first, "{arrange} {zoom}: chip {at} selected moves nothing"); }
            first.get_or_insert(still);
        }
    }
    // A page that nobody draws anew keeps the room it was drawn with.
    h.eval("(progn (setq romacs-page-draw-function nil) (text-scale-set 3))");
    for (_, blocks) in shown(&mut h) {
        let (selection, chips): (Vec<_>, Vec<_>) = blocks.into_iter().partition(|block| block.selected.is_some());
        assert_eq!(selection.len(), 1);
        assert!(chips.iter().any(|chip| chip.bounds == selection[0].bounds), "{:?} is not a chip's", selection[0].bounds);
    }
}
