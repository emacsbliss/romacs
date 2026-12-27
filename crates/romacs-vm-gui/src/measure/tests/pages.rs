//! A page of `lisp/ui/romacs-page.el` as it is painted: where its boxes
//! stand round their words.
use super::*;
use romacs_display_protocol::frame_glyphs::TextBlock;

/// The glyphs of the page's window, `(CHAR LEFT TOP RIGHT BOTTOM)`, and its boxes.
type Shown = (Vec<(char, [f32; 4])>, Vec<TextBlock>);

/// A page of more chips than a line of its buffer has, in the frame's one window.
fn chips() -> Hosted {
    let mut h = hosted_with(Some((1212, 1400)));
    h.vm.set_display_host(Some(Box::new(crate::fonts::Display::new().unwrap())));
    assert!(h.vm.open_display());
    h.eval(r#"(progn (require 'romacs-page) (delete-other-windows) (romacs-page-mode)
      (setq mode-line-format nil romacs-page-draw-function (lambda ()
        (romacs-page-show (list (romacs-page-section 'tags nil 'chips
          (mapcar (lambda (n) (romacs-page-item n (format "x%dx" (* n n n)) :note "xx")) (number-sequence 1 90)))))))
      (funcall romacs-page-draw-function))"#);
    h
}

fn shown(h: &mut Hosted) -> Shown {
    h.paint();
    let snapshot = h.vm.frame_snapshot(h.width, h.height).unwrap();
    let id = snapshot.windows[0].snapshot.id;
    let (frame, _) = h.engine.borrow_mut().layout_frame(&Rc::new(snapshot), 1, None).unwrap();
    let glyphs = frame.glyph_list().iter().filter_map(|glyph| match glyph {
        FrameGlyph::Char { window_id, char, x, y, width, height, .. } if window_id.get() == id.cast_signed() && *char != ' ' =>
            Some((*char, [*x, *y, x + width, y + height])),
        _ => None,
    }).collect();
    (glyphs, frame.blocks.iter().filter(|block| block.window.get() == id.cast_signed()).copied().collect())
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
    for (arrange, zoom) in [("(ignore)", 0), ("(ignore)", 2), ("(split-window-right)", 0)] {
        h.eval(&format!("(progn {arrange} (text-scale-set {zoom}))"));
        let space = |h: &mut Hosted, name: &str| h.eval(&format!("(romacs-ui-space '{name})")).parse::<f32>().unwrap();
        let (s, xs) = (space(&mut h, "s"), space(&mut h, "xs"));
        assert_eq!(zoom > 0, s > 8.0, "the spaces grow with the text");
        let mut first = None;
        for at in [1, 40, 65] {
            h.eval(&format!("(progn (romacs-page-goto 'tags {at}) (set-window-start nil 1))"));
            let (glyphs, blocks) = shown(&mut h);
            // The selection is a box of its own over the chip's.
            let (selection, chips): (Vec<_>, Vec<_>) = blocks.into_iter().partition(|block| block.selected.is_some());
            let bounds: Vec<_> = chips.iter().map(|block| block.bounds).collect();
            assert_eq!(bounds.len(), 90, "{arrange} {zoom}: every chip is one piece");
            assert_eq!(selection.iter().map(|block| block.bounds).collect::<Vec<_>>(), [bounds[at - 1]], "{arrange} {zoom}: chip {at}");
            if let Some(first) = &first {
                assert_eq!(&(glyphs, bounds), first, "{arrange} {zoom}: chip {at} selected moves nothing");
                continue;
            }
            for block in &chips {
                let room = room(block, &glyphs);
                assert!(room.iter().zip([s, xs, s, xs]).all(|(is, due)| (is - due).abs() < 0.01), "{arrange} {zoom}: {room:?} in {block:?}");
            }
            for (a, b) in bounds.iter().zip(&bounds[1..]) {
                let gap = if a.y.to_bits() == b.y.to_bits() { b.x - a.right() } else { b.y - a.bottom() };
                assert!((gap - s).abs() < 0.01, "{arrange} {zoom}: {gap} between {a:?} and {b:?}");
            }
            first = Some((glyphs, bounds));
        }
    }
}
