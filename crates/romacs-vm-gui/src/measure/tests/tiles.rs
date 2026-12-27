//! Check the publication itself as well as what gets painted. A cached
//! run must react to a fold in an off-screen tile and edits before it.
use super::{Hosted, hosted_with};

fn page(count: usize) -> Hosted {
    let mut h = hosted_with(Some((1212, 680)));
    h.eval(&format!(r#"(progn
      (delete-other-windows)
      (erase-buffer)
      (setq word-wrap t truncate-lines nil line-move-visual t)
      (insert "Weather station\n")
      (let ((beg (point)))
        (dotimes (n {count})
          (insert (format "Cloud %03d" n) (propertize " " 'romacs-tile-break t) "Rain later\n"))
        (put-text-property beg (point) 'romacs-tiles '(:min 18 :gap 9 :rows 2 :pad (6 . 5))))
      (insert "Forecast ends\n")
      (goto-char 1) (set-window-start nil 1))"#));
    h
}

fn columns(h: &mut Hosted) -> u16 {
    h.paint();
    let frame = h.vm.frame_snapshot(h.width, h.height).unwrap();
    frame.windows[0].snapshot.strips.first().map_or(0, |row| row.shape.columns)
}

#[test]
fn an_offscreen_fold_suspends_the_run_until_redisplay_can_show_it_all() {
    let mut h = page(80);
    let count = columns(&mut h);
    assert!(count > 1);
    let original = h.eval("(buffer-string)");
    h.eval(r#"(save-excursion (goto-char (point-max)) (search-backward "Cloud 078")
        (setq fold (make-overlay (point) (line-beginning-position 2)))
        (overlay-put fold 'invisible t))"#);
    assert_eq!(columns(&mut h), 0);
    h.eval("(delete-overlay fold)");
    assert_eq!(columns(&mut h), count);
    assert_eq!(h.eval("(buffer-string)"), original);
    h.eval("(put-text-property 17 (- (point-max) 14) 'romacs-tiles '(:min 18 :rows 300))");
    assert_eq!(columns(&mut h), 0);
}

/// Bare ASCII with no block, face, prefix, break, or substitution that
/// could disqualify direct queries for some other reason.
fn letter_rows(truncated: bool) {
    let mut h = hosted_with(Some((558, 460)));
    h.eval(r#"(progn (delete-other-windows) (erase-buffer)
        (setq truncate-lines nil truncate-partial-width-windows nil ctl-arrow t)
        (dotimes (_ 32) (insert "abc\n"))
        (put-text-property 1 (point-max) 'romacs-tiles '(:min 10 :gap 5))
        (goto-char 1))"#);
    // Force the converted path independently of the direct-view guard.
    if truncated { h.eval("(setq truncate-lines t ctl-arrow nil)"); }
    let stride = columns(&mut h);
    assert!(stride > 1);
    assert_eq!(h.eval("(vertical-motion 1)"), "1");
    assert_eq!(h.eval("(point)"), (1 + 4 * stride).to_string());
    assert_eq!(h.eval("(vertical-motion -1)"), "-1");
    assert_eq!(h.eval("(point)"), "1");
}

#[test]
fn plain_letters_move_by_strip() { letter_rows(false); }

#[test]
fn truncated_letters_move_by_strip() { letter_rows(true); }

/// A second-column, second-band hit uses both coordinates. Selecting
/// across the separator must change only ink, even after reflow.
#[test]
fn hit_the_painted_cursor_after_a_resize_and_selection() {
    let mut h = page(80);
    let cell = h.eval("(frame-char-width)").parse().unwrap();
    let line = h.eval("(frame-char-height)").parse().unwrap();
    for width in [1212, 558, 284] {
        h.width = width;
        h.vm.set_frame_geometry(width, h.height, line, cell).unwrap();
        h.eval(r#"(progn (setq mark-active nil) (goto-char 1)
            (search-forward "Cloud 001") (forward-char 3))"#);
        let before = h.paint();
        let (x, y, ..) = before.cursor.unwrap();
        let (x, y) = (super::px::truncate(x) + 1, super::px::truncate(y) + 2);
        let form = format!("(= (point) (posn-point (posn-at-x-y {x} {y})))");
        assert_eq!(h.eval(&form), "t", "cursor at {x},{y} in {width}");
        h.eval("(progn (set-mark (line-beginning-position)) (setq transient-mark-mode t mark-active t))");
        let selected = h.paint();
        assert_eq!(selected.cursor, before.cursor);
        assert_eq!(selected.glyphs, before.glyphs);
        assert_eq!(h.eval(&form), "t");
    }
}

/// A Greek word exercises the wrapped non-ASCII query path. The title
/// runs beyond the ellipsis but its source end is still the target.
#[test]
fn tile_edges_and_motion_agree_on_cut_and_short_titles() {
    let mut h = hosted_with(Some((1212, 680)));
    h.eval(r#"(progn (delete-other-windows) (erase-buffer)
        (setq noninteractive nil truncate-lines nil truncate-partial-width-windows nil
              line-move-visual t goal-column nil last-command nil this-command 'next-line)
        (dotimes (n 24) (insert (cond ((= n 1) "Άνεμος") ((= n 0) (make-string 90 ?a)) (t "Wind")) "\n"))
        (put-text-property 1 (point-max) 'romacs-tiles '(:min 20 :gap 5))
        (goto-char 1))"#);
    let stride = columns(&mut h);
    assert!(stride >= 3);
    for column in [0, 1] {
        h.eval(&format!("(progn (goto-char 1) (forward-line {column}))"));
        let start = h.eval("(point)");
        h.eval("(romacs--line-move 1 nil)");
        h.paint();
        assert_eq!(h.eval("(line-number-at-pos)"), (stride + column + 1).to_string());
        h.eval("(romacs--line-move -1 nil)");
        h.paint();
        assert_eq!(h.eval("(point)"), start);
    }
    for index in [0, stride / 2, stride - 1] {
        h.eval(&format!("(progn (goto-char 1) (forward-line {index}) (forward-char 1))"));
        let start = h.eval("(line-beginning-position)");
        let end = h.eval("(line-end-position)");
        for command in ["move-end-of-line", "move-beginning-of-line", "end-of-visual-line", "beginning-of-visual-line"] {
            let goal = if command.contains("end") { &end } else { &start };
            for _ in 0..2 {
                h.eval(&format!("({command} 1)"));
                h.paint();
                assert_eq!(&h.eval("(point)"), goal, "tile {index}: {command}");
            }
        }
        h.eval("(let ((line-move-visual nil)) (romacs--line-move 1 nil))");
        assert_eq!(h.eval("(line-number-at-pos)"), (index + 2).to_string());
    }
}

/// A fifth slot fits only if we forget one of the enclosing boxes.
/// A selection over the first character must not hide their padding.
#[test]
fn count_slots_inside_the_enclosing_boxes_and_limit_before_motion() {
    let mut h = hosted_with(Some((1264, 680)));
    h.eval(r#"(progn (delete-other-windows) (erase-buffer)
        (dotimes (_ 48) (insert (make-string 24 ?a) "\n"))
        (put-text-property 1 (point-max) 'romacs-block
          '((romacs-block :pad (8 . 0)) (romacs-block :gap (8 . 0))
            (romacs-block :extent tile :face highlight)))
        (overlay-put (make-overlay 1 25) 'romacs-block
          '(romacs-block :extent tile :face region :motion selection))
        (goto-char 1))"#);
    let cell: u32 = h.eval("(frame-char-width)").parse().unwrap();
    let line = h.eval("(frame-char-height)").parse().unwrap();
    let body: u32 = h.eval("(window-body-width nil t)").parse().unwrap();
    h.width = h.width - body + 5 * 24 * cell + 4 * 6 + 20;
    h.vm.set_frame_geometry(h.width, h.height, line, cell).unwrap();
    for (cap, expected) in [("", 4), (":max 3", 3), (":max 4", 4), (":max 5", 4)] {
        h.eval(&format!("(put-text-property 1 (point-max) 'romacs-tiles '(:min 24 :gap 6 {cap}))"));
        assert_eq!(columns(&mut h), expected, "{cap}");
        assert_eq!(h.eval("(progn (goto-char 1) (vertical-motion 1) (line-number-at-pos))"), (expected + 1).to_string());
    }
}
