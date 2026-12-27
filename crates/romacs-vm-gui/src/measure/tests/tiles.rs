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
