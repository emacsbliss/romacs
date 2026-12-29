//! Romacs's layers (lisp/ui/romacs-layer.el) are as large as their text is
//! painted: a size measured is held against the window shown at it.
use super::*;

/// A line as long as the layer is wide wraps, for its wrap mark's cell:
/// measured over the whole width, its last row was not counted.
#[test]
fn a_layer_of_its_texts_size_paints_all_of_it() {
    let mut h = windowed();
    h.eval("(progn (require 'romacs-layer) (fset 'make-frame #'romacs--create-frame)
        (setq buf (get-buffer-create \" *layer-probe*\"))
        (with-current-buffer buf (romacs-layer-wrap-words) (setq mode-line-format nil))
        (defun shown (length)
          (with-current-buffer buf (erase-buffer) (insert (make-string length ?x) \"\nend\"))
          (let* ((size (romacs-layer-text-size buf 40 12))
                 (window (frame-root-window (romacs-layer-show buf :position 'center :columns (car size) :lines (cdr size)))))
            (list size (= (cdr (window-text-pixel-size window)) (window-body-height window t))))))");
    assert_eq!(h.eval("(mapcar #'shown '(38 39 40 78 79))"), "(((39 . 2) t) ((40 . 2) t) ((40 . 3) t) ((40 . 3) t) ((40 . 4) t))");
}
