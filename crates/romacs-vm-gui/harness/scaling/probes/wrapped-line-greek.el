;;; wrapped-line-greek.el --- A glyph table need not replace any text  -*- lexical-binding: t -*-

;; The table can contain entries elsewhere. Rechecking each character of
;; a published paragraph would make moving one row linear in its length.
(scaling-probe wrapped-line-greek :gui t :work-only t :n 10000 :k 16 :steps 16 :budget 0.03
  :setup (progn
           (switch-to-buffer (generate-new-buffer "wrapped-line-greek"))
           (setq-local buffer-undo-list t display-line-numbers nil
                       word-wrap t truncate-lines nil line-move-visual t)
           (insert (apply #'concat (make-list (/ n 10) "αλφα βητα ")))
           (goto-char (/ n 2))
           (set-window-start nil (save-excursion (vertical-motion -4) (point)))
           (current-buffer))
  :body (with-current-buffer it
          (let ((before (point)) (down (cl-evenp i)))
            (if down (next-line 1) (previous-line 1))
            (unless (if down (> (point) before) (< (point) before))
              (error "Failed to move in Greek text")))))
