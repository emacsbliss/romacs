;;; wrapped-line-faces.el --- Moving inside a published line  -*- lexical-binding: t -*-

;; One more level or two of the property and row indexes is fine.
;; Rebuilding the runs or scanning to point on every step is not.
(scaling-probe wrapped-line-faces :gui t :work-only t :n 10000 :k 16 :steps 16 :budget 0.03
  :setup (progn
           (switch-to-buffer (generate-new-buffer "wrapped-line-faces"))
           (setq-local buffer-undo-list t display-line-numbers nil
                       word-wrap t truncate-lines nil line-move-visual t)
           (let ((a (propertize "xxxx xxxx xxxx xxxx " 'face 'bold))
                 (b (propertize "xxxx xxxx xxxx xxxx " 'face 'font-lock-comment-face)))
             (dotimes (_ (/ n 40)) (insert a b)))
           (goto-char (/ n 2))
           (set-window-start nil (save-excursion (vertical-motion -4) (point)))
           (current-buffer))
  :body (with-current-buffer it
          (let ((before (point)) (down (cl-evenp i)))
            (if down (next-line 1) (previous-line 1))
            (unless (if down (> (point) before) (< (point) before))
              (error "Failed to move on wrapped line")))))
