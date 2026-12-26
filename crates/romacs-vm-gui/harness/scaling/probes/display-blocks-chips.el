;;; display-blocks-chips.el --- scaling probe  -*- lexical-binding: t -*-

;; Typing in one wrapped line of N chips (`romacs-block' boxes on parts of it)
;; that keep room.  A step reads the chips of the line again and wraps it, about
;; 38,000 instructions a chip, and must not look through the line for each: that
;; cost 58,000 at this size.

(scaling-probe display-blocks-chips :gui t :n 500 :k 8 :steps 10 :slope 45000
  :setup (let ((buffer (switch-to-buffer (get-buffer-create "scaling-blocks-chips"))))
           (dotimes (at n)
             (insert (propertize "chip" 'romacs-block (list 'romacs-block :id at :face 'region :extent 'inline :pad '(6 . 2) :gap 4)) " "))
           (goto-char (/ (point-max) 2))
           (recenter)
           buffer)
  :body (with-current-buffer it (insert "x")))
