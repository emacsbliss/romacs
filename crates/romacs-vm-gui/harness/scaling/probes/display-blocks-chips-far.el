;;; display-blocks-chips-far.el --- scaling probe  -*- lexical-binding: t -*-

;; Typing at the end of one truncated line of N chips that keep room.  Those
;; scrolled off are laid out before the few in view, about 86,000 instructions a
;; chip.  No box may look through all of them for its own place: that cost
;; 185,000 at this size.

(scaling-probe display-blocks-chips-far :gui t :n 1000 :k 8 :steps 10 :slope 110000
  :setup (let ((buffer (switch-to-buffer (get-buffer-create "scaling-blocks-chips-far"))))
           (setq truncate-lines t)
           (dotimes (at n)
             (insert (propertize "chip" 'romacs-block (list 'romacs-block :id at :face 'region :extent 'inline :pad '(6 . 2) :gap 4)) " "))
           buffer)
  :body (with-current-buffer it (insert "x")))
