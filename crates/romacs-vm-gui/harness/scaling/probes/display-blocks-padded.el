;;; display-blocks-padded.el --- scaling probe  -*- lexical-binding: t -*-

;; Typing, moving and measuring in the middle of one box of N lines that
;; keeps room (`:pad'), with a chip on each that keeps some too: the room is
;; worked out for the lines shown, so a step costs the same however long the
;; box is.

(scaling-probe display-blocks-padded :gui t :n 2000 :k 8 :steps 20 :budget 0.1
  :setup (let ((buffer (switch-to-buffer (get-buffer-create "scaling-blocks-padded"))))
           (let* ((card '(romacs-block :id 1 :face highlight :pad (16 . 12)))
                  (chip (list card '(romacs-block :id chip :face region :extent inline :pad (6 . 2) :gap 4))))
             (dotimes (_ n)
               (insert (propertize "a line of the " 'romacs-block card) (propertize "card" 'romacs-block chip) (propertize "\n" 'romacs-block card))))
           (goto-char (/ (point-max) 2))
           (recenter)
           buffer)
  :body (with-current-buffer it
          (insert-and-inherit "x")
          (vertical-motion 1)
          (vertical-motion -1)
          (pos-visible-in-window-p (point) nil t)))
