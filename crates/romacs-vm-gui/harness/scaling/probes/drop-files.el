;;; drop-files.el --- scaling probe  -*- lexical-binding: t -*-

;; N files let go on a pane whose buffer has two handlers for them: each is
;; looked at once and taken once, by the handler of most.  What one took is
;; looked up, not walked, in what is left to the other: that shows only in
;; thousands of files, for `memq' is quick.
(scaling-probe drop-files :n 2000
  :setup (progn (require 'dnd) (require 'romacs-drop) (require 'url-util)
                (with-current-buffer (window-buffer)
                  (setq-local dnd-protocol-alist '(("[02468]\\'" . ignore) ("^file:" . always))))
                (mapcar (lambda (i) (format "/%s.%d" (make-string (1+ (% i 3)) ?.) i)) (number-sequence 1 n)))
  :body (with-current-buffer (window-buffer)
          (romacs-drop--sorted-out it)
          (romacs-drop--give it)))
