;;; list-rows-made.el --- scaling probe  -*- lexical-binding: t -*-

(require 'scaling-list-rows
         (expand-file-name "../list-rows.el" (file-name-directory load-file-name)))

;; A list of a source of N rows made as they are asked for, shown, then
;; filtered by a word none has (`romacs-rows-sequence' with :make): the page
;; and what the key looks at are made, no row past them.  Held by its
;; slope, instructions a row of the source.
(scaling-probe list-rows-made :n 20000 :slope 2
  :setup (scaling--list-of-made-rows n)
  :body (with-current-buffer (car it)
          (let ((romacs-rows--budget 0))
            (romacs-list-rows-show (cdr it))
            (romacs-list-rows--filter "zzz" nil))))
