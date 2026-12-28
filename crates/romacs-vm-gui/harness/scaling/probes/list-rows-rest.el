;;; list-rows-rest.el --- scaling probe  -*- lexical-binding: t -*-

(require 'scaling-list-rows
         (expand-file-name "../list-rows.el" (file-name-directory load-file-name)))

;; A list of a source of N rows after every turn an idle Romacs takes: it
;; rests `romacs-list-rows-ahead' rows past its window, so a row past those
;; costs nothing.  Held by its slope, instructions a row of the source.
;; The count moves by some 200K whatever N is, so N is large enough that this is
;; well under the budget a row.
(scaling-probe list-rows-rest :n 200000 :slope 2
  :setup (scaling--list-of-made-rows n)
  :body (with-current-buffer (car it)
          (romacs-list-rows-show (cdr it))
          (while (romacs-list-rows--growable-p) (romacs-list-rows--turn (current-buffer)))))
