;;; list-rows-place.el --- scaling probe  -*- lexical-binding: t -*-

(require 'scaling-list-rows
         (expand-file-name "../list-rows.el" (file-name-directory load-file-name)))

;; A hundred rows of a source of N found by their ids, their places not
;; known: the ids' places are noted once, in one pass.  Looking through the
;; rows for each takes over 200,000 instructions a row, the one pass 2,680
;; in a stage build.
(scaling-probe list-rows-place :n 20000 :slope 3000
  :setup (cdr (scaling--list-of-made-rows n))
  :body (dotimes (i 100)
          (romacs-rows-ask it nil `(at ,(- n i 1) . 0) 1 #'ignore)))
