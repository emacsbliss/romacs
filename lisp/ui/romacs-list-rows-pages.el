;;; romacs-list-rows-pages.el --- What pages say of the rows past them  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; The pages of a list's source (romacs-rows.el) read for where to go on, or to
;; count its rows, none of them made text (romacs-list-rows.el).

;;; Code:

(require 'romacs-list-rows-print)
(require 'romacs-list-rows-spot)
(require 'romacs-rows)

(defun romacs-list-rows--backward-p (anchor)
  "Whether the rows of a page at ANCHOR are those before it."
  (or (eq anchor 'last) (eq (car-safe anchor) 'before)))

(defun romacs-list-rows--none-yet-p (page anchor)
  "Whether PAGE says its source has no row for ANCHOR yet."
  (and (= (romacs-list-rows--size page) 0)
       (if (romacs-list-rows--backward-p anchor)
           (and (plist-get page :less) (not (plist-get page :first)))
         (and (plist-get page :more) (not (plist-get page :last))))))

(defun romacs-list-rows--further (page anchor)
  "The anchor to look on from past PAGE, asked for at ANCHOR, if there may be
rows there."
  (pcase-let ((`(,to ,past ,end) (if (romacs-list-rows--backward-p anchor) '(before :less :first) '(after :more :last))))
    (when-let* (((plist-get page past)) (key (plist-get page end))) `(,to nil . ,key))))

(defun romacs-list-rows--nth (n)
  "The (ID . KEY) of the source's row N of those shown, counted from 1, or of
its last; nil when they do not come at once."
  (let ((anchor 'first) (left (max 1 n)) (last nil))
    (while (and anchor (> left 0))
      (let ((page (romacs-rows-ask romacs-list-rows--source romacs-list-rows--view anchor (min left 500) #'ignore)))
        (if (not (romacs-rows-page-p page))
            (progn (romacs-rows-cancel romacs-list-rows--source page) (setq anchor nil last nil))
          (when (> (romacs-list-rows--size page) 0) (setq last (romacs-list-rows--end page t)))
          (setq left (- left (romacs-list-rows--size page))
                anchor (and (plist-get page :more) `(after . ,(romacs-list-rows--end page t)))))))
    last))

(provide 'romacs-list-rows-pages)
;;; romacs-list-rows-pages.el ends here
