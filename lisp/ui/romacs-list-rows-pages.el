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

(defun romacs-list-rows--look (anchor n)
  "The page of N rows at ANCHOR, or nil when it does not come at once."
  (let ((page (romacs-rows-ask romacs-list-rows--source romacs-list-rows--view anchor n #'ignore)))
    (if (romacs-rows-page-p page) page
      (romacs-rows-cancel romacs-list-rows--source page)
      nil)))

(defun romacs-list-rows--nth-of (page at)
  "The (ID . KEY) of PAGE's row at the index AT."
  (if (= at (1- (romacs-list-rows--size page))) (romacs-list-rows--end page t)
    (let ((row (elt (plist-get page :rows) (+ (or (plist-get page :start) 0) at)))
          (key (romacs-rows-source-key romacs-list-rows--source)))
      (cons (romacs-rows-id romacs-list-rows--source row) (and key (funcall key row (plist-get page :first) at))))))

(defun romacs-list-rows--counted (n)
  "The (ID . KEY) of the source's row N of those shown, counted from 1, or of
its last; nil when they do not come at once."
  (let ((anchor 'first) (left (max 1 n)) (last nil))
    (while (and anchor (> left 0))
      (let ((page (romacs-list-rows--look anchor (min left 500))))
        (if (not page) (setq anchor nil last nil)
          ;; A page of filtered rows may have more than were asked for.
          (let ((size (romacs-list-rows--size page)))
            (when (> size 0) (setq last (romacs-list-rows--nth-of page (1- (min left size)))))
            (setq left (- left size) anchor (romacs-list-rows--further page anchor))))))
    last))

(defun romacs-list-rows--nth (n)
  "`romacs-list-rows--counted', without its pages where the source can tell."
  (let ((nth (romacs-rows-source-nth romacs-list-rows--source)) (view romacs-list-rows--view))
    (if (and nth (or (not (plist-get view :filter)) (romacs-rows-source-filters romacs-list-rows--source)))
        (funcall nth view (max 1 n))
      (romacs-list-rows--counted n))))

(provide 'romacs-list-rows-pages)
;;; romacs-list-rows-pages.el ends here
