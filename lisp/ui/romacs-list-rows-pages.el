;;; romacs-list-rows-pages.el --- The pages of a list's source  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; The pages of a list's source (romacs-rows.el): where to look on from one,
;; which row is the Nth, one row anew, and all the rows of a draw as one.  They
;; are read before any is made text (romacs-list-rows.el), so that what cuts the
;; reading short changes nothing.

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

(defun romacs-list-rows--joined (one next)
  "The pages ONE and NEXT, of the rows after it, as one."
  (cl-flet ((rows (page) (let ((at (or (plist-get page :start) 0)))
                           (seq-subseq (plist-get page :rows) at (+ at (romacs-list-rows--size page))))))
    `(:rows ,(append (rows one) (rows next) nil) :first ,(plist-get one :first) :last ,(plist-get next :last)
            :less ,(plist-get one :less) :more ,(plist-get next :more) :stamp ,(plist-get one :stamp))))

(defun romacs-list-rows--around (page around)
  "PAGE with up to BEFORE rows more before it, and AFTER in all from its first
on, AROUND being (BEFORE . AFTER): those that come at once, of its state.  Its
own first row is then the one :at."
  (let ((before (or (car around) 0)) (after (min (or (cdr around) 0) romacs-list-rows-limit)) (got t))
    (cl-flet ((more (anchor n)
                (let ((other (romacs-list-rows--look anchor n)))
                  (setq got (and other (> (romacs-list-rows--size other) 0) (equal (plist-get other :stamp) (plist-get page :stamp)) other)))))
      (while (and got (< 0 (romacs-list-rows--size page) after) (plist-get page :more))
        (when (more `(after . ,(romacs-list-rows--end page t)) (- after (romacs-list-rows--size page)))
          (setq page (romacs-list-rows--joined page got))))
      (setq before (min before (- romacs-list-rows-limit (romacs-list-rows--size page))))
      (when (and (> before 0) (> (romacs-list-rows--size page) 0) (plist-get page :less)
                 (more `(before . ,(romacs-list-rows--end page nil)) before))
        (setq page `(:at ,(romacs-list-rows--size got) ,@(romacs-list-rows--joined got page)))))
    page))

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
        (if (or (not page) (romacs-list-rows--none-yet-p page anchor)) (setq anchor nil last nil)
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

(defun romacs-list-rows--renewal (id)
  "The row named ID read anew: (POSITION . PAGE), POSITION of its line, nil
when neither the list nor its source has it; or `moved'."
  (let* ((at (romacs-list-rows--find id (point-min) (point-max)))
         (key (if at (save-excursion (goto-char at) (romacs-list-rows--key (get-text-property at 'romacs-list-row)))
                (cdr (plist-get romacs-list-rows--ends :first))))
         (page (romacs-rows-ask romacs-list-rows--source romacs-list-rows--view `(at ,id . ,key) 1 #'ignore)))
    (if (not (romacs-rows-page-p page)) (progn (romacs-rows-cancel romacs-list-rows--source page) 'moved)
      (let ((there (and (> (romacs-list-rows--size page) 0) (equal id (car (romacs-list-rows--end page nil))))))
        (if (and (eq there (and at t)) (or (not at) (equal key (plist-get page :first)))) (cons at page) 'moved)))))

(provide 'romacs-list-rows-pages)
;;; romacs-list-rows-pages.el ends here
