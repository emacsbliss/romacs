;;; vc-icon.el --- The icons of the version control views  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Every view here takes its icons from `vc-icon', so that all show them,
;; and as what, by the same options: a glyph, the role's Unicode symbol
;; where the font is missing or unwanted, or its ASCII character; none
;; with `romacs-icons-mode' off or without `vc' in `romacs-icons-surfaces'.
;; A view that keeps its text says in `vc-icon-redraw-function' how to draw it
;; again when those options change.

;;; Code:

(require 'romacs-icons-roles)

(defun vc-icon (role &optional face)
  "The icon of ROLE, or nil, in FACE; nil while the vc views show none."
  (and role (romacs-icons-show-p 'vc) (romacs-icon role face)))

(defun vc-icon-space (role &optional face)
  "The icon of ROLE in FACE as a column of the vc views (`romacs-icons-cell'),
or the empty string for no ROLE."
  (if role (romacs-icons-cell (vc-icon role face) 'vc) ""))

(defun vc-icon-mark (role mark face)
  "ROLE's icon, or the text MARK where it has none, in FACE.
An icon among glyphs, wider than its column, takes a space after it."
  (if-let* ((icon (vc-icon role face))) (concat icon (and (romacs-icons-p 'vc) " "))
    (propertize mark 'face face)))

;;;; Views open while the options change

(defvar-local vc-icon-redraw-function nil
  "Draws this view again from what it has read, as icons show now, or nil.
Called without arguments; what is folded and where point is stay.")

(defun vc-icon--changed ()
  "Draw every view that has `vc-icon-redraw-function' again."
  (dolist (buffer (buffer-list))
    (when-let* ((redraw (buffer-local-value 'vc-icon-redraw-function buffer)))
      (with-current-buffer buffer
        (save-restriction (widen) (funcall redraw))))))

(add-hook 'romacs-icons-refresh-hook #'vc-icon--changed)

(provide 'vc-icon)
;;; vc-icon.el ends here
