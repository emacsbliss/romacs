;;; romacs-menu-registry.el --- The menu each mode and prefix opens  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Romacs's own menus are defaults, kept apart from those that users and
;; packages register or annotate, so that load order never decides which
;; menu a view opens.  romacs-mode-menu.el opens them.

;;; Code:

(require 'keymap-popup)

(defvar romacs-mode-menu--modes (make-hash-table :test 'eq)
  "Map of major or minor mode symbol to registered menu target.")

(defvar romacs-mode-menu--defaults (make-hash-table :test 'eq)
  "Romacs's own menu targets by mode, for modes with no other menu.")

(defvar romacs-mode-menu--prefixes (make-hash-table :test 'equal)
  "Map of (PREFIX-VECTOR . MODE-OR-NIL) to registered prefix menu target.")

(defun romacs-mode-menu--normalize-prefix (prefix)
  "Return PREFIX as a key vector."
  (cond ((vectorp prefix) prefix)
        ((stringp prefix) (key-parse prefix))
        (t (error "Invalid prefix key: %S" prefix))))

;;;###autoload
(defun romacs-mode-menu-register (mode target)
  "Register TARGET as the mode menu for major or minor MODE.
TARGET is a keymap symbol, a command or zero-argument function returning
a keymap, or a lazy `(FEATURE . SYMBOL)' pair loaded on first use."
  (puthash mode target romacs-mode-menu--modes))

;;;###autoload
(defun romacs-mode-menu-register-default (mode target)
  "Register TARGET as Romacs's own menu for MODE.
It is as in `romacs-mode-menu-register', whose menus win over this one
whichever comes first, as do those annotated on the mode's keymap."
  (puthash mode target romacs-mode-menu--defaults))

(defvar romacs-mode-menu--own-rows (make-hash-table :test 'eq :weakness 'key)
  "The rows that Romacs itself annotated a keymap with.")

(defun romacs-mode-menu--annotated-by-other-p (keymap)
  "Return non-nil if KEYMAP itself, not a parent, has rows not from Romacs."
  (catch 'other
    (map-keymap-internal
     (lambda (event binding)
       (when (eq event 'keymap-popup)
         (let ((rows (plist-get (keymap-popup--metadata-properties binding) 'descriptions)))
           (throw 'other (and rows (not (gethash rows romacs-mode-menu--own-rows)))))))
     keymap)
    nil))

(defmacro romacs-mode-menu-annotate-default (keymap &rest body)
  "Annotate KEYMAP with BODY as `keymap-popup-annotate' does.
Do nothing if a user or package has annotated KEYMAP itself."
  (declare (indent 1))
  `(unless (romacs-mode-menu--annotated-by-other-p ,keymap)
     (keymap-popup-annotate ,keymap ,@body)
     (puthash (keymap-popup--meta ,keymap 'descriptions) t romacs-mode-menu--own-rows)))

;;;###autoload
(defun romacs-mode-menu-register-prefix (prefix target &optional mode)
  "Register TARGET as the grouped prefix menu for PREFIX.
PREFIX is a key string (e.g. \"C-x\") or key vector.  When MODE is
non-nil, apply to buffers derived from MODE.  TARGET is a keymap symbol,
function returning a keymap, or a lazy `(FEATURE . SYMBOL)' pair."
  (puthash (cons (romacs-mode-menu--normalize-prefix prefix) mode) target romacs-mode-menu--prefixes))

(defun romacs-mode-menu--resolve-target (target)
  "Resolve TARGET, loading its feature when it is a `(FEATURE . SYMBOL)' pair."
  (if (and (consp target) (symbolp (car target)) (symbolp (cdr target)))
      (and (require (car target) nil t) (cdr target))
    target))

(provide 'romacs-menu-registry)
;;; romacs-menu-registry.el ends here
