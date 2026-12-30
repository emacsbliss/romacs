;;; romacs-menu-registry.el --- The menu each mode and prefix opens  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Menus registered by mode and by prefix key, for users, packages and
;; Romacs itself.  romacs-mode-menu.el opens them.

;;; Code:

(require 'keymap-popup)

(defvar romacs-mode-menu--modes (make-hash-table :test 'eq)
  "Map of major or minor mode symbol to registered menu target.")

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
