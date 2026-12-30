;;; romacs-menu-registry.el --- The menu each mode and prefix opens  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; One rule says which menu or header keys a view has, by mode and by
;; prefix key, whatever loads first: what a user or package registers,
;; then what they attached to the view's keymap, then Romacs's own.
;; romacs-mode-menu.el opens the menus, romacs-view-keys.el shows the keys.

;;; Code:

(require 'cl-lib)
(require 'keymap-popup)
(require 'seq)

;;; The rule

(defun romacs-menu-registry-make ()
  "Return an empty registry, (THEIRS . OURS), each a table by mode or prefix."
  (cons (make-hash-table :test 'equal) (make-hash-table :test 'equal)))

(defun romacs-menu-registry-find (registry keys &optional attached)
  "Return what REGISTRY has for the nearest of KEYS, the nearest first.
ATTACHED is called with the default for them, or nil, and returns what a user
or package attached instead, if anything: that wins over every default."
  (pcase-let* ((`(,theirs . ,ours) registry)
               (default (seq-some (lambda (key) (gethash key ours)) keys))
               (other (and attached (funcall attached default))))
    (or (seq-some (lambda (key) (or (gethash key theirs) (and (not other) (gethash key ours)))) keys)
        other)))

(defvar romacs-mode-menu--modes (romacs-menu-registry-make)
  "Registry of the menu target of each major or minor mode.")

(defvar romacs-mode-menu--prefixes (romacs-menu-registry-make)
  "Registry of the menu target of each (PREFIX-VECTOR . MODE-OR-NIL).")

;;; Registration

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
  (puthash mode target (car romacs-mode-menu--modes)))

;;;###autoload
(defun romacs-mode-menu-register-default (mode target)
  "Register TARGET as Romacs's own menu for MODE.
It is as in `romacs-mode-menu-register', whose menus win over this one
whichever comes first, as do those annotated on the mode's keymap."
  (puthash mode target (cdr romacs-mode-menu--modes)))

;;;###autoload
(defun romacs-mode-menu-register-prefix (prefix target &optional mode)
  "Register TARGET as the grouped prefix menu for PREFIX.
PREFIX is a key string (e.g. \"C-x\") or key vector.  When MODE is
non-nil, apply to buffers derived from MODE.  TARGET is a keymap symbol,
function returning a keymap, or a lazy `(FEATURE . SYMBOL)' pair."
  (puthash (cons (romacs-mode-menu--normalize-prefix prefix) mode) target (car romacs-mode-menu--prefixes)))

(defun romacs-mode-menu-register-prefix-default (prefix target)
  "Register TARGET as Romacs's own menu for PREFIX.
Both are as in `romacs-mode-menu-register-prefix', whose menus win over this
one whichever comes first."
  (puthash (list (romacs-mode-menu--normalize-prefix prefix)) target (cdr romacs-mode-menu--prefixes)))

(defun romacs-mode-menu--resolve-target (target)
  "Resolve TARGET, loading its feature when it is a `(FEATURE . SYMBOL)' pair."
  (if (and (consp target) (symbolp (car target)) (symbolp (cdr target)))
      (and (require (car target) nil t) (cdr target))
    target))

;;; Menus on a keymap

(defvar romacs-mode-menu--own-rows (make-hash-table :test 'eq :weakness 'key)
  "The rows that Romacs itself annotated a keymap with.")

(defun romacs-mode-menu--theirs (keymap)
  "Return the menu on KEYMAP itself, not a parent, if not from Romacs.
It is a plist of `keymap-popup' metadata."
  (catch 'theirs
    (map-keymap-internal
     (lambda (event binding)
       (when (eq event 'keymap-popup)
         (let* ((menu (keymap-popup--metadata-properties binding)) (rows (plist-get menu 'descriptions)))
           (throw 'theirs (and rows (not (gethash rows romacs-mode-menu--own-rows)) (copy-sequence menu))))))
     keymap)
    nil))

(defun romacs-mode-menu--settle (keymap theirs)
  "Give KEYMAP the menu THEIRS back, or note that the one it has is Romacs's."
  (if theirs
      (cl-loop for (prop value) on theirs by #'cddr
               do (setf (keymap-popup--meta keymap prop) value))
    (puthash (keymap-popup--meta keymap 'descriptions) t romacs-mode-menu--own-rows)))

(defmacro romacs-mode-menu-annotate-default (keymap &rest body)
  "Annotate KEYMAP with BODY as `keymap-popup-annotate' does.
A menu that a user or package attached to KEYMAP itself stays."
  (declare (indent 1))
  `(unless (romacs-mode-menu--theirs ,keymap)
     (keymap-popup-annotate ,keymap ,@body)
     (romacs-mode-menu--settle ,keymap nil)))

(defmacro romacs-mode-menu-define-default (name &rest body)
  "Define NAME with BODY as `keymap-popup-define' does.
A menu that a user or package attached to it stays when it is defined again."
  (declare (indent 1))
  `(progn
     (put ',name 'romacs-mode-menu--theirs (and (boundp ',name) (romacs-mode-menu--theirs (symbol-value ',name))))
     (keymap-popup-define ,name ,@body)
     (romacs-mode-menu--settle ,name (get ',name 'romacs-mode-menu--theirs))))

(provide 'romacs-menu-registry)
;;; romacs-menu-registry.el ends here
