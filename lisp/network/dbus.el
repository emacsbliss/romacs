;;; dbus.el --- D-Bus data conversions. -*- lexical-binding: t -*-

;; Copyright (C) 2007-2026 Free Software Foundation, Inc.

;; Author: Michael Albinus <michael.albinus@gmx.de>
;; Keywords: comm, hardware

;; This file is part of Romacs.

;; Romacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; Romacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with Romacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; The host has no bus transport.  Keep the independent data conversions.
;;; Code:
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'xml)

;;; D-Bus constants.

(defconst dbus-compound-types '(:array :variant :struct :dict-entry)
  "D-Bus compound types, represented as list.")

(defgroup dbus nil
  "D-Bus data conversions."
  :group 'comm
  :link '(custom-manual "(dbus)Top")
  :version "28.1")

(defvar dbus-debug nil
  "When non-nil, propagate errors inside `dbus-ignore-errors'.")

;;;###autoload
(defmacro dbus-ignore-errors (&rest body)
  "Run BODY, suppressing only D-Bus errors unless `dbus-debug' is set."
  (declare (indent 0) (debug t))
  `(condition-case err
       (progn ,@body)
     (dbus-error (when dbus-debug (signal (car err) (cdr err))))))

(defun dbus--unavailable (&rest _args)
  "Signal the missing transport as a D-Bus error for package handlers."
  (signal 'dbus-error '("Romacs not built with dbus support")))

(defalias 'dbus-init-bus #'dbus--unavailable)
(defalias 'dbus-call-method #'dbus--unavailable)
(defalias 'dbus-call-method-asynchronously #'dbus--unavailable)
(defalias 'dbus-send-signal #'dbus--unavailable)
(defalias 'dbus-setenv #'dbus--unavailable)
(defalias 'dbus-register-monitor #'dbus--unavailable)
(defalias 'dbus-register-signal #'dbus--unavailable)
(defalias 'dbus-register-method #'dbus--unavailable)
(defalias 'dbus-register-property #'dbus--unavailable)
(defalias 'dbus-register-service #'dbus--unavailable)
(defalias 'dbus-unregister-service #'dbus--unavailable)
(defalias 'dbus-get-property #'dbus--unavailable)
(defalias 'dbus-set-property #'dbus--unavailable)

;;;###autoload
(defun dbus-monitor (&optional bus)
  "Report that BUS cannot be monitored without a transport."
  (interactive)
  (dbus-register-monitor bus))

(defun dbus--absent (&rest _args)
  "Return nil for a discovery query without a bus."
  nil)

(defalias 'dbus-unregister-object #'dbus--absent)
(defalias 'dbus-list-activatable-names #'dbus--absent)
(defalias 'dbus-list-hash-table #'dbus--absent)
(defalias 'dbus-get-this-registered-property #'dbus--absent)
(defalias 'dbus-get-other-registered-properties #'dbus--absent)
(defalias 'dbus-list-names #'dbus--absent)
(defalias 'dbus-list-known-names #'dbus--absent)
(defalias 'dbus-list-queued-owners #'dbus--absent)
(defalias 'dbus-get-name-owner #'dbus--absent)
(defalias 'dbus-ping #'dbus--absent)
(defalias 'dbus-get-all-properties #'dbus--absent)
(defalias 'dbus-get-all-managed-objects #'dbus--absent)
(defalias 'dbus-introspect #'dbus--absent)
(defalias 'dbus-introspect-xml #'dbus--absent)
(defalias 'dbus-introspect-get-node-names #'dbus--absent)
(defalias 'dbus-introspect-get-interface-names #'dbus--absent)
(defalias 'dbus-introspect-get-interface #'dbus--absent)
(defalias 'dbus-introspect-get-method-names #'dbus--absent)
(defalias 'dbus-introspect-get-method #'dbus--absent)
(defalias 'dbus-introspect-get-signal-names #'dbus--absent)
(defalias 'dbus-introspect-get-signal #'dbus--absent)
(defalias 'dbus-introspect-get-property-names #'dbus--absent)
(defalias 'dbus-introspect-get-property #'dbus--absent)
(defalias 'dbus-introspect-get-annotation-names #'dbus--absent)
(defalias 'dbus-introspect-get-annotation #'dbus--absent)
(defalias 'dbus-introspect-get-argument-names #'dbus--absent)
(defalias 'dbus-introspect-get-argument #'dbus--absent)

(defun dbus-introspect-get-all-nodes (_bus _service path)
  "Return just PATH since no children can be discovered."
  (list path))

(defun dbus-introspect-get-signature (_bus _service _path _interface _name &optional _direction)
  "Return the empty signature when no arguments can be discovered."
  "")

(defun dbus-string-to-byte-array (string)
  "Transform STRING to list (:array :byte C1 :byte C2 ...).
The resulting byte array contains the raw bytes of the UTF-8 encoded
STRING."
  (if (length= string 0)
      '(:array :signature "y")
    (cons :array
          (mapcan (lambda (c) (list :byte c))
                  (let (last-coding-system-used)
                    (encode-coding-string string 'utf-8 'nocopy))))))

(defun dbus-byte-array-to-string (byte-array &optional _multibyte)
  "Transform BYTE-ARRAY with UTF-8 byte sequence into a string.
BYTE-ARRAY must be a list of structure (c1 c2 ...), or a byte array as
produced by `dbus-string-to-byte-array', and the individual bytes must
be a valid UTF-8 byte sequence."
  (declare (advertised-calling-convention (byte-array) "30.1"))
  (if-let* ((bytes (seq-filter #'characterp byte-array))
            (string (apply #'unibyte-string bytes)))
      (let (last-coding-system-used)
        (decode-coding-string string 'utf-8 'nocopy))
    ""))

(defun dbus-escape-as-identifier (string)
  "Escape an arbitrary STRING so it follows the rules for a C identifier.
The escaped string can be used as object path component, interface element
component, bus name component or member name in D-Bus.

The escaping consists of replacing all non-alphanumerics, and the
first character if it's a digit, with an underscore and two
lower-case hex digits:

   \"0123abc_xyz\\x01\\xff\" -> \"_30123abc_5fxyz_01_ff\"

i.e. similar to URI encoding, but with \"_\" taking the role of
\"%\", and a smaller allowed set.  As a special case, \"\" is
escaped to \"_\".

Returns the escaped string.  Algorithm taken from
telepathy-glib's `tp_escape_as_identifier'."
  (if (length= string 0)
      "_"
    (replace-regexp-in-string
     "\\`[0-9]\\|[^A-Za-z0-9]"
     (lambda (x) (format "_%2x" (aref x 0)))
     string nil t)))

(defun dbus-unescape-from-identifier (string)
  "Retrieve the original string from the encoded STRING as unibyte string.
STRING must have been encoded with `dbus-escape-as-identifier'."
  (if (string-equal string "_")
      ""
    (replace-regexp-in-string
     "_.."
     (lambda (x) (byte-to-string (string-to-number (substring x 1) 16)))
     string nil t)))

(defun dbus-delete-types (&rest args)
  "Delete type information from arguments retrieved via `dbus-handle-event'.
Basic type arguments (TYPE VALUE) will be transformed into VALUE, and
compound type arguments (TYPE VALUE) will be transformed into (VALUE)."
  (car
   (mapcar
    (lambda (elt)
      (cond
       ((atom elt) elt)
       ((memq (car elt) dbus-compound-types)
        (mapcar #'dbus-delete-types (cdr elt)))
       (t (cadr elt))))
    args)))

(defun dbus-flatten-types (arg)
  "Flatten type information from argument retrieved via `dbus-handle-event'.
Basic type arguments (TYPE VALUE) will be transformed into TYPE VALUE, and
compound type arguments (TYPE VALUE) will be kept as is."
  (let (result)
    (dolist (elt arg)
      (cond
       ((atom elt) (push elt result))
       ((and (not (memq (car elt) dbus-compound-types)))
	(push (car elt) result)
	(push (cadr elt) result))
       (t
	(push (cons (car elt) (dbus-flatten-types (cdr elt))) result))))
    (nreverse result)))

(defun dbus-introspect-get-attribute (object attribute)
  "Return the ATTRIBUTE value of D-Bus introspection OBJECT.
ATTRIBUTE must be a string according to the attribute names in
the D-Bus specification."
  (xml-get-attribute-or-nil object (intern attribute)))

(provide 'dbus)

;;; dbus.el ends here
