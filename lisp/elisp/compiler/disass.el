;;; disass.el --- disassembler for compiled Lisp code  -*- lexical-binding:t -*-

;; Copyright (C) 1986, 1991, 2002-2026 Free Software Foundation, Inc.

;; Author: Doug Cutting <doug@csli.stanford.edu>
;;	Jamie Zawinski <jwz@lucid.com>
;; Maintainer: emacs-devel@gnu.org
;; Keywords: internal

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

;; Romacs functions hold source or compiled register code.  Show the
;; available source and describe a compiled function by its metadata.

;; Original version by Doug Cutting (doug@csli.stanford.edu)
;; Substantially modified by Jamie Zawinski <jwz@lucid.com> for
;; the new lapcode-based byte compiler.

;;; Code:

(require 'macroexp)
(require 'cl-lib)

(require 'byte-compile "bytecomp")

(defvar disassemble-column-1-indent 8 "*")
(defvar disassemble-column-2-indent 10 "*")

(defvar disassemble-recursive-indent 3 "*")

;;;###autoload
(defun disassemble (object &optional buffer indent interactive-p)
  "Show OBJECT's arguments, documentation and available body in BUFFER.
OBJECT can be a function name, a function or a Lisp expression.
A compiled function may no longer hold its source.  With no BUFFER,
display the result in *Disassemble*."
  (interactive
   (let* ((fn (function-called-at-point))
          (def (and fn (symbol-name fn))))
     (list (intern (completing-read (format-prompt "Disassemble function" fn)
                                    obarray 'fboundp t nil nil def))
           nil 0 t)))
  (let ((lb lexical-binding))
    (when (and (consp object) (not (eq (car object) 'lambda)))
      (setq object
            (if (eq (car object) 'byte-code)
                (apply #'make-byte-code 0 (cdr object))
              `(lambda () ,object))))
    (or indent (setq indent 0))		;Default indent to zero
    (save-excursion
      (if (or interactive-p (null buffer))
	  (with-output-to-temp-buffer "*Disassemble*"
	    (set-buffer standard-output)
            (let ((lexical-binding lb))
	      (disassemble-internal object indent (not interactive-p))))
        (set-buffer buffer)
        (let ((lexical-binding lb))
          (disassemble-internal object indent nil)))))
  nil)

(defun disassemble--body (function)
  "Return a list of FUNCTION's body forms as its one element, or nil.
A closure gives up its body once Romacs compiles it, and holds no byte
code instead (ledger/divergences VM2-CLOSEQ1, VM2-BYTECODE1)."
  (cond ((consp function) (list function))
        ((interpreted-function-p function)
         (condition-case nil (list (aref function 1))
           (wrong-type-argument nil)))))

(cl-defun disassemble-internal (obj indent interactive-p)
  (let ((macro 'nil)
	(name (when (symbolp obj)
                (prog1 obj
                  (setq obj (indirect-function obj)))))
	args)
    (setq obj (autoload-do-load obj name))
    (if (subrp obj)
        (error "Can't disassemble #<subr %s>" name))
    (if (eq (car-safe obj) 'macro)	;Handle macros.
	(setq macro t
	      obj (cdr obj)))
    (when (or (consp obj) (interpreted-function-p obj))
      (unless (functionp obj) (error "Not a function"))
      (if interactive-p (message (if name
                                     "Compiling %s's definition..."
                                   "Compiling definition...")
                                 name))
      (setq obj (byte-compile obj))
      (if interactive-p (message "Done compiling.  Disassembling...")))
    (cond ((consp obj)
	   (setq args (help-function-arglist obj))	;save arg list
	   (setq obj (cdr obj))		;throw lambda away
	   (setq obj (cdr obj)))
	  ((closurep obj)
	   (setq args (help-function-arglist obj)))
          (t (error "Compilation failed")))
    (if (zerop indent)
	(progn
	  (indent-to indent)
	  (insert (format "byte code%s%s%s:\n"
			  (if (or macro name) " for" "")
			  (if macro " macro" "")
			  (if name (format " %s" name) "")))))
    (let ((doc (if (consp obj)
		   (and (stringp (car obj)) (car obj))
		 ;; Use documentation to get lazy-loaded doc string
		 (documentation obj t))))
      (if (and doc (stringp doc))
	  (progn (and (consp obj) (setq obj (cdr obj)))
		 (indent-to indent)
		 (princ "  doc:  " (current-buffer))
		 (if (string-match "\n" doc)
		     (setq doc (concat (substring doc 0 (match-beginning 0))
				       " ...")))
		 (insert doc "\n"))))
    (indent-to indent)
    (insert "  args: ")
    (prin1 args (current-buffer))
    (insert "\n")
    (let ((spec (interactive-form obj)))
      (when spec
        (when (eq (car-safe (car-safe obj)) 'interactive)
          (setq obj (cdr obj)))
        (indent-to indent)
        (insert " interactive: ")
        (let ((print-escape-newlines t))
          (prin1 (cadr spec) (current-buffer)))
        (insert "\n")))
    (disassemble-1 obj indent))
  (when interactive-p (message "")))

(defun disassemble-1 (obj indent)
  "Show the body of OBJ or report its absence at column INDENT."
  (let ((body (disassemble--body obj)))
    (if body
        (let ((print-escape-newlines t))
          (insert "Uncompiled body:  ")
          (prin1 (macroexp-progn (car body)) (current-buffer)))
      (indent-to indent)
      (insert "  compiled Lisp: no byte code to show\n")))
  nil)

(defun re-disassemble (regexp &optional case-table)
  "Describe the compiled form of REGEXP in a separate window.
If CASE-TABLE is non-nil, use it as translation table for case-folding.

This function is mainly intended for maintenance of Romacs itself
and may change at any time.  It requires Romacs to be built with
`--enable-checking'."
  (interactive "XRegexp (Lisp expression): ")
  (let ((desc (with-temp-buffer
                (when case-table
                  (set-case-table case-table))
                (let ((case-fold-search (and case-table t)))
                  (re--describe-compiled regexp)))))
    (with-output-to-temp-buffer "*Regexp-disassemble*"
      (with-current-buffer standard-output
        (insert desc)))))

(provide 'disass)

;;; disass.el ends here
