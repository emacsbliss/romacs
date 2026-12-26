;;; sqlite.el --- Functions for interacting with sqlite3 databases  -*- lexical-binding: t; -*-

;; Copyright (C) 2021-2026 Free Software Foundation, Inc.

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

;;

;;; Code:

(eval-when-compile (require 'cl-lib))

(declare-function sqlite-execute "sqlite.c")
(declare-function sqlite-rollback "sqlite.c")

(defmacro with-sqlite-transaction (db &rest body)
  "Execute BODY while holding a transaction for DB.
If BODY completes normally, commit the changes and return
the value of BODY.
If BODY exits nonlocally or the commit fails, roll back the
transaction.  Signal SQLite errors from beginning or committing."
  (declare (indent 1) (debug (form body)))
  (cl-with-gensyms (db-var func-var active)
    `(let ((,db-var ,db)
           (,func-var (lambda () ,@body))
           ,active)
       (if (sqlite-available-p)
           (unwind-protect
               (progn
                 ;; Unlike the boolean helpers, these signal SQLite's error.
                 (sqlite-execute ,db-var "BEGIN")
                 (setq ,active t)
                 (prog1 (funcall ,func-var)
                   (sqlite-execute ,db-var "COMMIT")
                   (setq ,active nil)))
             (when ,active (sqlite-rollback ,db-var)))
         (funcall ,func-var)))))

(provide 'sqlite)

;;; sqlite.el ends here
