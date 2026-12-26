;;; romacs-replace-file.el --- Write a whole file in one step -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:

;; For a small file Lisp keeps something in and rewrites whole: a crash
;; while it is written must not lose what it held.  A visited buffer is
;; saved so by romacs-save.el.

;;; Code:

(defun romacs-replace-file--write (file source)
  (cond ((stringp source) (write-region source nil file nil 'silent))
        (source (with-temp-file file (funcall source)))
        (t (write-region (point-min) (point-max) file nil 'silent))))

(defun romacs-replace-file--stage (target source modes inhibit-fsync)
  ;; Neither make-temp-file nor a metadata lookup here.  Private callers
  ;; have already read TARGET and cannot yield to another writer.
  (let ((temporary (format "%s.%d-%x.tmp" target (emacs-pid) (random most-positive-fixnum)))
        (coding-system-for-write (or coding-system-for-write 'utf-8-unix))
        (create-lockfiles nil) (write-region-inhibit-fsync inhibit-fsync)
        ours)
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion)
                (write-region-inhibit-fsync t) (inhibit-quit t))
            (setq ours t)
            (condition-case err (write-region "" nil temporary nil 'silent nil 'excl)
              (file-already-exists (setq ours nil) (signal (car err) (cdr err)))))
          (set-file-modes temporary #o600)
          (romacs-replace-file--write temporary source)
          (set-file-modes temporary modes)
          (rename-file temporary target t)
          (setq ours nil))
      (when ours (ignore-errors (delete-file temporary))))))

(defun romacs-replace-file (file insert &optional modes)
  "Replace FILE with what INSERT puts in an empty buffer.
With INSERT nil, write the accessible part of the current buffer.
Follow symbolic links and preserve permissions unless MODES is given.
Write in `coding-system-for-write', defaulting to UTF-8.  Regular local files
are installed by rename except for multiple hard links.  Write those
and files with handlers directly to preserve their semantics."
  (let* ((name (expand-file-name file))
         (handled (find-file-name-handler name 'write-region))
         (target (if handled name (file-truename name)))
         (attrs (unless handled (file-attributes target))))
    (cond
     ((and attrs (eq t (file-attribute-type attrs)))
      (signal 'file-error (list "Is a directory" target)))
     ((or handled (and attrs (or (> (file-attribute-link-number attrs) 1)
                                 (/= (aref (file-attribute-modes attrs) 0) ?-))))
      (romacs-replace-file--write name insert)
      (when modes (set-file-modes name modes)))
     (t (romacs-replace-file--stage
         target insert (or modes (file-modes target) (logand #o666 (default-file-modes))) nil)))))

(put 'romacs-replace-file 'romacs-lint-cost '(write . "replaces a file"))

(defun romacs-replace-file-private (file insert &optional inhibit-fsync)
  "Replace the local entry FILE at mode 0600 without metadata waits.
Replace a link itself.  INSERT is a string or a function to call in
an empty buffer.  Use `coding-system-for-write' or UTF-8.  Set
INHIBIT-FSYNC only for a cache that can be rebuilt."
  (when (directory-name-p file) (signal 'file-error (list "Is a directory" file)))
  (romacs-replace-file--stage (expand-file-name file) insert #o600 inhibit-fsync))

(put 'romacs-replace-file-private 'romacs-lint-cost '(write . "replaces a private file"))

(provide 'romacs-replace-file)
;;; romacs-replace-file.el ends here
