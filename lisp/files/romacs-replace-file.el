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

(defun romacs-replace-file--same-owner-p (attrs temporary)
  ;; Check the actual group inherited in this directory.
  (let ((new (file-attributes temporary)))
    (unless new (signal 'file-error (list "Cannot stat temporary file" temporary)))
    (and (equal (file-attribute-user-id attrs) (file-attribute-user-id new))
         (equal (file-attribute-group-id attrs) (file-attribute-group-id new)))))

(defun romacs-replace-file--rename (temporary target allow-copy)
  "Rename TEMPORARY onto TARGET, returning nil if copying is necessary."
  (condition-case err
      (progn (rename-file temporary target t) t)
    (file-error
     ;; Native rename-file already copies across devices.  Handlers
     ;; can report EXDEV.  A bind mount can be writable but busy.
     (unless (and allow-copy
                  (member (nth 2 err) '("Device or resource busy" "Resource busy"
                                        "Invalid cross-device link" "Cross-device link")))
       (signal (car err) (cdr err))))))

(defun romacs-replace-file--copy (temporary target)
  ;; Once copying starts, TARGET may be truncated.  Keep the complete
  ;; file until the copy succeeds and name it even in savehist's warning.
  (condition-case err
      (copy-file temporary target t nil nil t)
    (file-error
     (signal 'file-error
             (list "Copying file" (format "%s. Complete file kept at %s"
                                         (error-message-string err) temporary)
                   target))))
  (delete-file temporary))

(defun romacs-replace-file--stage (target source modes &optional fallback-attrs)
  ;; Private callers supply modes and no FALLBACK-ATTRS.  They cannot yield
  ;; to another writer for make-temp-file or a metadata lookup.
  (let ((temporary (format "%s.romacs-%d-%x.tmp" (file-name-directory target)
                           (emacs-pid) (random most-positive-fixnum)))
        (coding-system-for-write (or coding-system-for-write 'utf-8-unix))
        (create-lockfiles nil) (write-region-inhibit-fsync t)
        ours)
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion) (inhibit-quit t))
            (setq ours t)
            (condition-case err (write-region "" nil temporary nil 'silent nil 'excl)
              (file-already-exists (setq ours nil) (signal (car err) (cdr err)))))
          (set-file-modes temporary #o600)
          (if (and fallback-attrs (not (romacs-replace-file--same-owner-p fallback-attrs temporary)))
              (progn
                (romacs-replace-file--write target source)
                (when modes (set-file-modes target modes)))
            (let ((mode (or modes (file-modes target) (logand #o666 (default-file-modes)))))
              (romacs-replace-file--write temporary source)
              (set-file-modes temporary mode)
              (let ((renamed (romacs-replace-file--rename temporary target fallback-attrs)))
                (setq ours nil)
                (unless renamed (romacs-replace-file--copy temporary target))))))
      (when ours (ignore-errors (delete-file temporary))))))

(defun romacs-replace-file (file insert &optional modes allow-in-place)
  "Replace FILE with what INSERT puts in an empty buffer.
With INSERT nil, write the accessible part of the current buffer.
Follow symbolic links and preserve permissions unless MODES is given.
Write in `coding-system-for-write', defaulting to UTF-8.  Rename leaves
the whole old or new file after a Romacs crash, with no guarantee on
power loss.  Handlers, special files and hard links use direct writes.
With ALLOW-IN-PLACE, also write directly without crash protection if
replacement would change ownership, the directory is unwritable or
the file is a busy mount.  A failed copy onto a busy mount leaves
the complete sibling file named in the error."
  (let* ((name (expand-file-name file))
         (handled (find-file-name-handler name 'write-region))
         (target (if handled name (file-truename name)))
         (attrs (unless handled (file-attributes target))))
    (cond
     ((and attrs (eq t (file-attribute-type attrs)))
      (signal 'file-error (list "Is a directory" target)))
     ((or handled (and attrs (or (> (file-attribute-link-number attrs) 1)
                                 (/= (aref (file-attribute-modes attrs) 0) ?-)
                                 (and allow-in-place (not (file-writable-p (file-name-directory target)))))))
      (romacs-replace-file--write name insert)
      (when modes (set-file-modes name modes)))
     (t (romacs-replace-file--stage target insert modes (and allow-in-place attrs))))))

(put 'romacs-replace-file 'romacs-lint-cost '(write . "replaces a file"))

(defun romacs-replace-file-private (file insert)
  "Replace the local entry FILE at mode 0600 without metadata waits.
Replace a link itself.  INSERT is a string or a function to call in
an empty buffer.  Use `coding-system-for-write' or UTF-8.  A Romacs crash
leaves the old or new file whole.  Power loss can still lose data."
  (when (directory-name-p file) (signal 'file-error (list "Is a directory" file)))
  (romacs-replace-file--stage (expand-file-name file) insert #o600))

(put 'romacs-replace-file-private 'romacs-lint-cost '(write . "replaces a private file"))

(provide 'romacs-replace-file)
;;; romacs-replace-file.el ends here
