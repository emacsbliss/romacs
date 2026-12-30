;;; gnosis-card.el --- Read one collection-local card  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'gnosis-db)
(autoload 'gnosis-export--insert-themata "gnosis-export-import")

(defun gnosis-card-id (id)
  "Validate canonical decimal string ID and return its SQLite integer."
  (unless (and (stringp id) (string-match-p "\\`\\(?:0\\|-?[1-9][0-9]*\\)\\'" id)
               (<= -9223372036854775808 (string-to-number id) 9223372036854775807))
    (user-error "Thema ID must be a canonical decimal string within SQLite range"))
  (string-to-number id))

(defun gnosis-card--row (path)
  "Read PATH from the open collection without the writer's busy timeout.
Return (QUESTION), missing for no row, unknown if unavailable,
or nil for malformed input."
  (when-let* ((id (ignore-errors (gnosis-card-id path))))
    (or (and (gnosis-sqlite-live-p gnosis-db)
             (ignore-errors
               (let* ((file (gnosis-db--file-path gnosis-db))
                      (reader (and file (sqlite-open file t))))
                 (when reader
                   (unwind-protect
                       (or (car (gnosis-sqlite-select reader "SELECT keimenon FROM themata WHERE id=?" (list id)))
                           'missing)
                     (sqlite-close reader))))))
        'unknown)))

(defun gnosis-card-check (path)
  "Check PATH against this collection if available."
  (pcase (gnosis-card--row path)
    ('unknown nil)
    ((pred consp) 'found)
    (_ 'missing)))

(defun gnosis-card-title (path)
  "Return a short recall prompt for PATH if available."
  (when-let* ((text (car-safe (gnosis-card--row path))))
    (truncate-string-to-width text 60 nil nil "...")))

(defun gnosis-card-collection ()
  "Return the Gnosis connection for a read-only query, creating no collection.
Signal `user-error' when no connection is open and `gnosis-dir' holds no
database yet."
  (unless (or gnosis-db (file-regular-p (expand-file-name "gnosis.db" gnosis-dir)))
    (user-error "No Gnosis collection in %s yet" gnosis-dir))
  (gnosis--ensure-db))
(defun gnosis-card-open (path)
  "Show card PATH in the current collection, without editing or reviewing."
  (let ((id (gnosis-card-id path)))
    (gnosis-card-collection)
    (unless (gnosis-get 'id 'themata `(= id ,id))
      (user-error "No card %s in this collection" path))
    (let ((text (with-temp-buffer
                  (gnosis-export--insert-themata (list id))
                  (buffer-string))))
      (switch-to-buffer (generate-new-buffer (format "*Card %s*" path)))
      (insert text)
      (goto-char (point-min))
      (org-mode)
      (setq buffer-read-only t)
      (set-buffer-modified-p nil))))

(provide 'gnosis-card)
;;; gnosis-card.el ends here
