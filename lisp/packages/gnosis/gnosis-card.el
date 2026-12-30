;;; gnosis-card.el --- Read one collection-local card  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Citations name cards in the current collection.  Checks and titles
;; share its open connection.  Only a visit may open the collection.

;;; Code:

(require 'romacs-link-commands)
(require 'gnosis-db)
(autoload 'gnosis-org-plain "gnosis-org")
(autoload 'gnosis-export--insert-themata "gnosis-export-import")

(defvar-local gnosis-card--citation nil "Link and prompt of this read-only card.")
(defvar gnosis-review--state)
(declare-function gnosis-review-state-remaining "gnosis-review" (state))
(declare-function gnosis-dashboard--row-id "gnosis-dashboard-core" ())

(defun gnosis-card-link-here ()
  "Return a citation to the card shown.  Never read an answer in review."
  (or gnosis-card--citation
      (when-let* ((state (bound-and-true-p gnosis-review--state))
                  (id (car (gnosis-review-state-remaining state)))
                  ((integerp id)))
        (cons (format "card:%d" id) "Card in review"))
      (when-let* (((derived-mode-p 'gnosis-dashboard-themata-mode))
                  (id (gnosis-dashboard--row-id))
                  (cells (plist-get (romacs-list-row) :cells)))
        (cons (format "card:%d" id) (gnosis-org-plain (aref cells 1))))))

(defun gnosis-card-id (id)
  "Validate canonical decimal string ID and return its SQLite integer."
  (unless (and (stringp id) (string-match-p "\\`\\(?:0\\|-?[1-9][0-9]*\\)\\'" id)
               (<= -9223372036854775808 (string-to-number id) 9223372036854775807))
    (user-error "Thema ID must be a canonical decimal string within SQLite range"))
  (string-to-number id))

(defun gnosis-card-target (path)
  "Return PATH if it names a canonical card ID."
  (and (ignore-errors (gnosis-card-id path)) path))

(defun gnosis-card--row (path)
  "Return (QUESTION), missing for no row or nil for an unavailable collection."
  (when (gnosis-sqlite-live-p gnosis-db)
    (ignore-errors
      (or (car (gnosis-sqlite-select gnosis-db "SELECT keimenon FROM themata WHERE id=?"
                                     (list (gnosis-card-id path))))
          'missing))))

(defun gnosis-card-check (path)
  "Check PATH against this collection if available."
  (pcase (gnosis-card--row path)
    ('missing 'missing)
    ((pred consp) 'found)))

(defun gnosis-card-title (path)
  "Return a short recall prompt for PATH if available."
  (when-let* ((text (car-safe (gnosis-card--row path)))
              (label (gnosis-org-plain text))
              ((not (string-empty-p label))))
    (truncate-string-to-width label 60 nil nil "...")))

(defun gnosis-card-collection ()
  "Return the Gnosis connection for a read-only query, creating no collection.
Signal `user-error' when no connection is open and `gnosis-dir' holds no
database yet."
  (unless (gnosis-sqlite-live-p gnosis-db)
    (let ((file (expand-file-name "gnosis.db" gnosis-dir)))
      (unless (and (file-regular-p file) (> (file-attribute-size (file-attributes file)) 0))
        (user-error "No Gnosis collection in %s yet" gnosis-dir))))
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
      (setq gnosis-card--citation (cons (concat "card:" path) (gnosis-card-title path))
            buffer-read-only t)
      (set-buffer-modified-p nil))))

(provide 'gnosis-card)
;;; gnosis-card.el ends here
