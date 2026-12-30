;;; gnosis-backlinks.el --- Visit notes and cards citing a destination  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Only visible completions need their source text.  The index supplies
;; identity and title, and the same lookup locates a citation on arrival.

;;; Code:

(require 'gnosis-links)
(require 'gnosis-nodes)
(require 'gnosis-card)

(defun gnosis-backlinks--text (text)
  "Show TEXT with descriptions in place of targets, even for bare links."
  (string-clean-whitespace
   (replace-regexp-in-string org-link-bracket-re
                             (lambda (link) (or (match-string 2 link) "Link"))
                             (or text "") t t)))

(defun gnosis-backlinks--rows (key)
  "Return (ID TITLE FILE) for each source of KEY.  Card IDs are integers."
  (pcase-let ((`(,notes . ,cards) (gnosis-link-sources key)))
    (append
     (gnosis-sqlite-select-batch gnosis-db "SELECT id, title, file FROM nodes WHERE id IN (%s)" notes)
     (cl-loop for (id text) in (gnosis-sqlite-select-batch
                                gnosis-db "SELECT id, keimenon FROM themata WHERE id IN (%s)" cards)
              for title = (gnosis-backlinks--text text)
              collect (list id (if (string-empty-p title) "Card"
                                 (truncate-string-to-width title 60 nil nil "…")) "Card")))))

(defun gnosis-backlinks--position (id key)
  "Locate KEY in the source ID displayed here."
  (if (integerp id)
      (gnosis-org-bracket-position key (point-min) (point-max))
    (gnosis-org-link-position id key)))

(defun gnosis-backlinks--line (id key)
  "Return the cited line in the current buffer, or the implicit parent link."
  (if-let* ((pos (gnosis-backlinks--position id key)))
      (progn
        (goto-char pos)
        (gnosis-backlinks--text (buffer-substring-no-properties (pos-bol) (pos-eol))))
    (if (integerp id) "Citation unavailable" "Parent heading")))

(defun gnosis-backlinks--excerpt (row key)
  "Read only this visible ROW for destination KEY, preferring live text."
  (pcase-let ((`(,id ,_ ,file) row))
    (if (integerp id)
        (with-temp-buffer
          (pcase-let ((`(,prompt ,extra)
                       (car (gnosis-sqlite-select
                             gnosis-db "SELECT keimenon, parathema FROM themata LEFT JOIN extras USING(id) WHERE id=?"
                             (list id)))))
            (insert (or prompt "") "\n" (or extra "")))
          (gnosis-backlinks--line id key))
      (let* ((path (expand-file-name file gnosis-nodes-dir))
             (live (get-file-buffer path)))
        (cond (live (with-current-buffer live
                      (org-with-wide-buffer (gnosis-backlinks--line id key))))
              ((string-suffix-p ".gpg" path) "Encrypted note")
              (t (with-temp-buffer
                   (insert-file-contents path)
                   (let ((org-element-use-cache nil))
                     (delay-mode-hooks (org-mode))
                     (gnosis-backlinks--line id key)))))))))

(defun gnosis-backlinks--read (rows key)
  "Read a source from ROWS, loading context for KEY once per visible row."
  (let ((lookup (make-hash-table :test #'equal))
        (lines (make-hash-table :test #'equal))
        (choices (gnosis-nodes--completion-candidates rows)))
    (cl-mapc (lambda (choice row) (puthash (car choice) row lookup)) choices rows)
    (let* ((completion-extra-properties
            (list :category 'gnosis-backlink
                  :group-function
                  (lambda (name transform)
                    (cond (transform (truncate-string-to-width name 32 nil nil "…"))
                          ((integerp (car (gethash name lookup))) "Cards")
                          (t "Notes")))
                  :annotation-function
                  (lambda (name)
                    (or (gethash name lines)
                        (puthash name
                                 (concat "    " (condition-case nil
                                                    (gnosis-backlinks--excerpt (gethash name lookup) key)
                                                  (file-error "Note unavailable")))
                                 lines)))))
           (choice (funcall gnosis-nodes-completing-read-func "Backlink: " (mapcar #'car choices))))
      (or (gethash choice lookup) (user-error "No backlink selected")))))

(defun gnosis-backlinks (key)
  "Visit a note or read-only card citing index KEY."
  (gnosis-nodes-refresh)
  (if-let* ((rows (gnosis-backlinks--rows key)))
      (pcase-let ((`(,id ,_ ,file) (gnosis-backlinks--read rows key)))
        (org-mark-ring-push)
        (if (integerp id)
            (gnosis-card-open (number-to-string id))
          (gnosis-nodes-visit id (expand-file-name file gnosis-nodes-dir)))
        (when-let* ((pos (gnosis-backlinks--position id key)))
          (goto-char pos)
          (org-fold-show-context 'link-search))
        id)
    (message "No backlinks found")))

(provide 'gnosis-backlinks)
;;; gnosis-backlinks.el ends here
