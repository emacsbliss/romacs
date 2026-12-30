;;; gnosis-backlinks.el --- Visit notes and cards citing a destination  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Only visible completions need their source text.  The index supplies
;; identity and title, and the same lookup locates a citation on arrival.

;;; Code:

(require 'gnosis-links)
(require 'gnosis-nodes)
(require 'gnosis-card)
(require 'library-query)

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

(defun gnosis-backlinks--lead (before)
  "Keep a few words from BEFORE, leaving the citation in view."
  (cond ((string-match-p "\\`\\*+ " before) "Heading")
        ((string-match-p "\\`[ \t]*:[^ \t:]+:" before) "Property")
        (t (let ((text (gnosis-backlinks--text before)))
             (if (<= (string-width text) 14) text
               (let ((space (string-search " " text (max 0 (- (length text) 14)))))
                 (if space (concat "… " (substring text (1+ space))) "…")))))))

(defun gnosis-backlinks--context (pos)
  "Show the link at POS in its sentence, heading or property."
  (goto-char pos)
  (if-let* ((span (org-in-regexp org-link-any-re nil t)))
      (let* ((label (or (match-string-no-properties 3) "Link"))
             (tail (buffer-substring-no-properties (cdr span) (pos-eol)))
             (lead (gnosis-backlinks--lead (buffer-substring-no-properties (pos-bol) (car span)))))
        (concat lead (unless (string-empty-p lead) " ")
                (propertize (string-clean-whitespace label) 'face 'link)
                (and (string-match-p "\\`[ \t]" tail) " ")
                (gnosis-backlinks--text tail)))
    (gnosis-backlinks--text (buffer-substring-no-properties (pos-bol) (pos-eol)))))

(defun gnosis-backlinks--line (id key)
  "Return the cited line in the current buffer, or the implicit parent link."
  (if-let* ((pos (gnosis-backlinks--position id key)))
      (gnosis-backlinks--context pos)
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

(defun gnosis-backlinks--annotation (row key)
  "Dim ROW's excerpt, keeping the citation of KEY distinct."
  (let ((line (concat "  " (condition-case nil (gnosis-backlinks--excerpt row key)
                             (file-error "Note unavailable")))))
    (add-face-text-property 0 (length line) 'romacs-ui-muted t line)
    line))

(defun gnosis-backlinks--read (rows key)
  "Read a source from ROWS, loading context for KEY once per visible row."
  (let* ((lookup (make-hash-table :test #'equal))
         (lines (make-hash-table :test #'equal))
         (order (make-hash-table :test #'equal))
         (names (mapcar #'car (gnosis-nodes--completion-candidates rows)))
         (width (min 32 (/ (frame-width) 3) (apply #'max (mapcar #'string-width names))))
         (by-title (lambda (items)
                     (sort items :key (lambda (name) (gethash name order)) :lessp #'string-version-lessp))))
    (cl-mapc (lambda (name row)
               (puthash name row lookup)
               (puthash name (concat (if (integerp (car row)) "1 " "0 ") (library-query-fold name)) order))
             names rows)
    ;; Ranking styles such as fzf re-sort matches after a table's sort.
    ;; Category defaults keep the title order even as the query changes.
    (let* ((completion-category-defaults
            (cons `(gnosis-backlink (display-sort-function . ,by-title)
                                    (cycle-sort-function . ,by-title))
                  completion-category-defaults))
           (completion-extra-properties
            (list :category 'gnosis-backlink
                  :group-function
                  (lambda (name transform)
                    (cond (transform (truncate-string-to-width name width nil ?\s "…"))
                          ((integerp (car (gethash name lookup))) "Cards")
                          (t "Notes")))
                  :annotation-function
                  (lambda (name)
                    (or (gethash name lines)
                        (puthash name (gnosis-backlinks--annotation (gethash name lookup) key)
                                 lines)))))
           (choice (funcall gnosis-nodes-completing-read-func "Backlink: " names)))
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
