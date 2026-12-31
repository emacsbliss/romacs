;;; library-ui-links.el --- Search for links without opening the drawer  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Only the overflow action needs the full Library screen.

;;; Code:

(require 'library-ui-look)
(autoload 'library-ui-pick "library-ui-pick")

(defun library-ui-pick--link-row (item)
  "One line for ITEM in the shared link prompt."
  (let ((type (plist-get item :type)) (year (plist-get item :year)))
    (list (concat "library:" (plist-get item :id)) (plist-get item :title)
          (concat (library-type-get type :label) (and year (format " · %s" year)))
          (library-ui--icon (or type 'document) 'romacs-ui-accent))))

(defun library-ui-pick--link-page (words limit source anchor items)
  "Add one stretch of SOURCE at ANCHOR to ITEMS for WORDS, up to LIMIT plus one."
  (let* ((library--budget 0)
         (page (romacs-rows-ask source nil anchor (1+ limit) #'ignore))
         (found (cl-remove-duplicates (append items (mapcar #'library-row-item (plist-get page :rows)))
                                      :key (lambda (item) (plist-get item :id)) :test #'equal :from-end t))
         (more (length> found limit))
         (last (and (plist-get page :more) (plist-get page :last))))
    (list :rows (mapcar #'library-ui-pick--link-row (take limit found))
          :accept (lambda (link)
                    (let ((id (library-link-id (substring link 8))))
                      (and (library-item id) (library-citation id t))))
          :more (and more (lambda () (library-ui-pick words)))
          :next (and (not more) last
                     (lambda () (library-ui-pick--link-page words limit source (cons 'after (cons nil last)) found))))))

(defun library-ui-pick--exact (words count)
  "Seek up to COUNT items with folded title WORDS.
The words index holds the title alone or the title, a space and author.
An authored title after the first stretch of that space range can miss
promotion.  It remains searchable through ordinary pages."
  (let* ((key (library-query-fold words))
         (hits (library--items
                "WHERE path IN (
                   SELECT path FROM (SELECT path FROM items WHERE words=?1 ORDER BY path LIMIT ?2)
                   UNION ALL
                   SELECT path FROM (
                     SELECT path,title FROM items INDEXED BY items_words
                     WHERE words >= ?1 || ' ' AND words < ?1 || '!' ORDER BY words,path LIMIT ?3
                   ) WHERE length(title)-length(replace(title,' ',''))=?4 LIMIT ?2)"
                key count library--stretch (cl-count ?\s key))))
    (seq-filter (lambda (item) (equal (library-query-fold (plist-get item :title)) key)) hits)))

(defun library-ui-pick--link-query (words)
  "Literal WORDS for the shared prompt.  Reject unknown Library fields."
  (if (string-search ":" words)
      (let ((query (library-query words)))
        (and (plist-get query :terms) (not (plist-get query :unknown)) query))
    (unless (equal words "-")
      (list :terms (mapcar (lambda (word) (list :values (list (library-query-fold word))))
                           (split-string words))))))

(defun library-ui-pick-find-links (words limit _cache)
  "Start a Library search for WORDS, returning at most LIMIT citations."
  (when-let* (((library--available-p)) (query (library-ui-pick--link-query words))
              ((plist-get query :terms)))
    (library-ui-pick--link-page words limit (library-rows query) 'first
                                (library-ui-pick--exact words (1+ limit)))))

(provide 'library-ui-links)
;;; library-ui-links.el ends here
