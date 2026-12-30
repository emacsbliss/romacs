;;; romacs-link-read.el --- Choose a link for insertion  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; A single completion table for stored titles and pickers.

;;; Code:

(require 'ol)
(require 'romacs-link)
(require 'romacs-icons-roles)

(defconst romacs-link-read--names
  '(("library" "Library" library) ("id" "Note" library-paper)
    ("file" "File" default) ("http" "Web (HTTP)" web) ("https" "Web (HTTPS)" web)
    ("mailto" "Email" mail) ("mail" "Mail" mail) ("agent" "Chat" chat)
    ("gnosis-lecture" "Lecture" document) ("gnosis-model" "Model" image))
  "Display names and icon roles for link types.")

(defun romacs-link-read--types ()
  "All prefixes that can be typed, including abbreviations."
  (delete-dups (append (mapcar #'car org-link-abbrev-alist-local)
                       (mapcar #'car org-link-abbrev-alist) (org-link-types))))

(defun romacs-link-read--pickers (types)
  "The TYPES with real pickers, everyday destinations first."
  (let ((pick (seq-filter (lambda (type) (functionp (org-link-get-parameter type :complete))) types))
        (first '("library" "id" "file")) (last '("shortdoc" "help" "elisp" "info")))
    (append (seq-intersection first pick #'equal)
            (sort (seq-difference pick (append first last) #'equal) #'string<)
            (seq-intersection last pick #'equal))))

(defun romacs-link-read--stored-title (entry type path)
  "Title for stored ENTRY, looking up TYPE's PATH only in local catalogs."
  (or (org-string-nw-p (cadr entry))
      (when-let* (((member type '("library" "id")))
                  (title (romacs-link-operation type :title)))
        (ignore-errors (org-string-nw-p (funcall title path))))))

(defun romacs-link-read--rows (types)
  "Stored links and pickers in TYPES as (LABEL GROUP ICON TARGET) rows.
A stored TARGET is a pair of link and title, a type is a string."
  (let (stored kinds)
    (cl-labels ((row (name type group target)
                  (let ((label name) (n 1))
                    (while (or (assoc label kinds) (assoc label stored))
                      (setq label (format "%s (%d)" name (cl-incf n))))
                    (list label group (or (caddr (assoc type romacs-link-read--names)) 'text) target))))
      (dolist (type (romacs-link-read--pickers types))
        (let ((name (or (cadr (assoc type romacs-link-read--names)) (capitalize type))))
          (push (row name type "Choose" type) kinds)))
      (dolist (entry org-stored-links)
        (pcase-let* ((link (car entry)) (parts (romacs-link-split link))
                     (type (car parts)) (title (romacs-link-read--stored-title entry type (cdr parts)))
                     (name (string-clean-whitespace (substring-no-properties (or title link)))))
          (push (row name type "Stored" (cons link title)) stored)))
      (nconc (nreverse stored) (nreverse kinds)))))

(defun romacs-link-read--table (rows)
  "Complete ROWS with their group headings and icons."
  (lambda (string predicate action)
    (if (eq action 'metadata)
        `(metadata
          (category . romacs-link)
          (display-sort-function . identity)
          (group-function . ,(lambda (name transform) (if transform name (cadr (assoc name rows)))))
          (affixation-function
           . ,(lambda (names)
                (mapcar (lambda (name)
                          (let ((icon (caddr (assoc name rows))))
                            (list name (concat (romacs-icon icon 'romacs-ui-accent) "  ") "")))
                        names))))
      ;; Flex completion can ask for all rows with an empty STRING even
      ;; after a paste.  Never offer a fuzzy replacement for a literal.
      (let ((input (if (minibufferp) (minibuffer-contents-no-properties) string)))
        (unless (string-match-p (rx bos (or (seq alpha (* (any alnum "+.-")) ":")
                                            "/" "~/" "./" "../")) input)
          (complete-with-action action rows string predicate))))))

(defun romacs-link-read--target (input rows types)
  "Resolve INPUT from ROWS, a bare prefix in TYPES, or a literal link."
  (let* ((target (nth 3 (assoc input rows)))
         (type (or target (car (member (string-remove-suffix ":" input) types)))))
    (cond
     ((consp target) target)
     ((not type) (cons input nil))
     (t
      (let* ((complete (org-link-get-parameter type :complete))
             (pick (and complete (eq complete (org-link-get-parameter type :romacs-picker))
                        (romacs-link-operation type :pick))))
        (cond (pick (save-window-excursion (funcall pick)))
              ((functionp complete) (cons (save-window-excursion (funcall complete)) nil))
              (t (cons (read-string "Link: " (concat type ":")) nil))))))))

(defun romacs-link-read ()
  "Read (LINK . TITLE) for insertion.  A nil title invites a description."
  (let* ((types (romacs-link-read--types))
         (rows (romacs-link-read--rows types))
         (org-link--history (append (mapcar #'car org-stored-links) org-link--insert-history))
         (choice (org-completing-read "Insert link: " (romacs-link-read--table rows)
                                      nil nil nil 'org-link--history (and org-stored-links (caar rows)))))
    (unless (org-string-nw-p choice) (user-error "No link selected"))
    (romacs-link-read--target choice rows types)))

(provide 'romacs-link-read)
;;; romacs-link-read.el ends here
