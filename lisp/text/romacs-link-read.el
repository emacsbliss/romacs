;;; romacs-link-read.el --- Choose a link for insertion  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; A single completion table for stored titles, pickers and Org prefixes.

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
  "The registered link types and abbreviations, with pickers first."
  (let* ((all (delete-dups (append (mapcar #'car org-link-abbrev-alist-local)
                                   (mapcar #'car org-link-abbrev-alist) (org-link-types))))
         (pick (seq-filter (lambda (type) (functionp (org-link-get-parameter type :complete))) all)))
    (append (seq-intersection '("library" "id") pick #'equal)
            (sort (seq-difference pick '("library" "id") #'equal) #'string<)
            (sort (seq-difference all pick #'equal) #'string<))))

(defun romacs-link-read--rows (types)
  "Stored links and TYPES as (LABEL GROUP ICON TARGET) rows.
A stored TARGET is its original entry, a type is a string."
  (let (stored kinds)
    (cl-labels ((row (name type group target)
                  (let ((label name) (n 1))
                    (while (or (assoc label kinds) (assoc label stored))
                      (setq label (format "%s (%d)" name (cl-incf n))))
                    (list label group (or (caddr (assoc type romacs-link-read--names)) 'text) target))))
      (dolist (type types)
        (let ((name (or (cadr (assoc type romacs-link-read--names)) (capitalize type))))
          (push (row name type (if (functionp (org-link-get-parameter type :complete)) "Choose" "Other links") type) kinds)))
      (dolist (entry org-stored-links)
        (let* ((type (car (romacs-link-split (car entry))))
               (name (or (org-string-nw-p (cadr entry))
                         (and (member type '("library" "id")) (cadr (assoc type romacs-link-read--names)))
                         (car entry))))
          (push (row (string-clean-whitespace (substring-no-properties name)) type "Stored" entry) stored)))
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
      (complete-with-action action rows string predicate))))

(defun romacs-link-read--target (input rows types)
  "Resolve INPUT from ROWS, a bare prefix in TYPES, or a literal link."
  (let* ((target (nth 3 (assoc input rows)))
         (type (or (and (stringp target) target)
                   (car (member (string-remove-suffix ":" input) types)))))
    (cond
     (type
      (let* ((complete (org-link-get-parameter type :complete))
             (romacs-link-pick-result #'identity)
             (result (if (functionp complete) (save-window-excursion (funcall complete))
                       (read-string "Link: " (concat type ":")))))
        (if (consp result) result (cons result (cadr (assoc result org-stored-links))))))
     (target (cons (car target) (cadr target)))
     (t (cons input (cadr (assoc input org-stored-links)))))))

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
