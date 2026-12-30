;;; romacs-link-read.el --- Choose a link for insertion  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; A single completion table for stored titles and pickers.

;;; Code:

(require 'ol)
(require 'romacs-link)
(require 'romacs-icons-roles)
(require 'romacs-ui-card)
(require 'url-parse)

(defvar romacs-complete-preselect)

(defconst romacs-link-read--names
  '(("library" "Library" library) ("id" "Note" library-paper)
    ("file" "File" default) ("http" nil web) ("https" nil web)
    ("mailto" nil mail) ("mail" nil mail) ("agent" nil chat)
    ("gnosis-lecture" nil document) ("gnosis-model" nil image))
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

(defun romacs-link-read--path-p (input directory)
  "Whether INPUT looks like a path or names a file in local DIRECTORY.
Leave DIRECTORY nil when building rows to avoid probing stored titles."
  (or (file-name-absolute-p input) (string-prefix-p "./" input) (string-prefix-p "../" input)
      (and (string-search "/" input) (not (string-match-p "[[:space:]]" input)))
      (and directory (not (string-empty-p input)) (not (file-remote-p directory))
           (file-exists-p (expand-file-name input directory)))))

(defun romacs-link-read--literal-p (input types &optional directory)
  "Is INPUT a path in DIRECTORY, an internal target or a prefix in TYPES?"
  (or (string-prefix-p "#" input) (string-prefix-p "*" input)
      (if-let* ((colon (string-search ":" input))
                (prefix (substring input 0 colon)))
          (or (member prefix types) (assoc (downcase prefix) org-link-parameters))
        (member input types))
      (romacs-link-read--path-p input directory)))

(defun romacs-link-read-file-name (link)
  "Initial editable description for a local file LINK, without its search."
  (when-let* ((path (or (romacs-link-path "file" link)
                        (and (not (romacs-link-split link))
                             (not (string-prefix-p "#" link)) (not (string-prefix-p "*" link))
                             (romacs-link-read--path-p link default-directory) link)))
              ((not (string-prefix-p "//" path))) ((not (file-remote-p path))))
    (file-name-nondirectory (directory-file-name (substring path 0 (string-search "::" path))))))

(defun romacs-link-read--label (name rows &optional kinds)
  "Make NAME unique among ROWS and KINDS."
  (let ((label name) (n 1))
    (while (or (assoc label rows) (assoc label kinds))
      (setq label (format "%s (%d)" name (cl-incf n))))
    label))

(defun romacs-link-read--rows (types)
  "Stored links and pickers in TYPES as (LABEL GROUP ICON TARGET) rows.
A stored TARGET is a pair of link and title, a type is a string."
  (let (stored kinds)
    (cl-labels ((row (name type group target)
                  (list (romacs-link-read--label name stored kinds) group
                        (or (caddr (assoc type romacs-link-read--names)) 'text) target)))
      (dolist (type (romacs-link-read--pickers types))
        (let ((name (or (cadr (assoc type romacs-link-read--names)) (capitalize type))))
          (push (row name type "Link to" type) kinds)))
      (dolist (entry org-stored-links)
        (pcase-let* ((link (car entry)) (parts (romacs-link-split link))
                     (type (car parts)) (title (romacs-link-read--stored-title entry type (cdr parts)))
                     (name (string-clean-whitespace (substring-no-properties (or title link)))))
          ;; A typed literal and the chosen label must have distinct answers.
          (when (romacs-link-read--literal-p name types) (setq name (concat name " (stored)")))
          (push (row name type "Stored" (cons link (and title (string-trim title)))) stored)))
      (nconc (nreverse stored) (nreverse kinds)))))

(defun romacs-link-read--suffix (target)
  "Show the origin of a stored TARGET at the right."
  (or (when-let* (((consp target)) (link (car target))
                  (note (pcase (romacs-link-split link)
                          (`("id" . ,_) "Note")
                          (`("file" . ,file) (file-name-nondirectory (directory-file-name file)))
                          (_ (and (string-match-p "://" link) (url-host (url-generic-parse-url link)))))))
        (romacs-ui-at-right (propertize note 'face 'shadow) 1 2))
      ""))

(defun romacs-link-read--table (rows)
  "Complete ROWS with their group headings, icons and origins."
  (lambda (string predicate action)
    (if (eq action 'metadata)
        `(metadata
          (category . romacs-link)
          (display-sort-function . identity)
          (group-function . ,(lambda (name transform) (if transform name (cadr (assoc name rows)))))
          (affixation-function
           . ,(lambda (names)
                (mapcar (lambda (name)
                          (pcase-let ((`(,_ ,_ ,icon ,target) (assoc name rows)))
                            (list name (concat (romacs-icon icon 'romacs-ui-accent) "  ")
                                  (romacs-link-read--suffix target))))
                        names))))
      (complete-with-action action rows string predicate))))

(defun romacs-link-read--matches (rows types directory input)
  "Match INPUT in ROWS, preferring a picker prefix over a bare local name."
  (let* ((picker (unless (or (string-empty-p input) (string-match-p "[./]" input))
                   (cl-loop for (name _ _ target) in rows
                            when (and (stringp target) (string-prefix-p input name t))
                            return name)))
         (literal (romacs-link-read--literal-p input types (unless picker directory))))
    ;; Completion promotes the default and exact matches ahead of other rows.
    (when-let* ((row (and (or literal picker) (assoc input rows))) ((consp (nth 3 row))))
      (setcar row (romacs-link-read--label (concat input " (stored)") rows)))
    (setq-local romacs-complete-preselect (if literal 'prompt 'first)
                minibuffer-default (or picker (and (consp (nth 3 (car rows))) (caar rows)))))
  (let ((text (downcase input)))
    (cl-loop for (name _ _ target) in rows
             when (or (string-search text (downcase name))
                      (and (consp target) (string-search text (downcase (car target)))))
             collect name)))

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
  "Read (LINK . TITLE) for insertion.  A nil title invites a description.
Paths, known prefixes and URLs with known schemes select the prompt.
Stored titles and destinations remain searchable even for literal input."
  (let* ((types (romacs-link-read--types))
         (rows (romacs-link-read--rows types))
         (org-link--history (append (mapcar #'car org-stored-links) org-link--insert-history))
         (directory default-directory)
         (matches (lambda (input _table _pred _point) (romacs-link-read--matches rows types directory input)))
         (choice
          (minibuffer-with-setup-hook
              (lambda ()
                (setq-local completion-styles-alist (cons (list 'romacs-link #'ignore matches) completion-styles-alist)
                            completion-styles (cons 'romacs-link completion-styles)))
            (org-completing-read "Insert link: " (romacs-link-read--table rows)
                                 nil nil nil 'org-link--history (and org-stored-links (caar rows))))))
    (unless (org-string-nw-p choice) (user-error "No link selected"))
    (let ((answer (romacs-link-read--target choice rows types)))
      (unless (org-string-nw-p (car answer)) (user-error "No link selected"))
      answer)))

(provide 'romacs-link-read)
;;; romacs-link-read.el ends here
