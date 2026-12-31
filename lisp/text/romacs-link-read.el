;;; romacs-link-read.el --- Choose a link for insertion  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; A single completion table for stored links, catalog searches and pickers.

;;; Code:

(require 'ol)
(require 'romacs-link)
(require 'romacs-icons-roles)
(require 'romacs-ui-card)
(require 'url-parse)

(defvar romacs-complete-preselect)
(defvar romacs-complete-loading)
(declare-function romacs-complete-refresh "romacs-complete" (minibuffer))

(defconst romacs-link-read--names
  '(("library" "Library" library) ("id" "Note" library-paper)
    ("file" "File" default) ("http" nil web) ("https" nil web)
    ("mailto" nil mail) ("mail" nil mail) ("agent" nil chat)
    ("gnosis-lecture" nil document) ("gnosis-model" nil image))
  "Display names and icon roles for link types.")

(defun romacs-link-read--prefixes ()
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
      (and directory (string-search "." input) (not (file-remote-p directory))
           (file-regular-p (expand-file-name input directory)))))

(defun romacs-link-read--literal-p (input types &optional directory)
  "Is INPUT a path in DIRECTORY, an internal target or a prefix in TYPES?"
  (or (string-prefix-p "#" input) (string-prefix-p "*" input)
      (when-let* ((colon (string-search ":" input))
                (prefix (substring input 0 colon)))
          (or (member prefix types) (assoc (downcase prefix) org-link-parameters)))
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

(defun romacs-link-read--static (types)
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
  (or (when-let* (((consp target)) ((not (functionp target))) (link (car target))
                  (note (pcase (romacs-link-split link)
                          (`("id" . ,_) "Note")
                          (`("file" . ,file) (file-name-nondirectory (directory-file-name file)))
                          (_ (and (string-match-p "://" link) (url-host (url-generic-parse-url link)))))))
        (romacs-ui-at-right (propertize note 'face 'shadow) 1 2))
      ""))

(cl-defstruct (romacs-link-read--reader (:conc-name romacs-link-read--))
  types directory base input rows kinds next timer create accepted
  (cache (make-hash-table)) (labels (make-hash-table :test #'equal)) errors)

(defun romacs-link-read--highlight (name input)
  "Mark matching words of INPUT without changing the label NAME."
  (let ((text (copy-sequence name)))
    (dolist (word (split-string input))
      (when-let* ((span (romacs-search-folded (romacs-search-fold word) text)))
        (add-face-text-property (car span) (cdr span) 'completions-common-part nil text)))
    text))

(defun romacs-link-read--table (reader)
  "Complete the current page of READER with group headings and origins."
  (lambda (string predicate action)
    (if (eq action 'metadata)
        `(metadata
          (category . romacs-link)
          (display-sort-function . identity)
          (group-function . ,(lambda (name transform)
                               (if transform
                                   (romacs-link-read--highlight name (or (romacs-link-read--input reader) ""))
                                 (cadr (assoc name (romacs-link-read--rows reader))))))
          (affixation-function . ,(lambda (names)
                                    (mapcar (lambda (name) (romacs-link-read--line reader name)) names))))
      (complete-with-action action (romacs-link-read--rows reader) string predicate))))

(defun romacs-link-read--line (reader name)
  "Affix the icon and source of NAME in READER."
  (let* ((row (assoc name (romacs-link-read--rows reader)))
         (icon (nth 2 row)) (note (nth 4 row)))
    (list name (concat (if (stringp icon) icon (romacs-icon icon 'romacs-ui-accent)) "  ")
          (if note (romacs-ui-at-right (propertize note 'face 'shadow) 1 2)
            (if (nth 5 row) "" (romacs-link-read--suffix (nth 3 row)))))))

(defun romacs-link-read--found (reader group page previous)
  "Label PAGE in GROUP of READER, keeping PREVIOUS labels stable."
  (let* ((gone (gethash 'gone (romacs-link-read--cache reader)))
         (hits (seq-remove (lambda (hit) (member (car hit) gone)) (plist-get page :rows)))
         (used (append (romacs-link-read--rows reader) (romacs-link-read--kinds reader)))
         (words (romacs-link-read--input reader))
         (key (romacs-search-fold words))
         (ordered (seq-sort-by (lambda (row) (if (equal key (romacs-search-fold (cadr row))) 0 1)) #'< hits))
         (counts (make-hash-table :test #'equal)) rows)
    (dolist (hit hits) (cl-incf (gethash (cadr hit) counts 0)))
    (pcase-dolist (`(,link ,title ,note ,icon) ordered)
      (let* ((name (string-clean-whitespace (substring-no-properties title)))
             (qualify (or (assoc name used) (> (gethash title counts) 1)
                          (romacs-link-read--literal-p name (romacs-link-read--types reader))))
             (base (if qualify (concat name " — " (or note group)) name))
             (label (romacs-link-read--label base used rows))
             (shown (pop previous)))
        (push (or shown (list label group icon (cons link title) (unless qualify note) (plist-get page :accept))) rows)))
    (when-let* ((more (plist-get page :more)))
      (push (list (romacs-link-read--label (concat "More in " group "…") used rows)
                  group (propertize "›" 'face 'romacs-ui-accent) more) rows))
    (nreverse rows)))

(defun romacs-link-read--finish (reader)
  "Append actions after the last result in READER."
  (let* ((words (romacs-link-read--input reader))
         (rows (romacs-link-read--rows reader))
         (create (romacs-link-read--create reader))
         (key (romacs-search-fold words))
         (new (and create (org-string-nw-p words)
                   (not (cl-some (lambda (row)
                                   (let ((target (nth 3 row)))
                                     (and (consp target) (stringp (cdr target))
                                          (equal key (romacs-search-fold (cdr target))))))
                                 rows))
                   (list (list (romacs-link-read--label (format "Create note “%s”" words) rows)
                               "Create" 'library-paper (lambda () (funcall create words)))))))
    (setf (romacs-link-read--rows reader) (append rows new (romacs-link-read--kinds reader)))))

(defun romacs-link-read--step (reader sources &optional resume previous)
  "Ask SOURCES in order until one needs idle time.  RESUME extends PREVIOUS rows."
  (setf (romacs-link-read--next reader) nil)
  (while (and sources (not (romacs-link-read--next reader)))
    (let* ((source (cdr (car sources))) (find (plist-get source :find))
           (group (plist-get source :group)) (words (romacs-link-read--input reader))
           (before (romacs-link-read--rows reader)))
      (when find
        (condition-case err
            (let* ((page (if resume (funcall resume)
                           (funcall find words (plist-get source :limit) (romacs-link-read--cache reader))))
                   (next (plist-get page :next))
                   (found (romacs-link-read--found reader group page previous)))
              (when (plist-get page :create) (setf (romacs-link-read--create reader) (plist-get source :create)))
              (setf (romacs-link-read--rows reader) (append before found))
              (when next
                (let ((remaining sources))
                  (setf (romacs-link-read--next reader)
                        (lambda (copy)
                          (setf (romacs-link-read--rows copy) before)
                          (romacs-link-read--step copy remaining next found))))))
          (error
           (unless (member group (romacs-link-read--errors reader))
             (push group (romacs-link-read--errors reader))
             (message "%s: %s" group (error-message-string err))))))
      (setq sources (cdr sources) resume nil previous nil)))
  (unless (romacs-link-read--next reader) (romacs-link-read--finish reader)))

(defun romacs-link-read--cancel (reader)
  "Cancel any pending work for READER."
  (when-let* ((timer (romacs-link-read--timer reader)))
    (cancel-timer timer)
    (setf (romacs-link-read--timer reader) nil)))

(defun romacs-link-read--warm (reader)
  "Prepare snapshots after the first paint, unless typing gets there first."
  (let ((buffer (current-buffer)))
    (setf (romacs-link-read--timer reader)
          (run-with-idle-timer
           0.06 nil
           (lambda ()
             (setf (romacs-link-read--timer reader) nil)
             (when (and (active-minibuffer-window) (eq buffer (window-buffer (active-minibuffer-window)))
                        (not (input-pending-p)) (equal (romacs-link-read--input reader) ""))
               (dolist (entry romacs-link-types)
                 (when-let* (((plist-get (cdr entry) :snapshot)) (find (plist-get (cdr entry) :find)))
                   ;; A failed read is retried and reported when asked for.
                   (ignore-errors (funcall find nil 0 (romacs-link-read--cache reader)))))))))))

(defun romacs-link-read--resume (reader buffer)
  "Prepare the next page separately.  Publish it only at a refresh of BUFFER."
  (let ((page (copy-romacs-link-read--reader reader)))
    (funcall (romacs-link-read--next reader) page)
    (unless (or (input-pending-p) (not (equal (romacs-link-read--input reader) (minibuffer-contents-no-properties))))
      (setf (romacs-link-read--rows reader) (romacs-link-read--rows page)
            (romacs-link-read--next reader) (romacs-link-read--next page)
            (romacs-link-read--errors reader) (romacs-link-read--errors page)
            (romacs-link-read--create reader) (romacs-link-read--create page))
      (romacs-complete-refresh buffer))))

(defun romacs-link-read--later (reader)
  "Continue READER only while its minibuffer still asks the same question."
  (let ((buffer (current-buffer)) (text (romacs-link-read--input reader)))
    (setf (romacs-link-read--timer reader)
          (run-with-idle-timer
           0.04 nil
           (lambda ()
             (when (and (buffer-live-p buffer) (equal text (romacs-link-read--input reader)))
               (with-current-buffer buffer
                 (setf (romacs-link-read--timer reader) nil)
                 (when (equal text (minibuffer-contents-no-properties))
                   (when (and (not (input-pending-p)) (eq buffer (window-buffer (active-minibuffer-window))))
                     (romacs-link-read--resume reader buffer))
                   (when (and (romacs-link-read--next reader) (not (romacs-link-read--timer reader)))
                     (romacs-link-read--later reader))))))))))

(defun romacs-link-read--start (reader input literal)
  "Start a page for INPUT in READER.  LITERAL skips catalog searches."
  (romacs-link-read--cancel reader)
  (let* ((text (downcase input)) (empty (string-empty-p input))
         (saved (gethash input (romacs-link-read--labels reader)))
         stored kinds)
    (dolist (row (romacs-link-read--base reader))
      (let ((target (nth 3 row)) (match (string-search text (downcase (car row)))))
        (if (stringp target) (when match (push row kinds))
          (when (or match (string-search text (downcase (car target))))
            (push (if (and literal (equal input (car row)))
                      (cons (romacs-link-read--label (concat input " (stored)") (romacs-link-read--base reader)) (cdr row))
                    row) stored)))))
    (setf (romacs-link-read--input reader) input
          (romacs-link-read--rows reader) (if saved (list saved) (if empty (nreverse stored) (take 3 (nreverse stored))))
          (romacs-link-read--kinds reader) (unless saved (nreverse kinds))
          (romacs-link-read--create reader) nil)
    (romacs-link-read--step reader (unless (or saved literal (not (org-string-nw-p input))) romacs-link-types))
    (when empty (romacs-link-read--warm reader))))

(defun romacs-link-read--matches (reader input)
  "Serve one snapshot for INPUT until READER refreshes it."
  (let ((literal (romacs-link-read--literal-p input (romacs-link-read--types reader)
                                              (romacs-link-read--directory reader))))
    (unless (equal input (romacs-link-read--input reader))
      (let ((ready nil))
        (unwind-protect
            (progn (romacs-link-read--start reader input literal) (setq ready t))
          (unless ready (setf (romacs-link-read--input reader) nil)))))
    (let* ((rows (romacs-link-read--rows reader)) (pending (romacs-link-read--next reader))
           (kinds (unless pending (romacs-link-read--kinds reader)))
           (kind (assoc-string input kinds t))
           (thing (and (consp (nth 3 (car rows))) (not (functionp (nth 3 (car rows))))))
           (first (or kind (and thing (car rows)) (car kinds))))
      (setq-local romacs-complete-loading (and pending t)
                  romacs-complete-preselect (if (or literal (not first)) 'prompt 'first)
                  minibuffer-default (car first))
      (when (and pending (not (romacs-link-read--timer reader))) (romacs-link-read--later reader))
      (dolist (row rows)
        (when (or (and (nth 5 row) (not (equal (car row) (cdr (nth 3 row)))))
                  (functionp (nth 3 row)))
          (puthash (car row) row (romacs-link-read--labels reader))))
      (mapcar #'car rows))))

(defun romacs-link-read--validate (reader choice)
  "Check CHOICE while READER can still keep the user in the list."
  (let* ((row (assoc choice (romacs-link-read--rows reader)))
         (accept (nth 5 row)))
    (cond
     (accept
      (condition-case err
          (setf (romacs-link-read--accepted reader)
                (or (funcall accept (car (nth 3 row))) (user-error "%s is gone" choice)))
        (error
         (delete-minibuffer-contents)
         (insert (romacs-link-read--input reader))
         (romacs-link-read--cancel reader)
         (push (car (nth 3 row)) (gethash 'gone (romacs-link-read--cache reader)))
         (remhash choice (romacs-link-read--labels reader))
         (setf (romacs-link-read--input reader) nil)
         (romacs-complete-refresh (current-buffer))
         (user-error "%s" (error-message-string err)))))
     ((and (not row) (romacs-link-read--next reader)) (user-error "Still searching…"))
     (t t))))

(defun romacs-link-read--target (input rows types)
  "Resolve INPUT from ROWS, a colon prefix in TYPES, or a literal link."
  (let* ((target (nth 3 (assoc input rows)))
         (type (or target (and (string-suffix-p ":" input) (car (member (substring input 0 -1) types))))))
    (cond
     ((functionp target) (funcall target))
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
  (let* ((types (romacs-link-read--prefixes))
         (base (romacs-link-read--static types))
         (reader (make-romacs-link-read--reader :types types :directory default-directory :base base :rows base))
         (org-link--history (append (mapcar #'car org-stored-links) org-link--insert-history))
         (matches (lambda (input _table _pred _point) (romacs-link-read--matches reader input)))
         (minibuffer-local-must-match-map
          (make-composed-keymap (define-keymap "SPC" #'self-insert-command "?" #'self-insert-command)
                                minibuffer-local-must-match-map))
         (choice
          (unwind-protect
              (minibuffer-with-setup-hook
                  (lambda ()
                    (setq-local completion-styles-alist (cons (list 'romacs-link #'ignore matches) completion-styles-alist)
                                completion-styles '(romacs-link)))
                (org-completing-read "Insert link: " (romacs-link-read--table reader)
                                     nil (lambda (text) (romacs-link-read--validate reader text))
                                     nil 'org-link--history (and org-stored-links (caar base))))
            (romacs-link-read--cancel reader))))
    (unless (org-string-nw-p choice) (user-error "No link selected"))
    (let ((answer (or (romacs-link-read--accepted reader)
                      (romacs-link-read--target choice (romacs-link-read--rows reader) types))))
      (unless (org-string-nw-p (car answer)) (user-error "No link selected"))
      answer)))

(provide 'romacs-link-read)
;;; romacs-link-read.el ends here
