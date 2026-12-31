;;; library-ui-pick.el --- Choose a citation from the Library  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; The Library owns the search and its item ids.  The completion panel
;; handles the list, keyboard, mouse and preview.

;;; Code:

(require 'library-ui-search)
(require 'library-ui-preview)
(require 'library-ui-results)
(require 'romacs-complete)

(defvar-local library-ui-pick--items nil "Displayed names and their items.")
(defvar-local library-ui-pick--by-name nil "Items by unique title for drawing and accepting.")
(defvar-local library-ui-pick--words nil "Folded words to mark in the titles.")
(defvar-local library-ui-pick--next nil "Source and anchor of the next page.")
(defvar-local library-ui-pick--query nil "Search that supplied these rows.")
(defvar-local library-ui-pick--timer nil)

(defun library-ui-pick--page ()
  "Read one stretch of the results."
  (pcase-let* ((`(,source . ,anchor) library-ui-pick--next)
               (page (romacs-rows-ask source nil anchor 64 #'ignore))
               (last (and (plist-get page :more) (plist-get page :last))))
    (setq library-ui-pick--next (and last (cons source (cons 'after (cons nil last)))))
    (mapcar #'library-row-item (plist-get page :rows))))

(defun library-ui-pick--append (items)
  "Keep titles unique even when ITEMS share a name."
  (let (added)
    (dolist (item items)
      (let ((title (plist-get item :title)))
        (when (gethash title library-ui-pick--by-name)
          (setq title (concat title " — " (plist-get item :path))))
        (when (gethash title library-ui-pick--by-name)
          (setq title (format "%s (%s)" title (plist-get item :id))))
        (puthash title item library-ui-pick--by-name)
        (push (cons title item) added)))
    (setq library-ui-pick--items (append library-ui-pick--items (nreverse added)))))

(defun library-ui-pick--resume (buffer next)
  "Continue the same search in BUFFER from NEXT."
  (when (and (buffer-live-p buffer) (eq next (buffer-local-value 'library-ui-pick--next buffer)))
    (with-current-buffer buffer
      (setq library-ui-pick--timer nil)
      (when (and (eq (active-minibuffer-window) (get-buffer-window buffer t))
                 (equal library-ui-pick--query (minibuffer-contents-no-properties)))
        (library-ui-pick--append (library-ui-pick--page))
        (romacs-complete-refresh buffer)))))

(defun library-ui-pick--matches (text _table _pred _point)
  "Find TEXT across the catalog, starting with unfinished items on empty input."
  (unless (equal text library-ui-pick--query)
    (library-ui-pick--cancel)
    (let* ((recent (and (string-blank-p text) (library-continue 50)))
           (query (unless recent (library-query text)))
           (words (seq-remove #'string-empty-p (plist-get query :words))))
      (setq library-ui-pick--query text library-ui-pick--items nil
            library-ui-pick--by-name (make-hash-table :test #'equal)
            library-ui-pick--words (and words (regexp-opt words))
            library-ui-pick--next (unless recent (cons (library-rows query) 'first)))
      (library-ui-pick--append (or recent (library-ui-pick--page)))))
  (setq-local romacs-complete-loading (and library-ui-pick--next t))
  (unless library-ui-pick--items (library-ui-pick--more))
  (mapcar #'car library-ui-pick--items))

(defun library-ui-pick--cancel ()
  (when library-ui-pick--timer (cancel-timer library-ui-pick--timer))
  (setq library-ui-pick--timer nil library-ui-pick--next nil))

(defun library-ui-pick--more ()
  (when (and library-ui-pick--next (not library-ui-pick--timer))
    (setq library-ui-pick--timer
          (run-at-time 0.02 nil #'library-ui-pick--resume (current-buffer) library-ui-pick--next))))

(defun library-ui-pick--affixes (names)
  (when (and library-ui-pick--next (member (caar (last library-ui-pick--items)) names))
    (library-ui-pick--more))
  (mapcar
   (lambda (name)
     (let* ((item (gethash name library-ui-pick--by-name))
            (type (plist-get item :type))
            (icon (library-ui--icon type))
            (note (delq nil (list (library-type-get type :label) (plist-get item :year)
                                  (library-place-text item)))))
       (list (library-ui-results--matches name library-ui-pick--words)
             (romacs-icons-cell icon 'completion)
             (propertize (mapconcat (lambda (v) (format "%s" v)) note " · ") 'face 'romacs-complete-note))))
   names))

(defun library-ui-pick--snapshot (item width lines deliver)
  "Use the same item information as the Library view."
  (let* ((path (plist-get item :path))
         (author (and path (nth 2 (library-scan-parsed path (plist-get item :type)))))
         (note (alist-get 'annotation (plist-get item :place)))
         (text (string-join (append (library-ui-preview-lines item width nil)
                                    (and author (list (romacs-truncate author width)))
                                    (and (stringp note) (list "" (romacs-complete-preview-prose note width))))
                            "\n"))
         (cover (and path (file-name-absolute-p path) (image-supported-file-p path)
                     (romacs-complete-preview-image path (romacs-chrome-root-frame) width (max 1 (- lines 5))))))
    (funcall deliver (if cover (concat (propertize " " 'display cover) "\n" text) text))))

(defun library-ui-pick-preview-link (path width lines deliver)
  "Provide a snapshot of the Library link PATH."
  (if-let* ((id (library-link-id path)) (item (library-item id)))
      (library-ui-pick--snapshot item width lines deliver)
    (funcall deliver nil)))

(defun library-ui-pick--preview (name width lines deliver)
  (if-let* ((item (gethash name library-ui-pick--by-name)))
      (library-ui-pick--snapshot item width lines deliver)
    (funcall deliver nil)))

(setf (alist-get 'library-item romacs-complete-preview-functions) #'library-ui-pick--preview)

(defun library-ui-pick--table (text pred action)
  (if (eq action 'metadata)
      '(metadata (category . library-item) (display-sort-function . identity)
                 (affixation-function . library-ui-pick--affixes))
    (complete-with-action action library-ui-pick--items text pred)))

(defvar-local library-ui-pick--cycle nil "Start of the word and remaining replacements, original last.")

(defun library-ui-pick-complete ()
  "Complete this search word in place.  Repeat to cycle back to the original."
  (interactive nil minibuffer-mode)
  (unless (eq last-command this-command) (setq library-ui-pick--cycle nil))
  (unless library-ui-pick--cycle
    (pcase (library-ui-search-words t)
      (`(,start ,end ,(and words (pred consp)))
       (let ((beg (+ (minibuffer-prompt-end) start)) (to (+ (minibuffer-prompt-end) end)))
         (setq library-ui-pick--cycle
               (cons beg (append (mapcar #'car words) (list (buffer-substring-no-properties beg to)))))
         (goto-char to)))))
  (if (not library-ui-pick--cycle) (message "Nothing to complete")
    (delete-region (car library-ui-pick--cycle) (point))
    (insert (pop (cdr library-ui-pick--cycle)))
    (unless (cdr library-ui-pick--cycle) (setq library-ui-pick--cycle nil))))

(defun library-ui-pick-place ()
  "Link to the saved place, or the whole item if there is none."
  (interactive nil minibuffer-mode)
  (library-ui-pick-accept t))

(defun library-ui-pick-accept (&optional place)
  "Choose the current item, with PLACE if requested."
  (interactive nil minibuffer-mode)
  (let* ((name (romacs-complete-choice))
         (item (gethash name library-ui-pick--by-name)))
    (cond
     ((not item) (message (if library-ui-pick--next "Still searching…" "No item selected")))
     ((not (library-item (plist-get item :id)))
      (setq library-ui-pick--query nil)
      (romacs-complete-choice t)
      (message "%s is no longer in the Library" name))
     (t (throw 'library-ui-pick (cons (plist-get item :id) (not (and place (library-place-text item)))))))))

(defun library-ui-pick--setup ()
  (setq-local completion-styles-alist
              (cons '(library-item ignore library-ui-pick--matches) completion-styles-alist)
              completion-styles '(library-item) romacs-complete-preselect 'first)
  (use-local-map
   (make-composed-keymap
    (define-keymap "RET" #'library-ui-pick-accept "C-j" #'library-ui-pick-accept
                   "M-j" #'library-ui-pick-accept "M-RET" #'library-ui-pick-place
                   "TAB" #'library-ui-pick-complete "SPC" #'self-insert-command
                   "C-n" #'romacs-complete-next "<down>" #'romacs-complete-next
                   "C-p" #'romacs-complete-previous "<up>" #'romacs-complete-previous)
    (current-local-map)))
  (add-hook 'minibuffer-exit-hook #'library-ui-pick--cancel nil t)
  (unless romacs-complete-mode
    (add-hook 'pre-command-hook #'romacs-complete-choice nil t)))

(defun library-ui-pick (&optional initial)
  "Search from INITIAL and return (LINK . TITLE), or quit."
  (let ((answer (catch 'library-ui-pick
                  (minibuffer-with-setup-hook (:append #'library-ui-pick--setup)
                    (completing-read "Library: " #'library-ui-pick--table nil t initial
                                     'library-ui-search-history)))))
    (if (consp answer) (library-citation (car answer) (cdr answer))
      (signal 'quit nil))))

(provide 'library-ui-pick)
;;; library-ui-pick.el ends here
