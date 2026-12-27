;;; library-ui-home.el --- The first view of the Library screen  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Home: the types there are, what was read last, the most used tags, the
;; sources and Romacs's own manuals.  `library-ui-home-read' asks the Library
;; for what it shows, and `library-ui-home-page' says that as a page
;; (romacs-page.el).
;;
;; What names an item is what opens it: (search), (type . TYPE), nil for all,
;; (card . ID), (tag . NAME), (source . NAME), (manual . TITLE), or (tags) and
;; (sources) for those there is no place for.

;;; Code:

(require 'library)
(require 'library-ui-look)
(require 'library-ui-search)
(require 'romacs-key-hint)
(require 'romacs-manual)
(require 'romacs-page)

(defcustom library-ui-continue-limit 3
  "How many items opened last Home shows."
  :type 'natnum
  :group 'library-ui)

(defconst library-ui-home-spacing 0.2 "What a row of Home has more than its text, in rows (`line-spacing').")

(defconst library-ui-home--tags 400 "The most tags Home reads: more than a window shows.")
(defvar library-ui-home--manuals nil "Romacs's own manual, `romacs-manual-contents'', once read.")

;;;; What it shows

(defun library-ui-home-read ()
  "What Home shows of the Library now, a plist."
  (cl-flet ((named (counts) (seq-filter #'car counts)))
    (let ((types (library-count-by 'type)))
      (list :total (apply #'+ (mapcar #'cdr types)) :types (named types)
            :sources (named (library-count-by 'source))
            :tags (named (library-count-by 'tag nil library-ui-home--tags))
            :tag-count (library-count-values 'tag)
            :items (library-continue library-ui-continue-limit)
            :manuals (with-memoization library-ui-home--manuals (romacs-manual-contents))))))

(defun library-ui-home--as-shown (counts key items)
  "COUNTS, (NAME . COUNT) each, those that ITEMS has in the section KEY first,
in their order there."
  (let ((shown (cl-loop for (section (_ . name)) in items when (and name (eq section key)) collect name)))
    (append (delq nil (mapcar (lambda (name) (assoc name counts)) shown))
            (seq-remove (lambda (counted) (member (car counted) shown)) counts))))

(defun library-ui-home-as-shown (facts items)
  "FACTS with the names in the order of ITEMS, `romacs-page-items''s of Home.
A new one comes after them: nothing moves as a count changes."
  (cl-loop for (fact key) in '((:types types) (:tags tags) (:sources sources))
           do (setq facts (plist-put facts fact (library-ui-home--as-shown (plist-get facts fact) key items)))
           finally return facts))

;;;; What is on it

(defun library-ui-home--type (counted)
  "The chip of COUNTED, a type and how many items have it."
  (pcase-let* ((`(,type . ,count) counted) (name (library-type-get type :plural)))
    (romacs-page-item (cons 'type type) name :icon (library-ui--icon type) :note (romacs-grouped count)
                      :help (format "Show the %s" (downcase name)))))

(defun library-ui-home--card (item)
  "The card of ITEM: where it was left, and when."
  (let ((left (delq nil (list (library-ui--place-text item) (library-ui--ago (plist-get item :opened))))))
    (romacs-page-item (cons 'card (plist-get item :id)) (plist-get item :title)
                      :icon (library-ui--icon (plist-get item :type) 'romacs-ui-accent)
                      :note (and left (string-join left " · ")) :progress (library-ui--progress item)
                      :help (format "Open %s" (plist-get item :title)))))

(defun library-ui-home--link (field help)
  "A function that makes (NAME . COUNT) the link (FIELD . NAME), its help what
`format' makes of HELP and NAME."
  (pcase-lambda (`(,name . ,count))
    (romacs-page-item (cons field name) name :note (and count (romacs-grouped count)) :help (format help name))))

(defun library-ui-home--first (names count most)
  "Those of NAMES to show of COUNT, MOST places being there for them: the last
is to say how many more there are."
  (take (if (> count most) (1- most) most) names))

(defun library-ui-home--named (key title field names count most help)
  "The section KEY, called TITLE, of links to NAMES, (NAME . COUNT) each, in MOST
places of the COUNT there are, or nil without any.  FIELD and HELP are
`library-ui-home--link''s."
  (when names
    (romacs-page-section key title 'links (mapcar (library-ui-home--link field help) (library-ui-home--first names count most))
                         :note (romacs-grouped count) :count count :more (list key))))

(defun library-ui-home--sources (facts)
  "The sources in FACTS, or none when they are called as its types are."
  (let ((names (cl-loop for (type . _) in (plist-get facts :types)
                        nconc (list (library-type-get type :label) (library-type-get type :plural))))
        (sources (plist-get facts :sources)))
    (unless (seq-every-p (pcase-lambda (`(,name . ,_)) (member-ignore-case name names)) sources) sources)))

(defun library-ui-home--empty ()
  "The section of a Library with nothing in it, or nothing yet: what to do."
  (pcase-let ((`(,head . ,text)
               (if (library-refreshing-p)
                   '("Looking at your folders" . "Items appear here once your folders are read.")
                 (cons "Your library is empty"
                       (concat "Add a folder to " (propertize "library-sources" 'face 'bold)
                               " and press \\[library-ui-refresh] to scan,"
                               " or press \\[library-ui-add] to add an item.")))))
    (romacs-page-section 'empty head 'rows
                         (list (romacs-page-item '(empty) (romacs-key-hint text 'library-ui-muted)
                                                 :icon (library-ui--icon 'library) :action nil)))))

(defun library-ui-home--example (facts)
  "A search to type, of a type and a short tag that FACTS has."
  (let ((type (caar (plist-get facts :types)))
        (tag (seq-find (lambda (tag) (<= (string-width tag) library-ui--short-tag)) (mapcar #'car (plist-get facts :tags)))))
    (mapconcat #'library-ui-search-field
               (delq nil (list (and type (library-query-term "type" (symbol-name type)))
                               (and tag (library-query-term "tag" tag)) "…"))
               " ")))

(defun library-ui-home-page (facts)
  "The sections of Home, of FACTS, `library-ui-home-read''s."
  (pcase-let (((map :total :types :items :tags :tag-count :manuals) facts) (sources (library-ui-home--sources facts)))
    (list
     (and (> total 0)
          (romacs-page-section 'search nil 'field
                               (list (romacs-page-item '(search) (library-ui-home--example facts) :help "Search the Library"
                                                       :note (and (library-refreshing-p) "looking at your folders…")))))
     (if (= total 0) (library-ui-home--empty)
       (romacs-page-section 'types nil 'chips
                            (cons (romacs-page-item '(type) "All" :note (romacs-grouped total) :tone 'accent :help "Show all items")
                                  (mapcar #'library-ui-home--type types))))
     (and items (romacs-page-section 'continue "Continue" 'cards (mapcar #'library-ui-home--card items)
                                     :note (number-to-string (length items))))
     (library-ui-home--named 'tags "Subjects" 'tag tags tag-count 40 "Show what is tagged %s")
     (library-ui-home--named 'sources "Sources" 'source sources (length sources) 20 "Show what is in %s")
     (and manuals (romacs-page-section 'manuals "Romacs manuals" 'links
                                       (mapcar (library-ui-home--link 'manual "Read %s") (mapcar #'list (mapcar #'car manuals)))
                                       :note (number-to-string (length manuals)))))))

;;;; Where its windows are

(defun library-ui-home-start ()
  "Show Home from its top in each window, the first card selected or, without
one, the first item there is."
  (romacs-page-first)
  (when-let* ((card (seq-find (lambda (item) (eq (car item) 'continue)) (romacs-page-items)))) (romacs-page-goto 'continue (cadr card)))
  (dolist (window (get-buffer-window-list nil nil t))
    (set-window-point window (point))
    (romacs-page-from-top window)))

(defun library-ui-home-places ()
  "Where each window showing Home is: ((WINDOW . VIEW) ...), `romacs-page-view''s,
or `hidden' if none does.
VIEW is nil at the first of an empty Library's manuals: point was put there, and
goes elsewhere once there are items.  So is all of it where that is hidden."
  (let ((put (and (text-property-any (point-min) (point-max) 'romacs-page-section 'empty)
                  (seq-find (lambda (item) (eq (car item) 'manuals)) (romacs-page-items)))))
    (cl-flet ((put-p (window) (and put (equal (romacs-page-selected-name window) (take 2 put)))))
      (if-let* ((windows (get-buffer-window-list nil nil t)))
          (mapcar (lambda (window) (cons window (unless (put-p window) (romacs-page-view window)))) windows)
        (unless (put-p nil) 'hidden)))))

(defun library-ui-home-places-now (places)
  "PLACES, of when Home was left, for the windows it has now: a new one is where
the one it was left from was.  Those whose item is gone have none."
  (cl-loop for window in (get-buffer-window-list nil nil t)
           for view = (cdr (or (assq window places) (car places)))
           when (romacs-page-view-there-p view) collect (cons window view)))

(defun library-ui-home-go-back (places)
  "Put the windows of PLACES, `library-ui-home-places'', back."
  (pcase-dolist (`(,window . ,view) places)
    (when (and view (window-live-p window) (eq (window-buffer window) (current-buffer)))
      (romacs-page-view-back window view)
      (when (eq window (selected-window)) (goto-char (window-point window))))))

(provide 'library-ui-home)
;;; library-ui-home.el ends here
