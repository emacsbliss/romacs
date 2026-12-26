;;; romacs-mail-search-field.el --- The field over a list of threads  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Over the rows of each list of threads is a field with what the list is of,
;; its query and the filter that narrows it, where Mail's home has its own to
;; search with.  It is the head of the list (`romacs-list-rows-frame'): no row,
;; and nothing counts, pages, marks or selects it.  It scrolls off with the
;; rows; the header line then says what the list is of.
;;
;; A search or a filter is typed over the field, which keeps its text under
;; that.  What is typed stands where it will when it is taken: a filter after
;; the query it narrows (`romacs-mail-search-field-lead').

;;; Code:

(require 'romacs-key-hint)
(require 'romacs-list-rows)
(require 'romacs-mail-find)
(require 'romacs-mail-look)
(require 'romacs-page)
(require 'romacs-pane-header)
(require 'romacs-working)

(defun romacs-mail-search-field-lead (base)
  "What stands before a filter in this list's field: BASE, the query it narrows,
muted and cut to a third of the list."
  (propertize (concat (romacs-mail-truncate-width base (max 8 (/ (romacs-list-columns (current-buffer)) 3))) " / ")
              'face 'romacs-ui-muted))

(defun romacs-mail-search-field-draw (base filter count keymap)
  "Have the field over this list say BASE, its query, and FILTER, what that is
narrowed by, or nil, and COUNT, how many threads it has, where there is room for
it: at the right, as while it is typed in.  KEYMAP has what the mouse does
there."
  (let* ((line (concat (romacs-ui-field-mark) (and filter (romacs-mail-search-field-lead base)) (or filter base)))
         (left (- (romacs-page-field-columns romacs-mail-find-measure) (string-width line) (string-width count))))
    (romacs-list-rows-frame
     'head (propertize (romacs-page-field-over
                        (concat line (and (not (string-empty-p count)) (> left 3)
                                          (romacs-ui-field-at-right (propertize count 'face 'romacs-ui-muted) 0))
                                "\n")
                        romacs-mail-find-measure)
                       'keymap keymap 'pointer 'hand 'help-echo "Edit this search"))))

(defun romacs-mail-search-field-none ()
  "What a list without rows says, from its field's left edge on."
  (romacs-ui-block (propertize "No matching threads." 'face 'romacs-mail-muted)
                   :id 'none :pad (list (romacs-page-field-edge romacs-mail-find-measure) 0 0 0)))

(defun romacs-mail-search-field--named-p (base width)
  "Whether the name of this list's buffer has BASE and is whole beside a header
line of WIDTH columns: what is about it has 48% of these, its icons and the
mode's name among them (`embedded_name_budget' in pane_header/cut.rs)."
  (let ((name (buffer-name)))
    (and (string-search (concat ": " base "*") name)
         (<= (string-width name) romacs-pane-header-name-width)
         (<= (+ (string-width name) 7 2 (string-width mode-name)) (/ (* 48 width) 100)))))

(defun romacs-mail-search-field-header (base filter pending asked busy commands)
  "The header line of a list of BASE's threads: the keys of COMMANDS, first
things first, and, where its field is out of sight, what that says, less a BASE
that the buffer's name beside it has.  FILTER is
what narrows them, or nil, PENDING if it does not yet; the first command is
then to clear it.  ASKED says that threads are still to come, and
BUSY that the daemon works."
  (let* ((window (if (eq (window-buffer) (current-buffer)) (selected-window) (get-buffer-window)))
         (width (cond ((not window) (frame-width))
                      ;; Drawn as large as the list.
                      ((= 0 (romacs-ui-zoom)) (window-body-width window))
                      ((/ (window-body-width window t) (default-font-width)))))
         (base (if (romacs-mail-search-field--named-p base width) "" base))
         (clear (if filter (string-width (romacs-key-hints (take 1 commands) 'romacs-mail-muted width)) 0))
         (more (if asked (propertize " ..." 'face 'romacs-mail-count) "")) (mark (if busy (concat " " (romacs-working-mark 4)) ""))
         (lead (if (and window (romacs-list-rows-headed-p window)) (concat more mark)
                 (romacs-mail-find-search-lead (romacs-mail-icon 'search 'romacs-mail-section) base filter (and pending 'romacs-mail-count)
                                               more mark (max 0 (- width (if filter (+ clear 4) 4))))))
         (room (- width (string-width lead) 4))
         (hints (if (> room 6) (romacs-key-hints commands 'romacs-mail-muted room) "")))
    (romacs-mail-find-escape-header
     (cond ((string-empty-p hints) lead) ((string-blank-p lead) (concat " " hints))
           (t (concat lead (propertize " · " 'face 'romacs-mail-muted) hints))))))

(provide 'romacs-mail-search-field)
;;; romacs-mail-search-field.el ends here
