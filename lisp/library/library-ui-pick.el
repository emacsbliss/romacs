;;; library-ui-pick.el --- Choose a citation from the Library  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; A private Library screen in a drawer.  The search owns input as usual,
;; but motion and RET act on the list, even before its idle update runs.

;;; Code:

(require 'library-ui)
(require 'romacs-popup)
(require 'romacs-complete)

(defvar-local library-ui-pick--window nil "The Library window this minibuffer reads for.")
(defvar-local library-ui-pick--choice nil "In the drawer, (ID . WHOLE) when accepted.")

(defconst library-ui-pick--actions
  '((library-ui-pick-accept . "insert") (library-ui-pick-place . "saved place"))
  "What can be done with a selected item.")

(defun library-ui-pick--suggest (show)
  "SHOW or hide the search's word suggestions."
  (unless (eq show library-ui-search-suggest)
    (setq library-ui-search-suggest show)
    (romacs-complete-refresh (current-buffer))))

(defun library-ui-pick-suggest ()
  "Show word suggestions, or insert the current suggestion."
  (interactive nil minibuffer-mode)
  (if library-ui-search-suggest
      (progn (romacs-complete-insert) (library-ui-pick--suggest nil))
    (if (library-ui-search-words)
        (progn (library-ui-pick--suggest t) (romacs-complete-next))
      (message "No completions here"))))

(defun library-ui-pick--act (step &optional place)
  "Move STEP rows or, for nil STEP, choose the row, at PLACE if requested."
  (let ((window library-ui-pick--window)
        (text (minibuffer-contents-no-properties))
        (at (- (point) (minibuffer-prompt-end))))
    (unless (and (window-live-p window) (buffer-local-value 'library-ui-pick-commands (window-buffer window)))
      (abort-recursive-edit))
    (library-ui-pick--suggest nil)
    (when (with-selected-window window
            (unless (equal text (library-ui--screen-text library-ui--now))
              (library-ui--typed text at))
            (cond (step (romacs-list-next step) (romacs-list-highlight) nil)
                  ((and (library-ui--screen-source library-ui--now) (library-ui-results-item))
                   (setq library-ui-pick--choice (cons (library-ui--id) (not place))))
                  (t (message "No item selected") nil)))
      (exit-minibuffer))))

(defun library-ui-pick-next ()
  "Select the next result."
  (interactive nil minibuffer-mode)
  (library-ui-pick--act 1))

(defun library-ui-pick-previous ()
  "Select the previous result."
  (interactive nil minibuffer-mode)
  (library-ui-pick--act -1))

(defun library-ui-pick-accept ()
  "Link to the selected item, or accept a word while completing."
  (interactive nil minibuffer-mode)
  (if (and library-ui-search-suggest (library-ui-search-words))
      (library-ui-pick-suggest)
    (library-ui-pick--act nil)))

(defun library-ui-pick-place ()
  "Link to where the selected item was left."
  (interactive nil minibuffer-mode)
  (library-ui-pick--act nil t))

(defun library-ui-pick-click (event)
  "Select on press, then choose on release over the same result in EVENT."
  (interactive "e" library-ui-mode)
  (let* ((start (event-start event)) (window (posn-window start)) (pos (posn-point start)))
    (when-let* ((active (active-minibuffer-window)) ((integerp pos))
                ((eq (buffer-local-value 'library-ui-pick--window (window-buffer active)) window))
                (text (with-current-buffer (window-buffer active) (minibuffer-contents-no-properties))))
      (select-window active)
      (when (with-selected-window window
              (let ((id (save-excursion (goto-char pos) (plist-get (library-ui-results-item) :id)))
                    (shown (list (library-ui--screen-source library-ui--now))))
                (when (and id (equal text (library-ui--screen-text library-ui--now)))
                  (if (eq (car event) 'down-mouse-1)
                      (progn (goto-char pos) (romacs-list-highlight) (romacs-gesture-hold event id shown) nil)
                    (romacs-gesture-choose-p event id (plist-get (library-ui-results-item) :id) shown)))))
        (library-ui-pick--act nil)))))

(defvar-keymap library-ui-pick--map
  "C-n" #'library-ui-pick-next "<down>" #'library-ui-pick-next
  "C-p" #'library-ui-pick-previous "<up>" #'library-ui-pick-previous
  "RET" #'library-ui-pick-accept "M-RET" #'library-ui-pick-place "M-j" #'library-ui-pick-accept
  "TAB" #'library-ui-pick-suggest
  "M-n" #'romacs-complete-next "M-p" #'romacs-complete-previous)

(defun library-ui-pick--keys ()
  "The keys of the active search."
  (if (and library-ui-search-suggest (library-ui-search-words))
      '((library-ui-pick-accept . "complete word") (romacs-complete-next . "next")
        (romacs-complete-previous . "previous") (library-ui-pick-next . "results"))
    `(,@library-ui-pick--actions
      (library-ui-pick-suggest . "words") (library-ui-pick-next . "next")
      (library-ui-pick-previous . "previous") (abort-minibuffers . "cancel")
      (minibuffer-keyboard-quit . "cancel"))))

(defun library-ui-pick--field (window)
  "The search field of WINDOW in root frame pixels."
  (when-let* ((box (romacs-ui-field-place window)))
    (let ((origin (frame-position (window-frame window))))
      (cons (+ (car origin) (car box)) (cons (+ (cdr origin) (cadr box)) (cddr box))))))

(defun library-ui-pick--read ()
  "Read in this screen's window.  Return (ID . WHOLE) or quit."
  (let ((window (selected-window)) (screen (current-buffer)))
    (minibuffer-with-setup-hook
        (:append
         (lambda ()
           (setq-local library-ui-pick--window window
                       library-ui-search-suggest nil
                       romacs-complete-position (lambda () (library-ui-pick--field window)))
           (use-local-map (make-composed-keymap library-ui-pick--map (current-local-map)))))
      (library-ui-search-read
       "" (lambda (text at)
            (when (buffer-live-p screen) (with-current-buffer screen (library-ui--typed text at))))
       (lambda () "Search the Library") #'library-ui-pick--keys))
    (or library-ui-pick--choice (signal 'quit nil))))

(defun library-ui-pick--show ()
  "Show the results and read a choice in the selected window."
  (setq-local library-ui-pick-commands library-ui-pick--actions
              desktop-save-buffer nil mode-line-format nil)
  (use-local-map (define-keymap "<down-mouse-1>" #'library-ui-pick-click "<mouse-1>" #'library-ui-pick-click
                                "RET" #'library-ui-pick-accept "M-RET" #'library-ui-pick-place))
  (library-ui--look-first)
  (library-ui--show t)
  (library-ui-pick--read))

(defun library-ui-pick--drawer (screen)
  "Show SCREEN beside the note and return its window."
  (let ((width (frame-width (romacs-chrome-root-frame))))
    (frame-root-window
     (romacs-popup-show 'drawer screen :anchor 'right :columns (max 72 (min 112 (floor (* 0.6 width))))))))

(defun library-ui-pick ()
  "Search a temporary Library screen and return (LINK . TITLE), or quit."
  (let ((screen (generate-new-buffer " *Pick from Library*")))
    (unwind-protect
        (progn
          (with-current-buffer screen (library-ui-mode))
          (pcase-let ((`(,id . ,whole)
                       (if (display-graphic-p)
                           (with-selected-window (library-ui-pick--drawer screen) (library-ui-pick--show))
                         (save-window-excursion (switch-to-buffer screen) (library-ui-pick--show)))))
            (library-citation id whole)))
      (when (buffer-live-p screen)
        (when (display-graphic-p) (romacs-popup-hide screen))
        (kill-buffer screen)))))

(provide 'library-ui-pick)
;;; library-ui-pick.el ends here
