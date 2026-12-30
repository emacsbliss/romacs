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

(defvar-local library-ui-pick--gap nil "Room for the input when its field has scrolled away.")

(defun library-ui-pick--move (step)
  "Move STEP rows.  Keep the selection clear of the floating search input."
  (romacs-list-next step)
  (when (and (display-graphic-p) (romacs-list-row))
    (let* ((first (+ (point-min) (car library-ui--headed)))
           ;; The input, with its padding, occupies three lines.
           (rows (max 1 (- (floor (window-body-height nil t) (1+ (window-default-line-height))) 3)))
           ;; Leave a row above point so its selection box never includes the gap.
           (top (min (pos-bol (if (> rows 1) 0 1))
                     (max (window-start) (save-excursion (forward-line (- 1 rows)) (point))))))
      (if (<= top first)
          (progn (when library-ui-pick--gap (delete-overlay library-ui-pick--gap))
                 (set-window-start nil (point-min) t))
        (unless library-ui-pick--gap
          (setq library-ui-pick--gap (make-overlay top top))
          (overlay-put library-ui-pick--gap 'before-string "\n\n\n"))
        (move-overlay library-ui-pick--gap top top)
        (set-window-start nil top t))))
  (romacs-list-highlight)
  (force-mode-line-update))

(defun library-ui-pick--actions (item)
  "Insertion keys for ITEM, including its place when known."
  (when item
    (let ((place (library-place-text item)))
      `((library-ui-pick-accept . "insert")
        ,@(when place `((library-ui-pick-place . ,(concat "at " place))))))))

(defun library-ui-pick--suggest (start)
  "Offer suggestions for the word at START, or hide them for nil."
  (unless (eq start library-ui-search-suggest)
    (setq library-ui-search-suggest start)
    (romacs-complete-refresh (current-buffer))
    (when (window-live-p library-ui-pick--window)
      (with-current-buffer (window-buffer library-ui-pick--window) (force-mode-line-update)))))

(defun library-ui-pick--word ()
  "The span and suggestions for the current search word."
  (library-ui-search--ask (minibuffer-contents-no-properties) (- (point) (minibuffer-prompt-end))))

(defun library-ui-pick--leave-word ()
  "Stop suggesting once point leaves the word TAB was pressed on."
  (when (and library-ui-search-suggest (not (eq library-ui-search-suggest (car (library-ui-pick--word)))))
    (library-ui-pick--suggest nil)))

(defun library-ui-pick-suggest ()
  "Show word suggestions, or insert the current suggestion."
  (interactive nil minibuffer-mode)
  (if library-ui-search-suggest
      (progn (romacs-complete-insert) (library-ui-pick--suggest nil))
    (pcase (library-ui-pick--word)
      (`(,start ,_ ,(pred consp)) (library-ui-pick--suggest start) (romacs-complete-next))
      (_ (message "No completions here")))))

(defun library-ui-pick--choose (place)
  "Choose the result, with PLACE if requested.  Return nil to keep reading."
  (let* ((item (and (library-ui--screen-source library-ui--now) (library-ui-results-item)))
         (id (plist-get item :id)))
    (cond ((romacs-list-pending-p) (message "Still searching…") nil)
          ((not id) (message "No item selected") nil)
          ((not (library-item id))
           (library-ui--draw 'left)
           (message "“%s” is no longer in the Library" (plist-get item :title)) nil)
          (t (setq library-ui-pick--choice (cons id (not (and place (library-place-text item)))))))))

(defun library-ui-pick--act (step &optional place)
  "Move STEP rows or, for nil STEP, choose the row, at PLACE if requested."
  (when library-ui-pick-commands
    (when-let* ((active (active-minibuffer-window))
                ((eq (selected-window) (buffer-local-value 'library-ui-pick--window (window-buffer active)))))
      (select-window active)))
  (let ((window library-ui-pick--window))
    (unless (and (minibufferp) (window-live-p window)
                 (buffer-local-value 'library-ui-pick-commands (window-buffer window)))
      (user-error "No active Library picker"))
    (library-ui-pick--suggest nil)
    (let ((text (minibuffer-contents-no-properties)) (at (- (point) (minibuffer-prompt-end))))
      (when (with-selected-window window
              (unless (equal text (library-ui--screen-text library-ui--now))
                (library-ui--typed text at))
              (if step (progn (library-ui-pick--move step) nil)
                (library-ui-pick--choose place)))
        (exit-minibuffer)))))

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
  (if (and (minibufferp) library-ui-search-suggest (library-ui-search-words))
      (library-ui-pick-suggest)
    (library-ui-pick--act nil)))

(defun library-ui-pick-place ()
  "Link to the saved place, or the whole item if there is none."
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
  (let ((cancel '((abort-minibuffers . "cancel") (minibuffer-keyboard-quit . "cancel"))))
    (if (and library-ui-search-suggest (library-ui-search-words))
        `((library-ui-pick-accept . "complete word") ,@cancel
          ((romacs-complete-next romacs-complete-previous) . "words") (library-ui-pick-next . "results"))
      (let ((actions (when (window-live-p library-ui-pick--window)
                       (let ((window library-ui-pick--window))
                         (with-current-buffer (window-buffer window)
                           (unless (or library-ui--telling (romacs-list-pending-p window))
                             (library-ui-pick--actions (library-ui--item-in window))))))))
        `(,@(seq-take actions 1) ,@cancel ,@(cdr actions)
          ((library-ui-pick-next library-ui-pick-previous) . "move") (library-ui-pick-suggest . "words"))))))

(defun library-ui-pick--field (window)
  "The search field of WINDOW in root frame pixels."
  (when-let* ((box (romacs-ui-field-place window)))
    (let ((origin (frame-position (window-frame window))))
      (cons (+ (car origin) (car box)) (cons (+ (cdr origin) (cadr box)) (cddr box))))))

(defun library-ui-pick--read ()
  "Read in this screen's window.  Return (ID . WHOLE) or quit."
  (let ((window (selected-window)) (screen (current-buffer)) box)
    (minibuffer-with-setup-hook
        (:append
         (lambda ()
           (setq-local library-ui-pick--window window
                       library-ui-search-suggest nil
                       romacs-complete-position (lambda () (setq box (or (library-ui-pick--field window) box))))
           (add-hook 'post-command-hook #'library-ui-pick--leave-word -50 t)
           (use-local-map (make-composed-keymap library-ui-pick--map (current-local-map)))))
      (library-ui-search-read
       "" (lambda (text at)
            (when (buffer-live-p screen) (with-current-buffer screen (library-ui--typed text at))))
       (lambda () "Search the Library") #'library-ui-pick--keys))
    (or library-ui-pick--choice (signal 'quit nil))))

(defun library-ui-pick--show ()
  "Show the results and read a choice in the selected window."
  (setq-local library-ui-pick-commands #'library-ui-pick--actions
              desktop-save-buffer nil mode-line-format nil)
  (use-local-map (define-keymap "<down-mouse-1>" #'library-ui-pick-click "<mouse-1>" #'library-ui-pick-click
                                "RET" #'library-ui-pick-accept "M-RET" #'library-ui-pick-place))
  (add-hook 'romacs-list-rows-after-install-functions
            (lambda (_stamp) (when library-ui-pick--gap (delete-overlay library-ui-pick--gap))) nil t)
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
