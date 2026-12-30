;;; library-ui-pick.el --- Choose a citation from the Library  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; A private Library screen in a drawer.  The search owns input as usual,
;; but motion and RET act on the list, even before its idle update runs.

;;; Code:

(require 'library-ui)
(require 'romacs-popup)

(defvar-local library-ui-pick--window nil "The Library window this minibuffer reads for.")
(defvar-local library-ui-pick--choice nil "In the drawer, (ID . WHOLE) when accepted.")

(defvar-local library-ui-pick--gap nil "Room for the input when its field has scrolled away.")

(defun library-ui-pick--scroll ()
  "Keep the selected row below the floating input, also after a redraw."
  (when-let* (((display-graphic-p)) (window (get-buffer-window (current-buffer) t))
              (head (car library-ui--headed)))
    (with-selected-window window
      (let* ((height (window-default-line-height))
             ;; The field is a single unspaced line with two pads on each side.
             (field (+ (* 4 (romacs-ui-space 'l)) (let ((line-spacing nil)) (default-line-height))))
             (rows (max 1 (floor (- (window-body-height nil t) field) (1+ height))))
             (top (min (pos-bol (if (> rows 1) 0 1))
                       (max (window-start) (save-excursion (forward-line (- 1 rows)) (point))))))
        (if (or (not (romacs-list-row)) (<= top (+ (point-min) head)))
            (progn (when library-ui-pick--gap (delete-overlay library-ui-pick--gap))
                   (set-window-start window (point-min) t)
                   (set-window-vscroll window 0 t))
          ;; Only whole lines fit in the overlay.  Scroll off their excess.
          (let ((lines (ceiling field height)))
            (unless library-ui-pick--gap (setq library-ui-pick--gap (make-overlay top top)))
            (move-overlay library-ui-pick--gap top top)
            (overlay-put library-ui-pick--gap 'before-string (make-string lines ?\n))
            (set-window-start window top t)
            (set-window-vscroll window (- (* lines height) field) t)))))))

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

(defun library-ui-pick--active-p (window)
  "Whether WINDOW still shows a picker."
  (and (window-live-p window) (buffer-local-value 'library-ui-picking (window-buffer window))))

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
  (when library-ui-picking
    (when-let* ((active (active-minibuffer-window))
                ((eq (selected-window) (buffer-local-value 'library-ui-pick--window (window-buffer active)))))
      (select-window active)))
  (let ((window library-ui-pick--window))
    (unless (and (minibufferp) (library-ui-pick--active-p window))
      (user-error "No active Library picker"))
    (let ((text (minibuffer-contents-no-properties)) (at (- (point) (minibuffer-prompt-end))))
      (when (with-selected-window window
              (unless (equal text (library-ui--screen-text library-ui--now))
                (library-ui--typed text at))
              (if step (progn (romacs-list-next step) (romacs-list-highlight) (force-mode-line-update) nil)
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
  "Link to the selected item."
  (interactive nil minibuffer-mode)
  (library-ui-pick--act nil))

(defun library-ui-pick-cancel ()
  "Cancel the picker."
  (interactive nil minibuffer-mode)
  (abort-minibuffers))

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
  "TAB" #'library-ui-pick-complete "<escape>" #'library-ui-pick-cancel)

(defun library-ui-pick--keys ()
  "Insertion and navigation keys of the active search."
  (let* ((window library-ui-pick--window)
         (item (and (library-ui-pick--active-p window)
                    (with-current-buffer (window-buffer window)
                      (unless (romacs-list-pending-p window) (library-ui--item-in window)))))
         (place (and item (library-place-text item))))
    `(,@(when item '((library-ui-pick-accept . "insert")))
      (library-ui-pick-cancel . "cancel")
      ((library-ui-pick-next library-ui-pick-previous) . "move")
      (library-ui-pick-complete . "complete")
      ,@(when place `((library-ui-pick-place . ,(concat "insert at " place)))))))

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
                       completion-category-overrides '((library-query (styles)))
                       romacs-complete-position (lambda () (setq box (or (library-ui-pick--field window) box))))
           (use-local-map (make-composed-keymap library-ui-pick--map (current-local-map)))))
      (library-ui-search-read
       "" (lambda (text at)
            (when (buffer-live-p screen) (with-current-buffer screen (library-ui--typed text at))))
       (lambda () "Search the Library") #'library-ui-pick--keys))
    (or library-ui-pick--choice (signal 'quit nil))))

(defun library-ui-pick--none ()
  "Name the failed search and show how to clear the field."
  (let* ((text (string-trim (library-ui--screen-text library-ui--now)))
         (clear (when-let* ((active (active-minibuffer-window)))
                  (with-current-buffer (window-buffer active)
                    (romacs-key-hints '((kill-whole-line . "clear")) 'library-ui-muted))))
         (room (max 10 (- (library-ui-width) 8 (string-width (or clear ""))))))
    (concat "   " (library-ui--muted
                   (if (string-empty-p text) "The Library is empty."
                     (romacs-truncate (format "No matches for “%s”" text) room)))
            (and clear (not (string-empty-p text)) (concat "   " clear)))))

(defun library-ui-pick--show ()
  "Show the results and read a choice in the selected window."
  (setq-local library-ui-picking t romacs-list-empty-function #'library-ui-pick--none
              desktop-save-buffer nil mode-line-format nil)
  (use-local-map (define-keymap "<down-mouse-1>" #'library-ui-pick-click "<mouse-1>" #'library-ui-pick-click
                                "RET" #'library-ui-pick-accept "M-RET" #'library-ui-pick-place))
  (add-hook 'romacs-list-highlight-hook #'library-ui-pick--scroll 90 t)
  (library-ui--look-first)
  (library-ui--show t)
  (library-ui-pick--read))

(defun library-ui-pick--drawer (screen)
  "Show SCREEN beside the note and return its window."
  (romacs-popup-style-bands screen)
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
