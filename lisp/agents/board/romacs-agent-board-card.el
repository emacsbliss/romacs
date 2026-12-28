;;; romacs-agent-board-card.el --- More of the board's thread at point  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A card beside the board's drawer says more of the thread at point than
;; its two lines have room for: what it is after, its call, its workers
;; and theirs, what it waits on, asks or came to.  It takes neither focus
;; nor keys, and authorises nothing: the row alone is acted on.  It opens
;; once point rests on a thread and then follows it in place, asked again
;; every second while it shows.  Without room beside the drawer there is none.

;;; Code:
(require 'cl-lib)
(require 'subr-x)
(require 'romacs-agent-board-now)
(require 'romacs-agent-board-row)
(require 'romacs-agent-board-view)
(require 'romacs-floater)
(require 'romacs-list)
(require 'romacs-markdown)
(require 'romacs-popup)
(require 'romacs-quantity)
(require 'romacs-truncate)

(defcustom romacs-agent-board-card t
  "Whether a card beside the agent board says more of the thread at point.
It shows beside the floating drawer alone, where the frame has room."
  :type 'boolean
  :group 'romacs-agent)

(defcustom romacs-agent-board-card-delay 0.2
  "Seconds point rests on a thread before the board's card opens."
  :type 'number
  :group 'romacs-agent)

(defconst romacs-agent-board-card--buffer " *romacs-agent-board-card*")
(defconst romacs-agent-board-card--columns '(32 . 48) "The least and most columns of the card's text.")
(defconst romacs-agent-board-card--least-lines 6 "The least lines worth a card.")
(defconst romacs-agent-board-card--rest-lines 14
  "The lines a card has however little it says, so that it keeps still
from one thread to the next.")
(defconst romacs-agent-board-card--most-workers 4 "The most workers the card names.")

;;; What it says

(defun romacs-agent-board-card--lines (text width most)
  "TEXT in at most MOST lines of WIDTH columns, its own breaks kept."
  (let* ((lines (cl-loop for line in (split-string text "\n")
                         unless (string-blank-p line)
                         append (split-string (string-fill (string-trim-right line) width) "\n")))
         (shown (take most lines)))
    (when (nthcdr most lines)
      (setq shown (append (butlast shown) (list (romacs-truncate (concat (car (last shown)) " …") width)))))
    (mapconcat (lambda (line) (romacs-truncate line width)) shown "\n")))

(defun romacs-agent-board-card--part (label text &optional face)
  "A part of the card: LABEL in FACE, by default quiet, over TEXT; nil without TEXT."
  (when (and text (not (string-blank-p text)))
    (concat (propertize label 'face (or face 'romacs-ui-card-note)) "\n" text)))

(defun romacs-agent-board-card--head (row width)
  "ROW's title over what it runs on and where, WIDTH columns wide."
  (concat (propertize (romacs-agent-board-card--lines (substring-no-properties (romacs-agent-board-title row)) width 2)
                      'face 'romacs-popup-title)
          "\n"
          (propertize (romacs-truncate (concat (substring-no-properties (romacs-agent-board-instance row))
                                               " · " (or (plist-get row :project) ""))
                                       width)
                      'face 'romacs-ui-card-note)))

(defun romacs-agent-board-card--ask (row width)
  "What ROW needs of the user or why it failed, WIDTH columns wide, or nil."
  (when-let* ((tone (romacs-agent-board--tone row)))
    (let* ((own (cddr (romacs-agent-summary-ask (plist-get row :summary))))
           (key (romacs-agent-board--row-priority row)))
      (romacs-agent-board-card--part
       (nth 2 (romacs-agent-ui--state-of key))
       (romacs-agent-board-card--lines
        (if (and own (eq key (plist-get row :key)) (not (string-blank-p own))) own (romacs-agent-board--ask row))
        width 6)
       (if (eq tone 'error) 'romacs-agent-error 'romacs-agent-approval)))))

(defun romacs-agent-board-card--call (call width)
  "CALL, (STATE . TEXT), on a line of WIDTH columns."
  (let ((mark (romacs-agent-board--call-mark (car call))))
    (concat (propertize (romacs-truncate (cdr call) (if mark (- width 3) width)) ; A mark may be wide.
                        'face (if (eq (car call) 'started) 'default 'romacs-ui-card-note))
            (when mark (propertize (concat " " mark) 'face 'romacs-ui-card-note)))))

(defun romacs-agent-board-card--worker (worker width)
  "WORKER's name over what it does, WIDTH columns wide."
  (concat (propertize "• " 'face (nth 3 (romacs-agent-ui--state-of (plist-get worker :key))))
          (romacs-truncate (or (romacs-agent-board--worker-title worker) "Subagent") (- width 2))
          "\n  " (romacs-agent-board-card--call (romacs-agent-board-worker-doing worker) (- width 2))))

(defun romacs-agent-board-card--workers (row width)
  "ROW's workers, the first few named, WIDTH columns wide, or nil."
  (when-let* ((workers (romacs-agent-board-workers row)))
    (let ((more (- (length workers) romacs-agent-board-card--most-workers)))
      (romacs-agent-board-card--part
       (romacs-counted (length workers) "worker")
       (concat (mapconcat (lambda (worker) (romacs-agent-board-card--worker worker width))
                          (take romacs-agent-board-card--most-workers workers) "\n")
               (when (> more 0) (propertize (format "\n  +%d more" more) 'face 'romacs-ui-card-note)))))))

(defun romacs-agent-board-card--reset (row)
  "When the usage limit ROW is at resets."
  (let ((said (string-remove-prefix "limit" (substring-no-properties (cdr (romacs-agent-board-activity row))))))
    (if (string-empty-p said) "Its reset is not known" (string-trim said))))

(defun romacs-agent-board-card--waits (row width)
  "What holds ROW back that is no worker, WIDTH columns wide, or nil."
  (cl-flet ((lines (texts) (mapconcat (lambda (text) (romacs-truncate text width)) (take 4 texts) "\n")))
    (pcase (plist-get row :key)
      ('watching (romacs-agent-board-card--part "Waiting on" (lines (romacs-agent-board-jobs row))))
      ('queued (let ((queued (romacs-agent-summary-queued (plist-get row :summary))))
                 (romacs-agent-board-card--part
                  (romacs-counted (max 1 (length queued) (or (romacs-agent-summary-queue-length (plist-get row :summary)) 0)) "queued message")
                  (lines (or (delq nil (mapcar (lambda (entry) (plist-get entry :line)) queued)) '("Sent once it can take them"))))))
      ('limited (romacs-agent-board-card--part "At its usage limit" (romacs-agent-board-card--reset row) 'romacs-agent-limited)))))

(defun romacs-agent-board-card--result (row width)
  "What ROW's last turn came to, WIDTH columns wide, unless another runs."
  (when-let* ((key (plist-get row :key)) ((not (memq key '(working approval question failed unstarted))))
              ((not (romacs-agent-board--over-p row)))
              (reply (romacs-agent-summary-reply (plist-get row :summary))))
    (romacs-agent-board-card--part
     "Last reply"
     (romacs-agent-board-card--lines
      (substring-no-properties (romacs-markdown-plain-string (substring reply 0 (min (length reply) 1200))))
      width (if (memq key romacs-agent-board-active-keys) 4 12)))))

(defun romacs-agent-board-card-text (row width)
  "What the card says of ROW, a thread, in lines of WIDTH columns.
Its parts keep their order; one with nothing to say is left out."
  (let ((key (plist-get row :key)))
    (string-join
     (delq nil
           (list (romacs-agent-board-card--head row width)
                 (romacs-agent-board-card--ask row width)
                 (when-let* ((aim (romacs-agent-board--objective row)))
                   (romacs-agent-board-card--lines aim width 3))
                 (when (eq key 'working)
                   (romacs-agent-board-card--part
                    (if (eq (car (romacs-agent-board-activity row)) 'started) "Now" "Last call")
                    (and (romacs-agent-board-call row) (not (romacs-agent-board--over-p row))
                         (romacs-agent-board-card--call (romacs-agent-board-activity row) width))))
                 (romacs-agent-board-card--workers row width)
                 (romacs-agent-board-card--waits row width)
                 (romacs-agent-board-card--result row width)))
     "\n\n")))

;;; Where it goes

(defun romacs-agent-board-card--place (root drawer padding)
  "Where a card goes beside DRAWER on ROOT, as (LEFT TOP COLUMNS LINES).
ROOT is (WIDTH BOTTOM CHAR-WIDTH CHAR-HEIGHT), DRAWER (SIDE LEFT TOP
RIGHT), PADDING what the card has between its edge and text, all in
pixels.  Nil when no card worth showing fits."
  (pcase-let* ((`(,width ,bottom ,cw ,ch) root) (`(,side ,left ,top ,right) drawer)
               (pads (* 2 padding))
               ;; Flush: a gap shows slivers of the text behind.
               (gap 0)
               (room (- (if (eq side 'right) left (- width right)) gap romacs-layer-margin pads))
               (columns (min (cdr romacs-agent-board-card--columns) (/ room cw)))
               (lines (/ (- bottom top pads) ch)))
    (when (and (>= columns (car romacs-agent-board-card--columns)) (>= lines romacs-agent-board-card--least-lines))
      (list (if (eq side 'right) (- left gap pads (* columns cw)) (+ right gap)) top columns lines))))

(defun romacs-agent-board-card--drawer ()
  "The frame of the board's drawer, nil when it does not show as one."
  (when (romacs-popup-drawer-p romacs-agent-board--name)
    (plist-get (romacs-floater-info romacs-agent-board--name) :frame)))

(defun romacs-agent-board-card--room (frame)
  "The place beside the board's drawer FRAME (`romacs-agent-board-card--place')."
  (let* ((root (frame-parent frame)) (at (frame-position frame)))
    (romacs-agent-board-card--place
     (list (frame-native-width root) (romacs-chrome-bottom root) (frame-char-width root) (frame-char-height root))
     (list (car (frame-parameter frame 'romacs-popup-drawer)) (car at) (cdr at) (+ (car at) (frame-native-width frame)))
     (romacs-popup--padding 'card))))

;;; Showing it

(defvar romacs-agent-board-card--timer nil "What opens the card, then asks it again while it shows.")

(defun romacs-agent-board-card--at (seconds &optional repeat)
  "Update the card in SECONDS, and each REPEAT after, instead of when it was to."
  (when romacs-agent-board-card--timer (cancel-timer romacs-agent-board-card--timer))
  (setq romacs-agent-board-card--timer
        (and seconds (run-at-time seconds repeat #'romacs-agent-board-card--update))))

(defun romacs-agent-board-card--shown-p ()
  (romacs-popup-kind-p 'card romacs-agent-board-card--buffer))

(defun romacs-agent-board-card-hide ()
  "Hide the card and forget what would open it."
  (romacs-agent-board-card--at nil)
  (when (romacs-agent-board-card--shown-p) (romacs-popup-hide romacs-agent-board-card--buffer)))

(defun romacs-agent-board-card--row ()
  "The thread at point in the board's drawer, as it is now, or nil when
the card has none to show or something else floats over the board."
  (when-let* ((frame (and romacs-agent-board-card (zerop (minibuffer-depth)) (not (romacs-popup--panel-shown-p))
                          (romacs-agent-board-card--drawer)))
              (window (frame-root-window frame)))
    (with-current-buffer (window-buffer window)
      (when-let* ((row (save-excursion (goto-char (window-point window)) (romacs-list-row)))
                  ((eq (plist-get row :kind) 'thread))
                  ((not (assq window romacs-agent-board--lost))))
        (romacs-agent-board--fresh row)))))

(defun romacs-agent-board-card--draw (text place)
  "Show TEXT at PLACE, touching nothing that is as it was."
  (pcase-let ((`(,left ,top ,columns ,lines) place) (buffer (get-buffer-create romacs-agent-board-card--buffer)))
    (with-current-buffer buffer
      (unless (and (equal-including-properties (buffer-string) text) (romacs-agent-board-card--shown-p)
                   (equal place (get 'romacs-agent-board-card--draw 'place)))
        (setq-local cursor-type nil mode-line-format nil truncate-lines t)
        (let ((inhibit-read-only t)) (erase-buffer) (insert text) (goto-char (point-min)))
        (put 'romacs-agent-board-card--draw 'place place)
        (romacs-popup-show 'card buffer :anchor (cons left top) :columns columns
                           :lines (min lines (max romacs-agent-board-card--rest-lines
                                                  (count-lines (point-min) (point-max)))))))))

(defun romacs-agent-board-card--update ()
  "Show the card of the thread at point now, or hide it when it has none."
  (let* ((row (romacs-agent-board-card--row))
         (place (and row (romacs-agent-board-card--room (romacs-agent-board-card--drawer)))))
    (if (not place) (romacs-agent-board-card-hide)
      (romacs-agent-board-card--draw
       (with-current-buffer romacs-agent-board--name (romacs-agent-board-card-text row (1- (nth 2 place)))) place)
      ;; Repeating, as the list's ticker: one set anew each time never lets
      ;; `romacs_wait_idle' see the session at rest.
      (unless (and romacs-agent-board-card--timer (timer--repeat-delay romacs-agent-board-card--timer))
        (romacs-agent-board-card--at 1 1)))))

(defun romacs-agent-board-card-follow ()
  "Follow the board's point: at once while the card shows, else soon."
  (cond ((romacs-agent-board-card--shown-p) (romacs-agent-board-card--update))
        ((not (and romacs-agent-board-card (romacs-agent-board-card--drawer))) (romacs-agent-board-card-hide))
        (t (romacs-agent-board-card--at romacs-agent-board-card-delay))))

(defun romacs-agent-board-card--floater-gone (_frame buffer)
  "Hide the card with BUFFER when that is the board."
  (when (equal (buffer-name buffer) romacs-agent-board--name) (romacs-agent-board-card-hide)))

(add-hook 'romacs-floater-hide-functions #'romacs-agent-board-card--floater-gone)
(add-hook 'minibuffer-setup-hook #'romacs-agent-board-card-hide)

(provide 'romacs-agent-board-card)
;;; romacs-agent-board-card.el ends here
