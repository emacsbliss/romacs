;;; romacs-ui-field-read.el --- Typing in the field of a page  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A page has a field at its top to search in (`romacs-ui-field').
;; `romacs-ui-field-read' reads with completion there: the minibuffer is put
;; over the field, looks as that does, and has its candidates under it.  Who
;; reads says what may be typed and how it is drawn, what is said at its
;; right, and what the header line of the window has for keys
;; (`romacs-ui-field-keys').
;;
;; What is found may show as it is typed, in the same buffer or in another
;; one with a field at its top in the same place (`romacs-page-field-over').

;;; Code:

(require 'cl-lib)
(require 'romacs-input-core)
(require 'romacs-key-hint)
(require 'romacs-ui-card)

(defvar romacs-complete-preselect)
(defvar show-paren-mode)
(defvar romacs-complete-count-format)
(defvar romacs-complete-position)
(defvar romacs-complete-indent)
(declare-function romacs-complete-refresh "romacs-complete" (minibuffer))

;;;; Where one types

(defvar-local romacs-ui-field-readings nil
  "Where this buffer's field is typed in, the last first: (WINDOW . MINIBUFFER)
each, WINDOW being the one whose field that is over; or nil.")

(defvar-local romacs-ui-field-reading-hook nil
  "Run in a buffer once its field is typed in, and once it no longer is.")

(defun romacs-ui-field-read-in (buffer reading &optional done)
  "Have BUFFER show that its field is typed in at READING, a pair as in
`romacs-ui-field-readings', or, when DONE, no more there."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq romacs-ui-field-readings (delete reading romacs-ui-field-readings))
      (unless done (push reading romacs-ui-field-readings))
      (run-hooks 'romacs-ui-field-reading-hook)
      (force-mode-line-update))))

(defun romacs-ui-field-typed-p (window)
  "Whether the field of WINDOW, which shows this buffer, is typed in."
  (and window (assq window romacs-ui-field-readings) t))

(defun romacs-ui-field--drawer (window)
  "The field at the top of WINDOW, in its drawer even as its rows scroll."
  (when-let* ((block (get-text-property (point-min) 'romacs-block))
              (boxes (if (eq (car block) 'romacs-block) (list block) block))
              (body (window-edges window t nil t))
              (top (apply #'+ (cadr body) (mapcar (lambda (box) (cadr (romacs-ui-box--pads box))) boxes))))
    (romacs-ui-box--bounds boxes body (cons top (window-default-line-height window))
                           (frame-char-width (window-frame window)))))

(defun romacs-ui-field-place (window)
  "The place for input over WINDOW's field in root pixels, nil if out of sight."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (when-let* (((< (point-min) (point-max)))
                  (frame (window-frame window))
                  (place (if (eq (frame-parameter frame 'romacs-popup-kind) 'drawer)
                             (romacs-ui-field--drawer window)
                           (romacs-ui-box-place (point-min) window))))
        (when (frame-parent frame)
          (pcase-let ((`(,x . ,y) (frame-position frame)))
            (setq place (cons (+ x (car place)) (cons (+ y (cadr place)) (cddr place))))))
        `(,@place ,(romacs-ui-space 'l))))))

(defvar-local romacs-ui-field-reach-function nil
  "Brings the field this buffer has into the selected window's view, and
returns nil when there is none now; nil in a buffer without fields.")

(defun romacs-ui-field--room-p (window)
  "Whether WINDOW has room for a field at the top of its buffer with two lines of
suggestions in it, which take more than a line of its own under the field does.
In one without, these would be over the next window."
  (let ((line (window-default-line-height window)))
    (or (not (display-graphic-p)) ; Nothing is so small in a batch frame's cells.
        (<= (+ (* 5 (romacs-ui-space 'l)) (* 3 line)) (window-body-height window t)))))

(defun romacs-ui-field-reach ()
  "Bring the field at the top of the selected window's buffer in view, if it
has one to type in, and return whether it does: not in a window too short for
that and what it suggests, whose reader has a prompt over the header line."
  (and romacs-ui-field-reach-function (romacs-ui-field--room-p (selected-window))
       (funcall romacs-ui-field-reach-function)))

;;;; Who types

(defvar-local romacs-ui-field--how nil
  "In a minibuffer over a field, how it was asked for (`romacs-ui-field-read').")

(defun romacs-ui-field--ask (what &rest arguments)
  "What the function WHAT of this read says of ARGUMENTS, nil without one."
  (when-let* ((function (plist-get romacs-ui-field--how what))) (apply function arguments)))

(defun romacs-ui-field-keys (face)
  "The keys of what is typed over the selected window, in FACE, for its header
line; nil without that, and while another prompt is over it."
  (when-let* ((active (active-minibuffer-window)) (minibuffer (window-buffer active))
              ((eq (selected-window) (car (rassq minibuffer romacs-ui-field-readings)))))
    (with-current-buffer minibuffer
      (let ((lead (if (eq (frame-parameter (window-frame (selected-window)) 'romacs-popup-kind) 'drawer)
                      (propertize " " 'display `(space :width (,(romacs-ui-space 'l))))
                    " ")))
        (romacs-key-hints-after lead (romacs-ui-field--ask :keys) face)))))

;;;; How it is drawn

(defun romacs-ui-field--prompt ()
  "The mark as a prompt: a minibuffer shows what `display' says in the strings
after its text only where its own text has some.  A blank as wide as itself is
that, and has the text begin where the field has it, however large."
  (let ((mark (romacs-ui-field-mark)))
    (put-text-property (1- (length mark)) (length mark) 'display '(space :relative-width 1) mark)
    mark))

(defun romacs-ui-field--look-of-prompt ()
  "Show the mark, and what is after it in the prompt, as a field has them, and
not as a prompt's words."
  (let ((lead (or (plist-get romacs-ui-field--how :lead) "")) (start (+ (point-min) (length (romacs-ui-field-mark)))) (at 0))
    (cl-flet ((look (beg end face) (overlay-put (make-overlay beg end) 'face `(:inherit ,face :weight normal))))
      (look (point-min) start 'romacs-ui-accent)
      (while (< at (length lead))
        (let ((next (next-single-property-change at 'face lead (length lead))))
          (look (+ start at) (+ start next) (or (get-text-property at 'face lead) 'romacs-ui-muted))
          (setq at next))))))

(defvar-local romacs-ui-field--window nil
  "In a minibuffer over a field, the window it is in.")

(defun romacs-ui-field--in-window (draw)
  "Call DRAW, which draws in this minibuffer, with its window selected: what is
measured is that one's and its frame's, whichever a hook or a timer runs in."
  (let ((minibuffer (current-buffer)) (window romacs-ui-field--window))
    (if (or (eq window (selected-window)) (not (window-live-p window))) (funcall draw)
      ;; Another prompt may be in the window now.
      (with-selected-window window
        (with-current-buffer minibuffer (funcall draw))))))

(defvar-local romacs-ui-field--overlays nil "What the input is drawn with.")

(defun romacs-ui-field-overlay (beg end &rest properties)
  "Show the input from BEG to END with PROPERTIES, until it is drawn anew."
  (let ((overlay (make-overlay beg end)))
    (cl-loop for (key value) on properties by #'cddr do (overlay-put overlay key value))
    (push overlay romacs-ui-field--overlays)))

(defvar-local romacs-ui-field--columns 0 "The columns the input takes as it is drawn.")

(defun romacs-ui-field--window-columns ()
  "The columns of this minibuffer's text, which may be larger than the frame's,
that its window has room for."
  (/ (window-body-width (minibuffer-window) t) (default-font-width)))

(defun romacs-ui-field-room ()
  "The columns after the prompt of this minibuffer, over a field or a window,
but for the last one.  Until that is placed its window is as wide as the last
one was, and what then wraps leaves it a line too high."
  (let* ((window (minibuffer-selected-window))
         (over (or (and romacs-ui-field--how (nth 2 (romacs-ui-field-place window))) (window-pixel-width window))))
    ;; Its edges take less than three.
    (- (min (romacs-ui-field--window-columns) (- (/ over (default-font-width)) 3))
       (string-width (minibuffer-prompt)) 1)))

(defun romacs-ui-field-hint (text)
  "TEXT as what is said where nothing is typed, in a colour for the ground here.
`romacs-ui-muted' reads on any, so on a light one it is nearly as dark as input."
  (let ((colour (face-foreground 'romacs-input-placeholder nil t)))
    (propertize text 'face (if colour (list :foreground colour) 'romacs-ui-muted))))

(defun romacs-ui-field--draw-hint (hint)
  "Draw HINT, a text, where nothing is typed, and return the columns it takes."
  (let ((hint (copy-sequence hint)) (start (minibuffer-prompt-end)))
    (put-text-property 0 (min 1 (length hint)) 'cursor t hint)
    (romacs-ui-field-overlay start start 'after-string hint)
    (string-width hint)))

(defun romacs-ui-field--draw-text (text)
  "Draw TEXT, the input, and return the columns it takes, as painted: a line
that wraps would move what is under it."
  (+ (ceiling (string-pixel-width text (current-buffer)) (default-font-width)) (or (romacs-ui-field--ask :draw text) 0)))

(defun romacs-ui-field--draw ()
  "Draw what is typed, or while that is nothing what is said there."
  (romacs-ui-field--in-window #'romacs-ui-field--draw-here))

(defun romacs-ui-field--draw-here ()
  "`romacs-ui-field--draw' in the selected window."
  (mapc #'delete-overlay romacs-ui-field--overlays)
  (setq romacs-ui-field--overlays nil)
  (let ((text (minibuffer-contents-no-properties)))
    (setq romacs-ui-field--columns
          (+ (string-width (minibuffer-prompt))
             (if (string-empty-p text) (romacs-ui-field--draw-hint (or (romacs-ui-field--ask :hint) ""))
               (romacs-ui-field--draw-text text)))))
  (romacs-ui-field-draw-note))

;;;; What is said at its right

(defvar-local romacs-ui-field--note nil "The overlay with what is at the input's right.")

(defun romacs-ui-field--clear-note ()
  "Say nothing at the input's right."
  (when romacs-ui-field--note (delete-overlay romacs-ui-field--note))
  (setq romacs-ui-field--note nil))

(defun romacs-ui-field--told-p ()
  "Whether a message is after the input, which with the note would not fit."
  (seq-some (lambda (overlay)
              (and (overlay-get overlay 'after-string)
                   (not (memq overlay (cons romacs-ui-field--note romacs-ui-field--overlays)))))
            (overlays-in (point-max) (point-max))))

(defun romacs-ui-field--note-margin (end)
  "The pixels after the column END in the minibuffer's window but for a column,
if there are any."
  (if (not end) 0
    (max 0 (- (window-body-width (minibuffer-window) t) (* (1+ end) (default-font-width))))))

(defun romacs-ui-field-at-right (note margin)
  "NOTE, a text, as it ends a field's line in text of this buffer's size, a
column and MARGIN pixels from the right."
  (let ((unit (if (= (romacs-ui-zoom) 0) 1 (list (default-font-width)))))
    (romacs-ui-at-right note unit (cons 1 unit) (list margin))))

(defun romacs-ui-field-note-room ()
  "The columns at the right of this input, but for three that part it from what
is said there."
  (- (romacs-ui-field--window-columns) romacs-ui-field--columns 3))

(defun romacs-ui-field-draw-note ()
  "Say at the right of this input what its reader has for that now, while the
input is not near it and has nothing else after it, as a message."
  (romacs-ui-field--in-window #'romacs-ui-field--draw-note-here))

(defun romacs-ui-field--draw-note-here ()
  "`romacs-ui-field-draw-note' in the selected window."
  (romacs-ui-field--clear-note)
  (unless (romacs-ui-field--told-p)
    (pcase (romacs-ui-field--ask :note)
      (`(,(and note (pred stringp) (pred (not string-empty-p))) . ,end)
       (when (< (string-width note) (romacs-ui-field-note-room))
         (setq romacs-ui-field--note (make-overlay (point-max) (point-max)))
         ;; After the blank of a box that ends there.
         (overlay-put romacs-ui-field--note 'priority -1)
         (overlay-put romacs-ui-field--note 'after-string
                      ;; The cursor stays at the input's end.
                      (concat (propertize " " 'cursor t)
                              (romacs-ui-field-at-right note (romacs-ui-field--note-margin end)))))))))

(defun romacs-ui-field-draw-room ()
  "Draw what is said at the right again, and the hint, which makes room for it."
  (if (string-empty-p (minibuffer-contents-no-properties)) (romacs-ui-field--draw) (romacs-ui-field-draw-note)))

(defvar-local romacs-ui-field--again nil "The timer that draws the note again.")

(defun romacs-ui-field--draw-note-later ()
  "Draw the note once a message after the input is gone, which nothing tells of."
  (when romacs-ui-field--again (cancel-timer romacs-ui-field--again))
  (setq romacs-ui-field--again
        (when (romacs-ui-field--told-p)
          (run-with-timer (+ 0.1 (or minibuffer-message-timeout 0)) nil #'romacs-ui-field--draw-note-in
                          (current-buffer)))))

(defun romacs-ui-field--draw-note-in (minibuffer)
  "Draw the note in MINIBUFFER, a buffer, if that still is."
  (when (buffer-live-p minibuffer)
    (with-current-buffer minibuffer (romacs-ui-field-draw-note))))

(defun romacs-ui-field--place-over (window)
  "Have this minibuffer go over the field of WINDOW, in text as large as that
window's now.  The panel asks a `romacs-complete-position' once, so this one is
new."
  (let ((zoom (with-current-buffer (window-buffer window) (romacs-ui-zoom))))
    (unless (= zoom (romacs-ui-zoom)) (text-scale-set zoom)))
  (setq-local romacs-complete-position (lambda () (romacs-ui-field-place window))))

(defun romacs-ui-field--zoomed (minibuffer window)
  "Have MINIBUFFER, a buffer, go over the field of WINDOW, whose text has got
another size, as that is once it is laid out."
  (when (and (buffer-live-p minibuffer) (window-live-p window))
    (redisplay)
    (with-current-buffer minibuffer
      (romacs-ui-field--place-over window)
      (romacs-ui-field--draw))
    (when (fboundp 'romacs-complete-refresh) (romacs-complete-refresh minibuffer))))

(defun romacs-ui-field--refit (window)
  "Have the note out of the way as this minibuffer gets another width, for
which it may be too long, as the hint may, and go over the field again as the
text of WINDOW gets another size.  Returns a function that ends this.
Between the two `romacs-complete--preview-resize' refits the panel, on the same
hook: that runs for a window that only moved too, and for no mere selection."
  (let* ((minibuffer (current-buffer))
         (clear (lambda ()
                  (when (buffer-live-p minibuffer)
                    (with-current-buffer minibuffer (romacs-ui-field--clear-note)))))
         (draw (lambda ()
                 (when (buffer-live-p minibuffer)
                   (with-current-buffer minibuffer (romacs-ui-field-draw-room)))))
         (moved (lambda (frame kind)
                  (when (and (eq kind 'drawer) (eq window (frame-root-window frame)))
                    (romacs-ui-field--zoomed minibuffer window))))
         (zoomed (lambda ()
                   (when (and (window-live-p window) (eq (current-buffer) (window-buffer window)))
                     (run-at-time 0 nil #'romacs-ui-field--zoomed minibuffer window)))))
    (add-hook 'window-configuration-change-hook clear -90)
    (add-hook 'window-configuration-change-hook draw 90)
    (add-hook 'romacs-floater-show-functions moved)
    (add-hook 'text-scale-mode-hook zoomed)
    (lambda ()
      (remove-hook 'window-configuration-change-hook clear)
      (remove-hook 'window-configuration-change-hook draw)
      (remove-hook 'romacs-floater-show-functions moved)
      (remove-hook 'text-scale-mode-hook zoomed))))

;;;; Typing

(defun romacs-ui-field-previous (n)
  "Put the Nth text before this one in the history here, the cursor after it:
what is found for it shows, not what its start may be completed to."
  (interactive "p" minibuffer-mode)
  (previous-history-element n)
  (goto-char (point-max)))

(defun romacs-ui-field-next (n)
  "Put the Nth text after this one in the history here, the cursor after it."
  (interactive "p" minibuffer-mode)
  (next-history-element n)
  (goto-char (point-max)))

(defvar-keymap romacs-ui-field-map
  :doc "Keys while a field is typed in, over those of any minibuffer."
  "<remap> <previous-history-element>" #'romacs-ui-field-previous
  "<remap> <next-history-element>" #'romacs-ui-field-next)

(defun romacs-ui-field--new-keys (window)
  "Have the header line of WINDOW say the keys of what is typed now."
  (when (window-live-p window) (with-current-buffer (window-buffer window) (force-mode-line-update))))

(defun romacs-ui-field--tell (changed input)
  "Call CHANGED with INPUT; an error is told of and ends nothing."
  (with-demoted-errors "Field: %S" (apply changed input)))

(defun romacs-ui-field--input ()
  "What is typed in this minibuffer and where the cursor is in it, as a list."
  (list (minibuffer-contents-no-properties) (- (point) (minibuffer-prompt-end))))

(defun romacs-ui-field-suggest-again ()
  "Have what is typed over the fields of this buffer be completed anew: there
is something else to complete it to."
  (when (fboundp 'romacs-complete-refresh)
    (pcase-dolist (`(,_ . ,minibuffer) romacs-ui-field-readings) (romacs-complete-refresh minibuffer))))

(defun romacs-ui-field-tell-again ()
  "Tell who reads over a field of this buffer still, as while another read was
over it in a second window, what is typed there: that is to show again."
  (when-let* ((minibuffer (cdar romacs-ui-field-readings)) ((buffer-live-p minibuffer)))
    (with-current-buffer minibuffer
      (when-let* ((changed (plist-get romacs-ui-field--how :changed)))
        (romacs-ui-field--tell changed (romacs-ui-field--input))))))

(defun romacs-ui-field--follow (window)
  "Draw what is typed over WINDOW, now and as it changes.  Then, once that is
painted, say it is so.  Returns a function that ends this."
  (let ((shown nil) (keys nil) (timer nil) (refit (romacs-ui-field--refit window))
        (changed (plist-get romacs-ui-field--how :changed)))
    (romacs-ui-field--draw)
    (add-hook 'post-command-hook
              (lambda ()
                (let ((input (romacs-ui-field--input)))
                  (when (or (not romacs-ui-field--note) (romacs-ui-field--told-p))
                    (romacs-ui-field-draw-note))
                  (romacs-ui-field--draw-note-later)
                  (unless (equal input shown)
                    (when timer (cancel-timer timer))
                    (romacs-ui-field--draw)
                    ;; A header line made anew has the whole page painted.
                    (unless (equal keys (setq keys (romacs-ui-field--ask :keys)))
                      (romacs-ui-field--new-keys window))
                    (setq shown input
                          ;; One of no time at all runs before the paint.
                          timer (and changed (run-with-idle-timer 0.001 nil #'romacs-ui-field--tell changed input))))))
              nil t)
    (lambda ()
      (when timer (cancel-timer timer))
      (funcall refit))))

(defun romacs-ui-field-read (table history text &rest how)
  "Read over the field of the selected window with completion over TABLE, in
text as large as that window's, also once that changes.
HISTORY is a variable and TEXT what is there at first.  HOW is a plist of
functions, each called in the minibuffer and each optional, but for :lead:

:lead     a text that stands before what is typed, muted where it has no face,
          a symbol, of its own: what that is of
:hint     returns what is said while nothing is typed (`romacs-ui-field-hint')
:draw     given the text, draws it with `romacs-ui-field-overlay' and
          returns the columns that adds to it
:note     returns (NOTE . END), what is said at the right, ending at the
          column END, or the last one if nil; `romacs-ui-field-draw-note'
          asks again
:keys     returns the keys that do something now, (COMMAND . LABEL) each
:changed  given the text and where the cursor is in it, once a change of
          either is painted

Whoever shows another buffer in the window meanwhile tells that of the read
\(`romacs-ui-field-read-in'), and of its end."
  (let* ((end #'ignore) (window (selected-window)) (buffer (current-buffer)) (reading nil)
         (romacs-complete-count-format nil)
         ;; Another prompt over this one has its own keys.
         (prompted (lambda (_frame) (romacs-ui-field--new-keys window))))
    (add-hook 'window-buffer-change-functions prompted)
    (unwind-protect
        (minibuffer-with-setup-hook
            (lambda ()
              (setq-local romacs-complete-preselect 'prompt
                          romacs-complete-indent (string-width (romacs-ui-field-mark))
                          ;; A term in brackets would look selected.
                          show-paren-mode nil
                          romacs-ui-field--how how
                          romacs-ui-field--window (selected-window))
              (romacs-ui-field--place-over window)
              (setq-local minor-mode-overriding-map-alist
                          (cons (cons 'romacs-ui-field--how romacs-ui-field-map) minor-mode-overriding-map-alist))
              (romacs-ui-field--look-of-prompt)
              (romacs-ui-field-read-in buffer (setq reading (cons window (current-buffer))))
              (setq end (romacs-ui-field--follow window)))
          (completing-read (concat (romacs-ui-field--prompt) (plist-get how :lead)) table nil nil text history))
      (remove-hook 'window-buffer-change-functions prompted)
      (romacs-ui-field-read-in buffer reading t)
      (funcall end))))

(provide 'romacs-ui-field-read)
;;; romacs-ui-field-read.el ends here
