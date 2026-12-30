;;; rmc.el --- read from a multiple choice question -*- lexical-binding: t -*-

;; Copyright (C) 2016-2026 Free Software Foundation, Inc.

;; Maintainer: emacs-devel@gnu.org

;; This file is part of Romacs.

;; Romacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; Romacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with Romacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; A question answered with one key.  Its help is a card by it, which
;; changes no window; without layers it is a window at the bottom.

;;; Code:

(defun rmc--add-key-description (elem)
  (let* ((char (car elem))
         (name (cadr elem))
         (pos (seq-position name char))
         (desc (key-description (char-to-string char)))
         (graphical-terminal
          (display-supports-face-attributes-p
           '(:underline t) (window-frame)))
         (altered-name
          (cond
           ;; Not in the name string, or a special character.
           ((or (not pos)
                (member desc '("ESC" "TAB" "RET" "DEL" "SPC")))
            (format "%s %s"
                    (if graphical-terminal
                        (propertize desc 'face 'read-multiple-choice-face)
                      (propertize desc 'face 'help-key-binding))
                    name))
           ;; The prompt character is in the name, so highlight
           ;; it on graphical terminals.
           (graphical-terminal
            (setq name (copy-sequence name))
            (put-text-property pos (1+ pos)
                               'face 'read-multiple-choice-face
                               name)
            name)
           ;; And put it in [bracket] on non-graphical terminals.
           (t
            (concat
             (substring name 0 pos)
             "["
             (upcase (substring name pos (1+ pos)))
             "]"
             (substring name (1+ pos)))))))
    (cons char altered-name)))

(defun rmc--show-window (buf prompt help-string choices altered-names)
  "Show HELP-STRING, or what CHOICES do, in BUF in a window of its own.
PROMPT heads the choices, called by their ALTERED-NAMES."
  (let* (;; Show non-selected resized Help window at bottom.
         (help-window-select nil)
         (display-buffer-base-action
          `(display-buffer--maybe-at-bottom
            . ((window-height . ,#'fit-window-to-buffer))))
         ;; Inhibit useless message "Type q in help window to delete it".
         (set-message-functions (cons 'inhibit-message set-message-functions))
         (inhibit-message-regexps (cons "^Type " inhibit-message-regexps)))
    (if (stringp help-string)
        (with-help-window buf
          (with-current-buffer buf
            (insert help-string)))
      (with-help-window buf
        (with-current-buffer buf
          (erase-buffer)
          (insert prompt "\n\n")
          (let* ((columns (/ (window-width) 25))
                 (fill-column 21)
                 (times 0)
                 (start (point)))
            (dolist (elem choices)
              (goto-char start)
              (unless (zerop times)
                (if (zerop (mod times columns))
                    ;; Go to the next "line".
                    (goto-char (setq start (point-max)))
                  ;; Add padding.
                  (while (not (eobp))
                    (end-of-line)
                    (insert (make-string (max (- (* (mod times columns)
                                                    (+ fill-column 4))
                                                 (current-column))
                                              0)
                                         ?\s))
                    (forward-line 1))))
              (setq times (1+ times))
              (let ((text
                     (with-temp-buffer
                       (insert (format
                                "%c: %s\n"
                                (car elem)
                                (cdr (assq (car elem) altered-names))))
                       (fill-region (point-min) (point-max))
                       (when (nth 2 elem)
                         (let ((start (point)))
                           (insert (nth 2 elem))
                           (unless (bolp)
                             (insert "\n"))
                           (fill-region start (point-max))))
                       (buffer-string))))
                (goto-char start)
                (dolist (line (split-string text "\n"))
                  (end-of-line)
                  (if (not (bolp))
		      (insert line)
		    (insert (make-string
                             (max (- (* (mod (1- times) columns)
                                        (+ fill-column 4))
                                     (current-column))
                                  0)
			     ?\s))
                    (insert line "\n"))
                  (forward-line 1))))))))))

;;;; The help in a card by the question

(declare-function romacs-chrome-bottom "romacs-chrome" (&optional frame except))
(declare-function romacs-chrome-root-frame "romacs-chrome" (&optional frame))
(declare-function romacs-chrome-top "romacs-chrome" (&optional frame))
(declare-function romacs-layer--toast-line "romacs-layer-text" (line columns most))
(declare-function romacs-layer--toast-width "romacs-layer-text" (string))
(declare-function romacs-layer--untab "romacs-layer-text" (line))
(declare-function romacs-layer-question "romacs-layer" (text))
(declare-function romacs-layers "romacs-layer" ())
(declare-function romacs-popup--padding "romacs-popup" (kind))
(declare-function romacs-popup-clear-drawers "romacs-popup-view" (root left width))
(declare-function romacs-popup-hide "romacs-popup" (buffer))
(declare-function romacs-popup-kind-p "romacs-popup" (kind buffer))
(declare-function romacs-popup-show "romacs-popup" (kind buffer &rest args))
(defvar romacs-layer--toasts)
(defvar romacs-layer-margin)

(defconst rmc--card-gap 8 "Pixels between a question and the card by it.")

(defvar-local rmc--card nil
  "What this buffer's card says, (HELP KEY PAGE): a string or the choices,
the key that turns its pages, and the page shown.")

(defun rmc--card-p ()
  "Whether help shows in a card: on a display with layers."
  (and (display-graphic-p) (require 'romacs-popup nil t)))

(defun rmc--choice-lines (choices columns)
  "What CHOICES do: a line each of the key, the name and the description.
Descriptions start in one column, a long one going on there.  Where
COLUMNS are few for that, each has lines of its own under the name."
  (let* ((width (lambda (part some) (apply #'max 0 (mapcar (lambda (choice) (string-width (funcall part choice))) some))))
         (key (lambda (choice) (key-description (char-to-string (car choice)))))
         (told (seq-filter #'caddr choices))
         (indent (+ 2 (funcall width key choices)))
         (aside (+ indent 2 (funcall width #'cadr told)))
         (beside (or (<= aside (/ columns 2)) (<= (+ aside (funcall width #'caddr told)) columns)))
         (pad (lambda (string to) (concat string (make-string (max 0 (- to (string-width string))) ?\s))))
         (hang (lambda (line column) (propertize line 'wrap-prefix (make-string column ?\s)))))
    (mapcan (lambda (choice)
              (let ((name (concat (funcall pad (propertize (funcall key choice) 'face 'romacs-popup-key) indent)
                                  (cadr choice)))
                    (text (and (caddr choice) (propertize (caddr choice) 'face 'romacs-ui-muted))))
                (cond ((null text) (list (funcall hang name indent)))
                      (beside (list (funcall hang (concat (funcall pad name aside) text) aside)))
                      (t (list (funcall hang name indent)
                               (funcall hang (concat (make-string indent ?\s) text) indent))))))
            choices)))

(defun rmc--card-rows (help columns)
  "HELP, a string or the choices, as rows of at most COLUMNS."
  (mapcan (lambda (line) (romacs-layer--toast-line (romacs-layer--untab line) columns nil))
          (if (stringp help) (split-string (string-trim-right help) "\n")
            (rmc--choice-lines help columns))))

(defun rmc--card-page (rows page most key)
  "PAGE of ROWS, all of them where MOST hold them.
Else its last row counts the pages and names KEY, which turns them."
  (if (not (length> rows most)) rows
    (let* ((body (max 1 (1- most))) (pages (seq-partition rows body)) (count (length pages))
           (page (mod page count)) (shown (nth page pages)))
      (append shown (make-list (- body (length shown)) "")
              (list (concat (propertize (format "%d/%d · " (1+ page) count) 'face 'romacs-ui-muted)
                            (propertize (key-description (vector key)) 'face 'romacs-popup-key)
                            (propertize (if (< (1+ page) count) " next" " first") 'face 'romacs-ui-muted)))))))

(defun rmc--card-side (question room height)
  "Where a card HEIGHT pixels tall goes by QUESTION in ROOM, as (SIDE . SPACE).
Both are boxes, (LEFT TOP RIGHT BOTTOM).  It goes `below' where it fits or
where there is no more space `above'."
  (let ((below (- (nth 3 room) (nth 3 question) rmc--card-gap))
        (above (- (nth 1 question) rmc--card-gap (nth 1 room))))
    (if (or (<= height below) (>= below above)) (cons 'below below) (cons 'above above))))

(defun rmc--question-box (root)
  "The box of the question on ROOT, (LEFT TOP RIGHT BOTTOM) in pixels.
It is in the minibuffer's layer or in a toast.  With neither the box is
the middle of ROOT's top."
  (let* ((host (romacs--minibuffer-host root))
         (frame (if (and host (frame-visible-p host)) host
                  (seq-some (lambda (layer) (and (assq (plist-get layer :buffer) romacs-layer--toasts) (plist-get layer :frame)))
                            (romacs-layers)))))
    (if frame
        (pcase-let ((`(,left . ,top) (frame-position frame)))
          (list left top (+ left (frame-pixel-width frame)) (+ top (frame-pixel-height frame))))
      (let ((middle (/ (frame-native-width root) 2)) (top (romacs-chrome-top root)))
        (list middle top middle top)))))

(defun rmc--draw-card (buffer)
  "Show BUFFER's `rmc--card' by the question, at least as wide."
  (pcase-let*
      ((`(,help ,key ,page) (buffer-local-value 'rmc--card buffer))
       (root (romacs-chrome-root-frame)) (cw (frame-char-width root)) (ch (frame-char-height root))
       (edges (* 2 (romacs-popup--padding 'card))) (margin romacs-layer-margin)
       (question (rmc--question-box root))
       (room (list margin (romacs-chrome-top root) (- (frame-native-width root) margin)
                   (- (romacs-chrome-bottom root (romacs--minibuffer-host root)) margin)))
       ;; A window's last column is its continuation glyph's.
       (rows (rmc--card-rows help (max 1 (1- (/ (- (nth 2 room) (nth 0 room) edges) cw)))))
       (`(,side . ,space) (rmc--card-side question room (+ edges (* ch (length rows)))))
       (lines (rmc--card-page rows page (max 2 (/ (- space edges) ch)) key))
       (width (max (- (nth 2 question) (nth 0 question))
                   (+ edges (* cw (1+ (apply #'max (mapcar #'romacs-layer--toast-width rows)))))))
       (left (/ (- (+ (nth 0 question) (nth 2 question)) width) 2))
       (left (max 0 (min left (- (max (nth 2 room) (nth 2 question)) width)))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)) (erase-buffer) (insert (string-join lines "\n")) (goto-char (point-min))))
    (romacs-popup-show 'card buffer :columns (/ (- width edges) (float cw)) :lines (length lines)
                       :anchor (cons (romacs-popup-clear-drawers root left width)
                                     (if (eq side 'below) (+ (nth 3 question) rmc--card-gap)
                                       (- (nth 1 question) rmc--card-gap edges (* ch (length lines))))))))

(defun rmc--follow-question (buffer)
  "Until BUFFER is killed, move its card with the question.
Another prompt, which takes the question's place, hides it."
  (let* ((root (romacs-chrome-root-frame))
         (draw (lambda () (when (and (buffer-live-p buffer) (romacs-popup-kind-p 'card buffer)) (rmc--draw-card buffer))))
         ;; After the question's own layer has moved.
         (follow (lambda (frame) (when (eq frame root) (run-at-time 0 nil draw))))
         ;; A question in a toast is up only after its message.
         (told (lambda (_text) (funcall draw)))
         (hide (lambda () (romacs-popup-hide buffer))))
    (add-hook 'window-size-change-functions follow)
    (add-hook 'romacs-echo-area-functions told 90)
    (add-hook 'minibuffer-setup-hook hide)
    (with-current-buffer buffer
      (add-hook 'kill-buffer-hook
                (lambda ()
                  (remove-hook 'window-size-change-functions follow)
                  (remove-hook 'romacs-echo-area-functions told)
                  (remove-hook 'minibuffer-setup-hook hide))
                nil t))))

(defun rmc--show-card (buffer help key turn)
  "Show HELP, a string or the choices, in BUFFER's card by the question.
KEY turns the pages: with TURN, the one after the page that shows."
  (with-current-buffer buffer
    (unless rmc--card
      (setq-local mode-line-format nil header-line-format nil cursor-type nil truncate-lines t)
      (rmc--follow-question buffer))
    (setq rmc--card (list help key (cond ((not (romacs-popup-kind-p 'card buffer)) 0)
                                         (turn (1+ (nth 2 rmc--card)))
                                         (t (nth 2 rmc--card))))))
  (rmc--draw-card buffer))

(defun rmc--show-help (prompt help-string show-help choices altered-names &optional turn)
  "Show HELP-STRING, or what CHOICES do, and return its buffer.
SHOW-HELP names the buffer if it is a string.  On a display with layers
it is a card, whose next page TURN asks for; else a window, which PROMPT
heads and ALTERED-NAMES call the choices in."
  (let ((buffer (get-buffer-create (if (stringp show-help) show-help "*Multiple Choice Help*"))))
    (if (rmc--card-p)
        (rmc--show-card buffer (if (stringp help-string) help-string choices) (if show-help help-char ??) turn)
      (rmc--show-window buffer prompt help-string choices altered-names))
    buffer))

(defun rmc--read-with-help (show read)
  "Call SHOW, which shows the help, and READ, which asks the question.
A card is shown once the question is, for its place is by it."
  (if (rmc--card-p)
      (minibuffer-with-setup-hook (:append show) (funcall read))
    (funcall show)
    (funcall read)))

;;;###autoload
(defun read-multiple-choice (prompt choices &optional help-string show-help
                                    long-form)
  "Ask user to select an entry from CHOICES, prompting with PROMPT.
This function is used to ask the user a question with multiple
choices.

CHOICES should be a list of the form (KEY NAME [DESCRIPTION]).
KEY is a character the user should type to select the entry.
NAME is a short name for the entry to be displayed while prompting
\(if there's no room, it might be shortened).
DESCRIPTION is an optional longer description of the entry; it will
be displayed in a card by the question, or without layers in a help
window, if the user requests more help.  For greater flexibility,
instead of passing a DESCRIPTION, the caller can pass the optional
argument HELP-STRING.  This argument is a string that
should contain a more detailed description of all of the possible
choices.  `read-multiple-choice' will display that description in a
help buffer if the user requests that.
If optional argument SHOW-HELP is non-nil, show the help screen
immediately, before any user input.  If SHOW-HELP is a string,
use it as the name of the help buffer.

By default, this function uses the minibuffer to read the key
non-modally (see `read-from-minibuffer').  However, if
`read-char-choice-use-read-key' is non-nil, the modal `read-key'
function is used instead.

In case of using the modal `read-key', this function translates user
input into responses by consulting the bindings in `query-replace-map';
see the documentation of that variable for more information.  The
relevant bindings for the purposes of this function are `recenter',
`scroll-up', `scroll-down', and `edit'.
If the user types the `recenter', `scroll-up', or `scroll-down'
responses, the function performs the requested window recentering or
scrolling, and then asks the question again.  If the user enters `edit',
the function starts a recursive edit.  When the user exit the recursive
edit, the multiple-choice prompt gains focus again.

When `use-dialog-box' is t (the default), and the command using this
function was invoked via the mouse, this function pops up a GUI dialog
to collect the user input, but only if Romacs is capable of using GUI
dialogs.  Otherwise, the function will always use text-mode dialogs.

The return value is the matching entry from the CHOICES list.

If LONG-FORM is non-nil, do a `completing-read' over the NAME elements
in CHOICES instead.  In this case, GUI dialog is not used, regardless
of the value of `use-dialog-box' and whether the function was invoked
via a mouse gesture.

Usage example:

\(read-multiple-choice \"Continue connecting?\"
                      \\='((?a \"always\")
                        (?s \"session only\")
                        (?n \"no\")))"
  (cond (long-form
         (read-multiple-choice--long-answers prompt choices))
        ((or read-char-choice-use-read-key (use-dialog-box-p))
         (read-multiple-choice--short-answers
          prompt choices help-string show-help))
        (t
         (read-multiple-choice--from-minibuffer
          prompt choices help-string show-help))))

(defun rmc--read-dialog (prompt choices)
  "The key of the one of CHOICES picked in a dialog that asks PROMPT."
  (x-popup-dialog
   t (cons prompt (mapcar (lambda (elem) (romacs-menu-answer (car elem) (capitalize (cadr elem)) (car elem)))
                          choices))))

(defun rmc--read-key (choices)
  "Read a key, one of CHOICES or of `query-replace-map', or nil.
\\`C-g' and Escape quit."
  (condition-case nil
      (let* ((cursor-in-echo-area t)
             ;; Do NOT use read-event here.  That function does not
             ;; consult input-decode-map (bug#75886).
             (key (romacs-key-or-latin
                   (read-key)
                   (lambda (key) (or (assq key choices) (lookup-key query-replace-map (vector key) t))))))
        (when (and (memq key '(?\C-g ?\e escape)) (not (assq key choices)))
          (signal 'quit nil))
        key)
    (error nil)))

(defun rmc--obey-key (key)
  "Scroll, recenter or edit as KEY asks in `query-replace-map', if it does."
  (pcase (lookup-key query-replace-map (vector key) t)
    ('recenter (recenter) t)
    ('scroll-up (ignore-errors (scroll-up-command)) t)
    ('scroll-down (ignore-errors (scroll-down-command)) t)
    ('scroll-other-window (ignore-errors (scroll-other-window)) t)
    ('scroll-other-window-down (ignore-errors (scroll-other-window-down)) t)
    ('edit (save-match-data
             (save-excursion
               (message "%s" (substitute-command-keys
                              "Recursive edit; type \\[exit-recursive-edit] to return to help screen"))
               (recursive-edit)))
           t)))

(defun rmc--ask-with-keys (question choices show help)
  "Ask QUESTION until a key of one of CHOICES is read, and return the key.
SHOW shows the help, first of all with HELP; an argument asks for its
next page."
  (let (answer wrong asked)
    (unwind-protect
        (while (not answer)
          (let ((text (concat (and wrong "Invalid choice.  ") question)))
            ;; Asked anew, a question takes down the toast of the last one.
            (unless (equal text asked)
              (setq asked text)
              (when (fboundp 'romacs-layer-question) (romacs-layer-question text)))
            (message "%s" text))
          (when help (funcall show (eq help 'turn)))
          (setq help nil)
          (let ((key (rmc--read-key (append choices '((??))))))
            (cond ((null key))
                  ((rmc--obey-key key) (setq wrong nil))
                  ((assq key choices) (setq answer key))
                  (t (setq wrong (not (memq key `(?? ,help-char)))
                           help (if wrong t 'turn))
                     (when wrong (ding))))))
      (when (fboundp 'romacs-layer-question) (romacs-layer-question nil)))
    answer))

(defun read-multiple-choice--short-answers (prompt choices help-string show-help)
  (let* ((altered-names (mapcar #'rmc--add-key-description (if show-help choices (append choices '((?? "?"))))))
         (question (format "%s (%s): " prompt (mapconcat #'cdr altered-names ", ")))
         buf
         (show (lambda (&optional turn)
                 (setq buf (rmc--show-help prompt help-string show-help choices altered-names turn))))
         (ask (lambda () (rmc--read-dialog prompt choices))))
    (unwind-protect
        (save-window-excursion
          (save-excursion
            (assq (cond ((not (use-dialog-box-p)) (rmc--ask-with-keys question choices show show-help))
                        (show-help (rmc--read-with-help show ask))
                        (t (funcall ask)))
                  choices)))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(defun read-multiple-choice--long-answers (prompt choices)
  (let ((answer
         (completing-read
          (concat prompt " ("
                  (mapconcat #'identity (mapcar #'cadr choices) "/")
                  ") ")
          (mapcar #'cadr choices) nil t)))
    (seq-find (lambda (elem)
                (equal (cadr elem) answer))
              choices)))

(defvar overriding-text-conversion-style)

(defun rmc--minibuffer-map (choices show answer own-help)
  "The keys of a question in the minibuffer.
Those of CHOICES call ANSWER with the key.  `help-char', and `?' unless
OWN-HELP, call SHOW for the help's next page.  Another key is refused."
  (let ((map (make-sparse-keymap))
        (pick (lambda () (interactive) (funcall answer last-command-event)))
        (help (lambda () (interactive) (funcall show t))))
    (set-keymap-parent map minibuffer-local-map)
    (define-key map [escape] #'abort-recursive-edit)
    (dolist (choice choices)
      (define-key map `[,(car choice)] pick))
    (define-key map (vector help-char) help)
    (unless own-help (define-key map [??] help))
    (define-key map [remap self-insert-command]
                (romacs-refusing-command
                 (lambda ()
                   (interactive)
                   (ding)
                   (funcall show)
                   (minibuffer-message "Invalid choice")
                   (sit-for 2))))
    map))

(defun read-multiple-choice--from-minibuffer (prompt choices help-string show-help)
  ;; Read short answers from the minibuffer.
  (let* ((altered-names (mapcar #'rmc--add-key-description (if show-help choices (append choices '((?? "?"))))))
         (question (format "%s (%s): " prompt (mapconcat #'cdr altered-names ", ")))
         answer buf
         (show (lambda (&optional turn)
                 (setq buf (rmc--show-help prompt help-string show-help choices altered-names turn))))
         (map (rmc--minibuffer-map choices show (lambda (key) (setq answer key) (exit-minibuffer)) show-help))
         (read (lambda () (read-from-minibuffer question nil map)))
         (this-command this-command)
         (real-this-command real-this-command)
         (enable-recursive-minibuffers t)
         (overriding-text-conversion-style nil))
    (unwind-protect
        (progn
          (when (fboundp 'set-text-conversion-style)
            (set-text-conversion-style text-conversion-style))
          (if show-help (rmc--read-with-help show read) (funcall read)))
      (when (buffer-live-p buf)
        (let ((kill-buffer-quit-windows t))
          (kill-buffer buf))))
    (assq answer choices)))

(provide 'rmc)

;;; rmc.el ends here
