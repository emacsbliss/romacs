;;; romacs-mail-point.el --- The mail a command acts on  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Mail views are drawn again as mail comes, and can then have another mail
;; under point than the one the user saw there.  So each window has the name
;; of the mail that was at its point when a command last finished in it, or
;; when the view was first drawn.  With another there, `romacs-mail-point'
;; signals an error that names it, and has it seen: the next command acts.
;; How point moved does not matter, nor who drew the view.  A command given up as
;; it reads ends here too, and has nothing seen (`romacs-mail-point-keep').  Nor is
;; a mail seen that a draw left in another window, or a draw cut short
;; left in any window, until point has been on another.
;;
;; A command that rids a view of its mail goes to the next one itself.  Only
;; what a filter's own answer shows may take the seen mail's place unasked.
;;
;; While a menu is open, or as it closes, a command that leaves the mail at
;; point may have worked the menu alone: it has nothing seen.

;;; Code:

(declare-function romacs-list-rows-keep-place "romacs-list-rows" (window &optional now))

(defvar-local romacs-mail-point-function nil
  "Function of no argument returning the mail at point, or nil:
\(NAME WHAT ABOUT), WHAT commands act on and ABOUT to tell the user.")
(defvar-local romacs-mail-point-row-function #'identity
  "Function of a mail's name: the row it is in here, nil when in none.")
(defvar-local romacs-mail-point-refuses-function #'ignore
  "Function of no argument: why no mail here may be acted on now, or nil.")
(defvar-local romacs-mail-point--seen nil
  "What each window's user saw at its point: (NAME REQUEST NEW LEFT), by window.
The answer to REQUEST may take its place; NEW while the command that asked
runs.  LEFT is the replacement at point after a draw in another window,
under a prompt or cut short.  What t has is for windows with none.")

(defvar-local romacs-mail-point-keep-function #'romacs-list-rows-keep-place
  "Function of a window that shows this view: a function that has it there again,
on its mail, however the view was drawn meanwhile.")
(defvar-local romacs-mail-point--kept nil
  "Whether a window was put back here (`romacs-mail-point-keep') and no command
has begun since.")

(defvar-local romacs-mail-point--menu nil
  "What a menu opened here has under it, until the command that closes it ends:
\(NAME . OPEN), the mail at point as the current command began.")

(defun romacs-mail-point-name (&optional window)
  "The name of the mail at point, or at WINDOW's."
  (save-excursion
    (when window (goto-char (window-point window)))
    (car (funcall romacs-mail-point-function))))

(defun romacs-mail-point--see (window &rest seen)
  "Have SEEN be what WINDOW's user saw."
  (puthash window seen romacs-mail-point--seen))

(defun romacs-mail-point--same-p (was name)
  "Whether the mails WAS and NAME are one, or in one row."
  (or (equal was name)
      (when-let* ((row (funcall romacs-mail-point-row-function was)))
        (equal row (funcall romacs-mail-point-row-function name)))))

(defun romacs-mail-point--window ()
  "The selected window when it shows this buffer, and that is guarded."
  (and romacs-mail-point--seen (eq (window-buffer) (current-buffer)) (selected-window)))

(defun romacs-mail-point ()
  "The mail at point, for a command to act on.
Signal a `user-error' when there is none or the view refuses, or when it is not
the one that was seen in this window: then it is from now on."
  (when-let* ((why (funcall romacs-mail-point-refuses-function))) (user-error "%s" why))
  (romacs-mail-point--checked))

(defvar romacs-mail-point-observe-only nil "Non-nil to check the guard without acknowledging a replacement.")

(defun romacs-mail-point--checked ()
  "The mail at point, if that is the one seen; else signal so."
  (pcase-let* ((`(,name ,what ,about) (or (funcall romacs-mail-point-function) (user-error "No message here")))
               (window (romacs-mail-point--window))
               (was (car (and window (or (gethash window romacs-mail-point--seen) (gethash t romacs-mail-point--seen))))))
    (unless (or (null was) (romacs-mail-point--same-p was name))
      (unless romacs-mail-point-observe-only (romacs-mail-point--see window name))
      (user-error "Point is on another mail now: %s.  Repeat to act on it" (or about name)))
    what))

(defun romacs-mail-point-check ()
  "Signal an error if there is mail here not seen."
  (when (romacs-mail-point-name) (romacs-mail-point--checked)))

(defun romacs-mail-point--menu-opens ()
  "Refuse a menu for mail not seen, and note what this one is opened on."
  (romacs-mail-point-check)
  (setq romacs-mail-point--menu (cons (romacs-mail-point-name) t)))

(defun romacs-mail-point--menu-closes ()
  "Have the command that closes the menu be the last one under it."
  (when romacs-mail-point--menu (setcdr romacs-mail-point--menu nil)))

(defun romacs-mail-point--begins ()
  "Note that a command begins, and under a menu the mail at point then."
  (setq romacs-mail-point--kept nil)
  (when romacs-mail-point--menu (setcar romacs-mail-point--menu (romacs-mail-point-name))))

(defun romacs-mail-point--menu-only-p ()
  "Whether the command that ends may have worked a menu alone."
  (and romacs-mail-point--menu (equal (car romacs-mail-point--menu) (romacs-mail-point-name))))

(defun romacs-mail-point-await (request)
  "Let the answer to REQUEST take the place of the mail seen here, once."
  (when-let* ((window (romacs-mail-point--window)))
    (romacs-mail-point--see window (car (gethash window romacs-mail-point--seen)) request t)))

(defun romacs-mail-point-reset (&optional name)
  "Forget what was seen here: that was NAME, or nothing yet."
  (clrhash romacs-mail-point--seen)
  (when name (romacs-mail-point--see t name)))

(defun romacs-mail-point-keep (window)
  "A function that has WINDOW, which shows this view, there again, once what is
to be typed over it is given up.  That shows its user no other mail: they still
saw the one they did, and are told if point cannot be on that."
  (let ((view (current-buffer)) (back (funcall romacs-mail-point-keep-function window))
        (saw (romacs-mail-point-saved window)) (left (nth 3 (gethash window romacs-mail-point--seen))))
    (lambda ()
      (funcall back)
      (when (and saw (buffer-live-p view) (window-live-p window))
        (with-current-buffer view
          ;; The mail may have gone while reading.  A pending row tells us nothing yet.
          (let ((name (romacs-mail-point-name window)))
            (romacs-mail-point--see window saw nil nil
                                    (if name (unless (romacs-mail-point--same-p saw name) name) left)))
          (setq romacs-mail-point--kept t))))))

(defun romacs-mail-point-chosen ()
  "Have the mail at point be seen as this command ends, though its window was put
back in it: the user took what was typed, and with it what is selected."
  (when-let* ((window (romacs-mail-point--window)) (seen (gethash window romacs-mail-point--seen)) ((nth 3 seen)))
    (romacs-mail-point--see window (car seen)))
  (setq romacs-mail-point--kept nil))

(defun romacs-mail-point-saved (&optional window)
  "The name of the mail a restart is to come back to: the one seen here, in
WINDOW or one that shows this view."
  (or (car (gethash (or window (get-buffer-window nil t)) romacs-mail-point--seen))
      (car (gethash t romacs-mail-point--seen))
      (romacs-mail-point-name window)))

(defun romacs-mail-point--after (seen name event request same)
  "New record for SEEN after EVENT, or nil to leave it alone.
NAME is at point, SAME if still on the same row.  A draw can precede
its REQUEST's callback.  A cut that left another mail revokes that leave."
  (pcase-let ((`(,was ,awaited ,new ,left) seen))
    (cond ((and request (eq awaited request)) (list (or name was)))
          ((null name) nil)
          ((null was) (unless (eq event 'cut) (list name awaited)))
          (same (when left (list was awaited new)))
          ((eq event 'cut) (list was nil nil name))
          ((and (memq event '(background prompt)) (not (equal left name))) (list was awaited new name)))))

(defun romacs-mail-point--windows (event &optional request)
  "Note each window after EVENT, a command, draw or cut.
A command can add a new window.  Only a draw can answer REQUEST."
  (when romacs-mail-point--seen
    (let* ((before (gethash t romacs-mail-point--seen))
           (origin (minibuffer-selected-window)) (here (or origin (selected-window))))
      (dolist (window (get-buffer-window-list nil nil t))
        (let* ((seen (or (gethash window romacs-mail-point--seen) before))
               (was (car seen))
               (kind (cond ((not (eq event 'draw)) event)
                           ((not (eq window here)) 'background)
                           (origin 'prompt)
                           (t 'draw))))
          (unless (and was (eq event 'command))
            (let* ((name (romacs-mail-point-name window))
                   (same (and was name (or (nth 3 seen) (memq kind '(background prompt cut))) (romacs-mail-point--same-p was name)))
                   (next (romacs-mail-point--after seen name kind request same)))
              (when next (puthash window next romacs-mail-point--seen)))))))))

(defun romacs-mail-point-drawn (&optional request)
  "Note what each window has at point after a draw, possibly for REQUEST.
Neither selecting a window nor quitting a prompt accepts a replacement."
  (romacs-mail-point--windows 'draw request))

(defun romacs-mail-point--cut ()
  "Guard replacements in every window after a draw cut short."
  (romacs-mail-point--windows 'cut))

(defun romacs-mail-point-seen ()
  "Have the mail at point be seen, and what no window's user saw yet.
Each command ends with this; Lisp that moves point and then acts calls it."
  (romacs-mail-point--windows 'command)
  (let ((menu-only (romacs-mail-point--menu-only-p)))
    ;; This command closed it.
    (unless (cdr romacs-mail-point--menu) (setq romacs-mail-point--menu nil))
    (when-let* ((window (romacs-mail-point--window))
                ;; The command an argument is for is still to come.
                ((null prefix-arg))
                ;; A macro that starts runs this hook before its first key.
                ((not (and executing-kbd-macro (eql executing-kbd-macro-index 0)))))
      (pcase-let* ((`(,was ,request ,new ,left) (gethash window romacs-mail-point--seen))
                   (name (romacs-mail-point-name)) (left (and left (or (null name) (equal left name)) left)))
        ;; With no row there, the last one that was stays the one seen.
        (romacs-mail-point--see window (or (and (not (or menu-only romacs-mail-point--kept left)) name) was)
                                (and new request) nil left)))))

(defun romacs-mail-point-guard (function)
  "Have commands here act on the mail seen alone.
FUNCTION is the view's `romacs-mail-point-function'."
  (setq romacs-mail-point-function function
        romacs-mail-point--seen (make-hash-table :test #'eq :weakness 'key)
        romacs-mail-point--menu nil)
  (add-hook 'pre-command-hook #'romacs-mail-point--begins nil t)
  (add-hook 'post-command-hook #'romacs-mail-point-seen nil t)
  (add-hook 'romacs-list-rows-cut-hook #'romacs-mail-point--cut nil t)
  ;; A menu is a command too, and its keys act on what it was opened on.
  (add-hook 'keymap-popup-open-hook #'romacs-mail-point--menu-opens nil t)
  (add-hook 'keymap-popup-exit-hook #'romacs-mail-point--menu-closes nil t))

(provide 'romacs-mail-point)
;;; romacs-mail-point.el ends here
