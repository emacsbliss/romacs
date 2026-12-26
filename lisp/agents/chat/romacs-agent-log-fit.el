;;; romacs-agent-log-fit.el --- What a chat draws to its windows' width  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Prose wraps where a window ends.  A table, a tool's row and a thought are
;; drawn for the columns there are: those the narrowest window that shows the
;; chat gives its text, a page's (`romacs-agent-log-width') in one as wide as
;; its frame.  Each such piece
;; holds in `romacs-agent-log-fit' the function that fits it: called with a
;; place in it and the width, it returns where the piece ends then.
;;
;; At a new width what the windows show is fitted first, the rest at idle.

;;; Code:

(require 'cl-lib)
(require 'romacs-agent-log-core)

(defconst romacs-agent-log-fit-widest 240
  "The most columns of a line a chat keeps to cut to its windows' width: no
window is taken as wider, and RET shows all of it.")

(defvar romacs-agent-log-fit-rows-function #'ignore
  "Called in a chat fitted to a new width, to fit what waits under its
transcript: romacs-agent-log-queue.el.")

(defvar-local romacs-agent-log-fit--target nil
  "The chat's last width requested for fitting.")
(defvar-local romacs-agent-log-fit--next nil
  "Where the idle pass resumes, nil when it has finished.")
(defvar-local romacs-agent-log-fit--timer nil
  "The idle timer for the next slice.")

(defun romacs-agent-log-fit--set-page (option columns)
  "Set OPTION, the width of a chat's page, to COLUMNS, in the chats there are
too: a shown one is fitted now, another when a window shows it."
  (set-default-toplevel-value option columns)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when romacs-agent-log--end
        (setq-local romacs-measure columns)
        (when (get-buffer-window buffer 'visible) (romacs-agent-log-fit))))))

(defcustom romacs-agent-log-width 100
  "The columns of a chat's page: its prose, tables, cards and composer
take no more, and what a chat cuts, a tool's row or a thought, is cut to
them.  A narrower window leaves fewer, and one beside another takes what
it has (`romacs-measure')."
  :type 'natnum :group 'romacs-agent :set #'romacs-agent-log-fit--set-page)

(defun romacs-agent-log-fit--window-width ()
  "The columns the narrowest window gives the text, beside its line numbers,
or the last layout width when hidden, the page's for a chat no window
showed yet."
  (if-let* ((windows (get-buffer-window-list nil nil t)))
      (apply #'min (mapcar #'window-max-chars-per-line windows))
    (or romacs-agent-log-fit--target romacs-measure romacs-agent-log-width)))

(defun romacs-agent-log-fit-to (width)
  "Take the current chat, which no window shows, as fitted to WIDTH columns."
  (setq romacs-agent-log-fit--target width))

(defun romacs-agent-log-fit-width ()
  "The columns a piece may take: the narrowest window showing the chat."
  (max 20 (romacs-agent-log-fit--window-width)))

(defun romacs-agent-log-fit-known-width ()
  "The columns the chat was last fitted to, read off its windows only when
it never was: what streams asks often."
  (or romacs-agent-log-fit--target (romacs-agent-log-fit-width)))

(defun romacs-agent-log-fit--one (from to width)
  "Fit the first piece in FROM..TO to WIDTH and return its new end, or nil."
  (when-let* (((< from to)) (at (text-property-not-all from to 'romacs-agent-log-fit nil)))
    (funcall (get-text-property at 'romacs-agent-log-fit) at width)))

(defun romacs-agent-log-fit--range (span width)
  "Fit every piece in SPAN to WIDTH, following its moving end."
  (let ((at (car span)) (end (copy-marker (min (cdr span) romacs-agent-log--end) t)))
    (unwind-protect
        (while (setq at (romacs-agent-log-fit--one at end width)))
      (set-marker end nil))))

(defun romacs-agent-log-fit--span (from above below)
  "The logical lines from ABOVE before FROM through BELOW after it."
  (save-excursion
    (goto-char from)
    (forward-line (- above))
    (cons (point) (progn (goto-char from) (forward-line below) (point)))))

(defun romacs-agent-log-fit--shown (window width)
  "Fit the lines WINDOW could show at WIDTH, also around its point."
  (save-restriction
    (widen)
    (let* ((height (window-body-height window))
           (start (romacs-agent-log-fit--span (window-start window) height (* 2 height)))
           (point (romacs-agent-log-fit--span (window-point window) height height)))
      (if (and (<= (car start) (cdr point)) (<= (car point) (cdr start)))
          (romacs-agent-log-fit--range
           (cons (min (car start) (car point)) (max (cdr start) (cdr point))) width)
        ;; A replacement later in the buffer leaves the earlier span's positions.
        (when (< (car start) (car point))
          (cl-rotatef start point))
        (romacs-agent-log-fit--range start width)
        (romacs-agent-log-fit--range point width)))))

(defun romacs-agent-log-fit--before-redisplay (window)
  "Fit what WINDOW reaches while the pass at the current width is pending."
  ;; A start moved beyond the span or a deferred tree-sitter frame can draw an old width until redisplay or idle.
  (when (and romacs-agent-log-fit--next
             (= romacs-agent-log-fit--target (romacs-agent-log-fit-width)))
    (romacs-agent-log-fit--shown window romacs-agent-log-fit--target)))

(defun romacs-agent-log-fit--cancel ()
  "Stop this chat's pending pass and remove its redisplay hook."
  (when romacs-agent-log-fit--timer (cancel-timer romacs-agent-log-fit--timer))
  (when romacs-agent-log-fit--next (set-marker romacs-agent-log-fit--next nil))
  (setq romacs-agent-log-fit--timer nil romacs-agent-log-fit--next nil)
  (remove-hook 'pre-redisplay-functions #'romacs-agent-log-fit--before-redisplay t))

(defun romacs-agent-log-fit--schedule ()
  (setq romacs-agent-log-fit--timer
        (run-with-idle-timer (time-add (or (current-idle-time) 0) 0.01) nil
                             #'romacs-agent-log-fit--slice (current-buffer))))

(defun romacs-agent-log-fit--slice (buffer)
  "Fit another short slice in BUFFER, stopping for pending input."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq romacs-agent-log-fit--timer nil)
      (if (not (get-buffer-window buffer 'visible))
          (progn
            (setq romacs-agent-log-fit--target nil)
            (romacs-agent-log-fit--cancel))
        (save-restriction
          (widen)
          (let ((deadline (+ (float-time) 0.002)))
            (while (and romacs-agent-log-fit--next (not (input-pending-p))
                        (< (float-time) deadline))
              (if-let* ((next (romacs-agent-log-fit--one
                               romacs-agent-log-fit--next romacs-agent-log--end
                               romacs-agent-log-fit--target)))
                  (set-marker romacs-agent-log-fit--next next)
                (romacs-agent-log-fit--cancel)))))
        (when romacs-agent-log-fit--next (romacs-agent-log-fit--schedule))))))

(defun romacs-agent-log-fit (&rest _)
  "At a new width fit the shown spans, then schedule a pass at idle."
  (when romacs-agent-log--end
    (let ((width (romacs-agent-log-fit-width)))
      (unless (eql width romacs-agent-log-fit--target)
        (romacs-agent-log-fit--cancel)
        (setq romacs-agent-log-fit--target nil)
        (dolist (window (get-buffer-window-list nil nil 'visible))
          (romacs-agent-log-fit--shown window width))
        (let ((inhibit-quit t))
          (save-restriction
            (widen)
            (setq romacs-agent-log-fit--next (copy-marker (point-min) t)))
          (add-hook 'pre-redisplay-functions #'romacs-agent-log-fit--before-redisplay nil t)
          (romacs-agent-log-fit--schedule)
          (setq romacs-agent-log-fit--target width))
        (funcall romacs-agent-log-fit-rows-function)))))

(defun romacs-agent-log-fit--beside-numbers (window &rest _)
  "Fit the chat where WINDOW's line numbers may take other columns: they
were switched on or off, or it starts at another line."
  (let ((start (and display-line-numbers (window-start window))))
    (unless (eql start (window-parameter window 'romacs-agent-log-fit-start))
      (set-window-parameter window 'romacs-agent-log-fit-start start)
      (romacs-agent-log-fit))))

(defun romacs-agent-log-fit-setup ()
  "Keep the current chat fitted to the columns its windows give it."
  (add-hook 'window-size-change-functions #'romacs-agent-log-fit nil t)
  ;; A narrower pane can leave the chat without resizing any pane still in it.
  (add-hook 'window-configuration-change-hook #'romacs-agent-log-fit nil t)
  (add-hook 'pre-redisplay-functions #'romacs-agent-log-fit--beside-numbers nil t)
  (add-hook 'window-scroll-functions #'romacs-agent-log-fit--beside-numbers nil t)
  (add-hook 'kill-buffer-hook #'romacs-agent-log-fit--cancel nil t)
  (add-hook 'change-major-mode-hook #'romacs-agent-log-fit--cancel nil t))

(defun romacs-agent-log-fit-again ()
  "Fit all of the current chat anew, whatever its width was."
  (when romacs-agent-log--end
    (romacs-agent-log-fit--cancel)
    (setq romacs-agent-log-fit--target nil)
    (if (get-buffer-window-list nil nil 'visible)
        (romacs-agent-log-fit)
      (save-restriction
        (widen)
        (romacs-agent-log-fit--range
         (cons (point-min) romacs-agent-log--end)
         (romacs-agent-log-fit-width))))))

(provide 'romacs-agent-log-fit)
;;; romacs-agent-log-fit.el ends here
