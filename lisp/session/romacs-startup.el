;;; romacs-startup.el --- GUI session support -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:

;; What a GUI session sets up before the user's init: the launch faces and
;; the questions asked on quitting.

;;; Code:

;; As in bindings.el, allow a buffer's process indicator to use :eval.
(put 'mode-line-process 'risky-local-variable t)
;; The default face's font: Iosevka at 14 points, which Romacs ships and
;; registers for itself (assets/fonts, ledger/divergences VM2-FONT-BUNDLED), so
;; every way of starting a session gets it without a launcher saying so;
;; its colours, and every other face's, are the stock theme's
;; (etc/themes/default-theme.el, lisp/ui/themes/romacs-theme.el).
(defface default '((t (:family "Iosevka" :height 140))) "The launch font.")
(defface romacs-comment '((t (:inherit font-lock-comment-face))) "A dim annotation.")
(defface romacs-code '((t (:inherit font-lock-string-face))) "Source shown as text.")
(defface romacs-result '((t (:inherit font-lock-constant-face))) "An evaluation's result.")
(setq romacs-gui-quit-requested nil)
;; Pending confirmation consumes future GUI keys, not read-string's macro input.
(defvar romacs-gui-pending nil
  "The quit question asked and not yet answered, (BUFFER . MAP): where it was
asked, and the map that takes its answers there, or nil.")
(declare-function romacs-checkpoint--clear "romacs-checkpoint-write" ())
(defun romacs-gui-dirty-p ()
  (and (or buffer-file-name buffer-offer-save) (buffer-modified-p)))
(defun romacs-gui-echo (text)
  "Show TEXT in the echo area, unlogged.
It is the echo area's message, which the host shows and keeps until the
next command (crates/romacs-vm-gui/src/echo.rs): text put in the
minibuffer's buffer behind its back is erased by the next idle pass."
  (let ((message-log-max nil)) (message "%s" text)))
(declare-function romacs-popup-dismiss "romacs-popup" (&optional buffer))
(declare-function romacs-layer-question "romacs-layer" (text))
(defun romacs-gui-confirm-quit (&optional mail dirty)
  "Ask to confirm the quit with `y'/`n' in the current buffer, above its maps.
MAIL warns of outgoing mail, DIRTY of unsaved changes as well.
A menu taking keys is dismissed first: its map over every key would take
the answer.  The question shows until `romacs-gui-answer-no', which every
answer runs.  The answers are taken only once it shows: an error before
that leaves nothing for a `y' to consent to."
  (when (fboundp 'romacs-popup-dismiss) (romacs-popup-dismiss))
  (when romacs-gui-pending (romacs-gui-answer-no))
  (let ((question
         (substitute-command-keys
          (concat
           (and mail "Mail is still being sent and may be lost. ")
           (cond ((and (fboundp 'romacs-term-any-running-p) (romacs-term-any-running-p))
                  "Running terminals exist; close processes and discard changes?")
                 ((and mail (not dirty)) "Quit Romacs anyway?")
                 ((eq dirty 'offered) "Modified buffers exist; discard unsaved changes?")
                 (t "Modified file buffers exist; discard unsaved changes?"))
           " (\\`y'/\\`n'; \\`C-g' cancels)"))))
    (when (fboundp 'romacs-layer-question) (romacs-layer-question question))
    ;; `y' discards the text: what silences messages must not hide this.
    (let ((inhibit-message nil)) (romacs-gui-echo question)))
  (let ((map (make-sparse-keymap)) (buffer (current-buffer)))
    ;; Any other key cancels the question before it is looked up
    ;; (presentation.rs), so one that still comes here is an answer typed
    ;; under another layout: refused, whatever a search or a mode below makes
    ;; of it, it is tried as its Latin letter.
    (pcase-dolist (`(,key . ,command) '(([121] . romacs-gui-answer-yes) ([110] . romacs-gui-answer-no)
                                        ([7] . romacs-gui-answer-no) ([t] . undefined)))
      (define-key map key (list 'menu-item "" command
                                :filter (lambda (command) (and (eq (current-buffer) buffer) command)))))
    (setq romacs-gui-pending (cons buffer map))
    (add-hook 'pre-command-hook #'romacs-gui--cancel-unless-answered)
    (internal-push-keymap map 'overriding-terminal-local-map)))
(defun romacs-gui--cancel-unless-answered ()
  "Cancel the quit question before a command that does not answer it.
A command the user remapped an answer to is one.
The host does so before a key is looked up, but not in the command loop
of a prompt or a recursive edit."
  (let ((answers '(romacs-gui-answer-yes romacs-gui-answer-no)))
    (unless (or (memq this-command answers) (memq this-original-command answers))
      (romacs-gui-answer-no))))
(defun romacs-gui-answer-no ()
  (interactive)
  (remove-hook 'pre-command-hook #'romacs-gui--cancel-unless-answered)
  (when romacs-gui-pending
    (let ((pending romacs-gui-pending))
      (setq romacs-gui-pending nil)
      (when (fboundp 'romacs-layer-question) (romacs-layer-question nil))
      (internal-pop-keymap (cdr pending) 'overriding-terminal-local-map)))
  (romacs-gui-echo "Cancelled"))
(defun romacs-gui--cancel-pending-unless (answer)
  "Cancel a pending confirmation before a command runs.
A confirmation belongs only to the next answer in the buffer that asked:
keep it when ANSWER is non-nil and that buffer is current."
  (when (and romacs-gui-pending
             (not (and answer (eq (current-buffer) (car romacs-gui-pending)))))
    (romacs-gui-answer-no)))
(defun romacs-gui-answer-yes ()
  (interactive)
  (let ((pending romacs-gui-pending))
    (romacs-gui-answer-no)
    (when pending (romacs-gui-quit-confirmed))))
(defun romacs-gui-quit-confirmed ()
  "End the session at the GUI's next turn, its unsaved text let go: the
crash checkpoint holding it goes too (romacs-checkpoint-write.el), as
this end runs no `kill-emacs-hook'.  C-g, with a disk that does not
answer, ends the wait for that, not the quit."
  (unwind-protect (when (fboundp 'romacs-checkpoint--clear) (romacs-checkpoint--clear))
    (setq romacs-gui-quit-requested t)))
(defun romacs-gui-application-quit ()
  "Answer a native quit before the interrupted key read continues."
  (when romacs-gui-pending (romacs-gui-answer-no))
  (romacs-gui-quit)
  (when romacs-gui-pending
    (unwind-protect
        (let* ((typed (read-event (current-message)))
               (answer (or (romacs-latin-key typed) typed)))
          (cond ((eq answer ?y) (romacs-gui-answer-yes))
                ((and typed (not (memq answer '(?n 7))))
                 (setq unread-command-events (cons typed unread-command-events)))))
      (when romacs-gui-pending (romacs-gui-answer-no))))
  (when romacs-gui-quit-requested (kill-emacs)))
(declare-function romacs-mail-sending-p "romacs-mail-send" ())
(declare-function romacs-layer-toast "romacs-layer" (text &optional kind))
(defun romacs-gui--quit-behind-prompt ()
  "Say that the open prompt must end before the session can.
Say it in the prompt where the selected frame shows it.  Its frame may be
another, or closed: the echo area is not drawn while a prompt is open, so
a toast then names the command that ends it."
  (let ((prompt (active-minibuffer-window)))
    (if (and prompt (eq (window-frame prompt) (selected-frame)))
        (with-current-buffer (window-buffer prompt)
          (minibuffer-message "End this prompt, then quit"))
      (let ((text (substitute-command-keys
                   "A prompt is still open: \\[abort-recursive-edit] ends it, then quit")))
        (message "%s" text)
        (when (fboundp 'romacs-layer-toast) (romacs-layer-toast text))))))
(defun romacs-gui-quit ()
  "Ask before quitting with unsaved changes, running terminals or outgoing mail.
A prompt would hide the question and take its answer as text: with one
open, only say that it must end first."
  (interactive)
  (if (> (minibuffer-depth) 0)
      (romacs-gui--quit-behind-prompt)
    (let ((buffers (buffer-list)) (dirty nil)
          (mail (and (not noninteractive) (fboundp 'romacs-mail-sending-p) (romacs-mail-sending-p))))
      (while buffers
        (with-current-buffer (car buffers)
          (when (romacs-gui-dirty-p) (setq dirty (if buffer-file-name (or dirty t) 'offered))))
        (setq buffers (cdr buffers)))
      (if (or dirty mail (and (fboundp 'romacs-term-any-running-p) (romacs-term-any-running-p)))
          (romacs-gui-confirm-quit mail dirty)
        (romacs-gui-quit-confirmed)))))
;; M-x has nothing to answer, and GNU's name for quitting.
(put 'romacs-gui-answer-yes 'completion-predicate 'ignore)
(put 'romacs-gui-answer-no 'completion-predicate 'ignore)
(put 'romacs-gui-quit 'completion-predicate 'ignore)
