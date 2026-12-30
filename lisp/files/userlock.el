;;; userlock.el --- handle file access contention between multiple users  -*- lexical-binding: t -*-

;; Copyright (C) 1985-1986, 2001-2026 Free Software Foundation, Inc.

;; Author: Richard King
;; (according to authors.el)
;; Maintainer: emacs-devel@gnu.org
;; Keywords: internal
;; Package: emacs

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

;; This file is autoloaded to handle certain conditions
;; detected by the file-locking code within Emacs.
;; The two entry points are `ask-user-about-lock' and
;; `ask-user-about-supersession-threat'.

;;; Code:

(eval-when-compile (require 'cl-lib))

;;;###autoload
(put 'create-lockfiles 'safe-local-variable 'booleanp)

(define-error 'file-locked "File is locked" 'file-error)

;;;###autoload
(defun ask-user-about-lock (file opponent)
  "Ask user what to do when he wants to edit FILE but it is locked by OPPONENT.
This function has a choice of three things to do:
  do (signal \\='file-locked (list FILE OPPONENT))
    to refrain from editing the file
  return t (grab the lock on the file)
  return nil (edit the file even though it is locked).
You can redefine this function to choose among those three alternatives
in any way you like."
  (discard-input)
  (save-window-excursion
    (let ((choices `(?s ?q ?p ?S ?Q ?P ?\C-g ??))
          prompt short-opponent short-file answer)
      (setq short-file
	    (if (> (length file) 22)
		(concat "..." (substring file (- (length file) 22)))
	      file))
      (setq short-opponent
	    (if (> (length opponent) 25)
		(save-match-data
		  (string-match " (pid [0-9]+)" opponent)
		  (concat (substring opponent 0 13) "..."
			  (match-string 0 opponent)))
	      opponent))
      (setq prompt (format-message
                    (substitute-command-keys
                     "%s locked by %s: (\\`s', \\`q', \\`p', \\`?')? ")
                    short-file short-opponent))
      (while (null answer)
	(when noninteractive
          (signal 'file-locked (list file opponent "Cannot resolve lock conflict in batch mode")))
        (let ((tem (prog1 (downcase (let ((help-form '(userlock--lock-help))) (read-char-choice prompt choices t)))
		     (setq quit-flag nil))))
	  (setq answer (assoc tem '((?s . t)
				    (?q . yield)
				    (?\C-g . yield)
				    (?p . nil)
				    (?? . help))))
	  (cond ((null answer)
		 (beep)
                 (message (substitute-command-keys
                           "Please type \\`q', \\`s', or \\`p'; or \\`?' for help"))
		 (sit-for 3))
		((eq (cdr answer) 'help)
		 (ask-user-about-lock-help)
		 (setq answer nil))
		((eq (cdr answer) 'yield)
		 (signal 'file-locked (list file opponent))))))
      (cdr answer))))

(defun userlock--lock-help ()
  "What the answers to `ask-user-about-lock' do."
  (substitute-command-keys
   "It has been detected that you want to modify a file that someone else has
already started modifying in Romacs.

You can <\\`s'>teal the file; the other user becomes the
  intruder if (s)he ever unmodifies the file and then changes it again.
You can <\\`p'>roceed; you edit at your own (and the other user's) risk.
You can <\\`q'>uit; don't modify this file."))

(defun ask-user-about-lock-help ()
  (userlock--show-help (userlock--lock-help)))

(defun userlock--show-help (text)
  "Show TEXT in the help window."
  (with-output-to-temp-buffer "*Help*"
    (with-current-buffer standard-output
      (insert text)
      (help-mode))))

(defvar userlock-inhibit-questions nil
  "Non-nil means an edit of a buffer whose file changed on disk is an error.
Bound while Lisp runs for a program, whose edits the user is not to answer
for.")

(define-error 'file-supersession nil 'file-error)

;;;###autoload
(defun userlock--signal-changed (filename action)
  "Signal that FILENAME changed on disk, for a program that would ACTION."
  (signal 'file-supersession
          (list (format-message "File changed on disk; revert the buffer (`revert-buffer'), \
or to save over the file call `set-visited-file-modtime' and %s again" action)
                filename)))

(defun userlock--visitor (filename)
  "Return the buffer visiting FILENAME, by its truename, that is concerned.
The one whose text the current buffer shows comes before any other."
  (let* ((base (or (buffer-base-buffer) (current-buffer)))
         (truename (buffer-local-value 'buffer-file-truename base)))
    (if (and truename (equal (expand-file-name truename) (expand-file-name filename)))
        base
      (find-buffer-visiting filename))))

(defun userlock--check-content-unchanged (filename)
  (with-demoted-errors "Unchanged content check: %S"
    ;; Even tho we receive `filename', we know that `filename' refers
    ;; to the current buffer's file.
    (cl-assert (or (null buffer-file-truename) ; temporary buffer
                   (equal (expand-file-name filename)
                          (expand-file-name buffer-file-truename))))
    ;; Note: rather than read the file and compare to the buffer, we could save
    ;; the buffer and compare to the file, but for encrypted data this
    ;; wouldn't work well (and would risk exposing the data).
    (save-restriction
      (widen)
      (let ((buf (current-buffer))
            (cs buffer-file-coding-system)
            (start (point-min))
            (end (point-max)))
        ;; FIXME: To avoid a slow `insert-file-contents' on large or
        ;; remote files, it'd be good to include file size in the
        ;; "visited-modtime" check.
        (when (with-temp-buffer
                (let ((coding-system-for-read cs)
                      (non-essential t))
                  (insert-file-contents filename))
                (when (= (buffer-size) (- end start)) ;Minor optimization.
                  (= 0 (let ((case-fold-search nil))
                         (compare-buffer-substrings
                          buf start end
                          (current-buffer) (point-min) (point-max))))))
          ;; We know that some buffer visits FILENAME, because our
          ;; caller (see lock_file) verified that.  Thus, we set the
          ;; modtime in that buffer, to cater to use case where the
          ;; file is about to be written to from some buffer that
          ;; doesn't visit any file, like a temporary buffer.
          (let ((buf (userlock--visitor filename)))
            (when buf  ; If we cannot find the visiting buffer, punt.
              (with-current-buffer buf
                (set-visited-file-modtime))))
          'unchanged)))))

(declare-function auto-revert-active-p "autorevert" ())
(declare-function auto-revert-buffer "autorevert" (buf))
(defvar auto-revert-notify-modified-p)

(defun userlock--revert-due (filename)
  "Revert the buffer visiting FILENAME now if auto-revert would soon.
Return nil if it is modified, not auto-reverted or could not be.
If the current buffer shows its text, the edit about to be made there has
lost its place: signal `file-supersession'.  Else the file is about to be
written from elsewhere, and the write goes on."
  (when-let* (((featurep 'autorevert))
              (visitor (userlock--visitor filename)))
    (let (tick shown)
      (with-current-buffer visitor
        (when (and (not (buffer-modified-p)) (auto-revert-active-p))
          (setq tick (buffer-chars-modified-tick)
                auto-revert-notify-modified-p t)
          (save-match-data (auto-revert-buffer visitor))
          ;; The file can have changed once more by now.
          (setq shown (verify-visited-file-modtime visitor))))
      (when (and tick (eq visitor (or (buffer-base-buffer) (current-buffer)))
                 (or shown (/= tick (buffer-chars-modified-tick visitor))))
        (signal 'file-supersession (list "File reverted" filename)))
      shown)))

;;;###autoload
(defun userlock--ask-user-about-supersession-threat (filename)
  ;; Called from filelock.c.
  (unless (or (and files--agreed-stamp
                   (equal files--agreed-stamp (files--stamp filename)))
              (userlock--check-content-unchanged filename)
              (userlock--revert-due filename))
    (ask-user-about-supersession-threat filename)))

;;;###autoload
(defun ask-user-about-supersession-threat (filename)
  "Ask a user who is about to modify an obsolete buffer what to do.
This function has two choices: it can return, in which case the modification
of the buffer will proceed, or it can (signal \\='file-supersession (file)),
in which case the proposed buffer modification will not be made.

You can rewrite this to use any criterion you like to choose which one to do.
The buffer in question is current when this function is called."
  (when (or noninteractive inhibit-interaction userlock-inhibit-questions)
    (userlock--signal-changed filename "edit"))
  (discard-input)
  ;; The edit goes on at the positions it was asked with: no timer may
  ;; revert the text meanwhile, which an indirect buffer shares.
  (let ((buffer (current-buffer)))
    (with-current-buffer (or (buffer-base-buffer) buffer)
      (inhibit-auto-revert
        (with-current-buffer buffer
          (userlock--ask-about-supersession filename))))))

(defun userlock--ask-about-supersession (filename)
  "Ask whether to edit this buffer though FILENAME changed on disk.
Return if so, else signal `file-supersession'."
  (save-window-excursion
    (let ((prompt
           (format (substitute-command-keys
                    "%s changed on disk; \
edit anyway? (\\`y', \\`n', \\`r' or \\`?') ")
                   (file-name-nondirectory filename)))
          (choices '(?y ?n ?r ??))
          answer)
      (while (null answer)
        ;; `help-char' says this over the whole question, however long the name.
        (setq answer (let ((help-form '(userlock--supersession-help))) (read-char-choice prompt choices)))
        (cond ((eq answer ??)
               (ask-user-about-supersession-help)
               (setq answer nil))
              ((eq answer ?r)
               ;; Ask for confirmation if buffer modified
               (revert-buffer nil (not (buffer-modified-p)))
               (signal 'file-supersession
                       (list "File reverted" filename)))
              ((eq answer ?n)
               (signal 'file-supersession
                       (list "File changed on disk" filename)))
              ((eq answer ?y))
              (t (setq answer nil))))
      (message
       "File on disk now will become a backup file if you save these changes.")
      (setq buffer-backed-up nil))))

(defun userlock--supersession-help ()
  "What the answers to `userlock--ask-about-supersession' do."
  (substitute-command-keys
   "You want to modify a buffer whose disk file has changed
since you last read it in or saved it with this buffer.

If you say \\`y' to go ahead and modify this buffer,
you risk ruining the work of whoever rewrote the file.
If you say \\`r' to revert, the contents of the buffer are refreshed
from the file on disk.
If you say \\`n', the change you started to make will be aborted.

Usually, you should type \\`r' to get the latest version of the
file, then make the change again."))

(defun ask-user-about-supersession-help ()
  (userlock--show-help (userlock--supersession-help)))

;;;###autoload
(defun userlock--handle-unlock-error (error)
  "Report an ERROR that occurred while unlocking a file."
  (when create-lockfiles
    (display-warning
     '(unlock-file)
     ;; There is no need to explain that this is an unlock error because
     ;; ERROR is a `file-error' condition, which explains this.
     (message "%s, ignored" (error-message-string error))
     :warning)))

;;; userlock.el ends here
