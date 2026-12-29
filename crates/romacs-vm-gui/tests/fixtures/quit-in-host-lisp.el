;;; quit-in-host-lisp.el --- A quit in Lisp the session itself runs -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Loaded by quit_in_host_lisp.rs into a windowed session, which QUIT_CASE
;; tells what to do: a function on that hook signals `quit' once, or fails
;; at every call, or runs away until a key ends it, and the session says in
;; quit-result what it did afterwards.

;;; Code:

(defun quit-test-say (what)
  "Add WHAT to the result, a line of its own."
  (write-region (concat what "\n") nil (expand-file-name "quit-result" (getenv "HOME")) t 'silent))

(defvar quit-test-hook nil "The hook the case quits in.")

(defun quit-test-quit (&rest _)
  "Leave the hook, then signal `quit'.  A session that runs on says so."
  (remove-hook quit-test-hook #'quit-test-quit)
  (quit-test-say "quit")
  (run-with-timer 1 nil (lambda () (quit-test-say "alive") (kill-emacs 0)))
  (signal 'quit nil))

(defun quit-test-in (hook change)
  "Quit in HOOK, which CHANGE makes due."
  (setq quit-test-hook hook)
  (add-hook hook #'quit-test-quit)
  (funcall change))

(defvar quit-test-runs 0 "How often `quit-test-fail' ran.")

(defun quit-test-fail (&rest _)
  "Fail, by an error and a quit in turn, never with the same words."
  (setq quit-test-runs (1+ quit-test-runs))
  (if (= 0 (% quit-test-runs 2)) (signal 'quit nil)
    (error "Failure %d" quit-test-runs)))

(defun quit-test-count ()
  "Say whether `quit-test-fail' was reported, and whether it runs on and on."
  (let ((runs quit-test-runs))
    (quit-test-say
     (with-current-buffer (messages-buffer)
       (format "said %s" (pcase (how-many "Failure\\|Quit during" (point-min) (point-max))
                           (1 "once") (n n)))))
    (run-with-timer 1 nil (lambda ()
                            (quit-test-say (if (< (- quit-test-runs runs) 20) "idle" "again and again"))
                            (kill-emacs 0)))))

;; A function held once it left a message.

(defun quit-test-speak (&rest _)
  "Leave a message, once, and the hook to `quit-test-fail'."
  (remove-hook 'pre-redisplay-functions #'quit-test-speak)
  (add-hook 'pre-redisplay-functions #'quit-test-fail)
  (message "A message"))

(defun quit-test-wait (&rest _)
  "Leave a message, then at the next call wait while a timer and a filter fail."
  (setq quit-test-runs (1+ quit-test-runs))
  (pcase quit-test-runs
    (1 (message "A message"))
    (2 (run-with-timer 0.1 nil #'error "Failure in a timer")
       (make-process :name "quit-test" :command '("echo" "x")
                     :filter (lambda (&rest _) (message "Failure in a filter")))
       (sleep-for 0.5))))

(defvar quit-test-ran nil "Whether `quit-test-run-away' ran.")

(defvar quit-test-silence 0
  "How many seconds `quit-test-run-away' runs before it says so.")

(defvar quit-test-rest nil
  "What `quit-test-run-away' does for its ten seconds, if not run.")

(defun quit-test-run-away (&optional start)
  "Run for ten seconds at the first call, and say how that ended.
Say so at the second.  START, a position, is text to call fontified."
  (cond ((not quit-test-ran)
         (setq quit-test-ran t)
         (let ((end (+ (float-time) 10))
               (how "ended early"))
           (unwind-protect
               (progn (while (< (float-time) (+ end -10 quit-test-silence)))
                      (quit-test-say "runs away")
                      (if quit-test-rest (funcall quit-test-rest)
                        (while (< (float-time) end)))
                      (setq how "ran on"))
             (quit-test-say how))))
        ((eq quit-test-ran t)
         (setq quit-test-ran 'twice)
         (quit-test-say "runs again")))
  (when start (put-text-property start (point-max) 'fontified t))
  "")

(defvar quit-test-keys nil "How many C-g were read as keys, in a case that counts them.")

(defun quit-test-count-keys ()
  "Count each C-g read as a key."
  (setq quit-test-keys 0)
  (keymap-global-set "C-g" (lambda () (interactive) (setq quit-test-keys (1+ quit-test-keys)))))

(defvar quit-test-echoed "nothing" "The last message the echo area showed.")

(defun quit-test-watch-echo ()
  "Keep what the echo area shows: the next key clears it."
  (run-with-timer 0 0.05 (lambda () (setq quit-test-echoed (or (current-message) quit-test-echoed)))))

(defun quit-test-set-aside-p ()
  "Whether this buffer's display does without something, and the log says so.
The echo area may not: a second C-g read as a key says \"Quit\" over it."
  (and romacs-set-aside
       (with-current-buffer (messages-buffer)
         (save-excursion
           (goto-char (point-min))
           (search-forward "turn its mode off and on" nil t)))))

(defun quit-test-usable (turn start)
  "Say that the session is usable, and what it set aside and shows.
The window should still start at START.  Then TURN the case's mode off and
on, and leave."
  (quit-test-say
   (concat (if quit-test-keys (format "%d C-g read, " quit-test-keys) "")
           (if (quit-test-set-aside-p) "set aside, " "")
           (if (= (window-start) start) "" "start lost, ")
           "usable"))
  (funcall turn nil)
  (run-with-timer 0.5 nil turn t)
  (run-with-timer 1 nil #'kill-emacs 0))

(defun quit-test-shown (turn)
  "Call TURN with t in a buffer on screen: it turns the case's mode on.
F7 then says whether the session is usable.  No quit enters the debugger."
  (setq debug-on-quit t
        debugger (lambda (&rest _) (quit-test-say "debugger")))
  (switch-to-buffer (get-buffer-create "quit-shown"))
  (dotimes (_ 200) (insert "Some text\n"))
  (goto-char (point-min))
  (let ((start (pos-bol 100)))
    (keymap-global-set "<f7>" (lambda ()
                                (interactive)
                                (keymap-global-set "<f7>" #'ignore)
                                (run-with-timer 0.5 nil #'quit-test-usable turn start)))
    (set-window-start nil start))
  (funcall turn t))

(defun quit-test-early (turn)
  "As `quit-test-shown' of TURN, with no call long enough to be stuck."
  (setq romacs--set-aside-after 3600)
  (quit-test-shown turn))

(defun quit-test-header-line (on)
  "Have a header line that runs away, if ON."
  (setq header-line-format (and on '((:eval (quit-test-run-away))))))

(defvar romacs--set-aside-after)

(defun quit-test-pane-header (on)
  "Have the default pane header show a form that runs away, if ON."
  (unless (bound-and-true-p romacs-pane-header-mode) (quit-test-say "no pane header"))
  (setq-local mode-line-misc-info (and on '((:eval (quit-test-run-away))))))

(defun quit-test-command ()
  "Expand a mode line that runs away, inside a command.
A C-g left over would be the next key."
  (interactive)
  (keymap-global-set "C-g" (lambda () (interactive) (quit-test-say "another C-g")))
  (let ((how "command quit"))
    (unwind-protect
        (progn (format-mode-line '((:eval (quit-test-run-away))))
               (setq how "command went on"))
      (quit-test-say how))))

(defun quit-test-in-command (on)
  "Have `quit-test-command' run by a key, if ON."
  (when on
    (setq debug-on-quit nil)
    (keymap-global-set "<f8>" #'quit-test-command)
    (setq unread-command-events '(f8))))

(defun quit-test-fontify (start)
  "Run away at START, and signal a quit again as `jit-lock-function' does."
  (condition-case err
      (quit-test-run-away start)
    (quit (signal (car err) (cdr err)))))

(defun quit-test-fontification (on)
  "Have a fontification function that runs away, if ON."
  (setq-local fontification-functions (and on '(quit-test-fontify)))
  (when on (put-text-property (point-min) (point-max) 'fontified nil)))

(defun quit-test-draw (start)
  "Fontify from START, slowly but surely."
  (quit-test-say "draws")
  (let ((end (+ (float-time) 0.9))) (while (< (float-time) end)))
  (put-text-property start (point-max) 'fontified t)
  (quit-test-say "drawn"))

(defun quit-test-slow (on)
  "Have a slow fontification function, if ON, the first time."
  (when (and on (not fontification-functions))
    (setq-local fontification-functions '(quit-test-draw))
    (put-text-property (point-min) (point-max) 'fontified nil)))

(defun quit-test-woken-mode ()
  "A mode that runs away the first time."
  (interactive)
  (text-mode)
  (quit-test-run-away))

(defun quit-test-split ()
  "Say what the echo area last showed, split the window and leave."
  (quit-test-say quit-test-echoed)
  (split-window)
  (run-with-timer 1 nil #'kill-emacs 0))

(defun quit-test-wake ()
  "Show a buffer a restart left without its mode, whose mode runs away.
F7 then says what the echo area last showed, and splits the window onto it."
  (require 'warm-restart-buffer)
  (with-current-buffer (get-buffer-create "quit-woken")
    (warm-restart--defer-modes '(:mode quit-test-woken-mode) nil))
  (keymap-global-set "<f7>" (lambda ()
                              (interactive)
                              (keymap-global-set "<f7>" #'ignore)
                              (run-with-timer 0.5 nil #'quit-test-split)))
  (switch-to-buffer "quit-woken"))

(defun quit-test-for-a-second ()
  "Run for a second at the first call, say how that ended and leave."
  (unless quit-test-ran
    (setq quit-test-ran t)
    (let ((end (1+ (float-time)))
          (how "ended early"))
      (unwind-protect
          (progn (while (< (float-time) end))
                 (setq how "ran on"))
        (quit-test-say how)
        (run-with-timer 1 nil #'kill-emacs 0))))
  "")

(defun quit-test-terminal ()
  "Show a terminal that takes C-g itself.
Its header line runs for a second once the terminal has shown one, begun too
soon after the key for other Lisp on screen to be ended by it instead."
  (require 'romacs-term)
  (setq romacs-keeper-enabled nil)
  (setopt romacs-term-keymap-exceptions (remove "C-g" romacs-term-keymap-exceptions))
  (let ((shell (make-temp-file "quit-test-cat" nil nil "#!/bin/sh\nexec cat\n")))
    (set-file-modes shell #o700)
    (with-current-buffer (romacs-term shell)
      (setq header-line-format '((:eval (quit-test-after-c-g))))))
  (run-with-timer 1 nil #'quit-test-say "waits"))

(defun quit-test-after-c-g ()
  "Run for a second if the buffer shows a C-g."
  (if (save-excursion (goto-char (point-min)) (search-forward "^G" nil t)) (quit-test-for-a-second) ""))

(defun quit-test-start ()
  "Run the case QUIT_CASE names, counting C-g keys if that starts with one-."
  (let ((case (getenv "QUIT_CASE")))
    (when (string-prefix-p "one-" case) (quit-test-count-keys))
    (quit-test-case (string-remove-prefix "one-" case))))

(defun quit-test-shown-case (case)
  "Run CASE, one of Lisp on screen that runs until a key ends it."
  (quit-test-watch-echo)
  (pcase case
    ("command" (quit-test-shown #'quit-test-in-command))
    ("header-line" (quit-test-early #'quit-test-header-line))
    ("pane-header" (quit-test-early #'quit-test-pane-header))
    ("fontification" (quit-test-early #'quit-test-fontification))
    ("sleep"
     (setq quit-test-rest (lambda () (sleep-for 10)))
     (quit-test-early #'quit-test-header-line))
    ("process"
     (setq quit-test-rest (lambda () (accept-process-output (start-process "quit-test" nil "sleep" "20") 10)))
     (quit-test-early #'quit-test-header-line))
    ("slow" (quit-test-shown #'quit-test-slow))
    ("wake" (quit-test-wake))
    ("terminal" (quit-test-terminal))
    ("stuck-pane-header"
     (setq quit-test-silence 1.2)
     (quit-test-shown #'quit-test-pane-header))
    ("stuck-header-line"
     (setq quit-test-silence 1.2)
     (quit-test-shown #'quit-test-header-line))
    ("stuck-fontification"
     (setq quit-test-silence 1.2)
     (quit-test-shown #'quit-test-fontification))))

(defun quit-test-case (case)
  "Run CASE."
  (pcase case
    ("pre-redisplay"
     (quit-test-in 'pre-redisplay-functions (lambda () (force-mode-line-update t))))
    ("window-change"
     (quit-test-in 'window-buffer-change-functions
                   (lambda () (switch-to-buffer (get-buffer-create "quit-other")))))
    ("echo-area"
     (quit-test-in 'romacs-echo-area-functions (lambda () (message "A message"))))
    ("failing"
     (display-buffer (messages-buffer))
     (add-hook 'pre-redisplay-functions #'quit-test-fail)
     (run-with-timer 1 nil #'quit-test-count))
    ("failing-later"
     (add-hook 'pre-redisplay-functions #'quit-test-speak)
     (run-with-timer 1 nil #'quit-test-count))
    ("waiting"
     (add-hook 'pre-redisplay-functions #'quit-test-wait)
     (run-with-timer 2 nil #'quit-test-count))
    ("shutdown"
     (setq quit-test-hook 'kill-emacs-hook)
     (add-hook 'kill-emacs-hook (lambda () (quit-test-say "next function")) t)
     (add-hook 'kill-emacs-hook #'quit-test-quit)
     (signal-process (emacs-pid) 'TERM))
    (_ (quit-test-shown-case case))))

(run-with-timer 1 nil #'quit-test-start)

;;; quit-in-host-lisp.el ends here
