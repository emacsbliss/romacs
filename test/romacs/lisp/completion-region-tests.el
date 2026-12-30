;;; completion-region-tests.el --- Region transitions and placement  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Exercise the owner's transitions and key dispatch without a display.

;;; Code:

(require 'ert)
(require 'romacs-complete)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'completion-region-test-support))

(defun completion-region-tests--eglot-wait (wait)
  (require 'eglot)
  (romacs-capf-tests--with-source
    (let ((calls 0) changed)
      (cl-letf (((symbol-function 'eglot-server-capable) #'always)
                ((symbol-function 'eglot--current-server-or-lose) #'always)
                ((symbol-function 'eglot--CompletionParams) #'ignore)
                ((symbol-function 'eglot--request)
                 (lambda (_ method params &rest _)
                   (when (and (eq method wait) (not changed))
                     (save-excursion (goto-char 6) (delete-char 1) (insert " "))
                     (setq changed t))
                   (if (eq method :completionItem/resolve) params
                     (let ((line (if (= (cl-incf calls) 1) 1 0)) (start (if (= calls 1) 2 8)))
                       `(:isIncomplete :json-false :items
                         [(:label "alpha" :data t :sortText "a"
                           :textEdit (:range (:start (:line ,line :character ,start)
                                              :end (:line ,line :character ,(1+ start)))
                                      :newText "alpha()"))
                          (:label "atom" :sortText "b")]))))))
        (setq completion-at-point-functions '(eglot-completion-at-point))
        (insert "first\n  a\nsecond\n")
        (goto-char 10)
        (add-hook 'before-change-functions #'eglot--before-change nil t)
        (cl-letf (((symbol-function 'eglot--signal-textDocument/didChange) #'ignore))
          (execute-kbd-macro (kbd "C-M-i"))
          (when completion-region--timer (timer-event-handler completion-region--timer))
          (execute-kbd-macro (kbd "TAB")))
        (should changed)
        (should (equal (buffer-string) (if (eq wait :completionItem/resolve)
                                           "first   alpha\nsecond\n" "first   alpha()\nsecond\n")))))))

(ert-deftest completion-region-eglot-wait-list ()
  (completion-region-tests--eglot-wait :textDocument/completion))

(ert-deftest completion-region-eglot-wait-resolve ()
  (completion-region-tests--eglot-wait :completionItem/resolve))

(ert-deftest completion-region-queued-movement ()
  (pcase-dolist (`(,keys ,name) '(("C-n" "alpha") ("C-n C-n" "alpine") ("C-p" "alpine")))
    (romacs-capf-tests--with-source
      (insert "a")
      (execute-kbd-macro (kbd (concat "C-M-i l " keys " RET")))
      (should (equal (buffer-string) name)))))

(ert-deftest completion-region-typed-away-choice ()
  (romacs-capf-tests--with-source
    (insert "$ a")
    (setq completion-at-point-functions
          (list (lambda () (list (+ (line-beginning-position) 2) (point) '("alpha" "alpine" "atom")))))
    (execute-kbd-macro (kbd "C-M-i C-n l"))
    (save-excursion (goto-char 1) (insert "output\n"))
    (call-interactively (key-binding (kbd "RET")))
    (should (equal (buffer-string) "output\n$ al\n"))))

(ert-deftest completion-region-failed-refresh ()
  (romacs-capf-tests--with-source
    (let (fail)
      (setq completion-at-point-functions
            (list (lambda ()
                    (list (1- (point)) (point)
                          (completion-table-dynamic
                           (lambda (_) (if fail (error "Server gone") '("alpha" "atom"))))))))
      (insert "$ a")
      (execute-kbd-macro (kbd "C-M-i C-n"))
      (should (equal (romacs-capf--candidate) "atom"))
      (save-excursion (goto-char 1) (insert "output\n"))
      (setq fail t)
      (should-error (completion-region-step 'timer))
      (execute-kbd-macro (kbd "RET"))
      (should (equal (buffer-string) "output\n$ a"))
      (execute-kbd-macro (kbd "RET"))
      (should (equal (buffer-string) "output\n$ a\n")))))

(ert-deftest completion-region-quit-during-refresh ()
  (romacs-capf-tests--with-source
    (let (refresh)
      (setq completion-at-point-functions
            (list (lambda ()
                    ;; C-g interrupts running Lisp before keyboard-quit can close the region.
                    (when refresh (signal 'quit nil))
                    (list (1- (point)) (point) '("alpha" "atom")))))
      (insert "$ a")
      (execute-kbd-macro (kbd "C-M-i C-n"))
      (should (equal (romacs-capf--candidate) "atom"))
      (save-excursion (goto-char 1) (insert "output\n"))
      (setq refresh t)
      (should (condition-case nil (progn (completion-region-step 'timer) nil) (quit t)))
      (execute-kbd-macro (kbd "RET"))
      (should (equal (buffer-string) "output\n$ a\n")))))

(ert-deftest completion-region-user-edit-elsewhere ()
  (romacs-capf-tests--with-source
    (use-local-map
     (define-keymap "<f6>" (lambda () (interactive) (save-excursion (goto-char 1) (insert "> ")))))
    (insert "$ a")
    (completion-in-region 3 4 '("alpha" "atom"))
    (execute-kbd-macro (kbd "C-n <f6> RET"))
    (should (equal (buffer-string) "> $ a\n"))))

(ert-deftest completion-region-window-buffer-changed ()
  (romacs-capf-tests--with-source
    (insert "a")
    (execute-kbd-macro (kbd "C-M-i"))
    (romacs--run-window-change-functions)
    (should shown)
    (with-temp-buffer
      (set-window-buffer nil (current-buffer))
      (romacs--run-window-change-functions)
      (should-not shown)
      (should-not (eq (key-binding (kbd "C-n")) #'romacs-capf-next)))))

(ert-deftest completion-region-unmatched-tab ()
  (dolist (key '("TAB" "<tab>"))
    (romacs-capf-tests--with-source
      (use-local-map (define-keymap "TAB" (lambda () (interactive) (insert " tab"))))
      (insert "a")
      (execute-kbd-macro (kbd (concat "C-M-i z " key)))
      (should (equal (buffer-string) "az tab")))))

(ert-deftest romacs-capf-elisp-function-note ()
  (romacs-capf-tests--with-source
    (emacs-lisp-mode)
    (setq completion-at-point-functions '(elisp-completion-at-point))
    (insert "(string-trim")
    (execute-kbd-macro (kbd "C-M-i"))
    (with-current-buffer (car shown)
      (should (string-match-p "string-trim +Trim STRING" (buffer-string))))))

(ert-deftest romacs-capf-count-shares-a-row ()
  (romacs-capf-tests--with-source
    (let ((completion-extra-properties (list :annotation-function (lambda (_) "Return a list of names in order"))))
      (completion-in-region 1 1 '("air" "bat" "cat" "dog" "eel" "fox")))
    (with-current-buffer (car shown)
      (should (= (count-lines 1 (point-max)) 4))
      (should (string-search "1–4/6" (buffer-string)))
      (should (string-search "air  Return a list of names in order" (buffer-string))))
    (execute-kbd-macro (kbd "C-p"))
    (with-current-buffer (car shown)
      (should (string-search "fox" (buffer-string)))
      (should (string-search "3–6/6" (buffer-string))))))

(ert-deftest romacs-capf-name-width-stays-through-scrolling ()
  (romacs-capf-tests--with-source
    (completion-in-region 1 1 '("air" "bat" "cat" "dog" "eel" "flamingo"))
    (let ((width (plist-get (cdr shown) :columns)))
      (should (< width 20))
      (execute-kbd-macro (kbd "C-p"))
      (should (= width (plist-get (cdr shown) :columns))))))

(ert-deftest romacs-capf-room-for-notes ()
  (let ((romacs-capf--window (selected-window)) romacs-capf--side)
    (cl-letf (((symbol-function 'romacs-capf--bounds) (lambda () '(50 50 75)))
              ((symbol-function 'romacs-chrome-window-edges) (lambda (&rest _) '(10 20 980 420)))
              ((symbol-function 'romacs-chrome-bottom) (lambda (&rest _) 440))
              ((symbol-function 'frame-char-width) (lambda (&rest _) 10))
              ((symbol-function 'romacs-popup-room) (lambda (_) '(94 . 12))))
      (should (> (nth 2 (romacs-capf--room)) 80)))))

(ert-deftest romacs-capf-refit-keeps-side-while-a-row-fits ()
  (let ((romacs-capf--window (selected-window)) romacs-capf--side
        (line (frame-char-height)) (border (romacs-popup-padding 'card)) bottom)
    (cl-letf (((symbol-function 'romacs-capf--bounds) (lambda () (list 20 500 bottom)))
              ((symbol-function 'romacs-chrome-top) (lambda (&rest _) 0))
              ((symbol-function 'romacs-chrome-window-edges) (lambda (&rest _) '(10 20 980 590)))
              ((symbol-function 'romacs-chrome-bottom) (lambda (&rest _) 600)))
      (setq bottom (- 590 romacs-floater-card-gap (* 2 border) line) romacs-capf--side 'below)
      (should (= (nth 3 (romacs-capf--room)) 1))
      (should (eq romacs-capf--side 'below))
      (setq bottom (1+ bottom))
      (should (romacs-capf--room))
      (should (eq romacs-capf--side 'above)))))

(defun completion-region-tests--opening ()
  (let ((completion-in-region--data (list 'new)) (completion-region--state '(shown)))
    (completion-region--finish (list 'old) 'invalid)
    (should (equal completion-region--state '(shown)))
    (should (eq (car (completion-region--next '(running) 'invalid)) 'close)))
  (dolist (trace '(((replace replace) (displayed keep))
                   ((open match) (late retry) (accept nil) (timer resume) (1 take))
                   ((open match) (late retry) (post narrow) (2 expand)
                    (edited retry) (post narrow) (1 draw) (accept take))
                   ((open match) (2 expand) (edited retry) (occupied nil)
                    (post narrow) (timer nil) (edited retry) (timer resume) (0 close))
                   ((open match) (2 expand) (edited retry) (post narrow)
                    (2 draw) (displayed keep) (timer refit) (displayed keep) (accept take))))
    (let ((state '(stale)) (opening t))
      (pcase-dolist (`(,event ,expected) trace)
        (let ((next (completion-region--next state event (and (numberp event) opening))))
          (should (eq expected (car next)))
          (when next (setq state (cdr next)))
          (when (eq event 'edited) (setq opening nil)))))))

(defun completion-region-tests--events ()
  "Read the owner's event patterns so a new event needs a trace."
  (with-temp-buffer
    (insert-file-contents (locate-library "completion-region.el"))
    (goto-char (point-min))
    (search-forward "(defun completion-region--next ")
    (search-forward "(pcase event")
    (backward-char (length "(pcase event"))
    (let (events)
      (dolist (clause (cddr (read (current-buffer))) events)
        (let ((pattern (car clause)))
          (dolist (case (if (eq (car-safe pattern) 'or) (cdr pattern) (list pattern)))
            (push (pcase case
                    ((pred numberp) case)
                    ('(pred numberp) 2)
                    (_ (should (eq (car case) 'quote)) (cadr case)))
                  events)))))))

(defun completion-region-tests--return (state chosen)
  "Check both the decision and the binding after each prefix."
  (let* ((step (completion-region--next state 'return))
         (map (completion-region--keymap state nil))
         (key (and map (lookup-key map (kbd "RET")))))
    (pcase (car step)
      ('pass (should-not chosen) (should-not key))
      ((or 'dismiss 'consume)
       (should chosen)
       (should (eq key (if (eq (car step) 'consume) #'ignore #'romacs-capf-cancel)))
       (when (eq (car state) 'shown) (should (eq chosen 'missed)))
       (should (eq (car (completion-region--next (cdr step) 'return)) 'pass)))
      ((or 'take 'refresh)
       (should (eq key #'romacs-capf-accept))
       (should-not (memq (car state) '(lost searching)))
       (should (stringp chosen))
       (should (equal chosen (cdr state)))
       (should (eq (eq (car step) 'take) (eq (car state) 'shown))))
      (_ (ert-fail step)))))

(defun completion-region-tests--inputs (phase)
  (if (eq phase 'running)
      '(done gone replaced invalid displaced pending leave failed late edited empty searching hidden)
    (append '(output move typed tab click wheel post reposition timer)
            (when (memq phase '(stale retrying queued waiting)) '(delayed)))))

(defun completion-region-tests--walk (seen state chosen trace &optional previous)
  "Track the last visible name or refused movement independently of STATE."
  (let* ((phase (car state)) (depth (length trace))
         (key (list state chosen (eq previous 'retrying))))
    (unless (eq phase 'running) (completion-region-tests--return state chosen))
    (when (and state (not (eq phase 'lost)) (< depth (gethash key seen 6)))
      (puthash key depth seen)
      (dolist (event (completion-region-tests--inputs phase))
        (let* ((other (if (equal chosen "atom") "alpha" "atom"))
               (step (pcase event
                       ('done (completion-region--next state 'displayed (and (stringp chosen) chosen)))
                       ('gone (completion-region--next state 'displayed))
                       ('replaced (completion-region--next state 'displayed other))
                       (_ (completion-region--next state event (and (eq event 'displaced) previous)))))
               (next (cdr step)) (action (car step)) (want chosen))
          (ert-info ((format "%S %S -> %S" (reverse (cons event trace)) state step))
            (pcase event
              ((or 'typed 'leave 'reposition) (setq want nil))
              ('hidden (setq want 'missed))
              ('move
               (if (eq action 'use)
                   (let ((moving (cdr (completion-region--next state 'select))))
                     (setq want other next (cdr (completion-region--next moving 'selected other))))
                 (unless (memq action '(pass search)) (setq want 'missed))))
              ((or 'gone 'replaced 'invalid 'empty 'failed) (when want (setq want 'missed)))
              ('post
               (when (stringp chosen) (should (eq action 'check)))
               (when (eq action 'narrow)
                 (let ((queue (completion-region--next next 'queued)))
                   (should (eq (car queue) 'schedule))
                   (setq next (cdr queue)))))
              ('displaced (when (eq previous 'retrying) (should-not (eq action 'retry)))))
            (when (and (memq event '(typed output delayed displaced late edited))
                       (not (eq phase 'waiting)) (not (memq action '(close dismiss))))
              (should (eq action 'retry)))
            (unless (eq action 'pass)
              (completion-region-tests--walk seen next want (cons event trace) phase))))))))

(ert-deftest completion-region-return-traces ()
  (let ((unseen (completion-region-tests--events))
        (next (symbol-function 'completion-region--next))
        (seen (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'completion-region--next)
               (lambda (state event &optional value)
                 (setq unseen (delq event unseen))
                 (funcall next state event value))))
      (completion-region-tests--opening)
      (dolist (choice '("atom" nil))
        (completion-region-tests--walk seen (cons 'shown choice) choice nil)))
    (should-not unseen)))

(provide 'completion-region-tests)
;;; completion-region-tests.el ends here
