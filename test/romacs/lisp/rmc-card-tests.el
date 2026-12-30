;;; rmc-card-tests.el --- The pages of a question's help card  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'rmc)

(ert-deftest rmc-card-pages-have-no-empty-edge ()
  (should (equal (rmc--card-pages '("" "a" "" "b" "c" "" "" "d" "e" "") 3)
                 '(("a" "" "b") ("c") ("d" "e"))))
  (should (equal (rmc--card-pages '("a" "b" "c" "d" "e") 3) '(("a" "b" "c") ("d" "e"))))
  (should (equal (rmc--card-pages '("a" "" "") 2) '(("a")))))

;; Red when a short page pulls the row that turns the pages up.
(ert-deftest rmc-card-foot-stays-on-every-page ()
  (let ((pages '(("a" "b") ("c") ("d" "e"))))
    (dotimes (page 3)
      (let ((rows (rmc--card-page pages page 3 ??)))
        (should (= (length rows) 3))
        (should (get-text-property 0 'rmc-turn (nth 2 rows))))))
  ;; No row is made up where the card has none to spare, nor in a card of one page.
  (should (= (length (rmc--card-page '(("a" "b" "c") ("d")) 1 2 ??)) 2))
  (should (equal (rmc--card-page '(("a")) 0 5 ??) '("a"))))

;; Red when a narrow room hides a key that answers, or all of the question.
(ert-deftest rmc-narrow-question-says-every-key ()
  (let ((kinds (mapcar (lambda (key) (list key (format "kind %c" key))) (string-to-list "fvgmnace"))))
    (dolist (rows '(2 3))
      (cl-loop for columns from 24 to 60
               for said = (rmc--question "Find by kind" kinds (list columns rows))
               for shown = (rmc--refuse said t)
               do (should (string-match-p "\\`[^ \n]" said))
               do (should (rmc--fits-p shown columns rows))
               do (dolist (kind kinds) (should (string-match-p (format "\\_<%c\\_>" (car kind)) (substring shown (rmc--cursor shown)))))
               do (should (string-match-p "\\?\\(?:.help\\)? *\\'" said))))))

;; Red when a question is laid out for more columns than its box has: the rows
;; that wrap then push its last one, with the keys, out of sight.
(ert-deftest rmc-tall-question-has-the-room-of-its-box ()
  (require 'romacs-complete-panel)
  (let ((column (frame-char-width)))
    (with-temp-buffer
      (insert (rmc--question (concat "Provider error:\n" (apply #'concat (make-list 14 "  at handler (service/file.js:120:33)\n")) "Retry?")
                             '((?y "yes") (?n "no"))))
      (cl-letf (((symbol-function 'romacs--minibuffer-host) (lambda (_) (selected-frame)))
                ((symbol-function 'romacs-complete--prompt-room) (lambda (_) (* 140 column)))
                (romacs-complete-center-width 0.4))
        (let ((box (/ (romacs-complete--prompt-box (romacs-complete--measure-prompt (current-buffer) column (* 140 column)) (* 140 column) column) column)))
          (should (< box 70))
          (should (< (car (rmc--prompt-room)) box)))
        (goto-char (point-max))
        (insert (make-string 80 ?x))
        (should (> (car (rmc--prompt-room)) 80))))))

;; Red when the cut joins the start of one line to the end of another, which
;; reads as a line that was never there: a file nobody named, in one to delete.
(ert-deftest rmc-tall-question-is-cut-between-lines ()
  (cl-flet ((said (question columns rows)
              (let ((lines (split-string (substring-no-properties (rmc--question question '((?y "yes") (?n "no")) (list columns rows))) "\n")))
                (should (<= (length (rmc--card-rows lines columns)) rows))
                lines)))
    (let* ((steps (cl-loop for i from 1 to 14 collect (format "  at step%d (file%d.js:%d)" i (* 7 i) (* 31 i))))
           (trace (concat "Provider error:\n" (string-join steps "\n") "\nRetry?")))
      (cl-loop for rows from 4 to 12 for lines = (said trace 60 rows)
               do (should (member "…" lines))
               do (dolist (line lines) (should (or (member line steps) (string-match-p "\\`\\(?:Provider error:\\'\\|…\\'\\|Retry\\? \\)" line))))))
    ;; The outer lines are cut where they are, also with none between them.
    (let ((two "Delete prod/2026/december/billing/items.db\n       test/2026/december/billing/cache.db?"))
      (pcase-let ((`(,above ,below) (said two 42 2)))
        (should (string-match-p "\\`Delete prod/2026.*…\\'" above))
        (should (string-match-p "\\`….*billing/cache\\.db\\? +y" below)))
      (should (string-match-p "\\`Delete prod/2026.*items\\.db… +y" (car (said two 80 1)))))
    ;; Lines wider than the room fill it, each with what is left of it.
    (let ((lines (said (concat "Provider error:\n" (make-string 900 ?a) "\n" (make-string 900 ?b) "\nRetry?") 134 9)))
      (should (< 700 (length (string-join lines))))
      (dolist (line lines) (should-not (string-match-p "a.*b" line))))
    ;; One long line still keeps both its ends.
    (should (string-match-p "\\`File projx+…x* ?open\\? +y"
                            (string-join (said (concat "File proj" (make-string 90 ?x) " open?") 30 2) " ")))))

;; Red when a question under another says keys, which the other takes, or has
;; none after it: also laid out again meanwhile, and however a drawing ends.
(ert-deftest rmc-question-under-another-says-no-key ()
  (let ((choices '((?y "yes") (?n "no"))) said fail)
    (cl-letf (((symbol-function 'rmc--card-p) #'always))
      (cl-flet ((ask (name inner)
                  (rmc--with-help name choices nil nil
                                  (lambda (_ &optional refused)
                                    (push (cons name refused) said)
                                    (pcase fail ('nil) ('gone (throw 'gone nil)) (_ (signal fail nil))))
                                  (lambda (_) (funcall inner)))))
        (dolist (inner (list #'ignore (lambda () (signal 'quit nil))
                             (lambda () (run-hook-with-args 'text-scale-mode-hook))
                             (lambda () (ask "Third?" #'ignore))))
          (dolist (broken '(nil error quit gone))
            (dolist (back '(nil t))
              (setq said nil fail nil)
              (let ((inhibit-message t) debug-on-error)
                (catch 'gone
                  (condition-case nil
                      (ask "Outer?" (lambda ()
                                      (unless back (setq fail broken))
                                      (ask "Inner?" (lambda () (setq fail nil) (funcall inner) (when back (setq fail broken))))))
                    ((error quit) nil))))
              (let ((outer (seq-filter (lambda (at) (equal (car at) "Outer?")) said)))
                (should-not (cdar outer))
                (should (cdr outer))
                (dolist (at (cdr outer)) (should (eq (cdr at) 'under))))
              (should-not rmc--asking))))))))

(defvar romacs-layer--question)

;; Red when a refusal outlasts a key that was obeyed, or is back at a redraw.
(ert-deftest rmc-refusal-ends-with-the-next-key ()
  (let* ((choices '((?y "yes") (?n "no"))) (keys (list ?x ?\C-v ?y)) said
         (say (lambda (_ &optional refused) (push (and refused t) said) nil)))
    (cl-letf (((symbol-function 'rmc--card-p) #'always) ((symbol-function 'ding) #'ignore)
              ((symbol-function 'rmc--read-key)
               (lambda (_) (run-hooks 'text-scale-mode-hook) (push (pop keys) said) (car said))))
      (rmc--with-help "Sure?" choices nil nil say (lambda (show) (rmc--ask-with-keys choices say show nil))))
    (pcase-let ((`(,_ ,refused ,obeyed) (seq-split (reverse (delete-consecutive-dups said)) 2)))
      (should (equal refused '(t ?\C-v)))
      (should (equal obeyed '(nil ?y))))))

;; Red when a question's recursive edit says how it ends by a question that waits.
(ert-deftest rmc-edit-hint-waits-for-the-first-question ()
  (let ((rmc--edit-said "C-M-c returns") log)
    (cl-letf (((symbol-function 'rmc--card-p) #'always)
              ((symbol-function 'rmc--follow-question) (lambda (&rest _) #'ignore))
              ((symbol-function 'romacs-layer-toast-hide-text) (lambda (_) (push 'away log)))
              ((symbol-function 'message) (lambda (&rest _) (push 'hint log))))
      (rmc--while-asking #'ignore #'ignore
                         (lambda ()
                           (rmc--while-asking #'ignore #'ignore (lambda () (push 'third log)) #'ignore)
                           (push 'second log))
                         #'ignore))
    (should (equal (reverse log) '(away third second hint)))))

(defvar rmc-tests--choices)
(declare-function rmc-tests--ask-wide "ext:rmc-tests" (&rest question))

;; Red when what a setup hook asks first, in a minibuffer or by key, shows this
;; question's words or keys, or this one lacks them after or is left in a buffer.
(ert-deftest rmc-question-waits-for-its-own-setup ()
  (require 'rmc-tests (expand-file-name "rmc-tests" (file-name-directory (ert-test-file-name (ert-running-test)))))
  (dolist (inner (list (lambda () (read-string "Name: "))
                       (lambda () (read-multiple-choice "Inner?" '((?n "no") (?y "yes"))))
                       (lambda ()
                         (with-minibuffer-selected-window
                           (let ((read-char-choice-use-read-key t)) (read-multiple-choice "Inner?" '((?n "no") (?y "yes"))))))))
    (with-temp-buffer
      (insert "A document")
      (save-window-excursion
        (switch-to-buffer (current-buffer))
        (pcase-let* ((minibuffer-setup-hook (cons (lambda () (when (= (minibuffer-depth) 1) (funcall inner))) minibuffer-setup-hook))
                     (`(,answer ,_ ,states ,_) (rmc-tests--ask-wide [f8 ?n return f8 ?z f8 ?a] "Outer?" rmc-tests--choices)))
          (should (equal (car answer) ?a))
          (dolist (state (butlast states 2)) (should-not (string-search "Outer?" (or (nth 3 state) ""))))
          (should (string-match-p "\\`Outer\\? .*a all .*not a choice" (nth 3 (car (last states)))))
          (should-not (overlays-in (point-min) (point-max))))))))

;; Red when a question whose layout fails as it comes back stays dim or away
;; while it takes the keys, or is laid out for another that changed no room, or
;; one that a setup hook asks first has it said in the buffer of that.
(ert-deftest rmc-question-is-back-without-a-layout ()
  (let ((choices '((?y "yes") (?n "no"))) (inhibit-message t))
    (with-temp-buffer
      (insert "Outer? ")
      (setq-local cursor-type 'box)
      (cl-letf* (((symbol-function 'minibuffer-prompt-end) #'point-max)
                 ((symbol-function 'rmc--prompt-room) (lambda (&rest _) '(60 2)))
                 ((symbol-function 'rmc--refit-prompt) #'ignore)
                 (say (rmc--say-in-minibuffer "Outer?" choices))
                 (shown (lambda () (list cursor-type (mapcar (lambda (over) (list (overlay-get over 'before-string) (overlay-get over 'after-string)))
                                                             (overlays-in (point-min) (point-max))))))
                 (live (progn (funcall say 'same 'under) (funcall say 'full)
                              (should-not (overlays-in (point-min) (point-max)))
                              (funcall say 'open) (funcall shown))))
        (dolist (moved '(nil t))
          (funcall say 'same 'under)
          (when moved (funcall say 'full 'under))
          (should-not cursor-type)
          (cl-letf (((symbol-function 'rmc--prompt-room) (lambda (&rest _) (error "No room"))))
            (if moved (should-error (funcall say 'same)) (funcall say 'same)))
          (should (equal-including-properties (funcall shown) live)))))
    (cl-letf* (((symbol-function 'rmc--card-p) #'ignore) (romacs-layer--question nil)
               ((symbol-function 'romacs-layer-question) (lambda (text) (setq romacs-layer--question text)))
               (say (rmc--say-in-toast "Outer?" choices))
               (live (progn (funcall say nil) romacs-layer--question)))
      (should live)
      (dolist (moved '(nil t))
        (funcall say 'same 'under)
        (when moved (funcall say 'full 'under))
        (should-not romacs-layer--question)
        (cl-letf (((symbol-function 'rmc--question) (lambda (&rest _) (error "No room"))))
          (if moved (should-error (funcall say 'same)) (funcall say 'same)))
        (should (equal romacs-layer--question live)))
      ;; The same words asked in its recursive edit are not its own.
      (romacs-layer-question nil)
      (let ((other (rmc--say-in-toast "Outer?" choices)))
        (funcall other nil)
        (let ((theirs romacs-layer--question))
          (funcall say 'full 'under)
          (funcall say 'same)
          (should (eq romacs-layer--question theirs)))))))

;; Red when a question is not asked because the one under it cannot be drawn.
(ert-deftest rmc-question-asks-over-one-that-cannot-be-drawn ()
  (require 'rmc-tests (expand-file-name "rmc-tests" (file-name-directory (ert-test-file-name (ert-running-test)))))
  (let ((map (current-global-map)) (room (symbol-function 'rmc--prompt-room)))
    ;; With its card open, refused with it open, and refused without.
    (dolist (before '([??] [?? ?z] [?z]))
      (let (inner failed)
        (define-key map [f9]
          (lambda () (interactive)
            (cl-letf (((symbol-function 'rmc--prompt-room)
                       (lambda (&rest args) (if failed (apply room args) (setq failed t) (error "No room"))))
                      ((symbol-function 'rmc--read-key) (lambda (_) ?y)))
              (setq inner (let ((read-char-choice-use-read-key t))
                            (read-multiple-choice "Inner?" '((?y "yes") (?n "no"))))))))
        (unwind-protect
            (let ((answer (car (rmc-tests--ask-wide (vconcat before [f9 ?n]) "Outer?" rmc-tests--choices))))
              (should failed)
              (should (equal (list (car inner) (car answer) rmc--asking) '(?y ?n nil))))
          (define-key map [f9] nil))))))

;; Red when a trace is as heavy as the question, or its first line is not.
(ert-deftest rmc-tall-question-stresses-what-it-asks ()
  (cl-flet ((faces (text) (let ((question (copy-sequence text)))
                            (rmc--dress question)
                            (mapcar (lambda (line) (get-text-property 0 'face line)) (split-string question "\n")))))
    (should (equal (faces "Sure?") '(minibuffer-prompt)))
    (should (equal (faces "Delete a\nand b?") '(minibuffer-prompt minibuffer-prompt)))
    (should (equal (faces "Error:\n one\n two\nRetry?")
                   '(minibuffer-prompt (:inherit default :weight normal) (:inherit default :weight normal) minibuffer-prompt)))))

(provide 'rmc-card-tests)
;;; rmc-card-tests.el ends here
