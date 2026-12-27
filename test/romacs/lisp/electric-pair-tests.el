;;; electric-pair-tests.el --- Electric Pair regression tests -*- lexical-binding: t; -*-

(require 'elec-pair)
(require 'ert)

(defun electric-pair-tests--type (keys)
  "Type KEYS with electric pairing, fontifying between commands."
  (let ((electric-pair-mode t)
        (post-self-insert-hook '(electric-pair-post-self-insert-function)))
    (mapc (lambda (key)
            (execute-kbd-macro (if (integerp key) (vector key) key))
            (font-lock-ensure))
          keys)))

(defun electric-pair-tests--type-link (mode link &optional keys)
  "Type LINK in MODE, fontifying between commands.
KEYS, if given, edits the text up to the final closing delimiter."
  (with-temp-buffer
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (funcall mode)
      (electric-pair-tests--type (or keys (substring link 0 -1)))
      ;; The final key should step over the hidden, auto-inserted closer.
      (should (equal (buffer-string) link))
      (should (invisible-p (point)))
      (electric-pair-tests--type (substring link -1))
      (should (equal (buffer-string) link))
      (should (eobp))
      (should (invisible-p (1- (point))))
      (execute-kbd-macro "\C-b")
      (should (eq (char-after) ?s))
      (execute-kbd-macro "\C-f\C-f")
      (should (eobp)))))

(ert-deftest electric-pair-type-descriptive-markdown-link ()
  (require 'romacs-markdown-mode)
  (electric-pair-tests--type-link #'romacs-markdown-mode "[Romacs](https://romacs.org)"))

(ert-deftest electric-pair-type-link-before-outline-fold ()
  (require 'romacs-markdown-mode)
  (require 'outline)
  (with-temp-buffer
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (insert "# H \nbody\n# Next\n")
      (romacs-markdown-mode)
      (outline-minor-mode 1)
      (goto-char (point-min))
      (outline-hide-subtree)
      (end-of-line)
      (should (eq (invisible-p (point)) 2))
      (electric-pair-tests--type "[R](https://r)")
      (should (equal (buffer-string) "# H [R](https://r)\nbody\n# Next\n"))
      (should (eq (char-before) ?\)))
      (should (eq (invisible-p (point)) 2)))))

(ert-deftest electric-pair-correct-descriptive-markdown-link ()
  (require 'romacs-markdown-mode)
  (dolist (keys (list "[Romacs](htx\177tps://romacs.org"
                      (vconcat "[Romacs](ht" ["\C-qt"] "ps://romacs.org")
                      (vconcat "[Romacs](https://romacs.net" ["\M-\177"] "org")))
    (ert-info ((format "Editing with %S" keys))
      (electric-pair-tests--type-link #'romacs-markdown-mode "[Romacs](https://romacs.org)" keys))))

(ert-deftest electric-pair-type-descriptive-org-link ()
  (require 'org)
  (electric-pair-tests--type-link #'org-mode "[[https://romacs.org][Romacs]]"))

(ert-deftest electric-pair-replace-org-link-description ()
  (require 'org)
  (electric-pair-tests--type-link #'org-mode "[[https://romacs.org][Romacs]]"
                                  "[[https://romacs.org][r\177Romacs]"))

(ert-deftest electric-pair-ordinary-letter-leaves-syntax-lazy ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert ";; ordinary z")
    (set-mark (point-min))
    (string-match "b" "abc")
    (let ((before (list (point) (mark) (match-data t)
                        (buffer-chars-modified-tick) (syntax-table)))
          (frontier syntax-propertize--done)
          (electric-pair-mode nil))
      (should-not (electric-pair-syntax-info ?z))
      (should (equal before (list (point) (mark) (match-data t)
                                  (buffer-chars-modified-tick) (syntax-table))))
      (should (= syntax-propertize--done frontier))
      (should (nth 4 (syntax-ppss)))
      (should (> syntax-propertize--done frontier)))))

(ert-deftest electric-pair-string-pair-after-letter ()
  (dolist (in-text '(nil t))
    (with-temp-buffer
      (emacs-lisp-mode)
      (setq-local electric-pair-pairs (unless in-text '(("if" "fi" t))))
      (setq-local electric-pair-text-pairs (when in-text '(("if" "fi" t))))
      (let ((electric-pair-mode t)
            (post-self-insert-hook '(electric-pair-post-self-insert-function))
            (last-command-event ?f)
            (prefix (if in-text ";; " "")))
        (insert prefix "i")
        (self-insert-command 1)
        (should (equal (buffer-string) (concat prefix "if fi")))))))

(ert-deftest electric-pair-buffer-local-nonascii-pairs ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local electric-pair-pairs '((?α . ?ω)))
    (setq-local electric-pair-text-pairs '((?λ . ?ψ)))
    (insert "α")
    (should (equal (electric-pair-syntax-info ?α) '(?\( ?ω t nil)))
    (should (equal (electric-pair-syntax-info ?ω) '(?\) ?α t nil)))
    (insert "\n;; λ")
    (let ((start (save-excursion (forward-line 0) (point))))
      (should (equal (electric-pair-syntax-info ?λ) (list ?\( ?ψ t start)))
      (should (equal (electric-pair-syntax-info ?ψ) (list ?\) ?λ t start))))))

(ert-deftest electric-pair-local-text-syntax-and-quotes ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local electric-pair-text-syntax-table (copy-syntax-table))
    (modify-syntax-entry ?α "(ω" electric-pair-text-syntax-table)
    (modify-syntax-entry ?' "\"" electric-pair-text-syntax-table)
    (setq-local electric-pair-pairs nil)
    (setq-local electric-pair-text-pairs nil)
    (insert ";; α '\"")
    (should (equal (electric-pair-syntax-info ?α) '(?\( ?ω nil 1)))
    (should (equal (electric-pair-syntax-info ?') '(?\" ?' nil 1)))
    (should (equal (electric-pair-syntax-info ?\") '(?\" ?\" nil 1)))))

(ert-deftest electric-pair-prefix-inserts-multiple-characters ()
  (dolist (spec '((?z "zzzz" 5) (?\( "(((())))" 5)))
    (with-temp-buffer
      (emacs-lisp-mode)
      (let ((electric-pair-mode t)
            (electric-pair-inhibit-predicate #'ignore)
            (post-self-insert-hook '(electric-pair-post-self-insert-function))
            (current-prefix-arg '(4))
            (last-command-event (car spec)))
        (self-insert-command (prefix-numeric-value current-prefix-arg))
        (should (equal (buffer-string) (nth 1 spec)))
        (should (= (point) (nth 2 spec)))))))

(ert-deftest electric-pair-unset-text-options-in-code ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "z")
    (let ((electric-pair-pairs nil)
          (electric-pair-text-pairs nil)
          (electric-pair-text-syntax-table nil))
      (should-not (electric-pair-syntax-info ?z))
      (makunbound 'electric-pair-text-pairs)
      (makunbound 'electric-pair-text-syntax-table)
      (should-not (electric-pair-syntax-info ?z))
      (should (equal (electric-pair-syntax-info ?\() '(?\( ?\) nil nil)))))
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert ";; z")
    (let ((electric-pair-text-pairs nil))
      (makunbound 'electric-pair-text-pairs)
      (should-error (electric-pair-syntax-info ?z) :type 'void-variable))))
