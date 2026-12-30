;;; nix-mode-tests.el --- Nix editing workflows  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Thanos Apollo

(require 'ert)
(require 'nix-mode)

(ert-deftest nix-mode-enter-in-complete-and-unfinished-blocks ()
  (dolist (example '(("{" "\n}" 2)
                     ("{ a = 1;" "\n}" 2)
                     ("let x = 1;" "\nin x" 2)
                     ("{\n  a = { b = 1;" "\n  };\n}" 4)
                     ("let" "\n  x = 1;\nin x" 2)
                     ("{\n  a = 1;" "\n}" 2)
                     ("let\n  x = 1;" "\nin x" 2)
                     ("{\n  a = {" "\n  };\n}" 4)
                     ("{\n  a = {\n    b = 1;" "\n  };\n}" 4)
                     ("{\n  a = { # child" "\n  };\n}" 4)
                     ("{\n  a = 1; # {" "\n}" 2)))
    (pcase-let ((`(,before ,after ,column) example))
      (dolist (suffix (list "" after))
        (with-temp-buffer
          (nix-mode)
          (insert before)
          (save-excursion (insert suffix))
          (newline-and-indent)
          (should (equal (buffer-string)
                         (concat before "\n" (make-string column ?\s) suffix)))
          (should (= (current-column) column)))))))

(ert-deftest nix-mode-indent-nested-bindings-and-preserve-string-contents ()
  (with-temp-buffer
    (insert "{\nx = let\ny = 1;\nz = y;\nin\n{\nscript = ''\n echo ${y}\n  '';\n};\n}")
    (nix-mode)
    (indent-region (point-min) (point-max))
    (should (equal (buffer-string)
                   (concat "{\n  x = let\n    y = 1;\n    z = y;\n  in\n  {\n"
                           "    script = ''\n echo ${y}\n  '';\n  };\n}")))))

(ert-deftest nix-mode-interpolation-and-comments ()
  (with-temp-buffer
    (insert "{ # start\n  /* multi\n     line */\n"
            "  a = \"pre ${toString 1} post\";\n  b = ''echo ${a}'';\n}")
    (let ((treesit-font-lock-level 4))
      (nix-mode)
      (font-lock-ensure))
    (goto-char (point-min))
    (dolist (entry '(("start" . font-lock-comment-face)
                     ("line" . font-lock-comment-face)
                     ("pre" . font-lock-string-face)
                     ("${" . nix-interpolation-face)
                     ("toString" . font-lock-builtin-face)
                     ("1" . font-lock-number-face)
                     ("}" . nix-interpolation-face)
                     ("post" . font-lock-string-face)
                     ("echo" . font-lock-string-face)
                     ("${" . nix-interpolation-face)))
      (search-forward (car entry))
      (should (eq (get-text-property (match-beginning 0) 'face) (cdr entry))))
    (goto-char (point-min))
    (search-forward "line")
    (should (nth 4 (syntax-ppss)))
    (search-forward "pre")
    (should-not (nth 4 (syntax-ppss)))))

(ert-deftest nix-mode-index-and-visit-dotted-binding ()
  (with-temp-buffer
    (insert "{\n  packages.default = 1;\n  other = 2;\n}")
    (nix-mode)
    (let* ((bindings (cdr (assoc "Binding" (funcall imenu-create-index-function))))
           (target (cdr (assoc "packages.default" bindings))))
      (search-backward "1")
      (beginning-of-defun)
      (back-to-indentation)
      (should (looking-at-p "packages.default"))
      (should (= (point) target)))))

(ert-deftest nix-mode-dispatch-nix-shell-scripts ()
  (let ((interpreter-mode-alist '(("sh" . prog-mode)
                                  ("python[0-9]" . text-mode))))
    (dolist (entry '(("#!/usr/bin/env nix-shell\n#! nix-shell -p hello -i python3\n" . text-mode)
                     ("#!/usr/bin/nix-shell -i sh -p hello\n" . prog-mode)
                     ("#!/usr/bin/env nix-shell -i fish\n" . fundamental-mode)
                     ("#!/usr/bin/env nix-shell\n# comment\n#! nix-shell -i sh\n" . fundamental-mode)))
      (with-temp-buffer
        (insert (car entry))
        (set-auto-mode)
        (should (eq major-mode (cdr entry)))))))

(ert-deftest nix-mode-format-on-save ()
  (let ((file (make-temp-file "nix-mode-" nil ".nix"))
        (make-backup-files nil)
        (nix-formatter '("sh" "-c" "sed 's/=/ = /g'; echo warning >&2")))
    (unwind-protect
        (with-temp-buffer
          (setq buffer-file-name file)
          (nix-mode)
          (insert "{a=1;b=2;}\n")
          (search-backward "b")
          (forward-char)
          (nix-format-on-save-mode 1)
          (save-buffer)
          (should (equal (with-temp-buffer
                           (insert-file-contents file)
                           (buffer-string))
                         "{a = 1;b = 2;}\n"))
          (should (eq (char-before) ?b))
          (nix-format-on-save-mode -1)
          (should-not (memq #'nix-format-buffer before-save-hook)))
      (delete-file file))))

(ert-deftest nix-mode-format-failure-leaves-source-intact ()
  (with-temp-buffer
    (nix-mode)
    (insert "{a=1;}\n")
    (dolist (command '("echo partial; echo invalid >&2; exit 1" "exit 0"))
      (let ((nix-formatter (list "sh" "-c" command)))
        (should-error (nix-format-buffer) :type 'user-error)
        (should (equal (buffer-string) "{a=1;}\n"))))))

;;; nix-mode-tests.el ends here
