;;; haskell-mode.el --- Haskell, literate Haskell and GHCi  -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Visit .hs or .lhs to edit Haskell.  Literate buffers accept Bird tracks
;; and LaTeX code blocks.  GHCi is optional and starts only on request.

;;; Code:

(require 'comint)
(require 'syntax-propertize)

(defgroup haskell nil
  "Editing Haskell."
  :group 'languages)

(defcustom haskell-indent-spaces 2
  "Spaces per Haskell layout step."
  :type 'natnum
  :safe #'natnump)

(defvar haskell-mode-syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?- ". 123" table)
    (modify-syntax-entry ?{ "(}1n" table)
    (modify-syntax-entry ?} "){4n" table)
    (modify-syntax-entry ?\n ">" table)
    (modify-syntax-entry ?' "_" table)
    (modify-syntax-entry ?_ "_" table)
    (dolist (op (string-to-list "!#$%&*+./:<=>?@^|~"))
      (modify-syntax-entry op "." table))
    table)
  "Syntax table for Haskell identifiers, operators and nested comments.")

(defconst haskell--syntax
  (syntax-propertize-rules
   ;; A run of dashes belonging to a larger operator cannot start a
   ;; comment.  Keep the bits that pair a dash with a brace.
   ("[!#$%&*+./:<=>?@\\^|~]\\(--+\\)\\|\\(--+\\)[!#$%&*+./:<=>?@\\^|~]"
    (1 ". 23") (2 ". 23"))
   ("\\_<\\('\\)\\(?:[^'\\\n]\\|\\\\[^\n]\\)\\('\\)" (1 "\"") (2 "\""))))

(defconst haskell--code-marker "^\\\\\\(begin\\|end\\){code}[ \t]*$")

(defun haskell--in-code-block-p ()
  (save-excursion
    (and (re-search-backward haskell--code-marker nil t)
         (equal (match-string-no-properties 1) "begin"))))

(defconst haskell--prose
  (syntax-propertize-rules
   ("^\\([^>\n]\\)" (1 "<"))
   ;; In a Bird track the leading > is not part of an operator.
   ("^>\\(--+\\)\\(?:[^!#$%&*+./:<=>?@\\^|~-]\\|$\\)" (1 ". 123"))))

(defun haskell--literate-syntax (start end)
  "Treat prose as line comments, including its quotes and braces."
  (funcall haskell--syntax start end)
  (goto-char start)
  (let ((code (haskell--in-code-block-p)))
    (while (re-search-forward haskell--code-marker end t)
      (let ((next (point)) (marker (match-beginning 0))
            (begin (equal (match-string 1) "begin")))
        (unless code (funcall haskell--prose start next))
        (setq code begin start (if begin next marker))
        (goto-char next)))
    (unless code (funcall haskell--prose start end))))

(defconst haskell--keywords
  (regexp-opt '("as" "case" "class" "data" "default" "deriving" "do" "else"
                "family" "forall" "foreign" "hiding" "if" "import" "in"
                "infix" "infixl" "infixr" "instance" "let" "module" "newtype"
                "of" "pattern" "qualified" "then" "type" "where") 'symbols))

(defconst haskell--font-lock
  `((,haskell--keywords . font-lock-keyword-face)
    ("\\_<[[:upper:]][[:alnum:]_']*" . font-lock-type-face)
    ("^>?[ \t]*\\([[:lower:]_][[:alnum:]_']*\\)\\_>\\(?:[ \t]*::\\|[^=\n]*=\\)"
     1 font-lock-function-name-face)))

(defconst haskell--opener
  (concat "\\(?:\\_<\\(?:do\\|where\\|of\\|let\\|then\\|else\\)\\|=\\|->\\|[({[]\\)"
          "[ \t]*\\(?:--.*\\)?\\'"))

(defun haskell--layout (indent previous column current step)
  "Return the column for CURRENT at COLUMN given PREVIOUS, its INDENT and STEP."
  (cond
   ((string-match-p "\\`module\\_>" previous) indent)
   ((string-match-p "\\`\\(?:in\\_>\\|[])}]\\)" current) (max 0 (- indent step)))
   ((string-match-p "\\`|" current)
    (if (string-prefix-p "|" previous) indent (+ indent step)))
   ((string-match-p haskell--opener previous)
    (if (> column indent) column (+ indent step)))
   ((equal current "") indent)
   ;; An existing dedent can end a layout block, even without a blank line.
   (t column)))

(defun haskell--indentation (bird)
  (save-excursion
    (let ((column (- (current-column) (if bird 1 0)))
          (current (buffer-substring-no-properties (point) (line-end-position)))
          (case-fold-search nil))
      (beginning-of-line)
      (if (not (re-search-backward (if bird "^>[ \t]*[^ \t\n]" "[^ \t\n]") nil t))
          (if bird 1 0)
        (beginning-of-line)
        (when bird (forward-char 1))
        (let ((base (current-column)))
          (skip-chars-forward " \t")
          (haskell--layout (- (current-column) base)
                           (buffer-substring-no-properties (point) (line-end-position))
                           column current haskell-indent-spaces))))))

(defun haskell-indent-line ()
  "Indent Haskell layout, preserving prose and the Bird track at column zero."
  (interactive nil haskell-mode)
  (let ((pos (point)))
    (beginning-of-line)
    (let* ((literate (derived-mode-p 'literate-haskell-mode))
           (bird (and literate (eq (char-after) ?>))))
      (if (or (nth 8 (syntax-ppss))
              (and literate (not bird)
                   (or (looking-at haskell--code-marker) (not (haskell--in-code-block-p)))))
          (goto-char pos)
        (when bird (forward-char 1))
        (let ((start (point)))
          (skip-chars-forward " \t")
          (let ((offset (max 0 (- pos (point))))
                (column (haskell--indentation bird)))
            (save-restriction
              (narrow-to-region start (point-max))
              (indent-line-to column))
            (forward-char offset)))))))

(defun haskell--ghci ()
  "Start or reuse the GHCi Comint buffer."
  (make-comint "GHCi" (or (executable-find "ghci")
                          (user-error "Install GHC and put ghci on PATH"))
               nil "-ignore-dot-ghci"))

(put 'haskell--ghci 'romacs-lint-cost '(process . "starts GHCi on first use"))

(defun haskell-ghci ()
  "Switch to the shared GHCi session, starting it if needed."
  (interactive nil haskell-mode)
  (pop-to-buffer (haskell--ghci)))

(defun haskell-ghci-eval (expression)
  "Send EXPRESSION to GHCi and display its output."
  (interactive "sGHCi expression: " haskell-mode)
  (let* ((buffer (haskell--ghci))
         (process (get-buffer-process buffer)))
    (comint-send-string process (concat expression "\n"))
    (display-buffer buffer)
    process))

(defun haskell-ghci-load ()
  "Load the current saved file into GHCi."
  (interactive nil haskell-mode)
  (unless (and buffer-file-name (not (buffer-modified-p))
               (file-exists-p buffer-file-name))
    (user-error "Save the Haskell file first"))
  (let ((print-escape-newlines t))
    (haskell-ghci-eval (concat ":load " (prin1-to-string buffer-file-name)))))

(defvar-keymap haskell-mode-map
  :doc "Keys of `haskell-mode'."
  "C-c C-z" #'haskell-ghci
  "C-c C-l" #'haskell-ghci-load
  "C-c C-e" #'haskell-ghci-eval)

;;;###autoload
(define-derived-mode haskell-mode prog-mode "Haskell"
  "Edit Haskell.  TAB follows the previous layout line.
Use \\[haskell-ghci-load] to load the saved file, \\[haskell-ghci-eval]
to evaluate an expression and \\[haskell-ghci] to switch to GHCi."
  (setq-local comment-start "-- ")
  (setq-local comment-end "")
  (setq-local comment-start-skip "\\(?:--+\\|{-+\\)[ \t]*")
  (setq-local syntax-propertize-function haskell--syntax)
  (setq-local font-lock-defaults '(haskell--font-lock))
  (setq-local indent-tabs-mode nil)
  (setq-local electric-indent-inhibit t)
  (setq-local indent-line-function #'haskell-indent-line))

;;;###autoload
(define-derived-mode literate-haskell-mode haskell-mode "Literate Haskell"
  "Edit Haskell on lines starting with > or inside LaTeX code blocks."
  (setq-local syntax-propertize-function #'haskell--literate-syntax))

;;;###autoload (add-to-list 'auto-mode-alist '("\\.hs\\'" . haskell-mode) t)
;;;###autoload (add-to-list 'auto-mode-alist '("\\.lhs\\'" . literate-haskell-mode) t)

(provide 'haskell-mode)
;;; haskell-mode.el ends here
