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
    (modify-syntax-entry ?\\ "." table)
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
   ("\\(\\\\\\)[\"\\\\]" (1 "\\"))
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
   ;; Let comment commands skip the track.  In >-- the dashes start
   ;; a comment even though the operator rule above saw a leading >.
   ("^\\(>\\)[ \t]*\\(--+\\)\\(?:[^!#$%&*+./:<=>?@\\^|~-]\\|$\\)"
    (1 " ") (2 ". 123"))))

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
  (regexp-opt '("case" "class" "data" "default" "deriving" "do" "else"
                "family" "forall" "foreign" "hiding" "if" "import" "in"
                "infix" "infixl" "infixr" "instance" "let" "module" "newtype"
                "of" "pattern" "qualified" "then" "type" "where") 'symbols))

(defconst haskell--font-lock
  `((,haskell--keywords . font-lock-keyword-face)
    ("^>?[ \t]*import\\_>[^\n]*\\_<\\(as\\)\\_>" 1 font-lock-keyword-face)
    ("\\_<[[:upper:]][[:alnum:]_']*" . font-lock-type-face)
    ("^>?[ \t]*\\([[:lower:]_][[:alnum:]_']*\\)\\_>\\(?:[ \t]*::\\|[^={\n]*=\\(?:[^=>\n]\\|$\\)\\)"
     1 font-lock-function-name-face)))

(defconst haskell--opener
  "\\(?:\\_<\\(?:do\\|where\\|of\\|let\\|then\\|else\\)\\|=\\|->\\|[({[]\\)\\'")

(defun haskell--layout (indent previous kind step)
  "Suggest a column after PREVIOUS, indented to INDENT.
KIND is `new', `split' or `existing'.  Open a block by STEP spaces."
  (cond
   ((string-match-p "\\`\\(?:module\\_>\\|)[ \t]*where\\_>\\)" previous) 0)
   ((or (eq kind 'split) (string-match-p haskell--opener previous))
    (+ indent step))
   ((eq kind 'new) indent)
   ;; An explicit dedent can close several blocks at once.
   (t 0)))

(defun haskell--indentation (bird)
  "Suggest indentation for a new or flush-left line, excluding a BIRD prefix."
  (save-excursion
    (let ((kind (cond ((eolp) 'new)
                      ((and (bolp) (eq last-command-event ?\n))
                       ;; Splitting before a statement leaves an empty line.
                       (if (= (line-beginning-position 0) (1- (point))) 'new 'split))
                      (t 'existing)))
          (case-fold-search nil))
      (beginning-of-line)
      (forward-comment (- (point)))
      (if (bobp)
          (if (and bird (eq kind 'new)) 1 0)
        (let ((end (point)))
          (beginning-of-line)
          (when (and bird (eq (char-after) ?>)) (forward-char 1))
          (let ((base (current-column)))
            (skip-chars-forward " \t")
            (haskell--layout (- (current-column) base)
                             (buffer-substring-no-properties (point) end)
                             kind haskell-indent-spaces)))))))

(defun haskell--prose-p ()
  "Whether the literate syntax pass marked this line as prose."
  (let ((bol (line-beginning-position)))
    (syntax-propertize (min (point-max) (1+ bol)))
    (equal (get-text-property bol 'syntax-table) (string-to-syntax "<"))))

(defun haskell-indent-line ()
  "Indent Haskell layout, preserving prose and the Bird track at column zero."
  (interactive nil haskell-mode)
  (let ((pos (point)))
    (beginning-of-line)
    (let* ((literate (derived-mode-p 'literate-haskell-mode))
           (bird (and literate (eq (char-after) ?>)))
           (start (progn (when bird (forward-char 1)) (point))))
      (skip-chars-forward " \t")
      (cond
       ;; Existing indentation is part of the program, even after an opener.
       ((and (> (point) start) (not (eolp)))
        (goto-char (max pos (point))))
       ((or (and literate (not bird)
                 (or (haskell--prose-p) (and (eolp) (not (haskell--in-code-block-p)))))
            (nth 8 (syntax-ppss)))
        (goto-char pos))
       (t
        (let* ((offset (max 0 (- pos (point))))
               (opener (and (looking-at "[])}]") (nth 1 (syntax-ppss))))
               (column (if opener
                           (save-excursion
                             (goto-char opener)
                             (max 0 (- (current-column) (if bird 1 0))))
                         (haskell--indentation bird))))
          (save-restriction
            (narrow-to-region start (point-max))
            (indent-line-to column))
          (forward-char offset)))))))

(defun haskell--fill-paragraph (justify)
  "Fill prose or a comment at point without reflowing surrounding code."
  (if (and (derived-mode-p 'literate-haskell-mode) (haskell--prose-p))
      (let ((paragraph-start (concat paragraph-start "\\|" haskell--code-marker))
            (paragraph-separate (concat paragraph-separate "\\|" haskell--code-marker)))
        (fill-paragraph justify))
    (comment-normalize-vars)
    (let* ((state (syntax-ppss))
           (start (or (and (nth 4 state) (nth 8 state))
                      (save-excursion
                        (beginning-of-line)
                        (comment-search-forward (line-end-position) t)))))
      (if (and start (eq (char-after start) ?{))
          ;; The generic line-comment filler repeats the opener on every line.
          (let ((adaptive-fill-mode nil)
                (fill-prefix (when (and (derived-mode-p 'literate-haskell-mode)
                                        (eq (char-after (line-beginning-position)) ?>))
                               "> ")))
            (save-restriction
              (narrow-to-region start (save-excursion
                                        (goto-char start)
                                        (forward-comment 1)
                                        (point)))
              (fill-paragraph justify)))
        (fill-comment-paragraph justify))))
  t)

(defun haskell--comment-region (beg end &optional arg)
  "Comment code between BEG and END, retaining Bird prefixes."
  (save-excursion
    (goto-char end)
    (save-excursion
      (while (> (point) beg)
        (backward-char)
        (beginning-of-line)
        (let ((start (point))
              (limit (min end (line-end-position))))
          (unless (haskell--prose-p)
            (when (eq (char-after) ?>) (forward-char 1))
            (skip-chars-forward " \t")
            (when (< (point) limit)
              (comment-region-default (max beg (point)) limit arg)))
          (goto-char start))))
    ;; An immediate uncomment uses forward-comment before redisplay.
    (syntax-propertize (point))))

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
  (let ((dir (file-name-directory buffer-file-name))
        (print-escape-newlines t))
    ;; GHCi takes the rest of :cd literally, but :load parses quoted names.
    (when (string-match-p "[\r\n]" dir)
      (user-error "GHCi cannot change to a directory containing a newline"))
    (haskell-ghci-eval (concat ":cd " dir "\n:load " (prin1-to-string buffer-file-name)))))

(defvar-keymap haskell-mode-map
  :doc "Keys of `haskell-mode'."
  "C-c C-z" #'haskell-ghci
  "C-c C-l" #'haskell-ghci-load
  "C-c C-e" #'haskell-ghci-eval)

;;;###autoload
(define-derived-mode haskell-mode prog-mode "Haskell"
  "Edit Haskell.  TAB suggests layout on new and flush-left lines.
Use \\[haskell-ghci-load] to load the saved file, \\[haskell-ghci-eval]
to evaluate an expression and \\[haskell-ghci] to switch to GHCi."
  (setq-local comment-start "-- ")
  (setq-local comment-end "")
  (setq-local comment-start-skip "\\(?:--+\\|{-+\\)[ \t]*")
  (setq-local syntax-propertize-function haskell--syntax)
  (setq-local font-lock-defaults '(haskell--font-lock))
  (setq-local fill-paragraph-function #'haskell--fill-paragraph)
  (setq-local indent-tabs-mode nil)
  (setq-local electric-indent-inhibit t)
  (setq-local indent-line-function #'haskell-indent-line))

;;;###autoload
(define-derived-mode literate-haskell-mode haskell-mode "Literate Haskell"
  "Edit Haskell on lines starting with > or inside LaTeX code blocks."
  (setq-local comment-region-function #'haskell--comment-region)
  (setq-local syntax-propertize-function #'haskell--literate-syntax))

;;;###autoload (add-to-list 'auto-mode-alist '("\\.hs\\'" . haskell-mode) t)
;;;###autoload (add-to-list 'auto-mode-alist '("\\.lhs\\'" . literate-haskell-mode) t)

(provide 'haskell-mode)
;;; haskell-mode.el ends here
