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

(defun haskell--prose-p ()
  "Whether the literate syntax pass marked this line as prose."
  (let ((bol (line-beginning-position)))
    (syntax-propertize (min (point-max) (1+ bol)))
    (equal (get-text-property bol 'syntax-table) (string-to-syntax "<"))))

(defun haskell--bird-p ()
  (and (derived-mode-p 'literate-haskell-mode)
       (eq (char-after (line-beginning-position)) ?>)))

(defun haskell--code-start ()
  "Return the first code position on this line, or nil in prose."
  (save-excursion
    (beginning-of-line)
    (unless (and (derived-mode-p 'literate-haskell-mode)
                 (not (haskell--bird-p))
                 (if (eolp) (not (haskell--in-code-block-p)) (haskell--prose-p)))
      (when (haskell--bird-p) (forward-char))
      (skip-chars-forward " \t")
      (point))))

(defun haskell--suggest-column ()
  "Suggest indentation from the previous code line, skipping comments."
  (save-excursion
    (beginning-of-line)
    (forward-comment (- (point)))
    (if (bobp) 0
      (let ((end (point)) (case-fold-search nil))
        (beginning-of-line)
        (when (haskell--bird-p) (forward-char))
        (skip-chars-forward " \t" end)
        (+ (current-column)
           (if (string-match-p haskell--opener
                               (buffer-substring-no-properties (point) end))
               haskell-indent-spaces 0))))))

(defun haskell-indent-line ()
  "Suggest indentation on empty code lines.  Keep existing layout."
  (interactive nil haskell-mode)
  (when-let* ((start (haskell--code-start)))
    (if (< start (line-end-position))
        (goto-char (max start (point)))
      (unless (nth 8 (syntax-ppss))
        (goto-char start)
        (delete-horizontal-space)
        (indent-to (haskell--suggest-column))))))

(defun haskell-plain-newline (&optional arg)
  "Insert ARG newlines without indentation."
  (interactive "*P" haskell-mode)
  (let ((electric-indent-mode nil))
    (newline arg t)))

(defun haskell-newline-and-indent (&optional arg)
  "Insert ARG newlines, preserving existing indentation before the first token.
Continue Bird tracks and indent a split expression by one layout step."
  (interactive "*P" haskell-mode)
  (let ((start (haskell--code-start))
        (bol (line-beginning-position)))
    (cond
     ((or (not start) (<= (prefix-numeric-value arg) 0))
      (haskell-plain-newline arg))
     ;; Insert before the indentation while it still belongs to this line.
     ((and (<= (point) start) (< start (line-end-position)))
      (goto-char bol)
      (haskell-plain-newline arg)
      (forward-char (- start bol)))
     (t
      (let ((bird (haskell--bird-p))
            (split (and (not (eolp))
                        (+ (save-excursion (goto-char start) (current-column))
                           haskell-indent-spaces))))
        (delete-horizontal-space)
        (haskell-plain-newline arg)
        (when bird (insert ">"))
        (if split (indent-to split) (haskell-indent-line)))))))

(defun haskell-newline (&optional arg)
  "Insert ARG newlines, using Haskell layout when electric indentation is on."
  (interactive "*P" haskell-mode)
  (if electric-indent-mode
      (haskell-newline-and-indent arg)
    (haskell-plain-newline arg)))

(defun haskell-electric-newline (&optional arg)
  "Insert ARG newlines, reversing the electric indentation choice."
  (interactive "*P" haskell-mode)
  (if electric-indent-mode
      (haskell-plain-newline arg)
    (haskell-newline-and-indent arg)))

(defun haskell-newline-or-comment ()
  "Continue a comment with the standard command or split Haskell code."
  (interactive "*" haskell-mode)
  (if (and (nth 4 (syntax-ppss)) (haskell--code-start))
      (default-indent-new-line nil t)
    (haskell-newline-and-indent)))

(defun haskell--literate-break (&optional soft)
  "Keep Bird prefixes when continuing comments or auto-filling with SOFT breaks."
  (cond
   ((haskell--bird-p)
    (let* ((start (nth 8 (syntax-ppss)))
           (adaptive-fill-mode nil)
           (fill-prefix (save-excursion
                          (beginning-of-line)
                          (cond ((looking-at ">[ \t]*--+[ \t]*")
                                 (match-string-no-properties 0))
                                ((and start (eq (char-after start) ?-)) "> -- ")
                                (t "> ")))))
      (comment-indent-new-line soft)))
   ((haskell--prose-p)
    (let ((comment-start nil)) (default-indent-new-line soft)))
   (t (comment-indent-new-line soft))))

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
                (fill-prefix (when (haskell--bird-p) "> ")))
            (save-restriction
              (narrow-to-region start (save-excursion
                                        (goto-char start)
                                        (forward-comment 1)
                                        (point)))
              (fill-paragraph justify)))
        (fill-comment-paragraph justify))))
  t)

(defun haskell--map-code-lines (function beg end arg)
  "Apply FUNCTION to code between BEG and END with comment argument ARG."
  (save-excursion
    (goto-char end)
    (save-excursion
      (while (> (point) beg)
        (backward-char)
        (beginning-of-line)
        (unless (eolp)
          (let ((start (haskell--code-start))
                (limit (min end (line-end-position))))
            (when (and start (< start limit))
              (save-excursion
                (funcall function (max beg start) limit arg)))))))
    ;; An immediate uncomment uses forward-comment before redisplay.
    (syntax-propertize (point))))

(defun haskell--comment-region (beg end &optional arg)
  (haskell--map-code-lines #'comment-region-default beg end arg))

(defun haskell--uncomment-region (beg end &optional arg)
  (haskell--map-code-lines #'uncomment-region-default beg end arg))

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
  "<remap> <newline>" #'haskell-newline
  "<remap> <newline-and-indent>" #'haskell-newline-and-indent
  "<remap> <default-indent-new-line>" #'haskell-newline-or-comment
  "<remap> <electric-indent-just-newline>" #'haskell-plain-newline
  "<remap> <electric-newline-and-maybe-indent>" #'haskell-electric-newline
  "C-c C-z" #'haskell-ghci
  "C-c C-l" #'haskell-ghci-load
  "C-c C-e" #'haskell-ghci-eval)

;;;###autoload
(define-derived-mode haskell-mode prog-mode "Haskell"
  "Edit Haskell.  TAB suggests indentation only on empty code lines.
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
  (setq-local indent-region-function #'ignore)
  (setq-local indent-line-function #'haskell-indent-line))

;;;###autoload
(define-derived-mode literate-haskell-mode haskell-mode "Literate Haskell"
  "Edit Haskell on lines starting with > or inside LaTeX code blocks."
  (setq-local comment-line-break-function #'haskell--literate-break)
  (setq-local uncomment-region-function #'haskell--uncomment-region)
  (setq-local comment-region-function #'haskell--comment-region)
  (setq-local syntax-propertize-function #'haskell--literate-syntax))

;;;###autoload (add-to-list 'auto-mode-alist '("\\.hs\\'" . haskell-mode) t)
;;;###autoload (add-to-list 'auto-mode-alist '("\\.lhs\\'" . literate-haskell-mode) t)

(provide 'haskell-mode)
;;; haskell-mode.el ends here
