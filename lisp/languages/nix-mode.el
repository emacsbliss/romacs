;;; nix-mode.el --- Major mode for the Nix language  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Thanos Apollo

;; Author: Thanos Apollo <public@thanosapollo.org>
;; Maintainer: Thanos Apollo <public@thanosapollo.org>
;; Keywords: languages
;; URL: https://codeberg.org/thanosapollo/nix-mode

;; This file is part of Romacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Editing Nix expressions with the nix-community tree-sitter grammar.
;; The commands in nix-tools are loaded on first use.

;;; Code:

(require 'treesit)
(eval-when-compile (require 'rx))

(add-to-list 'treesit-language-source-alist
             '(nix "https://github.com/nix-community/tree-sitter-nix"
                   :commit "ea1d87f7996be1329ef6555dcacfa63a69bd55c6")
             t)

(defgroup nix nil
  "Nix language and tooling support."
  :prefix "nix-"
  :group 'languages)

(defcustom nix-indent-offset 2
  "Number of spaces for each indentation step in `nix-mode'."
  :type 'natnum
  :safe #'natnump
  :group 'nix)

(defface nix-interpolation-face
  '((t :inherit font-lock-misc-punctuation-face))
  "Face for the `${' and `}' antiquote delimiters inside Nix strings."
  :group 'nix)

(defconst nix-mode--builtins
  '("abort" "add" "addErrorContext" "all" "any" "attrNames" "attrValues"
    "baseNameOf" "bitAnd" "bitOr" "bitXor" "builtins" "catAttrs" "ceil"
    "compareVersions" "concatLists" "concatMap" "concatStringsSep"
    "currentSystem" "currentTime" "deepSeq" "derivation" "derivationStrict"
    "dirOf" "div" "elem" "elemAt" "false" "fetchGit" "fetchMercurial"
    "fetchTarball" "fetchTree" "fetchurl" "filter" "filterSource"
    "floor" "foldl'" "fromJSON" "fromTOML" "functionArgs" "genList"
    "genericClosure" "getAttr" "getEnv" "getFlake" "groupBy" "hasAttr"
    "hasContext" "hashFile" "hashString" "head" "import" "intersectAttrs"
    "isAttrs" "isBool" "isFloat" "isFunction" "isInt" "isList" "isNull"
    "isPath" "isString" "length" "lessThan" "listToAttrs" "map" "mapAttrs"
    "match" "mul" "null" "parseDrvName" "partition" "path" "pathExists"
    "placeholder" "readDir" "readFile" "removeAttrs" "replaceStrings"
    "scopedImport" "seq" "sort" "split" "splitVersion" "storePath"
    "stringLength" "sub" "substring" "tail" "throw" "toFile" "toJSON"
    "toPath" "toString" "toXML" "trace" "true" "tryEval" "typeOf"
    "unsafeDiscardStringContext" "unsafeGetAttrPos" "zipAttrsWith")
  "Nix built-in identifiers highlighted with `font-lock-builtin-face'.")

;;; Font-lock

(defvar nix-mode--font-lock-settings
  (treesit-font-lock-rules
   :default-language 'nix
   :feature 'comment
   '((comment) @font-lock-comment-face)

   :feature 'definition
   '((binding attrpath: (attrpath (identifier) @font-lock-variable-name-face))
     (formal name: (identifier) @font-lock-variable-name-face)
     (inherit attrs: (inherited_attrs (identifier)
                                      @font-lock-variable-name-face)))

   :feature 'keyword
   '(["let" "in" "rec" "if" "then" "else" "with" "assert" "inherit" "or"]
     @font-lock-keyword-face)

   ;; Leave the expressions inside interpolations to the other rules.
   :feature 'string
   '((string_fragment) @font-lock-string-face
     (string_expression ["\""] @font-lock-string-face)
     (indented_string_expression ["''"] @font-lock-string-face))

   :feature 'builtin
   `(((variable_expression name: (identifier) @font-lock-builtin-face)
      (:match ,(rx-to-string `(seq bos (or ,@nix-mode--builtins) eos) t)
              @font-lock-builtin-face)))

   :feature 'escape
   :override t
   '((escape_sequence) @font-lock-escape-face
     (dollar_escape) @font-lock-escape-face)

   :feature 'number
   '((integer_expression) @font-lock-number-face
     (float_expression) @font-lock-number-face)

   :feature 'path
   '((path_expression) @font-lock-constant-face
     (hpath_expression) @font-lock-constant-face
     (spath_expression) @font-lock-constant-face
     (uri_expression) @font-lock-constant-face)

   :feature 'interpolation
   :override t
   '((interpolation ["${" "}"] @nix-interpolation-face))

   :feature 'function
   '((apply_expression
      function: (variable_expression name: (identifier)
                                     @font-lock-function-call-face)))

   :feature 'operator
   '((binary_expression operator: _ @font-lock-operator-face)
     (unary_expression operator: _ @font-lock-operator-face)
     (has_attr_expression operator: _ @font-lock-operator-face))

   :feature 'bracket
   '((["(" ")" "[" "]" "{" "}"]) @font-lock-bracket-face)

   :feature 'delimiter
   '((["." ";" "," ":" "=" "@" "?"]) @font-lock-delimiter-face)

   :feature 'error
   :override t
   '((ERROR) @font-lock-warning-face))
  "Tree-sitter font-lock settings for `nix-mode'.")

;;; Indentation

(defun nix-mode--previous-token (bol)
  "Return the last token before BOL, skipping trailing comments."
  (save-excursion
    (goto-char bol)
    (skip-chars-backward " \t\n")
    (when (> (point) (point-min))
      (let ((token (treesit-node-at (1- (point)) 'nix)))
        (if (equal (treesit-node-type token) "comment")
            (progn
              (goto-char (treesit-node-start token))
              (skip-chars-backward " \t")
              (if (bolp) token (treesit-node-at (1- (point)) 'nix)))
          token)))))

(defun nix-mode--blank-line (_node _parent bol)
  "Indent a new line at BOL from the preceding token.
On whitespace the parser may give us the following closing
delimiter or an ERROR node for an unfinished expression."
  (when (memq (char-after bol) '(nil ?\n))
    (when-let* ((token (nix-mode--previous-token bol)))
      (let* ((type (treesit-node-type token))
             (parent (treesit-node-parent token))
             (binding (and (equal type ";")
                           (member (treesit-node-type parent)
                                   '("binding" "inherit" "inherit_from"))))
             (bindings (and binding (treesit-node-parent parent)))
             (start (treesit-node-start
                     (cond ((equal (treesit-node-type bindings) "binding_set") bindings)
                           (binding parent)
                           (t token)))))
        (save-excursion
          (goto-char start)
          (back-to-indentation)
          (cons (point)
                (if (or (and binding (> start (point)))
                        (member type '("{" "[" "(" "${" "let" "=" "then" "else")))
                    nix-indent-offset 0)))))))

(defun nix-mode--string-anchor (_node _parent bol &rest _)
  "Align a blank or newly split string line at BOL with the last content line."
  (when (or (memq (char-after bol) '(nil ?\n))
            (and (eq last-command-event ?\n) (bolp)))
    (save-excursion
      (goto-char bol)
      (skip-chars-backward " \t\n")
      (back-to-indentation)
      (point))))

(defun nix-mode--grandparent-bol (_node parent _bol &rest _)
  "Anchor on the line opening PARENT's enclosing block."
  (save-excursion
    (goto-char (treesit-node-start (treesit-node-parent parent)))
    (back-to-indentation)
    (point)))

(defconst nix-mode--string-types
  (rx bos (or "string_fragment" "indented_string_expression" "string_expression") eos))

(defconst nix-mode--indent-rules
  `((nix
     ((parent-is ,nix-mode--string-types) nix-mode--string-anchor 0)
     nix-mode--blank-line
     ;; Electric RET revisits the line just left.  An ERROR node can
     ;; span multiple indentation levels and cannot anchor its children.
     ((or (parent-is "ERROR") (node-is "ERROR") (parent-is "comment")) no-indent 0)
     ((node-is ,(rx bos (any "]})") eos)) parent-bol 0)
     ((node-is ,(rx bos (or "in" "then" "else") eos)) parent-bol 0)
     ((match nil "let_expression" "body") parent-bol 0)
     ((match nil "binding" "expression") parent-bol nix-indent-offset)
     ;; The first binding starts the binding_set, subsequent ones are
     ;; its children.  Both align relative to the opener.
     ((parent-is ,(rx bos (or "binding_set" "inherited_attrs") eos))
      nix-mode--grandparent-bol nix-indent-offset)
     ((parent-is ,(rx bos (or "attrset_expression" "rec_attrset_expression"
                              "let_attrset_expression" "let_expression"
                              "formals" "inherit" "inherit_from"
                              "if_expression" "interpolation") eos))
      parent-bol nix-indent-offset)
     ((parent-is ,(rx bos (or "list_expression" "apply_expression"
                              "select_expression" "parenthesized_expression") eos))
      standalone-parent nix-indent-offset)
     ((parent-is "binary_expression") standalone-parent 0)
     ((parent-is "source_code") column-0 0)
     (catch-all parent-bol 0)))
  "Indent rules for Nix expressions.")

;;; Navigation and imenu

(defconst nix-mode--defun-type-regexp
  (rx bos (or "binding" "function_expression") eos)
  "Regexp matching the node types treated as Nix defuns.")

(defun nix-mode--defun-name (node)
  "Return the defun name of NODE, or nil.
For a binding this is the dotted attribute path; anonymous
functions have no name."
  (when (equal (treesit-node-type node) "binding")
    (let ((attrpath (treesit-node-child-by-field-name node "attrpath")))
      (and attrpath (treesit-node-text attrpath t)))))

;;; Syntax table

(defun nix-mode--syntax-propertize (beg end)
  "Mark indented string fences in BEG to END so shell globs stay literal."
  (goto-char beg)
  (while (search-forward "''" end t)
    (let* ((start (match-beginning 0))
           (node (treesit-node-on start (point) 'nix))
           (parent (treesit-node-parent node)))
      (if (and (equal (treesit-node-type node) "''")
               (equal (treesit-node-type parent) "indented_string_expression"))
          (let ((pos (if (= start (treesit-node-start parent)) start (1+ start))))
            (put-text-property pos (1+ pos) 'syntax-table (string-to-syntax "|")))
        ;; A triple-quote escape can immediately precede the closing pair.
        (backward-char)))))

(defvar nix-mode--syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?# "< b" table)
    (modify-syntax-entry ?\n "> b" table)
    (modify-syntax-entry ?/ ". 14" table)
    (modify-syntax-entry ?* ". 23" table)
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?_ "_" table)
    (modify-syntax-entry ?- "_" table)
    (modify-syntax-entry ?' "." table)
    table)
  "Syntax table for `nix-mode'.")

;;; Mode definition

(declare-function nix-build "nix-tools")
(declare-function nix-flake "nix-tools")
(declare-function nix-repl "nix-tools")
(declare-function nix-edit "nix-tools")
(declare-function nix-search "nix-tools")
(declare-function nix-log "nix-tools")

(defvar-keymap nix-mode-map
  :doc "Keymap for `nix-mode'."
  "C-c C-b" #'nix-build
  "C-c C-f" #'nix-flake
  "C-c C-z" #'nix-repl
  "C-c C-e" #'nix-edit
  "C-c C-s" #'nix-search
  "C-c C-l" #'nix-log
  "C-c '" #'nix-format-buffer)

;;;###autoload
(define-derived-mode nix-mode prog-mode "Nix"
  "Major mode for editing Nix expressions with tree-sitter.

\\{nix-mode-map}"
  :group 'nix
  :syntax-table nix-mode--syntax-table
  (setq-local comment-start "# "
              comment-end ""
              comment-start-skip (rx (or (+ "#") "/*") (* blank))
              indent-tabs-mode nil)
  (when (treesit-ready-p 'nix)
    (treesit-parser-create 'nix)
    (setq-local syntax-propertize-function #'nix-mode--syntax-propertize
                treesit-simple-indent-rules nix-mode--indent-rules
                treesit-font-lock-settings nix-mode--font-lock-settings
                treesit-font-lock-feature-list
                '((comment definition)
                  (keyword string builtin escape)
                  (number path interpolation function)
                  (operator bracket delimiter error))
                treesit-defun-type-regexp nix-mode--defun-type-regexp
                treesit-defun-name-function #'nix-mode--defun-name
                treesit-simple-imenu-settings
                '(("Binding" "\\`binding\\'" nil nil))
                treesit-thing-settings
                `((nix
                   (list ,(rx bos (or "attrset_expression" "rec_attrset_expression"
                                       "let_attrset_expression" "list_expression"
                                       "formals" "parenthesized_expression") eos))
                   (sexp (not ,(rx bos (or "source_code" "comment"
                                           "binding_set" "inherited_attrs"
                                           (any "][(){};,")) eos)))
                   (sentence ,(rx bos (or "binding" "inherit" "inherit_from") eos))
                   (text ,(rx bos (or "comment" "string_fragment") eos)))))
    (treesit-major-mode-setup)
    (setq-local forward-sexp-function #'treesit-forward-sexp)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.nix\\'" . nix-mode))
;;;###autoload
(add-to-list 'auto-mode-alist '("/flake\\.lock\\'" . js-json-mode))

;;; Formatting

(defcustom nix-formatter '("nixfmt" "-")
  "Program and arguments for formatting Nix buffers.
The formatter reads standard input and writes the result to standard output."
  :type '(cons string (repeat string))
  :group 'nix)

(defun nix-mode--format-into (output)
  "Run `nix-formatter' on the current buffer, sending stdout to OUTPUT."
  (let* ((program (car nix-formatter))
         (path (or (and program (executable-find program))
                   (user-error "Cannot find Nix formatter %S" program)))
         (errors (make-temp-file "nix-format-")))
    (unwind-protect
        (let ((status (apply #'call-process-region
                             (point-min) (point-max) path nil
                             (list output errors) nil (cdr nix-formatter))))
          (unless (equal status 0)
            (user-error "%s failed (%s) %s" program status
                        (with-temp-buffer
                          (insert-file-contents errors)
                          (string-trim (buffer-string)))))
          (when (and (zerop (buffer-size output)) (> (buffer-size) 0))
            (user-error "%s returned no output" program)))
      (delete-file errors))))

(put 'nix-mode--format-into 'romacs-lint-cost '(wait . "waits for the Nix formatter"))

;;;###autoload
(defun nix-format-buffer ()
  "Replace the buffer with the output of `nix-formatter'.
Report formatter errors without changing the source."
  (interactive nil nix-mode)
  (let ((output (generate-new-buffer " *nix-format*")))
    (unwind-protect
        (save-excursion
          (save-restriction
            (widen)
            (nix-mode--format-into output)
            (replace-region-contents (point-min) (point-max) output)))
      (kill-buffer output))))

;;;###autoload
(define-minor-mode nix-format-on-save-mode
  "Format the buffer with `nix-format-buffer' before every save."
  :group 'nix
  :lighter nil
  (if nix-format-on-save-mode
      (add-hook 'before-save-hook #'nix-format-buffer nil t)
    (remove-hook 'before-save-hook #'nix-format-buffer t)))

;;; Shebang detection

(defun nix-mode--interpreter-mode (interpreter)
  "Return the mode matching INTERPRETER as a whole name."
  (assoc-default (file-name-nondirectory interpreter) interpreter-mode-alist
                 (lambda (regexp name)
                   (string-match-p (format "\\`\\(?:%s\\)\\'" regexp) name))))

;;;###autoload
(defconst nix-mode--shebang-regexp
  (concat "\\`#![ \t]*\\(?:[^ \t\n]*/\\)?\\(?:env[ \t]+\\(?:-S[ \t]+\\)?\\)?nix-shell"
          "\\(?:[ \t]*\n#![ \t]*nix-shell\\)?"
          "[ \t]+\\(?:.*[ \t]\\)?-i[ \t]+\\([^ \t\n]+\\)")
  "Match a nix-shell shebang and capture its interpreter on line one or two.")

;;;###autoload
(defun nix-shebang-mode ()
  "Select the mode for the interpreter named by nix-shell's -i flag."
  (when-let* ((interpreter
               (save-excursion
                 (goto-char (point-min))
                 (let ((case-fold-search nil))
                   (and (looking-at nix-mode--shebang-regexp)
                        (match-string-no-properties 1))))))
    (if-let* ((mode (nix-mode--interpreter-mode interpreter)))
        (set-auto-mode-0 mode)
      (let ((magic-mode-alist
             (remove (cons nix-mode--shebang-regexp 'nix-shebang-mode)
                     magic-mode-alist)))
        (set-auto-mode)))))

;;;###autoload
(add-to-list 'magic-mode-alist (cons nix-mode--shebang-regexp 'nix-shebang-mode))

(provide 'nix-mode)
;;; nix-mode.el ends here
