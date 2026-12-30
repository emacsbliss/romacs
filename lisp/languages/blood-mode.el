;;; blood-mode.el --- Tree-sitter support for Blood  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'project)
(require 'treesit)
(eval-when-compile (require 'rx))

(add-to-list 'treesit-language-source-alist
             '(blood "https://github.com/anomalyco/tree-sitter-blood"
                     :commit "53868306130cb4039580b2d12bf9d57684f93ab8"))

(defgroup blood nil
  "Editing Blood source and manifests."
  :group 'languages)

(defcustom blood-indent-offset 4
  "Number of columns for a Blood block or continuation."
  :type 'natnum
  :safe #'natnump
  :group 'blood)

(defvar blood-mode-syntax-table
  (let ((table (make-syntax-table)))
    (dolist (char '(?+ ?- ?* ?= ?% ?& ?| ?^ ?! ?< ?> ?@ ?$ ?~))
      (modify-syntax-entry char "." table))
    (modify-syntax-entry ?_ "_" table)
    (modify-syntax-entry ?' "\"" table)
    (modify-syntax-entry ?/ ". 12b" table)
    (modify-syntax-entry ?\n "> b" table)
    table)
  "Syntax table for `blood-mode'.")

(defun blood--fence (node start end &optional plain)
  "Fence NODE in START to END, restoring normal quotes if PLAIN."
  (let ((beg (treesit-node-start node))
        (last (1- (treesit-node-end node)))
        (fence (unless plain (string-to-syntax "|"))))
    (pcase (treesit-node-type node)
      ("interpolation_expression" (setq beg (1+ beg)))
      ("raw_string"
       (when (<= start last (1- end))
         (save-excursion
           (goto-char last)
           (when (< (skip-chars-backward "\\\\" (max start beg)) 0)
             (put-text-property (point) last 'syntax-table (string-to-syntax ".")))))))
    ;; Adding or removing the first interpolation can change a prior quote.
    (when (and (< beg end) (not (equal fence (get-text-property beg 'syntax-table))))
      (put-text-property beg (1+ beg) 'syntax-table fence)
      (when (< beg start) (syntax-ppss-flush-cache beg)))
    (when (and fence (<= start last (1- end)))
      (put-text-property last (1+ last) 'syntax-table fence))))

(defun blood--syntax-edge (root edge start end)
  "Restore delimiters in START to END for literals crossing EDGE in ROOT."
  (when (< (point-min) edge (point-max))
    (let ((node (treesit-node-descendant-for-range root (1- edge) (1+ edge) t)))
      (while node
        (pcase (treesit-node-type node)
          ((or "raw_string" "block_string")
           (blood--fence node start end))
          ("interpolation_expression"
           (when (equal (treesit-node-type (treesit-node-parent node)) "string")
             (blood--fence node start end)))
          ("string"
           (blood--fence node start end
                         (not (treesit-search-subtree
                               node "interpolation_expression" nil nil 1)))))
        (setq node (treesit-node-parent node))))))

(defun blood--syntax-propertize (start end)
  "Fence strings and their embedded expressions between START and END."
  (let ((root (treesit-buffer-root-node 'blood)))
    (blood--syntax-edge root start start end)
    (blood--syntax-edge root end start end)
    (goto-char start)
    (while (re-search-forward
            (rx (or "\"\"\"" (seq symbol-start "r" (* "#") "\"") "${")) end t)
      (let ((node (treesit-node-descendant-for-range
                   root (match-beginning 0) (point) t)))
        (pcase (treesit-node-type node)
          ((or "block_string" "raw_string")
           (blood--fence node start end)
           (goto-char (min end (treesit-node-end node))))
          ("interpolation_expression"
           (let ((parent (treesit-node-parent node)))
             (when (equal (treesit-node-type parent) "string")
               (blood--fence parent start end)
               (blood--fence node start end)))))))))

(defvar blood--font-lock-settings
  (treesit-font-lock-rules
   :default-language 'blood
   :feature 'comment
   '((doc_comment) @font-lock-doc-face
     [(line_comment) (shebang)] @font-lock-comment-face)
   :feature 'string
   '([(string_content) (string_dollar_raw) "\"" (raw_string) (block_string)
      (bytes_string) (c_string) (char)] @font-lock-string-face
     [(escape_sequence) (string_dollar)] @font-lock-escape-face
     [(interpolation_name) (dollar_hole)] @font-lock-variable-use-face)
   :feature 'keyword
   '([(visibility) (quote_open) "namespace" "struct" "enum" "const" "test"
      "prop" "trait" "impl" "type" "service" "shareable" "extern" "default"
      "layer" "bundle" "linear" "dyn" "requires" "ensures" "needs" "fails"
      "where" "let" "mut" "move" "view" "is" "in" "from" "catch" "provide"
      "defer" "errdefer" "fn" "if" "else" "match" "loop" "while" "for"
      "continue" "return" "break" "try" "assert" "fail" "scope" "fork"
      "all" "race" "race_ok" "with_timeout" "as"] @font-lock-keyword-face
     (self) @font-lock-builtin-face)
   :feature 'definition
   '((fn_item [(identifier) (raw_identifier)] @font-lock-function-name-face
              :anchor [(type_parameters) (parameters)])
     (const_item name: (_) @font-lock-constant-face)
     (parameter name: (_) @font-lock-variable-name-face)
     (closure_parameter name: (_) @font-lock-variable-name-face)
     (block_params name: (_) @font-lock-variable-name-face)
     (let_member name: (_) @font-lock-variable-name-face)
     (let_statement pattern: (primary (path (path_segment name: (_) @font-lock-variable-name-face))))
     (field name: (_) @font-lock-property-name-face)
     (variant name: (_) @font-lock-constant-face))
   :feature 'type
   '((namespace_item [(identifier) (raw_identifier)] @font-lock-type-face)
     (struct_item name: (_) @font-lock-type-face)
     (enum_item name: (_) @font-lock-type-face)
     (type_item name: (_) @font-lock-type-face)
     (trait_item name: (_) @font-lock-type-face)
     (service_item name: (_) @font-lock-type-face)
     (layer_item name: (_) @font-lock-type-face)
     (bundle_item name: (_) @font-lock-type-face)
     (type_parameter name: (_) @font-lock-type-face)
     (type_segment [(identifier) (raw_identifier)] @font-lock-type-face)
     [(scalar_type) (self_type)] @font-lock-type-face
     (manifest_item ["Package" "Workspace"] @font-lock-type-face)
     (construct_expr (path (path_segment) @font-lock-type-face))
     (construct_expr (member_expr property: (_) @font-lock-type-face)))
   :feature 'function
   '((call_expr function: (primary (path (path_segment) @font-lock-function-call-face)))
     (generic_call_expr function: (primary (path (path_segment) @font-lock-function-call-face)))
     (call_expr function: (member_expr property: (_) @font-lock-function-call-face))
     (generic_call_expr function: (member_expr property: (_) @font-lock-function-call-face)))
   :feature 'property
   '((member_expr property: (_) @font-lock-property-use-face)
     (field_initializer name: (_) @font-lock-property-name-face)
     (raw_identifier) @font-lock-variable-use-face)
   :feature 'literal
   '((number) @font-lock-number-face
     [(boolean) (implicit_variant)] @font-lock-constant-face)
   :feature 'annotation
   :override t
   '([(attribute) (pin)] @font-lock-preprocessor-face)
   :feature 'operator
   '(["+" "-" "*" "/" "%" "&" "|" "^" "!" "~" ".." "..=" "..." "->" "=>"
      "==" "!=" "<=" ">=" "<<" ">>" "&&" "||" "??" "+=" "-=" "*=" "/="
      "%=" "&=" "|=" "^=" "<<=" ">>=" "=" "<" ">" "?"] @font-lock-operator-face)
   :feature 'punctuation
   '(["(" ")" "[" "]" "{" "}"] @font-lock-bracket-face
     ["," ";" ":" "::" "."] @font-lock-delimiter-face))
  "Blood highlighting based on the grammar's highlights.scm.")

(defconst blood--imenu-settings
  '(("Namespace" "\\`namespace_item\\'" nil nil)
    ("Function" "\\`fn_item\\'" nil nil)
    ("Struct" "\\`struct_item\\'" nil nil)
    ("Enum" "\\`enum_item\\'" nil nil)
    ("Type" "\\`type_item\\'" nil nil)
    ("Trait" "\\`trait_item\\'" nil nil)
    ("Implementation" "\\`impl_item\\'" nil nil)
    ("Constant" "\\`const_item\\'" nil nil)
    ("Service" "\\`service_item\\'" nil nil)
    ("Layer" "\\`layer_item\\'" nil nil)
    ("Bundle" "\\`bundle_item\\'" nil nil)
    ("Test" "\\`test_item\\'" nil nil))
  "Imenu groups for Blood declarations.")

(defun blood--defun-name (node)
  "Return the name of declaration NODE, using the last part of a path."
  (pcase (treesit-node-type node)
    ("impl_item"
     (concat (treesit-node-text (treesit-node-child-by-field-name node "trait") t)
             " for "
             (treesit-node-text (treesit-node-child-by-field-name node "type") t)))
    ("test_item"
     (treesit-node-text (treesit-node-child-by-field-name node "name") t))
    (_ (treesit-node-text
        (treesit-search-subtree node (rx bos (opt "raw_") "identifier" eos)
                                t nil 1)
        t))))

(defun blood--project (dir)
  "Find the Blood workspace or package containing DIR for Eglot."
  (when-let* (((bound-and-true-p eglot-lsp-context))
              (root (or (locate-dominating-file dir "workspace.blood")
                        (locate-dominating-file dir "package.blood"))))
    (cons 'transient (expand-file-name root))))

(defun blood--line-anchor (position offset)
  "Return an indent anchor OFFSET columns from POSITION's indentation."
  (save-excursion
    (goto-char position)
    (back-to-indentation)
    (cons (point) offset)))

(defun blood--previous-token ()
  "Return the previous token, ignoring a trailing line comment."
  (skip-chars-backward " \t\n")
  (when (> (point) (point-min))
    (let ((token (treesit-node-at (1- (point)))))
      (if (equal (treesit-node-type token) "line_comment")
          (progn
            (goto-char (treesit-node-start token))
            (skip-chars-backward " \t")
            (unless (bolp) (treesit-node-at (1- (point)))))
        token))))

(defun blood--open-indent (open close)
  "Anchor to OPEN, discounting a continued header for a body or its CLOSE."
  (save-excursion
    (goto-char open)
    (back-to-indentation)
    (let ((offset (if close 0 blood-indent-offset)))
      (when (and (>= (current-column) blood-indent-offset)
                 (looking-at-p
                  (rx (or "&&" "||"
                          (seq (or "needs" "fails" "requires" "ensures" "where")
                               symbol-end)))))
        (setq offset (- offset blood-indent-offset)))
      (cons (point) offset))))

(defun blood--incomplete-indent (bol)
  "Find an anchor for an empty or unfinished line starting at BOL."
  (save-excursion
    (goto-char bol)
    (let* ((state (syntax-ppss bol))
           (open (nth 1 state))
           (close (memq (char-after) '(?\} ?\] ?\))))
           (prev (blood--previous-token)))
      (cond
       ((nth 3 state) nil)
       ((and (not close)
             (member (treesit-node-type prev)
                     '("=" "=>" "->" "+" "-" "*" "/" "%" "&&" "||" "??"
                       "==" "!=" "<=" ">=" "+=" "-=" "*=" "/=" "%=" "&="
                       "|=" "^=" "<<=" ">>=" "<<" ">>" "&" "|" "^" "is")))
        (blood--line-anchor (treesit-node-start prev) blood-indent-offset))
       (open (blood--open-indent open close))
       (t (cons (point-min) 0))))))

(defun blood--indent-base (parent type)
  "Find the declaration or expression governing TYPE under PARENT."
  (pcase (treesit-node-type parent)
    ("block"
     (let ((owner (treesit-node-parent parent)))
       (if (and (not (equal (treesit-node-field-name parent) "else"))
                (member (treesit-node-type owner)
                        '("fn_item" "test_item" "if_expr" "while_expr"
                          "for_expr" "loop_expr" "let_statement")))
           owner parent)))
    ("binary_expr" (treesit-parent-while parent "binary_expr"))
    ("if_expr" (treesit-parent-while parent "if_expr"))
    ((or "try_expr" "catch_expr")
     (let* ((catch (and (member type '("catch_arm" "}"))
                        (treesit-search-subtree parent (rx bos "catch" eos) nil t 1)))
            (start (treesit-node-start catch)))
       (if (and start (= start (car (blood--line-anchor start 0)))) catch parent)))
    (_ parent)))

(defun blood--align-p (node parent base type)
  "Whether NODE of TYPE under PARENT lines up with BASE."
  (or (member type '("}" "]" ")" ">"))
      (member (treesit-node-type (treesit-node-prev-sibling node))
              '("attribute" "pin"))
      (and (member type '("else" "catch" "line_comment"))
           (member (treesit-node-type parent) '("if_expr" "catch_expr" "try_expr"))
           (equal (treesit-node-type (treesit-node-parent base)) "statement"))
      (and (equal type "block")
           (member (treesit-node-type parent) '("fn_item" "test_item" "if_expr")))
      (and (equal (treesit-node-type base) "binary_expr")
           (member (treesit-node-field-name base) '("pattern" "guard")))))

(defun blood--indent (node parent bol)
  "Return the indentation of NODE at BOL relative to PARENT."
  (let ((kind (treesit-node-type parent))
        (type (treesit-node-type node)))
    (cond
     ((member kind '("raw_string" "block_string" "string" "string_content")) nil)
     ((and (equal kind "block")
           (equal (treesit-node-type (treesit-node-parent parent)) "ERROR"))
      (blood--open-indent (treesit-node-start parent) (equal type "}")))
     ;; The grammar also accepts a line-leading unary minus as subtraction.
     ((or (null node) (equal kind "ERROR")
          (and (equal kind "source_file")
               (member type '("line_comment" "doc_comment"))
               (treesit-node-check parent 'has-error))
          (and (equal type "-") (equal kind "binary_expr")
               (eq (1+ bol) (treesit-node-start (treesit-node-next-sibling node)))))
      (blood--incomplete-indent bol))
     ((equal kind "source_file") (cons (line-beginning-position) 0))
     (t
      (let ((base (blood--indent-base parent type)))
        (blood--line-anchor (treesit-node-start base)
                            (if (blood--align-p node parent base type)
                                0 blood-indent-offset)))))))

;;;###autoload
(define-derived-mode blood-mode prog-mode "Blood"
  "Major mode for Blood source files and manifests."
  (setq-local comment-start "// "
              comment-end ""
              comment-start-skip "//+\\s-*"
              electric-indent-chars (append "{}()[]" electric-indent-chars)
              indent-tabs-mode nil)
  (add-hook 'project-find-functions #'blood--project nil t)
  (when (and (treesit-ensure-installed 'blood) (treesit-ready-p 'blood))
    (treesit-parser-create 'blood)
    (setq-local syntax-propertize-function #'blood--syntax-propertize
                treesit-indent-function #'blood--indent
                treesit-font-lock-settings blood--font-lock-settings
                treesit-font-lock-feature-list
                '((comment definition)
                  (keyword string type annotation)
                  (function literal property)
                  (operator punctuation))
                treesit-defun-type-regexp
                (rx bos (or "namespace" "fn" "struct" "enum" "type" "trait"
                            "impl" "const" "service" "layer" "bundle" "test")
                    "_item" eos)
                treesit-defun-name-function #'blood--defun-name
                treesit-simple-imenu-settings blood--imenu-settings)
    (treesit-major-mode-setup)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.blood\\'" . blood-mode))

(provide 'blood-mode)
;;; blood-mode.el ends here
