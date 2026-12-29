;;; purify-e5-perf-tests.el --- Regression & parity tests for Smith E5 -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Regression tests for S7-4 (ox/ox-html), S7-6 (org-lint),
;; S7-3a (treesit indent query & navigate-thing), and S7-5 (outline-hide-sublevels).

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'org)
(require 'ox)
(require 'ox-html)
(require 'ox-latex)
(require 'ox-ascii)
(require 'org-lint)
(require 'treesit)
(require 'outline)
(require 'rust-ts-mode)
(require 'c-ts-mode)

(defvar org-html-standalone-image-predicate)

;;;; S7-4: ox.el & ox-html.el

(defun purify-e5--parse-export (org-text &optional backend)
  "Parse ORG-TEXT and return `(TREE . INFO)' for export tests."
  (with-temp-buffer
    (insert org-text)
    (org-mode)
    (let* ((be (org-export-get-backend (or backend 'html)))
           (info (org-combine-plists
                  (org-export--get-export-attributes be nil nil t)
                  (org-export--get-buffer-attributes)
                  (org-export-get-environment be nil nil)))
           (tree (org-element-parse-buffer)))
      (plist-put info :back-end be)
      (plist-put info :translate-alist (org-export-get-all-transcoders be))
      (plist-put info :exported-data (make-hash-table :test #'eq))
      (org-export--prune-tree tree info)
      (setq info (org-export--collect-tree-properties tree info))
      (cons tree info))))

(defun purify-e5--export-html (doc &optional ext-plist)
  "Export DOC to HTML body deterministically."
  (let ((org-export-with-author nil)
        (org-export-with-date nil)
        (org-export-with-creator nil)
        (org-html-validation-link nil)
        (org-export-time-stamp-file nil)
        (org-export-use-babel nil)
        (org-html-htmlize-output-type nil))
    (with-temp-buffer
      (insert doc)
      (org-mode)
      (org-export-as 'html nil nil t ext-plist))))

(ert-deftest purify-e5-ox-table-uncaptioned-skips-ordinal ()
  "Uncaptioned HTML tables skip `org-export-get-ordinal'; captioned ones number."
  (let ((calls 0)
        (orig (symbol-function 'org-export-get-ordinal)))
    (cl-letf (((symbol-function 'org-export-get-ordinal)
               (lambda (&rest args)
                 (cl-incf calls)
                 (apply orig args))))
      (purify-e5--export-html "| a | b |\n| 1 | 2 |\n\n| c | d |\n| 3 | 4 |\n")
      (should (= calls 0))
      (let ((html (purify-e5--export-html
                   "| a | b |\n\n#+CAPTION: First\n| c | d |\n\n#+CAPTION: Second\n| e | f |\n")))
        (should (= calls 2))
        (should (string-match-p "Table 1:" html))
        (should (string-match-p "Table 2:" html))))))

(ert-deftest purify-e5-ox-math-environments-numbered-and-unnumbered ()
  "Numbered math environments number sequentially; starred/displaymath do not."
  (let* ((doc (concat "\\begin{equation}\na=1\n\\end{equation}\n\n"
                      "\\begin{equation*}\nb=2\n\\end{equation*}\n\n"
                      "\\begin{displaymath}\nc=3\n\\end{displaymath}\n\n"
                      "\\begin{align}\nd=4\n\\end{align}\n\n"
                      "\\begin{verbatim}\ne=5\n\\end{verbatim}\n"))
         (html (purify-e5--export-html doc '(:with-latex html)))
         (pair (purify-e5--parse-export doc))
         (tree (car pair))
         (info (cdr pair))
         (envs (org-element-map tree 'latex-environment #'identity info)))
    (should (string-match-p "<span class=\"equation-label\">\n1\n</span>" html))
    (should (string-match-p "<span class=\"equation-label\">\n2\n</span>" html))
    (should-not (string-match-p "<span class=\"equation-label\">\n3\n</span>" html))
    (plist-put info :org-export--transcoding t)
    (should (equal (mapcar (lambda (e)
                             (org-export-get-ordinal
                              e info nil #'org-html--numbered-math-environment-p))
                           envs)
                   '(1 nil nil 2 nil)))))

(ert-deftest purify-e5-ox-ordinal-allowlist-and-standalone-predicate ()
  "Pure predicates cache; arbitrary symbols do not; dynamic image predicate keys."
  (let* ((doc (concat "[[file:a.png]]\n\n"
                      "#+CAPTION: Cap1\n[[file:b.png]]\n\n"
                      "[[file:c.png]]\n\n"
                      "#+CAPTION: Cap2\n[[file:d.png]]\n"))
         (pair (purify-e5--parse-export doc))
         (tree (car pair))
         (info (cdr pair))
         (links (org-element-map tree 'link #'identity info))
         (state t)
         (custom-calls 0))
    (plist-put info :org-export--transcoding t)
    ;; Dynamic `org-html-standalone-image-predicate': nil vs pure symbol.
    (let ((org-html-standalone-image-predicate nil))
      (should (equal (mapcar (lambda (l)
                               (org-export-get-ordinal
                                l info nil #'org-html-standalone-image-p))
                             links)
                     '(1 2 3 4))))
    (let ((org-html-standalone-image-predicate #'org-html--has-caption-p))
      (should (equal (mapcar (lambda (l)
                               (org-export-get-ordinal
                                l info nil #'org-html-standalone-image-p))
                             links)
                     '(nil 1 nil 2))))
    ;; Re-querying with nil must still see all 4 (separate cache key).
    (let ((org-html-standalone-image-predicate nil))
      (should (= (org-export-get-ordinal
                  (nth 3 links) info nil #'org-html-standalone-image-p)
                 4)))
    ;; Arbitrary symbol predicate MUST NOT be cached.
    (cl-letf (((symbol-function 'purify-e5--dyn-pred)
               (lambda (_el _info) (cl-incf custom-calls) state)))
      (should (= (org-export-get-ordinal
                  (nth 1 links) info nil 'purify-e5--dyn-pred)
                 2))
      (setq state nil)
      (should-not (org-export-get-ordinal
                   (nth 1 links) info nil 'purify-e5--dyn-pred))
      (should (> custom-calls 2)))
    ;; Dynamic impure `org-html-standalone-image-predicate' MUST NOT be cached.
    (let ((allow t))
      (cl-letf (((symbol-function 'purify-e5--img-pred)
                 (lambda (_p) allow)))
        (let ((org-html-standalone-image-predicate 'purify-e5--img-pred))
          (should (= (org-export-get-ordinal
                      (nth 0 links) info nil #'org-html-standalone-image-p)
                     1))
          (setq allow nil)
          (should-not (org-export-get-ordinal
                       (nth 0 links) info nil #'org-html-standalone-image-p)))))))

(ert-deftest purify-e5-ox-radio-loc-and-invalidation ()
  "Radio first-match, continued loc, filter mutation, and `:ignore-list' invalidation."
  (let* ((doc (concat "<<<Foo  Bar>>> and <<<foo bar>>>.\n\n"
                      "Link to foo bar.\n\n"
                      "#+begin_src text -n\na\nb\n#+end_src\n\n"
                      "#+begin_src text +n\nc\nd\ne\n#+end_src\n\n"
                      "#+begin_example +n 2\nf\n#+end_example\n\n"
                      "#+begin_src text -n 10\ng\n#+end_src\n\n"
                      "#+begin_src text +n\nh\n#+end_src\n"))
         (pair (purify-e5--parse-export doc))
         (tree (car pair))
         (info (cdr pair))
         (radios (org-element-map tree 'radio-target #'identity info))
         (rlink (org-element-map tree 'link
                  (lambda (l) (and (equal (org-element-property :type l) "radio") l))
                  info t))
         (blocks (org-element-map tree '(src-block example-block) #'identity info)))
    (plist-put info :org-export--transcoding t)
    ;; Radio link resolves to FIRST matching radio-target.
    (should (eq (org-export-resolve-radio-link rlink info) (nth 0 radios)))
    ;; Ignoring first radio-target invalidates index and resolves to second.
    (plist-put info :ignore-list (list (nth 0 radios)))
    (should (eq (org-export-resolve-radio-link rlink info) (nth 1 radios)))
    ;; Continued loc matches non-transcoding reference.
    (let ((expected (progn
                      (plist-put info :org-export--transcoding nil)
                      (prog1 (mapcar (lambda (b) (org-export-get-loc b info)) blocks)
                        (plist-put info :org-export--transcoding t)))))
      (should (equal expected '(0 2 6 9 10)))
      (should (equal (mapcar (lambda (b) (org-export-get-loc b info)) blocks)
                     expected)))
    ;; Mutating `:ignore-list' via tail `nconc' invalidates loc index too.
    (nconc (plist-get info :ignore-list) (list (nth 1 blocks)))
    (should (equal (mapcar (lambda (b) (org-export-get-loc b info)) blocks)
                   '(0 nil 3 9 10)))
    ;; Reset `:ignore-list' to nil, warm both caches, then mutate AST in place
    ;; inside a filter while keeping `:parse-tree' and `:ignore-list' eq.
    (plist-put info :ignore-list nil)
    (should (eq (org-export-resolve-radio-link rlink info) (nth 0 radios)))
    (should (= (org-export-get-loc (nth 1 blocks) info) 2))
    (org-export-filter-apply-functions
     (list (lambda (val _be _inf)
             (org-element-put-property (nth 0 radios) :value "Changed")
             (org-element-put-property (nth 0 blocks) :value "a\nb\nc\nd\n")
             val))
     "x" info)
    (should (eq (org-export-resolve-radio-link rlink info) (nth 1 radios)))
    (should (= (org-export-get-loc (nth 1 blocks) info) 4))))

(ert-deftest purify-e5-ox-radio-unicode-case-fold ()
  "Radio-target index matches `org-string-equal-ignore-case' for Unicode folding."
  ;; Single target Σ linked by final sigma ς.
  (let ((html (purify-e5--export-html "<<<Σ>>>.\n\nSee ς.\n")))
    (should (string-match-p "<a href=\"#org[0-9a-f]+\">ς</a>" html)))
  ;; First-match precedence across Unicode case-fold equivalences.
  (dolist (pair '(("ΟΣ" "ος") ("ς" "σ") ("Σ" "ς")
                  ("ſame" "Same") ("ı" "I") ("µ" "Μ") ("Σας" "ΣΑΣ")))
    (let* ((doc (format "<<<%s>>> and <<<%s>>>.\n\nSee %s.\n"
                        (car pair) (cadr pair) (cadr pair)))
           (pair-data (purify-e5--parse-export doc))
           (tree (car pair-data))
           (info (cdr pair-data))
           (rlink (org-element-map tree 'link
                    (lambda (l) (and (equal (org-element-property :type l) "radio") l))
                    info t))
           (direct (org-element-property
                    :value (org-export-resolve-radio-link rlink info))))
      (plist-put info :org-export--transcoding t)
      (should (equal direct (car pair)))
      (should (equal (org-element-property
                      :value (org-export-resolve-radio-link rlink info))
                     direct))))
  ;; Special-casing string expansion ("ß" vs "SS") must NOT falsely match.
  (let* ((pair-data (purify-e5--parse-export "<<<ß>>>.\n\nSee SS.\n"))
         (info (cdr pair-data))
         (fake-link (org-element-create 'link '(:type "radio" :path "SS"))))
    (plist-put info :org-export--transcoding t)
    (should-not (org-export-resolve-radio-link fake-link info))))

(ert-deftest purify-e5-ox-ordinal-inline-image-rules ()
  "Changing `:html-inline-image-rules' mid-export updates standalone image ordinals."
  (let ((orig-params (copy-tree org-link-parameters)))
    (unwind-protect
        (progn
          (org-link-set-parameters
           "e5img"
           :export (lambda (_path _desc _backend info)
                     (plist-put info :html-inline-image-rules
                                '(("file" . "\\.\\(jpg\\|png\\)\\'")))
                     "Switched"))
          (let ((html (purify-e5--export-html
                       (concat "#+CAPTION: One\n[[file:pic.jpg]]\n\n"
                               "[[e5img:enable]]\n\n"
                               "#+CAPTION: Two\n[[file:pic.png]]\n")
                       '(:html-inline-image-rules (("file" . "\\.jpg\\'"))))))
            (should (string-match-p "Figure 1:" html))
            (should (string-match-p "Figure 2:" html))))
      (setq org-link-parameters orig-params)
      (org-link-make-regexps)
      (org-element-update-syntax))
    ;; Verify derived link regexps and parser syntax were restored.
    (let* ((pair (purify-e5--parse-export "[[e5img:example]]\n"))
           (link (org-element-map (car pair) 'link #'identity (cdr pair) t)))
      (should (equal (org-element-property :type link) "fuzzy"))))
  ;; In-place mutation of `:html-inline-image-rules' alist must also miss cache.
  (let* ((pair (purify-e5--parse-export "[[file:pic.png]]\n"))
         (tree (car pair))
         (info (cdr pair))
         (img (org-element-map tree 'link #'identity info t))
         (rules (list (cons "file" "\\.png\\'"))))
    (plist-put info :org-export--transcoding t)
    (plist-put info :html-inline-image-rules rules)
    (should (= (org-export-get-ordinal img info nil #'org-html-standalone-image-p) 1))
    (setcdr (car rules) "\\.jpg\\'")
    (should-not (org-export-get-ordinal img info nil #'org-html-standalone-image-p))))

(ert-deftest purify-e5-ox-math-ordinal-case-fold-search ()
  "Math ordinal cache key respects `case-fold-search' across Equation/equation."
  (let* ((doc (concat "\\begin{Equation}\nx = 1\n\\end{Equation}\n\n"
                      "\\begin{equation}\ny = 2\n\\end{equation}\n"))
         (pair (purify-e5--parse-export doc))
         (tree (car pair))
         (info (cdr pair))
         (envs (org-element-map tree 'latex-environment #'identity info))
         (e1 (nth 0 envs))
         (e2 (nth 1 envs)))
    (plist-put info :org-export--transcoding t)
    (let ((case-fold-search nil))
      (should-not (org-export-get-ordinal e1 info nil #'org-html--numbered-math-environment-p))
      (should (= (org-export-get-ordinal e2 info nil #'org-html--numbered-math-environment-p) 1)))
    (let ((case-fold-search t))
      (should (= (org-export-get-ordinal e1 info nil #'org-html--numbered-math-environment-p) 1))
      (should (= (org-export-get-ordinal e2 info nil #'org-html--numbered-math-environment-p) 2)))))

(ert-deftest purify-e5-ox-ordinal-search-spaces-regexp ()
  "Image ordinal cache key respects `search-spaces-regexp'."
  (let* ((pair (purify-e5--parse-export "[[file:my-pic.png]]\n\n[[file:my pic.png]]\n"))
         (tree (car pair))
         (info (cdr pair))
         (links (org-element-map tree 'link #'identity info))
         (l1 (nth 0 links))
         (l2 (nth 1 links)))
    (plist-put info :org-export--transcoding t)
    (plist-put info :html-inline-image-rules '(("file" . "my pic\\.png\\'")))
    (let ((search-spaces-regexp "[ -]+"))
      (should (= (org-export-get-ordinal l1 info nil #'org-html-standalone-image-p) 1))
      (should (= (org-export-get-ordinal l2 info nil #'org-html-standalone-image-p) 2)))
    (let ((search-spaces-regexp nil))
      (should-not (org-export-get-ordinal l1 info nil #'org-html-standalone-image-p))
      (should (= (org-export-get-ordinal l2 info nil #'org-html-standalone-image-p) 1)))))

(ert-deftest purify-e5-ox-ignore-list-interior-delq ()
  "Interior `delq' on `:ignore-list' invalidates radio, loc, and ordinal caches."
  (let* ((doc (concat "<<<Foo>>> and <<<Foo>>> and <<<Foo>>>.\n\nSee Foo.\n\n"
                      "[[file:a.png]]\n\n[[file:b.png]]\n\n"
                      "#+begin_src text -n\na\n#+end_src\n\n"
                      "#+begin_src text +n\nb\n#+end_src\n\n"
                      "#+begin_src text +n\nc\n#+end_src\n"))
         (pair (purify-e5--parse-export doc))
         (tree (car pair))
         (info (cdr pair))
         (radios (org-element-map tree 'radio-target #'identity info))
         (rlink (org-element-map tree 'link
                  (lambda (l) (and (equal (org-element-property :type l) "radio") l))
                  info t))
         (imgs (org-element-map tree 'link
                 (lambda (l) (and (equal (org-element-property :type l) "file") l))
                 info))
         (blocks (org-element-map tree 'src-block #'identity info))
         ;; Keep head=(car radios) and tail=(cadr blocks); delete interior items.
         (ig (list (nth 0 radios) (nth 1 radios) (nth 0 imgs)
                   (nth 0 blocks) (nth 1 blocks))))
    (plist-put info :org-export--transcoding t)
    (plist-put info :ignore-list ig)
    (should (eq (org-export-resolve-radio-link rlink info) (nth 2 radios)))
    (should (= (org-export-get-loc (nth 2 blocks) info) 0))
    (should (= (org-export-get-ordinal (nth 1 imgs) info nil #'org-html-standalone-image-p) 1))
    ;; Interior `delq' keeps head and tail cons `eq'.
    (delq (nth 1 radios) ig)
    (delq (nth 0 imgs) ig)
    (delq (nth 0 blocks) ig)
    (should (eq (org-export-resolve-radio-link rlink info) (nth 1 radios)))
    (should (= (org-export-get-loc (nth 2 blocks) info) 1))
    (should (= (org-export-get-ordinal (nth 1 imgs) info nil #'org-html-standalone-image-p) 2))))

;;;; S7-6: org-lint.el

(ert-deftest purify-e5-org-lint-collect-duplicates-parity ()
  "Hash-table `org-lint--collect-duplicates' preserves order, equal, and nil skip."
  (with-temp-buffer
    (insert (concat "* H1\n<<a b>>\n<<c d>>\n<<a  b>>\n<<c d>>\n<<a b>>\n<<unique>>\n"))
    (org-mode)
    (let* ((ast (org-element-parse-buffer))
           (targets (org-element-map ast 'target #'identity))
           (pos (mapcar #'org-element-begin targets))
           (got (org-lint--collect-duplicates
                 ast 'target
                 (lambda (tgt)
                   (let ((v (split-string (org-element-property :value tgt))))
                     (unless (equal v '("unique")) v)))
                 (lambda (tgt _) (org-element-begin tgt))
                 (lambda (k) (mapconcat #'identity k " ")))))
      ;; Exact order of original: first occurrences of dupes in order of
      ;; becoming duplicate (A, C), then subsequent dupes in reverse (A3, C2, A2).
      (should (equal got
                     (list (list (nth 0 pos) "a b")
                           (list (nth 1 pos) "c d")
                           (list (nth 4 pos) "a b")
                           (list (nth 3 pos) "c d")
                           (list (nth 2 pos) "a b")))))))

(ert-deftest purify-e5-org-lint-footnotes-parity ()
  "Footnote lint checkers preserve inline, anonymous, and standard distinctions."
  (with-temp-buffer
    (insert (concat "Std[fn:ok], missing[fn:miss], inline-def[fn:inl:body],\n"
                    "ref-to-inline[fn:inl], anon[fn::anonymous].\n\n"
                    "[fn:ok] Defined.\n\n"
                    "[fn:unused] Orphan.\n"))
    (org-mode)
    (let* ((ast (org-element-parse-buffer))
           (undef (org-lint-undefined-footnote-reference ast))
           (unref (org-lint-unreferenced-footnote-definition ast)))
      (should (= (length undef) 1))
      (should (equal (cadar undef) "Missing definition for footnote [miss]"))
      (should (= (length unref) 1))
      (should (equal (cadar unref) "No reference for footnote definition [unused]")))))

;;;; S7-3a: treesit.el

(ert-deftest purify-e5-treesit-indent-query-shapes-and-edges ()
  "Indent `query' preset handles Java/Ruby/PHP shapes, nil, zero-width, and `#pred?'."
  ;; Java block + Ruby-style ("(" _ @indent) + PHP-style field capture.
  (with-temp-buffer
    (insert "class Demo {\n  void f(int a, int b) {\n    int x = 1;\n    foo(a, b);\n  }\n}\n")
    (let* ((parser (treesit-parser-create 'java))
           (root (treesit-parser-root-node parser))
           (block (treesit-search-subtree root "\\`block\\'"))
           (params (treesit-search-subtree root "\\`formal_parameters\\'"))
           (invoc (treesit-search-subtree root "\\`method_invocation\\'"))
           (stmts (treesit-node-children block t))
           (m-java (funcall (alist-get 'query treesit-simple-indent-presets)
                            (treesit-query-compile 'java "(block (_) @indent)")))
           (m-ruby-shape (funcall (alist-get 'query treesit-simple-indent-presets)
                                  (treesit-query-compile 'java "(formal_parameters \"(\" _ @indent)")))
           (m-php-shape (funcall (alist-get 'query treesit-simple-indent-presets)
                                 (treesit-query-compile 'java "(method_invocation arguments: (_) @indent)"))))
      (should (funcall m-java (nth 0 stmts) block))
      (should (funcall m-java (nth 1 stmts) block))
      (should-not (funcall m-java nil block))
      (should (funcall m-ruby-shape (treesit-node-child params 1) params))
      (should (funcall m-php-shape (treesit-node-child-by-field-name invoc "arguments") invoc))
      ;; Narrowed buffer where node spans outside narrowing must not error.
      (save-restriction
        (narrow-to-region (1+ (treesit-node-start (nth 0 stmts)))
                          (treesit-node-end (nth 0 stmts)))
        (should (funcall m-java (nth 0 stmts) block)))))
  ;; Zero-width MISSING node must still be matched.
  (with-temp-buffer
    (insert "class C { void f() { int x = 1 } }")
    (let* ((parser (treesit-parser-create 'java))
           (root (treesit-parser-root-node parser))
           (decl (treesit-search-subtree root "\\`local_variable_declaration\\'"))
           (semi (cl-find-if (lambda (c) (= (treesit-node-start c) (treesit-node-end c)))
                             (treesit-node-children decl)))
           (m-zero (funcall (alist-get 'query treesit-simple-indent-presets)
                            (treesit-query-compile 'java "(local_variable_declaration \";\" @indent)"))))
      (should semi)
      (should (= (treesit-node-start semi) (treesit-node-end semi)))
      (should (funcall m-zero semi decl))))
  ;; Custom `#pred?' and `.pred?' callbacks must run on out-of-range captures too.
  (with-temp-buffer
    (insert "class D { void f() { int a = 1; int b = 2; int c = 3; } }")
    (let* ((parser (treesit-parser-create 'java))
           (root (treesit-parser-root-node parser))
           (block (treesit-search-subtree root "\\`block\\'"))
           (stmts (treesit-node-children block t))
           (seen 0))
      (cl-letf (((symbol-function 'purify-e5--ts-pred)
                 (lambda (_n) (cl-incf seen) t)))
        (dolist (qry (list (treesit-query-compile
                            'java '(((local_variable_declaration) @id
                                     (:pred purify-e5--ts-pred @id))))
                           (treesit-query-compile
                            'java "((local_variable_declaration) @id (#pred? purify-e5--ts-pred @id))")
                           (treesit-query-compile
                            'java "((local_variable_declaration) @id (.pred? purify-e5--ts-pred @id))")))
          (setq seen 0)
          (let ((m-pred (funcall (alist-get 'query treesit-simple-indent-presets) qry)))
            (should (funcall m-pred (nth 0 stmts) block))
            (should (= seen 3))))))))

(ert-deftest purify-e5-treesit-navigate-thing-tactics-and-callbacks ()
  "Lazy `treesit-navigate-thing' matches eager across tactics and preserves callbacks."
  (with-temp-buffer
    (insert (concat "void f1() {\n  if (1) { int a = 1; }\n  if (2) { int b = 2; }\n}\n"
                    "void f2() {\n  int c = 3;\n}\n"))
    (let* ((parser (treesit-parser-create 'c))
           (re "\\`\\(?:function_definition\\|compound_statement\\)\\'")
           (fn-pred (lambda (n) (string-match-p re (treesit-node-type n))))
           (positions (list (point-min) 5 18 25 45 55 (point-max))))
      ;; Full parity matrix across positions, args, sides, and all tactics.
      (dolist (tactic '(nil nested top-level parent-first restricted))
        (dolist (side '(beg end))
          (dolist (arg '(1 -1 2 -2))
            (dolist (pos positions)
              (should (equal (treesit-navigate-thing pos arg side re tactic parser)
                             (treesit-navigate-thing pos arg side fn-pred tactic parser)))))))
      ;; Verify pure forward navigation skips `treesit-thing-prev'.
      (let ((prev-calls 0)
            (orig-prev (symbol-function 'treesit-thing-prev)))
        (cl-letf (((symbol-function 'treesit-thing-prev)
                   (lambda (&rest args)
                     (cl-incf prev-calls)
                     (apply orig-prev args))))
          (should (treesit-navigate-thing 1 1 'beg "function_definition" 'nested parser))
          (should (= prev-calls 0))))
      ;; Verify callback-bearing predicate still calls both directions eagerly.
      (let ((prev-calls 0)
            (orig-prev (symbol-function 'treesit-thing-prev)))
        (cl-letf (((symbol-function 'treesit-thing-prev)
                   (lambda (&rest args)
                     (cl-incf prev-calls)
                     (apply orig-prev args))))
          (should (treesit-navigate-thing 1 1 'beg fn-pred 'nested parser))
          (should (> prev-calls 0)))))))

(ert-deftest purify-e5-treesit-navigate-named-fn-and-c-things ()
  "Callable `named' takes precedence; `c-ts-mode' `sentence'/`sexp' stay pure."
  ;; Stateful callable `named' function must not be treated as pure built-in.
  (with-temp-buffer
    (insert "void a() {} void b() {} void c() {}")
    (let ((p (treesit-parser-create 'c))
          (seen nil))
      (cl-letf (((symbol-function 'named)
                 (lambda (n)
                   (let ((beg (treesit-node-start n)))
                     (when (and (equal (treesit-node-type n) "function_definition")
                                (not (memq beg seen)))
                       (push beg seen) t)))))
        (should-not (treesit--thing-pure-p 'named p))
        (should (= (treesit-navigate-thing 13 1 'end 'named 'nested p) 24))
        (should (equal seen '(25 13 1))))))
  ;; `c-ts-mode' `sentence' and `sexp' resolve via `treesit-thing-definition'
  ;; as pure and skip `treesit-thing-prev' when moving forward.
  (with-temp-buffer
    (insert "void f() { int x; int y; }\n")
    (c-ts-mode)
    (let* ((parser (car (treesit-parser-list)))
           (orig (symbol-function 'treesit-thing-prev))
           (calls 0))
      (cl-letf (((symbol-function 'treesit-thing-prev)
                 (lambda (&rest args) (cl-incf calls) (apply orig args))))
        (dolist (thing '(sentence sexp))
          (let ((pred (treesit-thing-definition thing 'c)))
            (should (treesit--thing-pure-p thing parser))
            (setq calls 0)
            (let ((by-sym (treesit-navigate-thing 10 1 'end thing 'nested parser))
                  (by-pred (treesit-navigate-thing 10 1 'end pred 'nested parser)))
              (should (= calls 0))
              (should (equal by-sym by-pred))))))
      ;; Cyclic thing definition terminates cleanly as impure.
      (let ((treesit-thing-settings '((c (e5-cyc e5-cyc)))))
        (should-not (treesit--thing-pure-p 'e5-cyc parser))))))

;;;; S7-5: outline.el

(defun purify-e5--outline-state (setup text levels blank narrow &optional pre-hide)
  "Run `outline-hide-sublevels' under SETUP on TEXT and return observable state."
  (with-temp-buffer
    (insert text)
    (funcall setup)
    (outline-minor-mode 1)
    (when pre-hide (funcall pre-hide))
    (let* ((outline-blank-line blank)
           (runs 0)
           (outline-view-change-hook (list (lambda () (cl-incf runs))))
           (tick (buffer-modified-tick)))
      (goto-char (max (point-min) (/ (point-max) 2)))
      (when (and narrow (> (buffer-size) 2))
        (narrow-to-region (1+ (point-min)) (1- (point-max))))
      (outline-hide-sublevels levels)
      (list
       (save-restriction
         (widen)
         (sort (delq nil
                     (mapcar (lambda (o)
                               (and (eq (overlay-get o 'invisible) 'outline)
                                    (list (overlay-start o) (overlay-end o)
                                          (overlay-get o 'invisible)
                                          (overlay-get o 'evaporate)
                                          (overlay-get o 'isearch-open-invisible))))
                             (overlays-in (point-min) (point-max))))
               (lambda (a b) (< (car a) (car b)))))
       (point) runs (= tick (buffer-modified-tick))))))

(ert-deftest purify-e5-outline-hide-sublevels-parity ()
  "Fast `outline-hide-sublevels' matches slow path across modes, blank, and narrow."
  (let ((flag (symbol-function 'outline-flag-region))
        (elisp-texts
         '(";; pre\n\n;;; A\nx\n;;;; B\ny\n\n(defun c ()\n  1)\n\n;;; D\nz\n"
           ";;; A\n;;; B\n;;;; C\n"
           ";;; A\nx"
           "preamble only\n"
           ""))
        (rust-text "fn a() {\n  1\n}\nmod m {\n  fn b() {\n    2\n  }\n}\nfn c() {\n  3\n}\n"))
    ;; emacs-lisp-mode (elisp-outline-search + lisp-outline-level)
    (dolist (text elisp-texts)
      (dolist (levels '(1 2))
        (dolist (blank '(nil t))
          (dolist (narrow '(nil t))
            (let ((fast (purify-e5--outline-state
                         #'emacs-lisp-mode text levels blank narrow))
                  (slow (cl-letf (((symbol-function 'outline-flag-region)
                                   (lambda (&rest args) (apply flag args))))
                          (purify-e5--outline-state
                           #'emacs-lisp-mode text levels blank narrow))))
              (should (equal fast slow))
              (should (= (nth 2 fast) 1)))))))
    ;; Re-running after hidden headings (hide-subtree + repeated hide-sublevels).
    (let* ((text (car elisp-texts))
           (pre (lambda () (goto-char (point-min)) (outline-hide-sublevels 1)))
           (fast (purify-e5--outline-state #'emacs-lisp-mode text 2 nil nil pre))
           (slow (cl-letf (((symbol-function 'outline-flag-region)
                            (lambda (&rest args) (apply flag args))))
                   (purify-e5--outline-state #'emacs-lisp-mode text 2 nil nil pre))))
      (should (equal fast slow)))
    ;; rust-ts-mode (treesit-outline-search + treesit-outline-level)
    (dolist (levels '(1 2))
      (let ((fast (purify-e5--outline-state #'rust-ts-mode rust-text levels nil nil))
            (slow (cl-letf (((symbol-function 'outline-flag-region)
                             (lambda (&rest args) (apply flag args))))
                    (purify-e5--outline-state #'rust-ts-mode rust-text levels nil nil))))
        (should (equal fast slow))))
    ;; Plain outline-mode (outline-search-function nil + default outline-level)
    (let ((plain "* A\nbody\n** B\nmore\n\n* C\nend\n"))
      (dolist (blank '(nil t))
        (let ((fast (purify-e5--outline-state #'outline-mode plain 1 blank nil))
              (slow (cl-letf (((symbol-function 'outline-flag-region)
                               (lambda (&rest args) (apply flag args))))
                      (purify-e5--outline-state #'outline-mode plain 1 blank nil))))
          (should (equal fast slow)))))))

(ert-deftest purify-e5-outline-hide-sublevels-guards ()
  "Advice, buttons, custom flag/search fns, and `t' fallback bypass fast path."
  (let ((text ";;; A\nx\n;;;; B\ny\n;;; C\nz\n")
        (calls 0))
    (cl-flet ((bump (&rest _) (cl-incf calls)))
      ;; Advice on outline-flag-region or elisp-outline-search disables fast path.
      (dolist (fn '(outline-flag-region elisp-outline-search))
        (with-temp-buffer
          (insert text)
          (emacs-lisp-mode)
          (outline-minor-mode 1)
          (setq calls 0)
          (unwind-protect
              (progn
                (advice-add fn :before #'bump '((name . purify-e5-guard)))
                (outline-hide-sublevels 1))
            (advice-remove fn 'purify-e5-guard))
          (should (> calls 0))))
      ;; Provider returning t falls back cleanly to slow path.
      (with-temp-buffer
        (insert text)
        (emacs-lisp-mode)
        (outline-minor-mode 1)
        (cl-letf (((symbol-function 'elisp--outline-headings) (lambda () t)))
          (outline-hide-sublevels 1)
          (should (overlays-in (point-min) (point-max)))))
      ;; `outline-minor-mode-use-buttons' disables fast path.
      (with-temp-buffer
        (insert text)
        (emacs-lisp-mode)
        (let ((outline-minor-mode-use-buttons t))
          (outline-minor-mode 1)
          (should-not (outline--sublevels-plain-p (point-min))))))))

(provide 'purify-e5-perf-tests)
;;; purify-e5-perf-tests.el ends here
