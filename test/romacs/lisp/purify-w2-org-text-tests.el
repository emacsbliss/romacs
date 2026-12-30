;;; purify-w2-org-text-tests.el --- Tests for BibTeX, org-list, rst, org-num -*- lexical-binding: t; -*-

;;; Commentary:
;; Regression and contract tests for M2-2 (bibtex), M2-3 (org-list),
;; M2-7 (rst), and M2-8 (org-num).

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'bibtex)
(require 'org)
(require 'org-list)
(require 'org-num)
(require 'rst)

;;; M2-2: BibTeX validation

(ert-deftest purify-w2-bibtex-validate-duplicates-order-and-case ()
  "Duplicate keys are case-sensitive; sort order and line sorting stay exact."
  (let ((inhibit-message t))
    (with-temp-buffer
      (insert "@String{j = \"Journal\"}\n"
              "@Preamble{\"P\"}\n"
              "@article{zeta, author = {Z}, title = {T}}\n"
              "@article{alpha, author = {A}, title = {T}}\n"
              "@article{Alpha, author = {A2}, title = {T}}\n"
              "@article{alpha, author = {A3}, title = {T}}\n")
      (bibtex-mode)
      (setq-local bibtex-maintain-sorted-entries 'plain)
      (setq-local bibtex-files nil)
      (cl-letf (((symbol-function 'display-buffer) #'ignore))
        (should-not (bibtex-validate)))
      (with-current-buffer "*BibTeX validation errors*"
        (let ((text (buffer-string))
              (case-fold-search nil))
          (should (string-match-p ":4: Entries out of order" text))
          (should (string-match-p
                   (regexp-quote (format-message ":6: Duplicate key `alpha'"))
                   text))
          (should-not (string-match-p "Alpha" text)))))))

(ert-deftest purify-w2-bibtex-validate-cross-file-and-crossref-trap ()
  "Cross-file validation skips crossref-only entries and is case-sensitive."
  (let* ((inhibit-message t)
         (dir (make-temp-file "purify-bib-" t))
         (f1 (expand-file-name "a.bib" dir))
         (f2 (expand-file-name "b.bib" dir))
         b1 b2)
    (unwind-protect
        (progn
          (with-temp-file f1
            (insert "@String{strA = \"x\"}\n"
                    "@article{onlyA, crossref = {xrefOnly}, title = {T}}\n"
                    "@article{shared, title = {T}}\n"
                    "@article{CaseKey, title = {T}}\n"))
          (with-temp-file f2
            (insert "@String{strA = \"x\"}\n"
                    "@article{xrefOnly, title = {T}}\n"
                    "@article{shared, title = {T}}\n"
                    "@article{casekey, title = {T}}\n"))
          (setq b1 (find-file-noselect f1)
                b2 (find-file-noselect f2))
          (with-current-buffer b1
            (setq-local bibtex-maintain-sorted-entries nil)
            (let ((bibtex-files (list f1 f2)))
              (cl-letf (((symbol-function 'display-buffer) #'ignore))
                (should-not (bibtex-validate)))))
          (with-current-buffer "*BibTeX validation errors*"
            (let ((text (buffer-string)))
              (should (string-match-p
                       (regexp-quote (format-message "Duplicate key `shared' in"))
                       text))
              (should-not (string-match-p "xrefOnly" text))
              (should-not (string-match-p "CaseKey\\|casekey" text))
              (should-not (string-match-p "strA" text)))))
      (when (buffer-live-p b1) (kill-buffer b1))
      (when (buffer-live-p b2) (kill-buffer b2))
      (delete-directory dir t))))

(ert-deftest purify-w2-bibtex-validate-globally-case-and-strings ()
  "Global validation catches intra/inter-file duplicates and honors STRINGS."
  (let* ((inhibit-message t)
         (dir (make-temp-file "purify-bibg-" t))
         (f1 (expand-file-name "a.bib" dir))
         (f2 (expand-file-name "b.bib" dir))
         b1 b2)
    (unwind-protect
        (progn
          (with-temp-file f1
            (insert "@String{jname = \"J1\"}\n"
                    "@article{dup1, title = {T}}\n"
                    "@article{dup1, title = {T2}}\n"
                    "@article{shared, title = {T}}\n"
                    "@article{Mixed, title = {T}}\n"))
          (with-temp-file f2
            (insert "@String{jname = \"J2\"}\n"
                    "@article{shared, title = {T}}\n"
                    "@article{mixed, title = {T}}\n"))
          (setq b1 (find-file-noselect f1)
                b2 (find-file-noselect f2))
          (with-current-buffer b1
            (let ((bibtex-files (list f1 f2)))
              (cl-letf (((symbol-function 'display-buffer) #'ignore))
                (should-not (bibtex-validate-globally nil))
                (with-current-buffer "*BibTeX validation errors*"
                  (let ((text (buffer-string))
                        (case-fold-search nil))
                    (should (string-match-p
                             (regexp-quote (format-message "Duplicate key `dup1'"))
                             text))
                    (should (string-match-p
                             (regexp-quote (format-message "Duplicate key `shared' in"))
                             text))
                    (should-not (string-match-p "Mixed\\|mixed" text)))))))
          ;; Clean disjoint files return t.
          (with-current-buffer b2
            (let ((bibtex-files (list f2)))
              (should (bibtex-validate-globally nil)))))
      (when (buffer-live-p b1) (kill-buffer b1))
      (when (buffer-live-p b2) (kill-buffer b2))
      (delete-directory dir t))))

;;; M2-3: org-list helpers, indent/outdent, checkbox counts

(ert-deftest purify-w2-org-list-accessors-small-and-large ()
  "Accessors preserve exact ordering for both small and large (>32) lists."
  (let ((inhibit-message t))
    (dolist (n '(5 60))
      (with-temp-buffer
        (dotimes (i n)
          (insert (format "- item %d\n" i))
          (when (= i 2)
            (insert "  - child a\n  - child b\n")))
        (org-mode)
        (goto-char (point-min))
        (let* ((struct (org-list-struct))
               (prevs (org-list-prevs-alist struct))
               (parents (org-list-parents-alist struct))
               (top-items (org-list-get-children nil struct parents))
               (first (car top-items))
               (mid (nth (/ n 2) top-items))
               (last (car (last top-items)))
               (p2 (nth 2 top-items))
               (children (org-list-get-children p2 struct parents)))
          (should (= (length top-items) n))
          (should (= (length children) 2))
          (should (equal (org-list-get-all-items first struct prevs) top-items))
          (should (equal (org-list-get-all-items mid struct prevs) top-items))
          (should (equal (org-list-get-all-items last struct prevs) top-items))
          (should (eq (org-list-get-list-begin first struct prevs) first))
          (should (eq (org-list-get-list-begin last struct prevs) first))
          (should (eq (org-list-get-last-item first struct prevs) last))
          (should (eq (org-list-get-last-item last struct prevs) last))
          (should (equal (org-list-get-all-items (car children) struct prevs)
                         children)))))))

(ert-deftest purify-w2-org-list-indent-outdent-bullets-and-errors ()
  "Indent/outdent preserve reparenting, bullet rewriting, and errors."
  (let ((inhibit-message t))
    (with-temp-buffer
      (insert "+ p0\n+ p1\n  + c1\n  + c2\n+ p2\n")
      (org-mode)
      (goto-char (point-min))
      (let* ((struct (org-list-struct))
             (prevs (org-list-prevs-alist struct))
             (parents (org-list-parents-alist struct))
             (p0 (car (nth 0 struct)))
             (p1 (car (nth 1 struct)))
             (c1 (car (nth 2 struct)))
             (p2 (car (nth 4 struct)))
             (org-list-demote-modify-bullet '(("+" . "-"))))
        ;; Top-level outdent and first-item indent still signal errors.
        (should-error (org-list-struct-outdent p0 p1 struct parents)
                      :type 'error)
        (should-error (org-list-struct-indent p0 p1 struct parents prevs)
                      :type 'user-error)
        ;; Indent p1 alone (without children c1..c2): c1/c2 follow acc to p0.
        (let* ((s1 (copy-tree struct))
               (ind-only (org-list-struct-indent p1 c1 s1 parents prevs)))
          (should (equal (org-list-get-bullet p1 s1) "- "))
          (should (eq (cdr (assq p1 ind-only)) p0))
          (should (eq (cdr (assq c1 ind-only)) p0)))
        ;; Outdent c1..c2 when c2 has a following sibling under p1:
        ;; verify acc maps p1 to the LAST outdented child (c1 -> nil, c2 -> c1).
        (let* ((s3 (copy-tree struct))
               (c2 (car (nth 3 struct)))
               (out-c1 (org-list-struct-outdent c1 c2 s3 parents)))
          (should (eq (cdr (assq c1 out-c1)) nil))
          (should (eq (cdr (assq c2 out-c1)) c1)))
        ;; Indent p1 with its subtree (p1..p2), then outdent p1..p2 back.
        (let* ((s2 (copy-tree struct))
               (ind-sub (org-list-struct-indent p1 p2 s2 parents prevs)))
          (should (eq (cdr (assq p1 ind-sub)) p0))
          (should (eq (cdr (assq c1 ind-sub)) p1))
          (should (equal (org-list-struct-outdent p1 p2 s2 ind-sub)
                         parents)))))))

(ert-deftest purify-w2-org-update-checkbox-count-hierarchical-and-recursive ()
  "Checkbox statistics handle hierarchical, recursive, multiple cookies, and todo."
  (let ((inhibit-message t)
        (doc (concat "* H [/] [%]\n"
                     "- [ ] a [/]\n"
                     "  - [X] a1\n"
                     "  - [ ] a2\n"
                     "  - plain\n"
                     "- [X] b [/]\n"
                     "  - [X] b1\n"
                     "  - [X] b2\n"
                     "* Ignored [/]\n"
                     ":PROPERTIES:\n:COOKIE_DATA: todo\n:END:\n"
                     "- [X] t1\n")))
    ;; Hierarchical mode
    (with-temp-buffer
      (insert doc)
      (org-mode)
      (let ((org-checkbox-hierarchical-statistics t))
        (org-update-checkbox-count t))
      (goto-char (point-min))
      (should (search-forward "* H [1/2] [50%]" nil t))
      (should (search-forward "- [ ] a [1/2]" nil t))
      (should (search-forward "- [X] b [2/2]" nil t))
      (should (search-forward "* Ignored [/]" nil t)))
    ;; Recursive mode
    (with-temp-buffer
      (insert doc)
      (org-mode)
      (let ((org-checkbox-hierarchical-statistics nil))
        (org-update-checkbox-count t))
      (goto-char (point-min))
      (should (search-forward "* H [4/6] [66%]" nil t))
      (should (search-forward "- [ ] a [1/2]" nil t))
      (should (search-forward "- [X] b [2/2]" nil t)))))

;;; M2-7: rst-hdr-hierarchy cache contract

(ert-deftest purify-w2-rst-hdr-hierarchy-cache-contract ()
  "Cached `rst-hdr-hierarchy' skips `rst-all-ttls' and preserves all contracts."
  (let ((inhibit-message t))
    ;; Buffer with sections
    (with-temp-buffer
      (insert "Title 1\n=======\n\nSub 1\n-----\n\nSub 2\n-----\n")
      (rst-mode)
      (rst-reset-section-caches)
      (let ((calls 0)
            (orig (symbol-function 'rst-all-ttls)))
        (cl-letf (((symbol-function 'rst-all-ttls)
                   (lambda () (cl-incf calls) (funcall orig))))
          (let ((h1 (rst-hdr-hierarchy)))
            (should (= calls 1))
            (should (= (length h1) 2))
            ;; Mutating returned list must not corrupt cache.
            (setcar h1 nil)
            (let ((h2 (rst-hdr-hierarchy)))
              (should (= calls 1))
              (should (= (length h2) 2))
              (should (car h2))))
          ;; ignore-position ignores unique adornment and clears cache.
          (let ((h3 (rst-hdr-hierarchy 1)))
            (should (= calls 2))
            (should (= (length h3) 1))
            (should-not rst-hdr-hierarchy-cache)))))
    ;; Buffer with no sections: cache is `t', return is `nil', no rescan.
    (with-temp-buffer
      (insert "Just plain text.\n")
      (rst-mode)
      (rst-reset-section-caches)
      (let ((calls 0)
            (orig (symbol-function 'rst-all-ttls)))
        (cl-letf (((symbol-function 'rst-all-ttls)
                   (lambda () (cl-incf calls) (funcall orig))))
          (should-not (rst-hdr-hierarchy))
          (should (eq rst-hdr-hierarchy-cache t))
          (should (= calls 1))
          (should-not (rst-hdr-hierarchy))
          (should (= calls 1)))))))

;;; M2-8: org-num shared hook, display caching, and verify traps

(defun purify-w2--org-num-strings ()
  "Return list of `after-string' values across `org-num--overlays'."
  (mapcar (lambda (o)
            (let ((s (overlay-get o 'after-string)))
              (and s (substring-no-properties s))))
          org-num--overlays))

(ert-deftest purify-w2-org-num-shared-hook-and-skip-redundant-display ()
  "Overlays share one hook list and unchanged headings skip redisplay writes."
  (let ((inhibit-message t))
    (with-temp-buffer
      (insert "* H1\n* H2\n* H3\n* H4\n* H5\n")
      (org-mode)
      (org-num-mode 1)
      (should (= (length org-num--overlays) 5))
      ;; All overlays share the exact same hook list.
      (let ((hooks (overlay-get (car org-num--overlays) 'modification-hooks)))
        (should (consp hooks))
        (dolist (o org-num--overlays)
          (should (eq (overlay-get o 'modification-hooks) hooks))
          (should (eq (overlay-get o 'insert-in-front-hooks) hooks))))
      ;; Editing H5 must not rewrite `after-string' on H1..H4.
      (let ((writes 0)
            (orig-put (symbol-function 'overlay-put)))
        (cl-letf (((symbol-function 'overlay-put)
                   (lambda (ov prop val)
                     (when (eq prop 'after-string) (cl-incf writes))
                     (funcall orig-put ov prop val))))
          (goto-char (point-max))
          (search-backward "* H5")
          (insert "*"))
        ;; Only H5's newly created overlay should write `after-string'.
        (should (= writes 1))
        (should (equal (purify-w2--org-num-strings)
                       '("1 " "2 " "3 " "4 " "4.1 ")))))))

(ert-deftest purify-w2-org-num-custom-format-function-trap ()
  "Custom `org-num-format-function' is still called and face changes apply."
  (let ((inhibit-message t)
        (tag "A")
        (use-face 'bold)
        (fmt-calls 0))
    (with-temp-buffer
      (insert "* H1\n* H2\n")
      (org-mode)
      (let ((org-num-format-function
             (lambda (nums)
               (cl-incf fmt-calls)
               (propertize (format "%s%s " tag
                                   (mapconcat #'number-to-string nums "."))
                           'face use-face))))
        (org-num-mode 1)
        (should (equal (purify-w2--org-num-strings) '("A1 " "A2 ")))
        (should (eq (get-text-property
                     0 'face (overlay-get (car org-num--overlays) 'after-string))
                    'bold))
        ;; Same text, different face property: must update after-string.
        (setq fmt-calls 0
              use-face 'italic)
        (org-num--update)
        (should (= fmt-calls 2))
        (should (eq (get-text-property
                     0 'face (overlay-get (car org-num--overlays) 'after-string))
                    'italic))
        ;; Same text AND same face: formatter runs, overlay-put skipped.
        (let ((writes 0)
              (orig-put (symbol-function 'overlay-put)))
          (setq fmt-calls 0)
          (cl-letf (((symbol-function 'overlay-put)
                     (lambda (ov prop val)
                       (when (eq prop 'after-string) (cl-incf writes))
                       (funcall orig-put ov prop val))))
            (org-num--update))
          (should (= fmt-calls 2))
          (should (= writes 0))))
      ;; Switching back to default formatter updates overlays.
      (org-num--update)
      (should (equal (purify-w2--org-num-strings) '("1 " "2 "))))))

(ert-deftest purify-w2-org-num-verify-unnumbered-and-newline-traps ()
  "Verify honors `:UNNUMBERED:', newline deletion before heading, and body fast path."
  (let ((inhibit-message t))
    ;; Trap 1: org-num-skip-unnumbered non-nil must react to drawer edits.
    (with-temp-buffer
      (insert "* H1\n:PROPERTIES:\n:UNNUMBERED: nil\n:END:\n* H2\n")
      (org-mode)
      (let ((org-num-skip-unnumbered t))
        (org-num-mode 1)
        (should (equal (purify-w2--org-num-strings) '("1 " "2 ")))
        (goto-char (point-min))
        (search-forward ":UNNUMBERED: ")
        (delete-region (point) (line-end-position))
        (insert "t")
        (should (equal (purify-w2--org-num-strings) '(nil "1 ")))))
    ;; Trap 2: org-num-skip-unnumbered nil skips heading scan on body edit,
    ;; but still catches newline deletion right before a heading and multiline inserts.
    (with-temp-buffer
      (insert "* H1\nbody line\n* H2\n* H3\n")
      (org-mode)
      (let ((org-num-skip-unnumbered nil))
        (org-num-mode 1)
        (should (equal (purify-w2--org-num-strings) '("1 " "2 " "3 ")))
        ;; Single-line body edit must skip `org-back-to-heading'.
        (let ((back-calls 0)
              (orig-back (symbol-function 'org-back-to-heading)))
          (cl-letf (((symbol-function 'org-back-to-heading)
                     (lambda (&rest args)
                       (cl-incf back-calls)
                       (apply orig-back args))))
            (goto-char (point-min))
            (search-forward "body")
            (insert " text"))
          (should (= back-calls 0)))
        ;; Deleting newline right before "* H2" must invalidate H2 and renumber H3.
        (goto-char (point-min))
        (search-forward "body text line")
        (delete-char 1)
        (should (equal (purify-w2--org-num-strings) '("1 " "2 ")))
        ;; Multi-line insertion creating a new heading must number it.
        (goto-char (point-max))
        (insert "para\n* H4\n")
        (should (equal (purify-w2--org-num-strings) '("1 " "2 " "3 "))))
      ;; Headline tag edit with `org-num-skip-tags' must still update numbering.
      (let ((org-num-skip-unnumbered nil)
            (org-num-skip-tags '("ARCHIVE")))
        (goto-char (point-min))
        (end-of-line)
        (insert " :ARCHIVE:")
        (should (equal (purify-w2--org-num-strings) '(nil "1 " "2 ")))))))

(provide 'purify-w2-org-text-tests)
;;; purify-w2-org-text-tests.el ends here
