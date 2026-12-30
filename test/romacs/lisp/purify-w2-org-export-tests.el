;;; purify-w2-org-export-tests.el --- Tests for W2-E3 Org caches & indexing -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Regression and trap-coverage tests for Wave 2 E3 optimizations:
;; - M2-1: `oc.el' & `oc-basic.el' citation activation and key-number caches
;; - M2-4: `ob-core.el' single-pass noweb index & `ob-tangle.el' block grouping
;; - M2-5: `ox-latex.el' memoized footnote-reference label lookup
;; - M2-6: `org-macro.el' hash-indexed templates and per-position cycle checks

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'org)
(require 'oc)
(require 'oc-basic)
(require 'ob-core)
(require 'ob-tangle)
(require 'ox)
(require 'ox-latex)
(require 'org-macro)

;;;; M2-1: Org citations (`oc.el', `oc-basic.el')

(defun purify-w2--make-bib (specs)
  "Build fake parsed bibliography from SPECS of (KEY AUTHOR YEAR TITLE)."
  (let ((entries (make-hash-table :test #'equal)))
    (pcase-dolist (`(,key ,author ,year ,title) specs)
      (puthash key `((id . ,key)
                     (type . "article")
                     (author . ,author)
                     (year . ,year)
                     (title . ,title))
               entries))
    (list (cons "/tmp/purify-w2-fake.bib" entries))))

(ert-deftest purify-w2-oc-basic-activate-lazy-all-keys ()
  "Known keys never call `org-cite-basic--all-keys'; unknown keys call it once."
  (let ((bib (purify-w2--make-bib
              '(("knuth84" "Knuth, Donald" "1984" "TeXbook")
                ("lamport94" "Lamport, Leslie" "1994" "LaTeX"))))
        (all-keys-calls 0))
    (cl-letf (((symbol-function 'org-cite-basic--parse-bibliography)
               (lambda (&optional _info) bib))
              ((symbol-function 'org-cite-basic--all-keys)
               (lambda ()
                 (cl-incf all-keys-calls)
                 '("knuth84" "lamport94"))))
      (with-temp-buffer
        (insert "Known [cite:@knuth84;@lamport94] and bad [cite:@knuth85;@zzzzzzzz].\n")
        (org-mode)
        (let ((cites (org-element-map (org-element-parse-buffer)
                         'citation #'identity)))
          (org-cite-basic-activate (nth 0 cites))
          (should (= all-keys-calls 0))
          (let* ((ref0 (car (org-cite-get-references (nth 0 cites))))
                 (beg (car (org-cite-key-boundaries ref0))))
            (should (memq 'org-cite-key (get-text-property beg 'face)))
            (should (string-match-p "TeXbook" (get-text-property beg 'help-echo))))
          (org-cite-basic-activate (nth 1 cites))
          (should (= all-keys-calls 1))
          (let* ((refs (org-cite-get-references (nth 1 cites)))
                 (beg-close (car (org-cite-key-boundaries (nth 0 refs))))
                 (beg-far (car (org-cite-key-boundaries (nth 1 refs)))))
            (should (memq 'error (get-text-property beg-close 'face)))
            (should (string-match-p "knuth84"
                                    (get-text-property beg-close 'help-echo)))
            (should (memq 'error (get-text-property beg-far 'face)))
            (should-not (get-text-property beg-far 'help-echo))))))))

(ert-deftest purify-w2-oc-list-citations-keys-cache-and-mutation ()
  "Footnote definitions are indexed once; key list copies protect the cache."
  (with-temp-buffer
    (insert (concat "A [cite:@k1] [fn:f1] [fn:empty] [fn:missing] [fn::[cite:@k3]].\n\n"
                    "[fn:f1] Note [cite:@k2;@k1].\n"
                    "[fn:f1] Duplicate ignored [cite:@dup].\n"
                    "[fn:empty]\n"))
    (org-mode)
    (let* ((tree (org-element-parse-buffer))
           (info (list :parse-tree tree)))
      (should (equal (org-cite-list-keys info) '("k1" "k2" "k3")))
      (should (= (org-cite-key-number "k1" info) 1))
      (should (= (org-cite-key-number "k2" info) 2))
      (should (= (org-cite-key-number "k3" info) 3))
      (should-not (org-cite-key-number "dup" info))
      ;; Mutating returned list or passing a sort predicate must not corrupt cache.
      (let ((copy (org-cite-list-keys info)))
        (setcar copy "mutated")
        (should (equal (org-cite-list-keys info) '("k1" "k2" "k3"))))
      (should (= (org-cite-key-number "k1" info #'string>) 3))
      (should (= (org-cite-key-number "k1" info) 1))
      ;; Replacing `:citations' invalidates the cached keys/ordinals.
      (plist-put info :citations (last (org-cite-list-citations info)))
      (should (equal (org-cite-list-keys info) '("k3")))
      (should (= (org-cite-key-number "k3" info) 1))
      (should-not (org-cite-key-number "k1" info)))))

(ert-deftest purify-w2-oc-basic-key-number-cache-and-invalidation ()
  "Sorted key-number cache avoids re-sorting per key and invalidates on changes."
  (let* ((bib1 (purify-w2--make-bib
                '(("k1" "Zeta, A" "2020" "T1")
                  ("k2" "Alpha, B" "2022" "T2")
                  ("k3" "Mid, C" "2019" "T3"))))
         (bib2 (purify-w2--make-bib
                '(("k1" "Aaron, A" "2020" "T1")
                  ("k2" "Zorro, B" "2022" "T2")
                  ("k3" "Mid, C" "2019" "T3"))))
         (pred-calls 0)
         (orig-pred (symbol-function 'org-cite-basic--field-less-p)))
    (with-temp-buffer
      (insert "See [cite:@k1;@k2;@k3].\n")
      (org-mode)
      (let* ((info (list :parse-tree (org-element-parse-buffer)
                         :cite-basic/bibliography bib1))
             (org-cite-basic-sorting-field 'author))
        (cl-letf (((symbol-function 'org-cite-basic--field-less-p)
                   (lambda (field inf)
                     (cl-incf pred-calls)
                     (funcall orig-pred field inf))))
          (should (= (org-cite-basic--key-number "k2" info) 1))
          (should (= (org-cite-basic--key-number "k3" info) 2))
          (should (= (org-cite-basic--key-number "k1" info) 3))
          (should (= pred-calls 1))
          ;; Changing sorting field invalidates cache.
          (let ((org-cite-basic-sorting-field 'year))
            (should (= (org-cite-basic--key-number "k3" info) 1))
            (should (= (org-cite-basic--key-number "k1" info) 2))
            (should (= (org-cite-basic--key-number "k2" info) 3))
            (should (= pred-calls 2)))
          ;; Unsorted mode uses oc.el's citation-order cache.
          (let ((org-cite-basic-sorting-field nil))
            (should (= (org-cite-basic--key-number "k1" info) 1))
            (should (= (org-cite-basic--key-number "k2" info) 2)))
          ;; Replacing bibliography invalidates cache.
          (plist-put info :cite-basic/bibliography bib2)
          (should (= (org-cite-basic--key-number "k1" info) 1))
          (should (= (org-cite-basic--key-number "k3" info) 2))
          (should (= (org-cite-basic--key-number "k2" info) 3)))))))

;;;; M2-4: Babel Noweb & Tangle (`ob-core.el', `ob-tangle.el')

(ert-deftest purify-w2-ob-noweb-precedence-and-sep ()
  "Verify exact 5-tier noweb precedence, comment skipping, and :noweb-sep order."
  (let ((main-file (make-temp-file "purify-w2-noweb-main-" nil ".org"))
        (ext-file (make-temp-file "purify-w2-noweb-ext-" nil ".org")))
    (unwind-protect
        (progn
          (with-temp-file ext-file
            (insert "* External\n:PROPERTIES:\n:ID: ext-hid\n:END:\next-body\n"))
          (with-current-buffer (find-file-noselect main-file)
            (erase-buffer)
            (insert (concat
                     "* Master\n"
                     "#+begin_src text :noweb yes\n"
                     "1:<<cust-id>>\n"
                     "2:<<local-id>>\n"
                     "3:<<ext-hid>>\n"
                     "4:<<shared-name>>\n"
                     "5:<<lob-only>>\n"
                     "6:<<grp>>\n"
                     "7:<<missing-ref>>\n"
                     "#+end_src\n\n"
                     "* Custom Heading\n:PROPERTIES:\n:CUSTOM_ID: cust-id\n:END:\ncustom-body\n\n"
                     "* ID Heading\n:PROPERTIES:\n:ID: local-id\n:END:\nlocal-id-body\n\n"
                     "* COMMENT Skip\n"
                     "#+NAME: shared-name\n#+begin_src text\ncommented-name\n#+end_src\n"
                     "#+begin_src text :noweb-ref grp\ncommented-ref\n#+end_src\n\n"
                     "* Active\n"
                     "#+NAME: cust-id\n#+begin_src text\nshadowed-by-custom-id\n#+end_src\n"
                     "#+NAME: shared-name\n#+begin_src text\nfrom-name\n#+end_src\n"
                     "#+begin_src text :noweb-ref shared-name\nfrom-noweb-ref\n#+end_src\n"
                     "#+begin_src text :noweb-ref lob-only\nlob-shadowed\n#+end_src\n"
                     "#+begin_src text :noweb-ref grp :noweb-sep \" | \"\nfirst\n#+end_src\n"
                     "#+begin_src text :noweb-ref grp :noweb-sep \" / \"\nsecond\n#+end_src\n"
                     "#+begin_src text :noweb-ref grp :noweb-sep \"IGNORED\"\nthird\n#+end_src\n"))
            (save-buffer)
            (org-mode)
            (goto-char (point-min))
            (re-search-forward "^#\\+begin_src")
            (let ((info (org-babel-get-src-block-info 'no-eval))
                  (org-babel-library-of-babel '(("lob-only" nil "from-lob")))
                  (org-babel-noweb-error-all-langs nil)
                  (org-babel-noweb-error-langs nil))
              (cl-letf (((symbol-function 'org-id-find-id-file)
                         (lambda (id)
                           (cond ((equal id "ext-hid") ext-file)
                                 ((equal id "local-id") main-file)
                                 (t main-file)))))
                (let ((out (org-babel-expand-noweb-references info nil :tangle)))
                  (should (string-match-p "1:custom-body" out))
                  (should (string-match-p "2:local-id-body" out))
                  (should (string-match-p "3:ext-body" out))
                  (should (string-match-p "4:from-name" out))
                  (should (string-match-p "5:from-lob" out))
                  (should (string-match-p "6:first | second / third" out))
                  (should-not (string-match-p "commented-name\\|commented-ref\\|IGNORED" out))))
              ;; Missing ref signals when configured.
              (let ((org-babel-noweb-error-all-langs t))
                (should-error (org-babel-expand-noweb-references info nil :tangle))))))
      (dolist (f (list main-file ext-file))
        (when-let* ((b (get-file-buffer f))) (kill-buffer b))
        (ignore-errors (delete-file f))))))

(ert-deftest purify-w2-ob-noweb-narrowing-and-eval-invalidation ()
  "Cache respects buffer narrowing and invalidates when `id()' edits buffer."
  (with-temp-buffer
    (insert (concat
             "* Outside\n"
             ":PROPERTIES:\n:CUSTOM_ID: out-cid\n:END:\noutside-cid-body\n"
             "#+NAME: out-blk\n#+begin_src text\noutside-block\n#+end_src\n\n"
             "* Inside\n"
             "#+NAME: mut-target\n#+begin_src text\nbefore-edit\n#+end_src\n"
             "#+begin_src text :noweb yes\n"
             "A:<<out-cid>>\nB:<<out-blk>>\nC:<<mut-target>>\n"
             "D:<<mutate()>>\nE:<<mut-target>>\n"
             "#+end_src\n"))
    (org-mode)
    (let ((inside-pos (save-excursion
                        (goto-char (point-min))
                        (re-search-forward "^\\* Inside$")
                        (line-beginning-position)))
          (org-id-track-globally nil)
          (org-babel-noweb-error-all-langs nil))
      ;; While narrowed to * Inside, out-cid (:CUSTOM_ID:) is invisible while
      ;; out-blk (#+NAME:) widens like `org-with-point-at'; mutating buffer
      ;; during <<mutate()>> invalidates cache for E:<<mut-target>>.
      (save-restriction
        (narrow-to-region inside-pos (point-max))
        (goto-char (point-min))
        (re-search-forward "^#\\+begin_src text :noweb")
        (let ((info (org-babel-get-src-block-info 'no-eval)))
          (cl-letf (((symbol-function 'org-babel-ref-resolve)
                     (lambda (ref)
                       (should (equal ref "mutate()"))
                       (save-excursion
                         (goto-char (point-min))
                         (re-search-forward "before-edit")
                         (replace-match "after-edit"))
                       "mutated")))
            (let ((narrow-out (org-babel-expand-noweb-references info nil :tangle)))
              (should (string-match-p "^A:$" narrow-out))
              (should (string-match-p "^B:outside-block$" narrow-out))
              (should (string-match-p "^C:before-edit$" narrow-out))
              (should (string-match-p "^D:mutated$" narrow-out))
              (should (string-match-p "^E:after-edit$" narrow-out))))))
      ;; After widening, cache invalidates and out-cid + out-blk resolve.
      (goto-char (point-min))
      (re-search-forward "^#\\+begin_src text :noweb")
      (let ((info (org-babel-get-src-block-info 'no-eval)))
        (cl-letf (((symbol-function 'org-babel-ref-resolve) (lambda (_r) "ok")))
          (let ((wide-out (org-babel-expand-noweb-references info nil :tangle)))
            (should (string-match-p "A:outside-cid-body" wide-out))
            (should (string-match-p "B:outside-block" wide-out))
            (should (string-match-p "C:after-edit" wide-out))))))))

(ert-deftest purify-w2-ob-noweb-single-ref-reads-constant-block-infos ()
  "Expanding one named reference among N blocks after an edit reads O(1) infos."
  (with-temp-buffer
    (insert "* Blocks\n")
    (dotimes (i 120)
      (insert (format "#+NAME: b-%d\n#+begin_src text\nval-%d\n#+end_src\n" i i)))
    (insert "#+begin_src text :noweb yes\n<<b-57>>\n#+end_src\n")
    (org-mode)
    (goto-char (point-max))
    (re-search-backward "^#\\+begin_src")
    (let* ((info (org-babel-get-src-block-info 'no-eval))
           (orig (symbol-function 'org-babel-get-src-block-info))
           (calls 0)
           (org-id-track-globally nil))
      ;; Edit the buffer so any prior cache is invalidated.
      (save-excursion (goto-char (point-min)) (insert "# edit\n"))
      (cl-letf (((symbol-function 'org-babel-get-src-block-info)
                 (lambda (&rest args)
                   (cl-incf calls)
                   (apply orig args))))
        (should (equal (org-babel-expand-noweb-references info nil :eval)
                       "val-57"))
        (should (<= calls 2))))))

(ert-deftest purify-w2-ob-noweb-tangle-comments-point-to-target-block ()
  "Tangle `:comments noweb' emits links rooted at the referenced block."
  (let ((tmp-org (make-temp-file "purify-w2-noweb-link-" nil ".org")))
    (unwind-protect
        (with-current-buffer (find-file-noselect tmp-org)
          (erase-buffer)
          (insert (concat
                   "* Main\n"
                   "#+begin_src sh :tangle out.sh :noweb yes :comments noweb\n"
                   "<<foo:1>>\n"
                   "<<foo:1>>\n"
                   "<<grp>>\n"
                   "#+end_src\n\n"
                   "* Other heading\n"
                   "#+NAME: foo:1\n"
                   "#+begin_src sh\necho from-other\n#+end_src\n\n"
                   "* Third heading\n"
                   "#+begin_src sh :noweb-ref grp\necho from-third\n#+end_src\n"))
          (save-buffer)
          (org-mode)
          (goto-char (point-min))
          (re-search-forward "^#\\+begin_src")
          (let* ((info (org-babel-get-src-block-info 'no-eval))
                 (org-id-track-globally nil)
                 (org-link-parameters nil)
                 (out (org-babel-expand-noweb-references info nil :tangle)))
            (should (string-match-p "Other heading\\|::foo:1" out))
            (should (string-match-p "Third heading" out))
            (should-not (string-match-p "\\*Main" out))))
      (when-let* ((b (get-file-buffer tmp-org))) (kill-buffer b))
      (ignore-errors (delete-file tmp-org)))))

(ert-deftest purify-w2-ob-tangle-collect-blocks-order-and-eval ()
  "Hash-grouped tangling preserves exact file/block order and Lisp/var eval."
  (let ((tmp-org (make-temp-file "purify-w2-tangle-" nil ".org")))
    (unwind-protect
        (with-current-buffer (find-file-noselect tmp-org)
          (erase-buffer)
          (insert (concat
                   "* First\n"
                   "#+begin_src emacs-lisp :tangle a.el :comments no\n(a1)\n#+end_src\n"
                   "#+begin_src emacs-lisp :tangle b.el :comments no\n(b1)\n#+end_src\n"
                   "#+begin_src emacs-lisp :tangle no :comments no\n(skip)\n#+end_src\n"
                   "* COMMENT Ignored\n"
                   "#+begin_src emacs-lisp :tangle a.el :comments no\n(commented)\n#+end_src\n"
                   "* Archived :ARCHIVE:\n"
                   "#+begin_src emacs-lisp :tangle a.el :comments no\n(archived)\n#+end_src\n"
                   "* Second\n"
                   "#+begin_src emacs-lisp :tangle a.el :comments no :var x=7\n(+ x 1)\n#+end_src\n"
                   "#+begin_src emacs-lisp :tangle (concat \"dyn\" \".el\") :comments no\n(dyn)\n#+end_src\n"
                   "#+begin_src emacs-lisp :tangle b.el :comments no\n(b2)\n#+end_src\n"))
          (save-buffer)
          (org-mode)
          (let* ((dir (file-name-directory tmp-org))
                 (collected (org-babel-tangle-collect-blocks))
                 (files (mapcar (lambda (x) (file-relative-name (car x) dir))
                                collected))
                 (a-bodies (mapcar (lambda (s) (nth 5 (cdr s)))
                                   (cdr (nth 0 collected))))
                 (b-bodies (mapcar (lambda (s) (nth 5 (cdr s)))
                                   (cdr (nth 1 collected)))))
            (should (equal files '("a.el" "b.el" "dyn.el")))
            (should (= (length a-bodies) 2))
            (should (equal (nth 0 a-bodies) "(a1)"))
            (should (string-match-p "(let ((x '7))" (nth 1 a-bodies)))
            (should (equal b-bodies '("(b1)" "(b2)")))
            ;; Standalone `org-babel-tangle-single-block' preserves public API.
            (goto-char (point-min))
            (re-search-forward "^#\\+begin_src")
            (let ((single (org-babel-tangle-single-block 1 t)))
              (should (= (length single) 1))
              (should (equal (file-relative-name (caar single) dir) "a.el")))))
      (when-let* ((b (get-file-buffer tmp-org))) (kill-buffer b))
      (ignore-errors (delete-file tmp-org)))))

(ert-deftest purify-w2-ob-tangle-eval-results-exports-and-output-dir ()
  "Tangling evaluates Lisp expressions in :results, :exports, and :output-dir + :file."
  (let ((tmp-org (make-temp-file "purify-w2-tangle-eval-" nil ".org"))
        (out-dir (make-temp-file "purify-w2-outdir-" t)))
    (unwind-protect
        (with-current-buffer (find-file-noselect tmp-org)
          (erase-buffer)
          (insert
           (format (concat
                    "* Eval Headers\n"
                    "#+begin_src emacs-lisp :tangle e.el :comments no"
                    " :results (concat \"output\" \" raw\")"
                    " :exports (if t \"both\" \"none\")"
                    " :output-dir %s :file (concat \"fig\" \".png\")\n"
                    "(ok)\n#+end_src\n")
                   out-dir))
          (save-buffer)
          (org-mode)
          (let* ((collected (org-babel-tangle-collect-blocks))
                 (spec (cdr (car (cdar collected))))
                 (params (nth 4 spec)))
            (should (equal (cdr (assq :results params)) "raw output replace"))
            (should (eq (cdr (assq :result-type params)) 'output))
            (should (equal (cdr (assq :exports params)) "both"))
            (should (equal (cdr (assq :file params))
                           (expand-file-name "fig.png" out-dir)))))
      (when-let* ((b (get-file-buffer tmp-org))) (kill-buffer b))
      (ignore-errors (delete-file tmp-org))
      (ignore-errors (delete-directory out-dir t)))))

;;;; M2-5: LaTeX footnote references (`ox-latex.el')

(ert-deftest purify-w2-ox-latex-footnote-labels-and-ignore-list ()
  "LaTeX emits \\label only for multi-referenced non-ignored footnotes."
  (let* ((doc (concat
               "#+OPTIONS: toc:nil\n"
               "* Exported\n"
               "Single[fn:one] and inline[fn:: inline body].\n"
               "Multi first[fn:two] and multi second[fn:two].\n"
               "Ignored peer[fn:ign].\n\n"
               "* Hidden :noexport:\n"
               "Hidden ref[fn:ign].\n\n"
               "[fn:one] Only once.\n"
               "[fn:two] Shared twice.\n"
               "[fn:ign] Second ref excluded.\n"))
         (org-export-with-author nil)
         (org-export-with-date nil)
         (org-export-with-creator nil)
         (org-export-time-stamp-file nil)
         (org-export-use-babel nil)
         (map-calls 0)
         (orig-map (symbol-function 'org-element-map)))
    (with-temp-buffer
      (insert doc)
      (org-mode)
      (let ((out (org-export-as 'latex nil nil t)))
        ;; `one', `inline', and `ign' must NOT get \label; `two' MUST get \label + \footnoteref.
        (should (string-match-p "\\\\footnote{Only once\\.}" out))
        (should (string-match-p "\\\\footnote{inline body}" out))
        (should (string-match-p "\\\\footnote{Second ref excluded\\.}" out))
        (should (string-match-p "\\\\footnote{Shared twice\\.\\\\label{[^}]+}}" out))
        (should (string-match-p "\\\\textsuperscript{\\\\ref{[^}]+}}" out))))
    ;; Verify invalid line-break cleanup still works in paragraphs & verse blocks.
    (with-temp-buffer
      (insert "#+OPTIONS: toc:nil\n\\begin{equation}\nx=1\n\\end{equation}\\\\\n\n#+begin_verse\nline 1\n\\end{foo}\\\\\n#+end_verse\n")
      (org-mode)
      (let ((out (org-export-as 'latex nil nil t)))
        (should-not (string-match-p "\\\\end{equation}\\\\\\\\" out))
        (should-not (string-match-p "\\\\end{foo}\\\\\\\\" out))))
    ;; Verify `org-latex--footnote-reference-table' scans the parse tree O(1) times per export.
    (let ((big-doc (with-temp-buffer
                     (insert "#+OPTIONS: toc:nil\n* S\n")
                     (dotimes (i 25) (insert (format "T%d[fn:f%d]. " i i)))
                     (insert "\n\n")
                     (dotimes (i 25) (insert (format "[fn:f%d] Body %d.\n" i i)))
                     (buffer-string))))
      (cl-letf (((symbol-function 'org-element-map)
                 (lambda (data types fun &rest args)
                   (when (and (eq types 'footnote-reference)
                              (eq (org-element-type data) 'org-data))
                     (cl-incf map-calls))
                   (apply orig-map data types fun args))))
        (with-temp-buffer
          (insert big-doc)
          (org-mode)
          (org-export-as 'latex nil nil t)))
      ;; Constant number of full-tree footnote-reference maps (not 25+).
      (should (< map-calls 5)))))

(ert-deftest purify-w2-ox-latex-pure-filter-preservation-and-advice ()
  "LaTeX keeps :filter-paragraph/:filter-verse-block and invalidates on advice."
  (let ((filters (org-export-get-all-filters (org-export-get-backend 'latex)))
        (org-export-with-author nil)
        (org-export-with-date nil)
        (org-export-with-creator nil)
        (org-export-time-stamp-file nil)
        (org-export-use-babel nil))
    (should (memq 'org-latex-clean-invalid-line-breaks
                  (let ((v (cdr (assq :filter-paragraph filters))))
                    (if (listp v) v (list v)))))
    (should (memq 'org-latex-clean-invalid-line-breaks
                  (let ((v (cdr (assq :filter-verse-block filters))))
                    (if (listp v) v (list v)))))
    ;; Derived backend overriding paragraph/verse-block still runs the filter.
    (let ((derived (org-export-create-backend
                    :parent 'latex
                    :transcoders
                    '((paragraph . (lambda (_p c _i) c))
                      (verse-block . (lambda (_v c _i)
                                       (concat "\\begin{verse}\n" c "\\end{verse}")))))))
      (with-temp-buffer
        (insert "#+OPTIONS: toc:nil\n\\begin{equation}\nx=1\n\\end{equation}\\\\\n\n#+begin_verse\n\\end{foo}\\\\\n#+end_verse\n")
        (org-mode)
        (let ((out (org-export-as derived nil nil t)))
          (should-not (string-match-p "\\\\end{equation}\\\\\\\\" out))
          (should-not (string-match-p "\\\\end{foo}\\\\\\\\" out)))))
    ;; `org-export-with-backend' intentionally bypasses filters.
    (with-temp-buffer
      (insert "\\begin{equation}\nx=1\n\\end{equation}\\\\\n")
      (org-mode)
      (let* ((tree (org-element-parse-buffer))
             (para (org-element-map tree 'paragraph #'identity nil t))
             (out (org-export-with-backend
                   'latex para "\\begin{equation}\nx=1\n\\end{equation}\\\\\n" nil)))
        (should (string-match-p "\\\\end{equation}\\\\\\\\" out))))
    ;; Advising `org-latex-clean-invalid-line-breaks' triggers cache invalidation.
    (let ((invalidations 0)
          (orig-inv (symbol-function 'org-export--invalidate-transcoding-caches))
          (advice-fn (lambda (fn data be info) (funcall fn data be info))))
      (unwind-protect
          (progn
            (advice-add 'org-latex-clean-invalid-line-breaks :around advice-fn)
            (cl-letf (((symbol-function 'org-export--invalidate-transcoding-caches)
                       (lambda (info)
                         (cl-incf invalidations)
                         (funcall orig-inv info))))
              (with-temp-buffer
                (insert "#+OPTIONS: toc:nil\nHello.\n")
                (org-mode)
                (org-export-as 'latex nil nil t)))
            (should (> invalidations 0)))
        (advice-remove 'org-latex-clean-invalid-line-breaks advice-fn)))))

;;;; M2-6: Org macros (`org-macro.el')

(ert-deftest purify-w2-org-macro-templates-precedence-and-cycles ()
  "Hash-indexed macro templates & cycle detection match Org semantics exactly."
  ;; 1. `org-macro--set-templates' override, nil handling, eval compilation.
  (let ((tmpls (org-macro--set-templates
                '(("a" . "one")
                  ("b" . nil)
                  ("a" . nil)
                  ("c" . "(eval (+ 1 2))")
                  ("a" . "two")))))
    (should (equal (cdr (assoc "a" tmpls)) "two"))
    (should (equal (cdr (assoc "b" tmpls)) ""))
    (should (functionp (cdr (assoc "c" tmpls))))
    (should (= (funcall (cdr (assoc "c" tmpls))) 3)))
  ;; 2. Case-folding, first-entry-wins (including nil entry), symbol keys, public expand.
  (with-temp-buffer
    (insert "Hi {{{FOO(x)}}} {{{sym}}} {{{results(keep)}}}.\n")
    (org-mode)
    (org-macro-replace-all '(("foo" . "FIRST-$1")
                             ("FOO" . "SECOND-$1")
                             (sym . "SYMVAL")))
    (should (equal (buffer-string) "Hi FIRST-x SYMVAL {{{results(keep)}}}.\n")))
  ;; First entry with nil value wins over later case-variant (matches `assoc-string').
  (with-temp-buffer
    (insert "{{{FOO}}}")
    (org-mode)
    (should-error
     (org-macro-replace-all '(("foo" . nil) ("FOO" . "shadowed")))
     :type 'error))
  ;; Public `org-macro-expand' keeps alist signature.
  (with-temp-buffer
    (insert "{{{GREET(world)}}}")
    (org-mode)
    (goto-char (point-min))
    (should (equal (org-macro-expand (org-element-context)
                                     '(("greet" . "Hello $1!")))
                   "Hello world!")))
  ;; 3. Circularity vs repeated non-circular vs same-pos different-args.
  (with-temp-buffer
    (insert "{{{a}}}")
    (org-mode)
    (should-error (org-macro-replace-all '(("a" . "{{{b}}}") ("b" . "{{{a}}}")))
                  :type 'error))
  (with-temp-buffer
    (insert "{{{cd(2)}}} {{{rep}}} {{{rep}}}\n* COMMENT Skip\n{{{undef}}}\n")
    (org-mode)
    (org-macro-replace-all
     `(("cd" . ,(lambda (n &rest _)
                  (let ((k (string-to-number n)))
                    (if (> k 0) (format "{{{cd(%d)}}}" (1- k)) "done"))))
       ("rep" . "ok")))
    (should (equal (buffer-string)
                   "done ok ok\n* COMMENT Skip\n{{{undef}}}\n"))))

(provide 'purify-w2-org-export-tests)
;;; purify-w2-org-export-tests.el ends here
