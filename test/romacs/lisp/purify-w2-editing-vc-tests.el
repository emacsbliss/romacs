;;; purify-w2-editing-vc-tests.el --- Tests for W2-E5 editing/savehist/diff/vc-dir/lang fixes  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'font-lock)
(require 'pp)
(require 'savehist)
(require 'diff-mode)
(require 'vc-dir)
(require 'elisp-mode)
(require 'make-mode)

;;; M1-4: font-lock.el

(ert-deftest purify-w2-font-lock-apply-highlight-forms ()
  (with-temp-buffer
    (insert "quoted bare nilval kwface expr strface faceprop")
    ;; Quoted symbol literal
    (goto-char (point-min))
    (should (re-search-forward "quoted"))
    (font-lock-apply-highlight '(0 'font-lock-keyword-face))
    (should (eq (get-text-property (match-beginning 0) 'face)
                'font-lock-keyword-face))
    ;; Bare symbol bound to a face
    (should (re-search-forward "bare"))
    (font-lock-apply-highlight '(0 font-lock-builtin-face))
    (should (eq (get-text-property (match-beginning 0) 'face)
                font-lock-builtin-face))
    ;; Bare nil does nothing
    (should (re-search-forward "nilval"))
    (font-lock-apply-highlight '(0 nil))
    (should-not (get-text-property (match-beginning 0) 'face))
    ;; Bare keyword self-evaluates (must not signal void-variable)
    (should (re-search-forward "kwface"))
    (font-lock-apply-highlight '(0 :foo))
    (should (eq (get-text-property (match-beginning 0) 'face) :foo))
    ;; Arbitrary expression falls back to eval
    (should (re-search-forward "expr"))
    (font-lock-apply-highlight '(0 (if t 'font-lock-warning-face 'bold)))
    (should (eq (get-text-property (match-beginning 0) 'face)
                'font-lock-warning-face))
    ;; Self-evaluating string face
    (should (re-search-forward "strface"))
    (font-lock-apply-highlight '(0 "custom-face"))
    (should (equal (get-text-property (match-beginning 0) 'face) "custom-face"))
    ;; (face FACE PROP VAL) compound value
    (should (re-search-forward "faceprop"))
    (font-lock-apply-highlight '(0 '(face font-lock-doc-face help-echo "tip")))
    (should (eq (get-text-property (match-beginning 0) 'face) 'font-lock-doc-face))
    (should (equal (get-text-property (match-beginning 0) 'help-echo) "tip"))
    ;; Unbound symbol still signals void-variable
    (goto-char (point-min))
    (should (re-search-forward "quoted"))
    (should-error
     (font-lock-apply-highlight '(0 purify-w2--definitely-unbound-face-sym))
     :type 'void-variable)
    ;; Malformed quote still falls back to eval and signals
    (should-error
     (font-lock-apply-highlight '(0 (quote)))
     :type 'wrong-number-of-arguments)))

(ert-deftest purify-w2-font-lock-multiline-marking ()
  (with-temp-buffer
    (insert "one\nexact\nmore\nspan1\nspan2\n")
    (setq-local font-lock-multiline t)
    (setq-local font-lock-set-defaults t)
    (setq-local font-lock-keywords
                (font-lock-compile-keywords
                 '(("\\bone\\b" 0 'font-lock-keyword-face)
                   ("exact\n" 0 'font-lock-builtin-face)
                   ("span1\nspan2" 0 'font-lock-constant-face))))
    (font-lock-fontify-keywords-region (point-min) (point-max))
    ;; Single-line match has no font-lock-multiline
    (should-not (get-text-property 1 'font-lock-multiline))
    ;; Match ending right at next line start marks only (1- end)..end
    (goto-char (point-min))
    (re-search-forward "exact\n")
    (should-not (get-text-property (match-beginning 0) 'font-lock-multiline))
    (should (get-text-property (1- (match-end 0)) 'font-lock-multiline))
    ;; Match spanning into next line marks full match-beginning..match-end
    (re-search-forward "span1\nspan2")
    (should (get-text-property (match-beginning 0) 'font-lock-multiline))
    (should (get-text-property (1- (match-end 0)) 'font-lock-multiline))))

;;; M1-7: pp.el

(ert-deftest purify-w2-pp-fill-detaches-all-markers-normal ()
  (let* ((markers nil)
         (orig-copy (symbol-function 'copy-marker))
         (input '(defun sample-long-function (alpha beta gamma delta)
                   (let ((result (list (foo-bar alpha beta)
                                       (baz-qux gamma delta)
                                       [1 2 3 4 5 6 7 8 9 10])))
                     (message "Long string %S %S" result '(a b c d e f g))))))
    (cl-letf (((symbol-function 'copy-marker)
               (lambda (&rest args)
                 (let ((m (apply orig-copy args)))
                   (push m markers)
                   m))))
      (with-temp-buffer
        (emacs-lisp-mode)
        (let ((fill-column 40))
          (insert (prin1-to-string input))
          (pp-fill (point-min) (point-max)))
        (should (> (length markers) 0))
        (should (= 0 (cl-count-if #'marker-buffer markers)))
        (goto-char (point-min))
        (should (equal (read (current-buffer)) input))))))

(ert-deftest purify-w2-pp-fill-detaches-all-markers-on-error ()
  (let ((markers nil)
        (orig-copy (symbol-function 'copy-marker))
        (indent-calls 0))
    (cl-letf (((symbol-function 'copy-marker)
               (lambda (&rest args)
                 (let ((m (apply orig-copy args)))
                   (push m markers)
                   m))))
      (with-temp-buffer
        (emacs-lisp-mode)
        (setq-local indent-line-function
                    (lambda ()
                      (cl-incf indent-calls)
                      (when (>= indent-calls 2)
                        (error "Simulated indent failure"))))
        (let ((fill-column 30))
          (insert "(progn (alpha-one 1 2 3) (beta-two 4 5 6) (gamma-three 7 8 9))")
          (should-error (pp-fill (point-min) (point-max))))
        (should (> (length markers) 0))
        (should (= 0 (cl-count-if #'marker-buffer markers)))))))

;;; M1-8: savehist.el

(defvar purify-w2-savehist--hist nil)

(defun purify-w2-savehist--roundtrip (entries)
  "Save ENTRIES as a minibuffer history and return (FILE-TEXT . PARSED-VALUE)."
  (let ((tmp (make-temp-file "purify-w2-savehist-"))
        (purify-w2-savehist--hist entries))
    (let ((savehist-file tmp)
          (savehist-save-hook nil)
          (savehist-loaded t)
          (savehist-minibuffer-history-variables '(purify-w2-savehist--hist))
          (savehist-additional-variables nil)
          (savehist-save-minibuffer-history t)
          (savehist-ignored-variables nil))
      (unwind-protect
          (progn
            (savehist-save)
            (let ((text (with-temp-buffer
                          (insert-file-contents tmp)
                          (buffer-string))))
              (with-temp-buffer
                (insert text)
                (goto-char (point-min))
                (let ((val 'unsaved) form)
                  (while (setq form (ignore-error end-of-file
                                      (read (current-buffer))))
                    (when (eq (nth 1 form) 'purify-w2-savehist--hist)
                      (setq val (cadr (nth 2 form)))))
                  (cons text val)))))
        (delete-file tmp)))))

(ert-deftest purify-w2-savehist-plain-strings-and-mixed-roundtrip ()
  (let* ((plain-entries (list "" "simple" "with \"quotes\" and \\slash"
                              "line1\nline2" "unicode-αβγ"))
         (prop-str (propertize "bold-text" 'face 'bold))
         (read-calls 0)
         (orig-read (symbol-function 'read)))
    ;; Fast path skips `read' for plain propertyless strings.
    (cl-letf (((symbol-function 'read)
               (lambda (&rest args)
                 (cl-incf read-calls)
                 (apply orig-read args))))
      (let* ((tmp (make-temp-file "purify-w2-savehist-fast-"))
             (purify-w2-savehist--hist plain-entries)
             (savehist-file tmp)
             (savehist-save-hook nil)
             (savehist-loaded t)
             (savehist-minibuffer-history-variables '(purify-w2-savehist--hist))
             (savehist-additional-variables nil)
             (savehist-save-minibuffer-history t)
             (savehist-ignored-variables nil))
        (unwind-protect
            (savehist-save)
          (delete-file tmp))))
    (should (= read-calls 0))
    ;; Mixed entries round-trip accurately (unreadable buffer commented out).
    (let* ((res (purify-w2-savehist--roundtrip
                 (append plain-entries
                         (list prop-str '(1 2 3) [a b] (current-buffer) "tail"))))
           (val (cdr res)))
      (should (equal val (append plain-entries (list prop-str '(1 2 3) [a b] "tail"))))
      (should (string-search ";;;  #<buffer" (car res))))))

(ert-deftest purify-w2-savehist-secrets-and-category-trap ()
  (let ((cat (make-symbol "purify-w2-secret-cat")))
    (put cat 'romacs-secret t)
    (let* ((direct-secret (propertize "topsecret1" 'romacs-secret t))
           (cat-secret (propertize "topsecret2" 'category cat))
           (cyc (list 'a))
           (cyc-prop (propertize "cyclic-str" 'note cyc)))
      (setcdr cyc cyc)
      (let* ((res (purify-w2-savehist--roundtrip
                   (list "before" direct-secret cat-secret cyc-prop "after")))
             (text (car res))
             (val (cdr res)))
        (should-not (string-search "topsecret1" text))
        (should-not (string-search "topsecret2" text))
        (should (equal (nth 0 val) "before"))
        (should (equal (substring-no-properties (nth 1 val)) "cyclic-str"))
        (should (equal (nth 2 val) "after"))))))

;;; M3-2: diff-mode.el

(defun purify-w2-diff--fontify-all-hunks ()
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward "^@@ " nil t)
      (let* ((beg (line-beginning-position))
             (end (save-excursion
                    (forward-line 1)
                    (if (re-search-forward "^@@ " nil t)
                        (line-beginning-position)
                      (point-max)))))
        (diff-syntax-fontify beg end)))))

(ert-deftest purify-w2-diff-branch2-caches-and-invalidates ()
  (let* ((dir (make-temp-file "purify-w2-diff2-" t))
         (src (expand-file-name "sample.el" dir))
         (lines (mapcar (lambda (i)
                          (format "(defun fn-%d (x) (let ((y %d)) (+ x y)))" i i))
                        (number-sequence 1 20)))
         (init-calls 0)
         (orig-props (symbol-function 'diff-syntax-fontify-props)))
    (unwind-protect
        (progn
          (with-temp-file src
            (insert (mapconcat #'identity lines "\n") "\n"))
          (let ((diff-text
                 (concat "--- sample.el\n+++ sample.el\n"
                         (mapconcat
                          (lambda (k)
                            (let ((ln (+ 1 (* k 4))))
                              (format "@@ -%d,2 +%d,2 @@\n %s\n-%s\n+%s\n"
                                      ln ln
                                      (nth (1- ln) lines)
                                      (nth ln lines)
                                      (nth ln lines))))
                          '(0 1 2 3) ""))))
            (cl-letf (((symbol-function 'diff-syntax-fontify-props)
                       (lambda (file text line-nb &optional hunk-only)
                         (when file (cl-incf init-calls))
                         (funcall orig-props file text line-nb hunk-only))))
              (with-temp-buffer
                (setq default-directory (file-name-as-directory dir))
                (insert diff-text)
                (diff-mode)
                (setq-local diff-vc-backend nil)
                (setq-local diff-default-directory (file-name-as-directory dir))
                (setq-local diff-font-lock-syntax 'hunk-also)
                (when (get-buffer " *diff-syntax-file*")
                  (kill-buffer " *diff-syntax-file*"))
                (purify-w2-diff--fontify-all-hunks)
                (should (= init-calls 1))
                (should (> (length (overlays-in (point-min) (point-max))) 0))
                (with-current-buffer " *diff-syntax-file*"
                  (should-not buffer-file-name))
                ;; Modify file on disk (new size) -> must invalidate cache
                (with-temp-file src
                  (insert (mapconcat #'identity lines "\n") "\n;; updated\n"))
                (purify-w2-diff--fontify-all-hunks)
                (should (= init-calls 2))
                ;; Visiting the file reuses live buffer with zero init-calls
                (let ((live (find-file-noselect src)))
                  (unwind-protect
                      (progn
                        (purify-w2-diff--fontify-all-hunks)
                        (should (= init-calls 2)))
                    (kill-buffer live)))))))
      (when (get-buffer " *diff-syntax-file*")
        (kill-buffer " *diff-syntax-file*"))
      (delete-directory dir t))))

(ert-deftest purify-w2-diff-branch3-reuses-hunk-buffer-and-resets-on-switch ()
  (let ((init-calls 0)
        (orig-props (symbol-function 'diff-syntax-fontify-props))
        (diff-el (concat "--- foo.el\n+++ foo.el\n"
                         "@@ -1,1 +1,1 @@\n-(defun alpha () 1)\n+(defun alpha () 2)\n"
                         "@@ -10,1 +10,1 @@\n-(defun beta () 1)\n+(defun beta () 2)\n"
                         "@@ -20,1 +20,1 @@\n-(defun gamma () 1)\n+(defun gamma () 2)\n"))
        (diff-unk (concat "--- plain.unknownext\n+++ plain.unknownext\n"
                          "@@ -1,1 +1,1 @@\n-(defun not-elisp () 1)\n+(defun not-elisp () 2)\n")))
    (unwind-protect
        (cl-letf (((symbol-function 'diff-syntax-fontify-props)
                   (lambda (file text line-nb &optional hunk-only)
                     (when file (cl-incf init-calls))
                     (funcall orig-props file text line-nb hunk-only))))
          (when (get-buffer " *diff-syntax-hunk*")
            (kill-buffer " *diff-syntax-hunk*"))
          (with-temp-buffer
            (insert diff-el)
            (diff-mode)
            (setq-local diff-vc-backend nil)
            (setq-local diff-default-directory nil)
            (setq-local diff-font-lock-syntax 'hunk-only)
            (purify-w2-diff--fontify-all-hunks)
            (should (= init-calls 1))
            (with-current-buffer " *diff-syntax-hunk*"
              (should-not buffer-file-name)
              (should (eq major-mode 'emacs-lisp-mode)))
            ;; Every hunk's "defun" should have a syntax overlay
            (goto-char (point-min))
            (let ((defun-hits 0))
              (while (search-forward "defun" nil t)
                (when (cl-some (lambda (ol) (eq (overlay-get ol 'diff-mode) 'syntax))
                               (overlays-at (match-beginning 0)))
                  (cl-incf defun-hits)))
              (should (= defun-hits 6))))
          ;; Switching to an unknown extension resets mode to fundamental-mode
          (with-temp-buffer
            (insert diff-unk)
            (diff-mode)
            (setq-local diff-vc-backend nil)
            (setq-local diff-default-directory nil)
            (setq-local diff-font-lock-syntax 'hunk-only)
            (purify-w2-diff--fontify-all-hunks)
            (should (= init-calls 2))
            (with-current-buffer " *diff-syntax-hunk*"
              (should (eq major-mode 'fundamental-mode)))
            (should (= 0 (length (cl-remove-if-not
                                  (lambda (ol) (eq (overlay-get ol 'diff-mode) 'syntax))
                                  (overlays-in (point-min) (point-max))))))))
      (when (get-buffer " *diff-syntax-hunk*")
        (kill-buffer " *diff-syntax-hunk*")))))

(ert-deftest purify-w2-diff-read-only-and-narrowing-reuse ()
  (let* ((dir (make-temp-file "purify-w2-diff-ro-" t))
         (patch-src (expand-file-name "change.patch" dir))
         (el-src (expand-file-name "code.el" dir))
         (diff-default-read-only t)
         (patch-diff (concat "--- change.patch\n+++ change.patch\n"
                             "@@ -1,2 +1,2 @@\n --- a\n-+++ b\n++++ c\n"
                             "@@ -4,2 +4,2 @@\n -old\n-+new1\n++new2\n"))
         (el-diff (concat "--- code.el\n+++ code.el\n"
                          "@@ -1,1 +1,1 @@\n-(defun ok () 1)\n+(defun ok () 2)\n")))
    (unwind-protect
        (progn
          (with-temp-file patch-src
            (insert "--- a\n+++ c\n\n-old\n+new2\n"))
          (with-temp-file el-src
            (insert "(defun ok () 2)\n"))
          (dolist (buf '(" *diff-syntax-file*" " *diff-syntax-hunk*"))
            (when (get-buffer buf) (kill-buffer buf)))
          ;; Branch 3 (hunk-only): .patch with diff-default-read-only t across
          ;; multiple hunks, then read-only text prop + narrowing, then .el.
          (with-temp-buffer
            (setq default-directory (file-name-as-directory dir))
            (insert patch-diff)
            (diff-mode)
            (setq-local diff-vc-backend nil)
            (setq-local diff-default-directory nil)
            (setq-local diff-font-lock-syntax 'hunk-only)
            (purify-w2-diff--fontify-all-hunks))
          (with-current-buffer " *diff-syntax-hunk*"
            (let ((inhibit-read-only t))
              (put-text-property (point-min) (point-max) 'read-only t)
              (narrow-to-region (point-min) (min (point-max) (1+ (point-min))))))
          (with-temp-buffer
            (setq default-directory (file-name-as-directory dir))
            (insert el-diff)
            (diff-mode)
            (setq-local diff-vc-backend nil)
            (setq-local diff-default-directory nil)
            (setq-local diff-font-lock-syntax 'hunk-only)
            (purify-w2-diff--fontify-all-hunks)
            (should (> (length (overlays-in (point-min) (point-max))) 0)))
          ;; Branch 2 (non-VC file): .patch with diff-default-read-only t,
          ;; then read-only text prop + narrowing, then .el.
          (with-temp-buffer
            (setq default-directory (file-name-as-directory dir))
            (insert patch-diff)
            (diff-mode)
            (setq-local diff-vc-backend nil)
            (setq-local diff-default-directory (file-name-as-directory dir))
            (setq-local diff-font-lock-syntax 'hunk-also)
            (purify-w2-diff--fontify-all-hunks))
          (with-current-buffer " *diff-syntax-file*"
            (let ((inhibit-read-only t))
              (put-text-property (point-min) (point-max) 'read-only t)
              (narrow-to-region (point-min) (min (point-max) (1+ (point-min))))))
          (with-temp-buffer
            (setq default-directory (file-name-as-directory dir))
            (insert el-diff)
            (diff-mode)
            (setq-local diff-vc-backend nil)
            (setq-local diff-default-directory (file-name-as-directory dir))
            (setq-local diff-font-lock-syntax 'hunk-also)
            (purify-w2-diff--fontify-all-hunks)
            (should (> (length (overlays-in (point-min) (point-max))) 0))))
      (dolist (buf '(" *diff-syntax-file*" " *diff-syntax-hunk*"))
        (when (get-buffer buf) (kill-buffer buf)))
      (delete-directory dir t))))

;;; M3-3: vc-dir.el

(defmacro purify-w2-vc-dir--with-ewoc (&rest body)
  (declare (indent 0))
  `(let ((root "/tmp/purify-w2-vc-dir/"))
     (with-temp-buffer
       (setq default-directory root)
       (setq-local vc-ewoc
                   (ewoc-create
                    (lambda (info)
                      (insert (format "%s %-22s %s"
                                      (if (vc-dir-fileinfo->marked info) "*" " ")
                                      (or (vc-dir-fileinfo->state info) "")
                                      (vc-dir-fileinfo->name info))))))
       (ewoc-enter-last vc-ewoc (vc-dir-create-fileinfo "./" nil nil nil root))
       (ewoc-enter-last vc-ewoc (vc-dir-create-fileinfo "a.el" 'edited nil nil nil))
       (ewoc-enter-last vc-ewoc (vc-dir-create-fileinfo "b.el" 'added nil nil nil))
       (ewoc-enter-last vc-ewoc (vc-dir-create-fileinfo "sub/" nil nil nil (concat root "sub/")))
       (ewoc-enter-last vc-ewoc (vc-dir-create-fileinfo "sub/c.el" 'edited nil nil nil))
       (ewoc-enter-last vc-ewoc (vc-dir-create-fileinfo "sub/d.el" 'added nil nil nil))
       ,@body)))

(defun purify-w2-vc-dir--marked-names ()
  (ewoc-collect vc-ewoc (lambda (fi) (vc-dir-fileinfo->marked fi))))

(ert-deftest purify-w2-vc-dir-mark-all-files-and-policies ()
  (purify-w2-vc-dir--with-ewoc
    ;; Mark all files with state `edited'
    (ewoc-goto-node vc-ewoc (ewoc-nth vc-ewoc 1))
    (vc-dir-mark-all-files nil)
    (should (equal (mapcar #'vc-dir-fileinfo->name (purify-w2-vc-dir--marked-names))
                   '("a.el" "sub/c.el")))
    ;; Mark all child files of marked directory sub/
    (ewoc-map (lambda (fi) (setf (vc-dir-fileinfo->marked fi) nil) t) vc-ewoc)
    (setf (vc-dir-fileinfo->marked (ewoc-data (ewoc-nth vc-ewoc 3))) t)
    (ewoc-goto-node vc-ewoc (ewoc-nth vc-ewoc 3))
    (vc-dir-mark-all-files nil)
    (should (equal (mapcar #'vc-dir-fileinfo->name (purify-w2-vc-dir--marked-names))
                   '("sub/c.el" "sub/d.el")))
    ;; Parent directory marked: nil refuses
    (ewoc-map (lambda (fi) (setf (vc-dir-fileinfo->marked fi) nil) t) vc-ewoc)
    (setf (vc-dir-fileinfo->marked (ewoc-data (ewoc-nth vc-ewoc 0))) t)
    (ewoc-goto-node vc-ewoc (ewoc-nth vc-ewoc 1))
    (let ((vc-dir-allow-mass-mark-changes nil))
      (should-error (vc-dir-mark-all-files nil) :type 'user-error))
    (should (vc-dir-fileinfo->marked (ewoc-data (ewoc-nth vc-ewoc 0))))
    ;; Parent directory marked: 'ask declined refuses
    (let ((vc-dir-allow-mass-mark-changes 'ask))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
        (should-error (vc-dir-mark-all-files nil) :type 'user-error)))
    (should (vc-dir-fileinfo->marked (ewoc-data (ewoc-nth vc-ewoc 0))))
    ;; Parent directory marked: 'ask accepted unmarks parent and marks state files
    (let ((vc-dir-allow-mass-mark-changes 'ask)
          (prompts 0))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (_) (cl-incf prompts) t)))
        (vc-dir-mark-all-files nil))
      (should (= prompts 1))
      (should-not (vc-dir-fileinfo->marked (ewoc-data (ewoc-nth vc-ewoc 0))))
      (should (equal (mapcar #'vc-dir-fileinfo->name (purify-w2-vc-dir--marked-names))
                     '("a.el" "sub/c.el"))))))

(ert-deftest purify-w2-vc-dir-mark-files-and-unmark-file ()
  (purify-w2-vc-dir--with-ewoc
    ;; vc-dir-mark-files filters children under marked directory and handles trailing dir
    (vc-dir-mark-files (list (concat root "sub/c.el")
                             (concat root "a.el")
                             (concat root "sub/")))
    (should (equal (mapcar #'vc-dir-fileinfo->name (purify-w2-vc-dir--marked-names))
                   '("a.el" "sub/")))
    ;; vc-dir-unmark-file on subdirectory inside marked root
    (ewoc-map (lambda (fi) (setf (vc-dir-fileinfo->marked fi) nil) t) vc-ewoc)
    (setf (vc-dir-fileinfo->marked (ewoc-data (ewoc-nth vc-ewoc 0))) t)
    (ewoc-goto-node vc-ewoc (ewoc-nth vc-ewoc 3))
    (let ((vc-dir-allow-mass-mark-changes nil))
      (vc-dir-unmark-file)
      (should (equal (mapcar #'vc-dir-fileinfo->name (purify-w2-vc-dir--marked-names))
                     '("./"))))
    (ewoc-goto-node vc-ewoc (ewoc-nth vc-ewoc 3))
    (let ((vc-dir-allow-mass-mark-changes t))
      (vc-dir-unmark-file)
      (should (equal (mapcar #'vc-dir-fileinfo->name (purify-w2-vc-dir--marked-names))
                     '("a.el" "b.el"))))
    ;; vc-dir-unmark-file on a single file inside marked root
    (ewoc-map (lambda (fi) (setf (vc-dir-fileinfo->marked fi) nil) t) vc-ewoc)
    (setf (vc-dir-fileinfo->marked (ewoc-data (ewoc-nth vc-ewoc 0))) t)
    (ewoc-goto-node vc-ewoc (ewoc-nth vc-ewoc 1))
    (let ((vc-dir-allow-mass-mark-changes t))
      (vc-dir-unmark-file)
      (should (equal (mapcar #'vc-dir-fileinfo->name (purify-w2-vc-dir--marked-names))
                     '("b.el" "sub/c.el" "sub/d.el"))))))

(ert-deftest purify-w2-vc-dir-mark-unmark-region ()
  (purify-w2-vc-dir--with-ewoc
    ;; Region spanning a.el, b.el, sub/, sub/c.el (skipping sub/ error if needed)
    (let ((transient-mark-mode t))
      (goto-char (ewoc-location (ewoc-nth vc-ewoc 1)))
      (push-mark (ewoc-location (ewoc-nth vc-ewoc 2)) t t)
      (vc-dir-mark-unmark #'vc-dir-mark-file)
      (should (equal (mapcar #'vc-dir-fileinfo->name (purify-w2-vc-dir--marked-names))
                     '("a.el" "b.el")))
      ;; Unmark just a.el with single-line region
      (goto-char (ewoc-location (ewoc-nth vc-ewoc 1)))
      (push-mark (ewoc-location (ewoc-nth vc-ewoc 1)) t t)
      (vc-dir-mark-unmark #'vc-dir-unmark-file)
      (should (equal (mapcar #'vc-dir-fileinfo->name (purify-w2-vc-dir--marked-names))
                     '("b.el"))))))

;;; M3-4: elisp-mode.el

(ert-deftest purify-w2-elisp-local-variables-semantics ()
  ;; let body with backtracking
  (should (equal (elisp--local-variables-1
                  nil '(let ((a 1) (b 2)) (foo elisp--witness--lisp) (bar 3)))
                 '(b a)))
  ;; let binding init does not see earlier sibling bindings
  (should (equal (elisp--local-variables-1
                  nil '(let ((a 1) (b elisp--witness--lisp))))
                 '(nil)))
  ;; let* binding init sees earlier sibling bindings
  (should (equal (elisp--local-variables-1
                  nil '(let* ((a 1) (b 2) (c elisp--witness--lisp))))
                 '(a b)))
  ;; lambda args skip &optional and &rest
  (should (equal (elisp--local-variables-1
                  nil '(lambda (x &optional y &rest z) elisp--witness--lisp (other)))
                 '(x y z)))
  ;; lambda without body returns nil
  (should-not (elisp--local-variables-1 nil '(lambda (elisp--witness--lisp))))
  ;; condition-case: catch binds error var, protected body does not
  (should (equal (elisp--local-variables-1
                  nil '(condition-case err (foo) (error elisp--witness--lisp) (quit 1)))
                 '(err)))
  (should (equal (elisp--local-variables-1
                  nil '(condition-case err (foo elisp--witness--lisp) (error 1)))
                 '(nil)))
  ;; quote stops search
  (should-not (elisp--local-variables-1 nil '(let ((a 1)) '(elisp--witness--lisp))))
  ;; Dotted / improper lists do not signal
  (should (equal (elisp--local-variables-1
                  nil '(let ((a 1)) (foo elisp--witness--lisp . tail)))
                 '(a)))
  (should (equal (elisp--local-variables-1
                  nil '(let ((a 1) . bad) elisp--witness--lisp))
                 '(a)))
  (should (equal (elisp--local-variables-1
                  nil '(lambda (x . y) elisp--witness--lisp))
                 '(x)))
  (should (equal (elisp--local-variables-1
                  nil '(condition-case e (foo elisp--witness--lisp) . bad))
                 '(nil)))
  ;; Long list worst-case backtrack succeeds cleanly
  (let ((big `(let ((k 1))
                (progn elisp--witness--lisp
                       ,@(mapcar (lambda (i) `(item ,i))
                                 (number-sequence 1 1200))))))
    (should (equal (elisp--local-variables-1 nil big) '(k)))))

;;; M3-8: make-mode.el

(ert-deftest purify-w2-makefile-pickup-targets-and-macros ()
  (with-temp-buffer
    (makefile-mode)
    (insert "CC = gcc\n"
            "CFLAGS := -O2\n"
            "CC = clang\n"
            "\n"
            "all build: main.o util.o\n"
            "\t$(CC) -o app main.o util.o\n"
            "clean:\n"
            "\trm -f *.o\n"
            "all: extra.o\n")
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (setq makefile-need-target-pickup t
              makefile-need-macro-pickup t)
        (makefile-pickup-targets)
        (makefile-pickup-macros))
      ;; Only final summary messages, no per-item spam
      (should (equal (nreverse messages)
                     '("Read targets OK" "Read macros OK")))
      ;; Exact alist formats and deduplication
      (should (equal makefile-target-table '(("clean") ("build") ("all"))))
      (should (equal makefile-has-prereqs '("all" "build" "all")))
      (should (equal makefile-macro-table '(("CFLAGS") ("CC"))))
      ;; Standalone APIs remain intact
      (makefile-remember-target "install" t)
      (makefile-remember-target "install" nil)
      (should (equal (car makefile-target-table) '("install")))
      (should (= 1 (cl-count '("install") makefile-target-table :test #'equal)))
      (makefile-remember-macro "LDFLAGS")
      (makefile-remember-macro "LDFLAGS")
      (should (equal (car makefile-macro-table) '("LDFLAGS")))
      (should (= 1 (cl-count '("LDFLAGS") makefile-macro-table :test #'equal))))))

(provide 'purify-w2-editing-vc-tests)
;;; purify-w2-editing-vc-tests.el ends here
