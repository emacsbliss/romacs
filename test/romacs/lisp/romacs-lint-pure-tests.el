;;; romacs-lint-pure-tests.el --- A declared core is held to it  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Each test writes a small source tree, lints it through `romacs-lint-files'
;; and reads the purity findings: the violations planted, and good code beside.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'romacs-lint)
(require 'vc-git-environment)

(defvar romacs-lint-pure-tests--root nil "The source tree of the test that runs.")

(defmacro romacs-lint-pure-tests--with-tree (&rest body)
  "Run BODY with an empty source tree at `romacs-lint-pure-tests--root'.
Git works in that tree, though a hook that runs the tests names another."
  (declare (indent 0))
  `(let ((romacs-lint-pure-tests--root (file-name-as-directory (make-temp-file "romacs-lint-pure-" t)))
         (process-environment (append vc-git-redirecting-variables process-environment)))
     (unwind-protect
         (progn
           (make-directory (expand-file-name "lisp/trial" romacs-lint-pure-tests--root) t)
           (write-region "" nil (expand-file-name "Cargo.lock" romacs-lint-pure-tests--root) nil 'quiet)
           (write-region "{\"packages\": \"packages\", \"directories\": [\"trial\"], \"files\": [], \"owned\": [], \"off_path\": []}"
                         nil (expand-file-name "lisp/bundled.json" romacs-lint-pure-tests--root) nil 'quiet)
           ,@body)
       (delete-directory romacs-lint-pure-tests--root t))))

(defun romacs-lint-pure-tests--write (name marker &rest forms)
  "Write the library NAME of FORMS, strings, with MARKER, a line or nil.
Return its file."
  (let ((file (expand-file-name (format "lisp/trial/%s.el" name) romacs-lint-pure-tests--root)))
    (write-region (concat (format ";;; %s.el --- Trial  -*- lexical-binding: t -*-\n" name)
                          (and marker (concat marker "\n")) "(require 'cl-lib)\n(require 'subr-x)\n"
                          (string-join forms "\n") (format "\n(provide '%s)\n" name))
                  nil file nil 'quiet)
    file))

(defun romacs-lint-pure-tests--lint (file &optional base)
  "The purity findings in FILE against BASE, as \"LEVEL: TEXT\" strings."
  (cl-loop for (_ level text) in (cdar (romacs-lint-files (list file) base))
           when (string-search "[purity-" text) collect (format "%s: %s" level text)))

(defun romacs-lint-pure-tests--core (&rest forms)
  "The purity findings in a declared core of FORMS."
  (romacs-lint-pure-tests--with-tree
    (romacs-lint-pure-tests--lint (apply #'romacs-lint-pure-tests--write "romacs-trial-core" ";; Purity: core" forms))))

(ert-deftest romacs-lint-pure-tests-conditional-copies ()
  (let ((found (romacs-lint-pure-tests--core
                "(require 'seq)" "(require 'cl-seq)"
                "(defun trial-conditional-copies-0 (x n) (aset (remove nil x) 0 42))"
                "(defun trial-conditional-copies-1 (x n) (setcar (butlast x n) 42))"
                "(defun trial-conditional-copies-2 (x n) (setcar (butlast x) 42))")))
    (should (seq-some (lambda (item) (string-search "in trial-conditional-copies-0:" item)) found))
    (should (seq-some (lambda (item) (string-search "in trial-conditional-copies-1:" item)) found))
    (should (= (length found) 2))))

(ert-deftest romacs-lint-pure-tests-remove-copies-the-list-spine ()
  (let ((found (romacs-lint-pure-tests--core
                "(defun trial-sort (x xs) (sort (remove x xs) #'<))"
                "(defun trial-reverse (x xs) (nreverse (remove x xs)))"
                "(defun trial-concat (x xs ys) (nconc (remove x xs) ys))"
                "(defun trial-head (x xs) (setcar (remove x xs) 1))"
                "(defun trial-copy (x xs) (remove x xs))"
                "(defun trial-first (x xs) (setcar (trial-copy x xs) 1))"
                "(defun trial-array (x xs) (let ((a (trial-copy x xs))) (aset a 0 1)))")))
    (should (= (length found) 1))
    (should (string-search "in trial-array:" (car found)))))

(ert-deftest romacs-lint-pure-tests-sequence-effects ()
  (let ((found (romacs-lint-pure-tests--core
                "(require 'seq)" "(require 'cl-seq)"
                "(defun trial-sequence-effects-0 (x n) (seq-random-elt x))"
                "(defun trial-sequence-effects-1 (x n) (seq-position x n #'string-match))"
                "(defun trial-sequence-effects-2 (x n) (cl-nsubstitute-if 0 #'null x))"
                "(defun trial-sequence-effects-3 (x n) (seq-position x n #'equal))")))
    (should (seq-some (lambda (item) (string-search "in trial-sequence-effects-0:" item)) found))
    (should (seq-some (lambda (item) (string-search "in trial-sequence-effects-1:" item)) found))
    (should (seq-some (lambda (item) (string-search "in trial-sequence-effects-2:" item)) found))
    (should (= (length found) 3))))

(ert-deftest romacs-lint-pure-tests-match-source ()
  (let ((found (romacs-lint-pure-tests--core
                "(require 'seq)" "(require 'cl-seq)"
                "(defun trial-match-source-0 (x n) (save-match-data (and (string-match \"a\" x) (match-string 0))))"
                "(defun trial-match-source-1 (x n) (save-match-data (match-string-no-properties 0)))"
                "(defun trial-match-source-2 (x n) (save-match-data (and (string-match \"a\" x) (match-string 0 x))))")))
    (should (seq-some (lambda (item) (string-search "in trial-match-source-0:" item)) found))
    (should (seq-some (lambda (item) (string-search "in trial-match-source-1:" item)) found))
    (should (= (length found) 2))))

(ert-deftest romacs-lint-pure-tests-chain ()
  "An effect is said once, where it is, with the calls that lead down to it."
  (should (equal (romacs-lint-pure-tests--core
                  "(defun trial-top (x) (mapcar #'trial-middle x))"
                  "(defun trial-middle (x) (list x (trial-low x)))"
                  "(defun trial-low (x) (- (float-time) x))"
                  "(defun trial-other (x) (1+ x))")
                 '("error: in trial-low: [purity-effect] `float-time' reads the machine's state; \
fix: pass what it gives in as an argument, or return what to do and let the caller do it")))
  ;; Through what Romacs inherits, whose source says what it does.
  (let ((found (romacs-lint-pure-tests--core "(defun trial-short (x) (abbreviate-file-name x))")))
    (should (= (length found) 1))
    (should (string-match-p ", through abbreviate-file-name; fix:" (car found)))))

(ert-deftest romacs-lint-pure-tests-violations ()
  "Each way to reach past a function's own values is one finding, of its kind."
  (let* ((planted
          '((effect current-buffer "(x) (with-no-warnings (list x (current-buffer)))")
            (effect get-buffer "(x) (pcase x (`(,y) (let ((f (lambda (z) (get-buffer z)))) (funcall f y))))")
            (effect trial-width "(x) (+ x trial-width)")
            (effect trial-width "(x) (let ((trial-width x)) (1+ x))")
            (effect trial-width "(x) (setq trial-width x)")
            (effect put-text-property "(x) (put-text-property 1 2 'face x)")
            (effect trial-option "(x) (concat trial-option x)")
            (effect window-width "(x) (truncate-string-to-width x (window-width))")
            (effect truncate-string-to-width "(x) (truncate-string-to-width x 9 nil nil t)")
            (effect float-time "(x) (- (float-time) x)")
            (effect time-less-p "(x) (time-less-p x nil)")
            (effect format-time-string "(x) (format-time-string \"%H:%M\" x)")
            (effect json-parse-string "(x) (json-parse-string x :object-type 'alist)")
            (effect json-parse-string "(x y) (json-parse-string x :null-object nil :object-type y)")
            (effect json-parse-string "(x y) (apply #'json-parse-string x y)")
            (effect current-buffer "(x) (replace-regexp-in-string \"a\" #'current-buffer x)")
            (effect current-buffer "(x) (secure-hash x (current-buffer))")
            (effect last-coding-system-used "(x) (secure-hash 'sha256 'iv-auto x)")
            (effect last-coding-system-used "(x) (apply #'secure-hash x)")
            (match string-match "(x) (string-match \"a\" x)")
            (syntax string-match-p "(x) (string-match-p \"\\\\_<a\" x)")
            (syntax string-match-p "(x) (string-match-p (if x \"a\" (concat x \"[^][:space:]]\")) x)")
            (syntax replace-regexp-in-string "(x) (replace-regexp-in-string trial-word \"\" x)")
            (syntax string-match-p "(x) (string-match-p (concat \"^\" trial-word) x)")
            (syntax string-match-p "(x) (string-match-p trial-verb x)")
            (syntax string-match-p "(x) (string-match-p trial-line x)")
            (syntax string-match-p "(x) (let ((y (list \"a\"))) (nconc y (list \"\\\\w\")) (string-match-p (string-join y) x))")
            (syntax split-string "(x) (let ((by \"[]a]\\\\\\\\\\\\S-\")) (split-string x by))")
            (argument nconc "(x) (nconc x (list 1))")
            (argument puthash "(x) (let ((y (or x (make-hash-table)))) (puthash 1 2 y) y)")
            (argument setcdr "(x) (dolist (cell x) (setcdr cell nil))")
            (argument sort "(x) (sort x #'<)")
            (argument nconc "(x) (apply #'nconc x)")
            (argument put-text-property "(x) (put-text-property 0 1 'face 'bold x) x")
            (argument aset "(x) (setf (trial-item-width x) 3)")
            (argument mapcan "(x) (mapcan #'cdr x)")
            (argument plist-put "(x) (plist-put x :width 3)")
            (argument subst-char-in-string "(x) (subst-char-in-string ?a ?b x t)")
            (argument subst-char-in-string "(x y) (subst-char-in-string ?a ?b x y)")
            (argument aset "(x) (let ((y (subst-char-in-string ?a ?b x))) (aset y 0 ?c) y)")
            (argument aset "(x) (let ((y (string-replace \"a\" \"b\" x))) (aset y 0 ?c) y)")
            ;; What a fresh value holds may still be the caller's.
            (argument nreverse "(x) (nreverse (cons 1 x))")
            (argument nreverse "(x) (nreverse (gethash 1 (make-hash-table) x))")
            (argument nreverse "(x) (nreverse (plist-get (plist-put nil 'a x) 'a))")
            (argument nreverse "(x) (let ((y (list 1 nil))) (setcar (cdr y) x) (nreverse (cadr y)))")
            (argument nreverse "(x) (let* ((y (list nil)) (z y)) (setcar z x) (nreverse (car y)))")
            (shared aset "(x) (let ((y (copy-tree x nil))) (setf (trial-item-width y) 3) y)")
            (shared setcar "(x) (dolist (group (seq-group-by #'car x)) (setcar (cadr group) 1))")
            (argument setcar "(x) (let ((y (make-hash-table))) (puthash 1 x y) (maphash (lambda (_ z) (setcar z 1)) y))")
            (argument setcar "(x) (let ((y (make-hash-table))) (setcar (puthash 1 x y) 1) y)")
            ;; What is stored in a value, all that hold the value hold too.
            (argument nreverse "(x) (let ((y (make-hash-table)) (z (list 1))) (puthash 1 z y) (setcdr (gethash 1 y) x) (nreverse z))")
            (argument nreverse "(x) (let ((y (make-hash-table))) (setcdr (puthash 1 (list 1) y) x) (maphash (lambda (_ z) (nreverse (cdr z))) y))")
            (argument nreverse "(x) (let* ((y (make-hash-table)) (z (list 1))) (setcdr (gethash 1 y z) x) (nreverse (cdr z)))")
            (argument nreverse "(x) (let ((y (list 1 2))) (plist-put y 1 x) (nreverse (plist-get y 1)))")
            (shared setcar "(x) (let ((y (make-hash-table))) (puthash x 1 y) (setcar (car (hash-table-keys y)) 1))")
            (argument match-data "(x) (save-match-data (match-data t x))")
            (argument romacs--timer-delete "(x) (romacs--timer-delete 1 x nil)")
            (argument romacs--timer-insert "(x) (romacs--timer-insert 1 nil x nil)")
            (argument romacs--nconc-list "(x) (romacs--nconc-list (list x (list 1)))")
            (shared setcar "(x) (let ((y '(1 2))) (setcar y x) y)")
            (effect nreverse "() (nreverse trial-words)")
            (effect puthash "(x) (with-memoization (gethash x trial--table) (1+ x))")
            (effect trial--table "(x) (gethash x trial--table)")
            (effect intern "(x) (intern (concat \"trial-\" x))")
            (effect prin1-to-string "(x) (prin1-to-string x)")
            ;; A handler for the name may run any Lisp.
            (effect file-name-nondirectory "(x) (file-name-nondirectory x)")
            (effect expand-file-name "(x) (expand-file-name x \"/a\")")
            (effect make-hash-table "(x) (make-hash-table :test x)")
            (effect float-time "(x) (mapcar #'float-time x)")
            (effect get-buffer "(x) (funcall (car (list #'get-buffer)) x)")
            (signal error "(x) (or x (error \"No x\"))")
            (signal user-error "(x) (or x (user-error \"No x\"))")
            (signal error "(x) (or x (apply #'error x))")
            (signal signal "(x) (or x (funcall 'signal 'error x))")
            ;; Where the machine has it from before it keeps a history.
            (effect symbol-function "(x) (func-arity x)")
            (unresolved funcall "(x) (funcall (alist-get 'a trial-kinds) x)")
            (unresolved trial-kind "(x) (trial-kind x)")))
         (found (apply #'romacs-lint-pure-tests--core
                       "(defvar trial-width 3)" "(defcustom trial-option \"-\" \"Glyph.\")" "(defvar trial--table (make-hash-table))"
                       "(defconst trial-words '(1 2))" "(defconst trial-kinds '((a . car)))"
                       "(defconst trial-word (rx (+ word)))" "(defconst trial-verb (regexp-opt '(\"do\") 'words))"
                       "(defconst trial-line (let ((type \"\\\\w+\")) (concat \"^\" type \"$\")))"
                       "(cl-defstruct trial-item width)" "(cl-defgeneric trial-kind (x))"
                       ;; Of two methods the first is judged too.
                       "(cl-defmethod trial-kind ((x integer)) (- x (float-time)))" "(cl-defmethod trial-kind ((x string)) x)"
                       (cl-loop for (_ _ code) in planted for i from 0
                                collect (format "(defun trial-planted-%d %s)" i code)))))
    (cl-loop for (kind name code) in planted for i from 0
             for mine = (cl-remove-if-not (lambda (text) (string-search (format "in trial-planted-%d:" i) text)) found)
             do (ert-info ((format "%s: %S" code mine))
                  (should (= (length mine) 1))
                  (should (string-prefix-p (if (eq kind 'shared) "warning: " "error: ") (car mine)))
                  (should (string-search (format "[purity-%s]" kind) (car mine)))
                  (should (string-search (format "] `%s' " name) (car mine)))))
    (should (cl-some (lambda (text) (string-search "in trial-kind: [purity-effect]" text)) found))
    (should (= (length found) (1+ (length planted))))))

(ert-deftest romacs-lint-pure-tests-good-code ()
  "What a function makes it may change, and what it is given it may call."
  (should-not
   (romacs-lint-pure-tests--core
    "(defconst trial-kinds '((a . 1)))"
    "(defconst trial-sign (regexp-opt '(\"\\\\b\" \"+\")))"
    "(cl-defstruct (trial-item (:copier trial-item-copy)) width name)"
    "(defun trial-seen (xs) (let ((seen (make-hash-table)) out)
       (dolist (x xs (nreverse out)) (unless (gethash x seen) (puthash x t seen) (push x out)))))"
    "(defun trial-grouped (xs) (let (groups)
       (dolist (x xs) (let ((cell (assq (car x) groups)))
                        (if cell (setcdr cell (cons x (cdr cell))) (push (list (car x) x) groups))))
       (nreverse groups)))"
    "(defun trial-sums (xs) (let ((sums (make-vector 3 nil)))
       (cl-loop for x in xs for i from 0 do (push x (aref sums i))) (sort (aref sums 0) #'<)))"
    "(defun trial-sorted (xs) (cl-flet ((twice (x) (* 2 x))) (sort (mapcar #'twice xs) (lambda (a b) (< a b)))))"
    "(defun trial-heads (xs) (delete-dups (delq nil (mapcar #'trial-head xs))))"
    "(defun trial-head (x) (car x))"
    "(defun trial-joined (xs) (nconc (trial-more xs) (list 1)))"
    "(defun trial-more (xs) (mapcar #'1+ xs))"
    "(defun trial-mapped (fn xs) (cl-loop for x in xs collect (funcall fn x)))"
    "(defun trial-found (xs) (cl-find-if #'consp (cl-remove-if #'null xs)))"
    "(defun trial-widened (item) (let ((new (trial-item-copy item))) (setf (trial-item-width new) 3) new))"
    "(defun trial-named (n) (trial-item-name (make-trial-item :width n)))"
    "(defun trial-asserted (x) (cl-assert (consp x)) (pcase-exhaustive x (`(,a) (condition-case nil (car a) (error a)))))"
    "(defun trial-bold (x) (let ((s (concat x \"!\"))) (put-text-property 0 1 'face 'bold s) s))"
    "(defun trial-matched (x) (save-match-data (and (string-match \"a\\\\(b\\\\)\" x) (match-string 1 x))))"
    ;; A backslash and a w, sets of characters that look like more, and a class of its own.
    "(defun trial-spelled (x) (split-string x \"\\\\\\\\w\\\\|[]\\\\w]\\\\|[^]\\\\b]\\\\|[[:alpha:]\\\\s-]\\\\|[:space:]\\\\|\\\\(?:a\\\\)\"))"
    "(defun trial-quoted (x) (string-match-p (concat (regexp-quote \"\\\\begin\") trial-sign) x))"
    "(defun trial-any (x) (let ((any \"a\")) (dolist (y x) (setq any (concat any \"\\\\|\" y))) (string-match-p any (car x))))"
    "(defun trial-parsed (x) (list (json-parse-string x :null-object nil) (json-parse-string x :object-type 'hash-table)))"
    "(defun trial-joined (xs) (mapcan #'cdr (seq-group-by #'car xs)))"
    "(defun trial-by-key (xs) (let ((seen (make-hash-table)) out)
       (dolist (x xs) (push x (gethash (car x) seen)))
       (maphash (lambda (key each) (push (cons key (nreverse each)) out)) seen) out))"
    "(defun trial-tables (xs) (let ((all (make-hash-table)))
       (dolist (x xs all) (puthash x 1 (or (gethash (car x) all) (puthash (car x) (make-hash-table) all))))))"
    "(defun trial-put (x) (let ((y (make-hash-table))) (setcdr (puthash 1 (cons 1 x) y) 2) y))"
    "(defun trial-path (x) (if (directory-name-p x) x (file-name-concat x \"a\")))"
    "(defun trial-dashed (x) (subst-char-in-string ?_ ?- x))"
    "(defun trial-digest (x) (secure-hash 'sha256 (concat \"a\" x) 0 8))"
    "(defun trial-address (x) (format-network-address x t))"
    "(defun trial-exactly (x) (let ((case-fold-search nil)) (string-match-p \"a\" x)))"
    "(defun trial-replaced (x) (replace-regexp-in-string \"a\" \"b\" (string-trim x)))"
    "(defun trial-styled (x) (let ((y (replace-regexp-in-string \"a\" \"b\" x))) (put-text-property 0 1 'face 'bold y) y))"
    "(defun trial-kind (x) (or (plist-get x :kind) (alist-get x trial-kinds)))"
    "(defun trial-kept (x) (list x #'point))"
    "(defun trial-copied (x) (let ((new (copy-tree x t))) (setf (trial-item-width new) 3) new))"
    "(defun trial-marked (x) (let ((new (cons 1 x))) (setcar new 2) new))"
    "(defun trial-chosen (x) (pcase-exhaustive x ((pred keywordp) (condition-case nil (car (member x '(:a))) (error 'error)))))"
    "(defun trial-counted (x) (let ((n (make-hash-table :test 'equal))) (puthash x (mod (logand x 3) 2) n) n))"
    "(defun trial-shown (x) (format \"%s %d\" (upcase x) (string-width x)))"
    "(defconst trial--table (make-hash-table))"
    "(dolist (x '(1 2)) (puthash x (1+ x) trial--table))"
    "(defun trial-filled (x) (gethash x trial--table))"
    "(defvar trial--kinds (make-hash-table))"
    ";; SMELL(memo): trial--kinds, asked for each row."
    "(defun trial-remembered (x) (with-memoization (gethash x trial--kinds) (trial-kind x)))"
    "(defun trial-said (message) (let ((buffer message)) (cl-flet ((point () 1)) (list (point) buffer message))))"
    "(defun trial-old (now times) (cl-loop for time in (sort times :lessp #'time-less-p)
       when (> (float-time (time-subtract now time)) 60) collect (format-time-string \"%F\" time t)))"
    "(defun trial-cut (x) (let ((truncate-string-ellipsis \"-\")) (truncate-string-to-width x 9 nil nil t)))"
    "(defun trial-cell (x) (let ((cell (list (copy-sequence x) 1)))
       (add-text-properties 0 1 '(face bold) (car cell)) (setcar (cdr cell) 3) (nconc cell (list 2))))"
    ";; SMELL(signal): only the program's own tables come here."
    "(defun trial-invariant (x) (or x (error \"No x\")))")))

(ert-deftest romacs-lint-pure-tests-aliases ()
  "What a function was given is known by whatever way it comes to be changed."
  (let* ((planted
          '(;; A variable is given what holds the value after the store, or one store shows another.
            "(x) (let ((a (list 1)) (b (list 2))) (dotimes (_ 2) (setcar a x) (setq a b)) (nreverse (car b)))"
            "(x) (let ((z (list nil)) (y (list nil))) (setcar y z) (setcar (car y) x) (setcar (car z) 9))"
            ;; Through a function of the file, before and after this one.
            "(x) (let ((z (list nil))) (setcar (car (trial-wrap z)) x) (setcar (car z) 9))"
            "(x) (let ((z (list nil))) (setcar (trial-same z) x) (setcar (car z) 9))"
            "(x) (setcar (car (trial-set (list 0) x)) 9)"
            "(x) (setcar (car (trial-shadow nil (list x))) 9)"
            "(x) (setcar (car (trial-lambda (list 0) (list x))) 9)"
            ;; What a spread list holds may be any argument.
            "(x) (nreverse (apply #'cons (list 1 x)))"
            "(x) (setcar (apply #'trial-second (list 1 x)) 9)"
            "(x) (aset (identity (remove nil x)) 0 9)"
            "(x) (fillarray (remove nil x) 9)"
            "(x) (let ((s (remove ?a x))) (put-text-property 0 1 'face 'bold s) s)"
            ;; What a list function moves.
            "(x) (let ((b (list 2))) (nconc nil b x) (nreverse b))"
            "(x) (let* ((z (list 1)) (y (cons x z))) (nreverse y) (setcar (cadr z) 9))"
            "(x) (let* ((z (list 1)) (y (cons x z))) (sort y #'trial-less) (setcar (car z) 9))"
            "(x) (let* ((z (list 1)) (y (cons x z))) (cl-sort y #'trial-less) (setcar (car z) 9))"
            "(x) (let ((y (list 1 2))) (setcar (sort y :in-place t) x) (nreverse (car y)))"
            "(x) (let ((k :in-place)) (sort x k t))"
            ;; What a new value holds.
            "(x) (aset (car (split-string x \"q\")) 0 ?z)"
            "(x) (setcar (aref (substring x 0) 0) 9)"
            "(x) (setcar (cadr (make-sparse-keymap x)) 9)"
            "(x) (let ((f nil)) (aset (copy-tree x f) 0 9))"
            "(x) (let ((v (make-vector 1 nil))) (fillarray v x) (setcar (aref v 0) 9))"
            "(x) (let ((v (list 1))) (rplaca v x) (setcar (car v) 9))"
            "(x) (let ((v (list 1))) (rplacd v x) (nreverse v))"
            "(x) (let ((v (list 1))) (cl-fill v x) (setcar (car v) 9))"
            "(x) (let ((v (list 1))) (cl-replace v x) (setcar (car v) 9))"
            "(x) (let ((v (list 1))) (cl-nsubstitute x 1 v) (setcar (car v) 9))"
            "(x) (let ((v (list 1))) (cl-nsubst x 1 v) (setcar (car v) 9))"
            "(x) (let ((v (list 1))) (setf (seq-elt v 0) x) (setcar (car v) 9))"
            "(x) (let ((v (list 1))) (cl-nsubst-if x #'numberp v) (setcar (car v) 9))"
            "(x) (let ((v (list 1))) (cl-nsublis (list (cons 1 x)) v) (setcar (car v) 9))"
            "(x) (setcar (cl-nsubst x 1 1) 9)"
            "(x) (setcar (car (number-sequence x)) 9)"
            "(x) (subst-char-in-string ?a ?b (remove ?z x) t)"
            "(x) (setf (seq-elt x 0) 9)"
            "(x) (cl-nsubst-if 1 #'null x)"
            "(x) (cl-nsublis '((1 . 2)) x)"))
         (found (apply #'romacs-lint-pure-tests--core
                       "(require 'seq)" "(require 'cl-seq)"
                       "(defun trial-wrap (a) (list a))" "(defun trial-second (_ b) b)" "(defun trial-less (_ _) t)"
                       (append (cl-loop for code in planted for i from 0 collect (format "(defun trial-planted-%d %s)" i code))
                               '("(defun trial-same (a) a)" "(defun trial-set (a b) (setq a b) (list a))"
                                 "(defun trial-shadow (a b) (ignore a) (mapcar (lambda (a) a) b))"
                                 "(defun trial-lambda (lambda b) (ignore lambda) (mapcar (lambda (z) z) b))")))))
    (cl-loop for code in planted for i from 0
             do (ert-info (code)
                  (should (cl-some (lambda (text) (string-match-p (format "in trial-planted-%d: \\[purity-\\(?:argument\\|shared\\)\\]" i) text))
                                   found))))
    (should (= (length found) (length planted)))))

(ert-deftest romacs-lint-pure-tests-aliases-good-code ()
  "Near each way above, code that changes only what it made.
Two functions that store through each other are both judged."
  (should-not
   (romacs-lint-pure-tests--core
    "(defun trial-ping (n) (let ((y (list n))) (when (> n 0) (setcar (trial-pong (1- n)) y)) y))"
    "(defun trial-pong (n) (let ((y (list n))) (when (> n 0) (setcar (trial-ping (1- n)) y)) y))"
    "(defun trial-parts (x) (let ((parts (split-string x \",\"))) (setcar parts \"a\") (nreverse parts)))"
    "(defun trial-cut (x) (let ((s (substring x 1))) (aset s 0 ?a) (put-text-property 0 1 'face 'bold s) s))"
    "(defun trial-filled (x) (let ((v (make-vector 2 x))) (fillarray v x) v))"
    "(defun trial-ordered (x) (list (sort x :in-place nil) (sort x :key #'car :reverse t)))"
    "(defun trial-gathered (xs) (let (out) (dolist (x xs) (push x out)) (sort (nreverse out) #'<)))"
    "(defun trial-swapped (x) (let ((v (list 1 2))) (cl-nsubst x 1 v) v))"
    "(defun trial-map (x) (let ((map (make-sparse-keymap x))) (setcdr map nil) map))"
    "(defun trial-named (x) (let ((name (apply #'concat x))) (aset name 0 ?a) name))"
    "(defun trial-numbered (plist key) (let ((new (copy-sequence plist))) (plist-put new key 1) new))")))

(ert-deftest romacs-lint-pure-tests-many-stores ()
  "Four times the stores in one value take no more than four times the steps."
  (dolist (store '("(setcar y x)" "(puthash x x z)" "(plist-put y x x)" "(push x (cdr y))" "(setcar (identity y) x)" "(setcar (trial-one y) x)" "(cl-nsubst x 1 y)"))
    (cl-flet ((steps (count)
                (let ((steps 0) (step (symbol-function 'romacs-lint-fresh--branches)))
                  (cl-letf (((symbol-function 'romacs-lint-fresh--branches) (lambda (form) (cl-incf steps) (funcall step form))))
                    (should-not (romacs-lint-pure-tests--core
                                 "(defun trial-one (a) a)"
                                 (format "(defun trial-many (x) (let ((y (list 1)) (z (make-hash-table))) %s (list y z)))"
                                         (string-join (make-list count store) "\n")))))
                  steps)))
      (ert-info (store) (should (<= 1 (steps 16) (steps 64) (* 4 (steps 16))))))))

;; What cannot be followed may do anything, so a core may not call it.
(ert-deftest romacs-lint-pure-tests-no-source ()
  "A core that calls a function without source is in error, defined or not."
  (let ((found (romacs-lint-pure-tests--core
                "(fset 'trial-bare (lambda (x) x))"
                "(defun trial-calls-bare (x) (trial-bare x))"
                "(defun trial-calls-absent (x) (trial-absent x))"
                "(defun trial-known (x) (1+ x))"
                "(defun trial-calls-known (x) (list (trial-known x) (string-remove-prefix \"a\" \"ab\")))")))
    (should (= (length found) 2))
    (cl-loop for text in found for name in '("bare" "absent")
             do (should (string-prefix-p (format "error: in trial-calls-%s: [purity-unresolved] `trial-%s' has no source to follow;" name name)
                                         text)))))

(ert-deftest romacs-lint-pure-tests-other-files ()
  "A core may call another core with a pure function; of an undeclared file nothing is known."
  (dolist (marker '(";; Purity: core" nil))
    (romacs-lint-pure-tests--with-tree
      (romacs-lint-pure-tests--write "romacs-trial-other" marker "(defun romacs-trial-other-each (f x) (mapcar f x))")
      (let ((found (romacs-lint-pure-tests--lint
                    (romacs-lint-pure-tests--write "romacs-trial-core" ";; Purity: core" "(require 'romacs-trial-other)"
                                                   "(defun trial-a (x) (romacs-trial-other-each #'car x))"
                                                   "(defun trial-b (x) (romacs-trial-other-each #'get-buffer x))"))))
        (unload-feature 'romacs-trial-other t)
        (should (string-match-p (if marker "in trial-b: \\[purity-effect\\] `get-buffer'"
                                  "\\`error: in trial-a: \\[purity-unresolved\\].*romacs-trial-other\\.el")
                                (car found)))
        (should (= (length found) (if marker 1 2)))))))

(ert-deftest romacs-lint-pure-tests-other-files-stores ()
  "A core that calls the file judged back is known by what that stores later."
  (romacs-lint-pure-tests--with-tree
    (romacs-lint-pure-tests--write "romacs-trial-other" ";; Purity: core"
                                   "(defun romacs-trial-other-back (x) (let ((z (list nil))) (setcar (trial-a nil z nil) x) z))")
    (let ((found (romacs-lint-pure-tests--lint
                  (romacs-lint-pure-tests--write
                   "romacs-trial-core" ";; Purity: core" "(require 'romacs-trial-other)"
                   "(defun trial-a (mode p x)
                      (let ((w (list nil)))
                        (setcar w p)
                        (when (eq mode 'ping) (setcar (romacs-trial-other-back x) 1))
                        (if (eq mode 'go) (romacs-trial-other-back x) (car w))))"
                   "(defun trial-c (x) (setcar (car (trial-a 'go nil x)) 9))"))))
      (unload-feature 'romacs-trial-other t)
      (should (cl-some (lambda (text) (string-search "in trial-c: [purity-argument] `setcar' changes the argument `x'" text)) found)))))

(ert-deftest romacs-lint-pure-tests-marker ()
  "A file that drops its marker says so against the base, whatever it does."
  (romacs-lint-pure-tests--with-tree
    (cl-flet ((git (&rest arguments)
                (should (eql 0 (apply #'call-process "git" nil nil nil "-C" romacs-lint-pure-tests--root
                                      "-c" "user.name=Trial" "-c" "user.email=trial@example.invalid"
                                      "-c" "commit.gpgsign=false" "-c" "core.hooksPath=/dev/null" arguments))))
              (core (marker) (romacs-lint-pure-tests--write "romacs-trial-core" marker "(defun trial-a (x) x)")))
      (core ";; Purity: core")
      (git "init" "-q")
      (git "add" ".")
      (git "commit" "-q" "-m" "Trial")
      (should-not (romacs-lint-pure-tests--lint (core ";; Purity: core") "HEAD"))
      (should (string-match-p "\\`warning: \\[purity-marker\\] the file is no longer"
                              (car (romacs-lint-pure-tests--lint (core nil) "HEAD"))))
      (should-not (romacs-lint-pure-tests--lint (core nil)))
      ;; One that is not read would hold the file to nothing.
      (should (string-match-p "\\[purity-marker\\] this declares nothing"
                              (car (romacs-lint-pure-tests--lint (core ";; Purity: pure"))))))))

;; A new name must not hide the text that the file had under the old one.
(ert-deftest romacs-lint-pure-tests-marker-rename ()
  "A file that drops its marker as it is renamed says so against its old text."
  (romacs-lint-pure-tests--with-tree
    (cl-flet ((git (&rest arguments)
                (should (eql 0 (apply #'call-process "git" nil nil nil "-C" romacs-lint-pure-tests--root
                                      "-c" "user.name=Trial" "-c" "user.email=trial@example.invalid"
                                      "-c" "commit.gpgsign=false" "-c" "core.hooksPath=/dev/null" arguments))))
              (core (name marker)
                (romacs-lint-pure-tests--write name marker "(defun trial-a (x) x)"
                                               "(defun trial-b (x y) (list (trial-a x) (trial-a y)))"
                                               "(defun trial-c (items) (mapcar #'trial-a (reverse items)))"
                                               "(defun trial-d (items) (apply #'+ (trial-c items)))")))
      (let ((old (core "romacs-trial-core" ";; Purity: core")))
        (git "init" "-q")
        (git "add" ".")
        (git "commit" "-q" "-m" "Trial")
        (delete-file old))
      (let ((moved (core "romacs-trial-moved" ";; Purity: core")))
        (git "add" "-A")
        (should-not (romacs-lint-pure-tests--lint moved "HEAD")))
      (let ((found (romacs-lint-pure-tests--lint (core "romacs-trial-moved" nil) "HEAD")))
        (should (= (length found) 1))
        (should (string-match-p "\\`warning: \\[purity-marker\\] the file is no longer" (car found)))))))

(provide 'romacs-lint-pure-tests)
;;; romacs-lint-pure-tests.el ends here
