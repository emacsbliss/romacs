;;; purify-e2-perf-tests.el --- Regression tests for Smith E2 optimizations -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'cl-seq)
(require 'which-key)
(require 'ls-lisp)

;;; S6-5a: which-key shared hash table

(ert-deftest purify-e2-which-key-shadowing-and-filter-rejection ()
  "First accepted binding shadows later ones; rejected bindings do not."
  (let ((m1 (make-sparse-keymap))
        (m2 (make-sparse-keymap)))
    (define-key m1 (kbd "a") 'cmd-m1-a)
    (define-key m1 (kbd "b") 'cmd-rejected-b)
    (define-key m1 (kbd "c") 'ignore)
    (define-key m1 (kbd "d") nil)
    (define-key m2 (kbd "a") 'cmd-m2-a)
    (define-key m2 (kbd "b") 'cmd-m2-b)
    (define-key m2 (kbd "c") 'cmd-m2-c)
    (define-key m2 (kbd "d") 'cmd-m2-d)
    (let* ((filter (lambda (cell) (not (equal (cdr cell) "cmd-rejected-b"))))
           (res (cl-letf (((symbol-function 'current-active-maps)
                           (lambda (&optional _olp _pos) (list m1 m2)))
                          (which-key-extra-keymaps nil))
                  (which-key--get-current-bindings nil filter))))
      (should (equal (cdr (assoc "a" res)) "cmd-m1-a"))
      (should (equal (cdr (assoc "b" res)) "cmd-m2-b"))
      (should (equal (cdr (assoc "c" res)) "cmd-m2-c"))
      (should (equal (cdr (assoc "d" res)) "cmd-m2-d"))
      (should (= (length res) 4)))))

(ert-deftest purify-e2-which-key-recursive-and-start-compat ()
  "Recursive collection and direct 6-arg start calls deduplicate accurately."
  (let ((km (make-sparse-keymap))
        (sub (make-sparse-keymap)))
    (define-key sub (kbd "x") 'cmd-sub-x)
    (define-key sub (kbd "y") 'cmd-sub-y)
    (define-key km (kbd "p") sub)
    (define-key km (kbd "a") 'cmd-a)
    (let* ((start '(("p x" . "preset-x") ("a" . "preset-a")))
           (res (which-key--get-keymap-bindings-1 km start nil nil t nil)))
      (should (equal (cdr (assoc "p x" res)) "preset-x"))
      (should (equal (cdr (assoc "p y" res)) "cmd-sub-y"))
      (should (equal (cdr (assoc "a" res)) "preset-a"))
      (should (= (length res) 3)))))

(defvar evil-local-mode)
(defvar evil-state)

(ert-deftest purify-e2-which-key-evil-pass-shares-seen ()
  "Evil-state accepted bindings shadow base map; filtered ones fall through."
  (let ((km (make-sparse-keymap))
        (evil-sub (make-sparse-keymap))
        (evil-local-mode t)
        (evil-state 'normal))
    (define-key evil-sub (kbd "a") 'evil-a)
    (define-key evil-sub (kbd "b") 'evil-filtered)
    (define-key evil-sub (kbd "c") 'ignore)
    (define-key km (kbd "<normal-state>") evil-sub)
    (define-key km (kbd "a") 'base-a)
    (define-key km (kbd "b") 'base-b)
    (define-key km (kbd "c") 'base-c)
    (let* ((filter (lambda (cell) (not (equal (cdr cell) "evil-filtered"))))
           (res (which-key--get-keymap-bindings km nil nil filter nil t)))
      (should (equal (cdr (assoc "a" res)) "evil-a"))
      (should (equal (cdr (assoc "b" res)) "base-b"))
      (should (equal (cdr (assoc "c" res)) "base-c")))))

;;; S6-5b: keymap-canonicalize

(defun purify-e2--make-pad-keymap (n prefix)
  "Create a sparse keymap with N distinct symbol bindings."
  (let ((km (make-sparse-keymap)))
    (dotimes (i n)
      (define-key km (vector (intern (format "%s-%d" prefix i)))
                  (intern (format "cmd-%s-%d" prefix i))))
    km))

(ert-deftest purify-e2-keymap-canonicalize-merge-direction-and-menus ()
  "Large canonicalization preserves right-to-left merge and menu wrappers."
  (let ((grand (purify-e2--make-pad-keymap 20 "g"))
        (mid (make-sparse-keymap))
        (child (make-sparse-keymap))
        (m1 (make-sparse-keymap))
        (m2 (make-sparse-keymap))
        (m3 (make-sparse-keymap))
        (filter-called 0))
    (define-key m1 [?x] 'c1)
    (define-key m2 [?x] 'c2)
    (define-key m2 [?y] 'c2y)
    (define-key m3 [?z] 'c3z)
    ;; Right-to-left: non-keymap in mid blocks grand submap from merging.
    (define-key grand [f5] m3)
    (define-key mid [f5] 'blocker-cmd)
    (define-key child [f5] m1)
    ;; Menu wrapper in parent preserved when child has plain submap.
    (define-key grand [f6] `(menu-item "GrandMenu" ,m3
                                       :filter ,(lambda (b)
                                                  (setq filter-called (1+ filter-called))
                                                  b)))
    (define-key child [f6] m1)
    ;; Three-level submap merge preserves right-associative nesting.
    (define-key grand [f7] m3)
    (define-key mid [f7] m2)
    (define-key child [f7] m1)
    (set-keymap-parent mid grand)
    (set-keymap-parent child mid)
    (let ((canon (keymap-canonicalize child)))
      (should (eq (lookup-key canon [f5 ?x]) 'c1))
      (should-not (lookup-key canon [f5 ?z]))
      (should (= filter-called 1))
      (let ((f6-entry (assq 'f6 (cdr canon))))
        (should (eq (cadr f6-entry) 'menu-item))
        (should (equal (nth 2 f6-entry) "GrandMenu"))
        (should-not (plist-get (nthcdr 4 f6-entry) :filter))
        (let ((f6-map (keymap--menu-item-binding (cdr f6-entry))))
          (should (eq (lookup-key f6-map [?x]) 'c1))
          (should (eq (lookup-key f6-map [?z]) 'c3z))))
      (should (eq (lookup-key canon [f7 ?x]) 'c1))
      (should (eq (lookup-key canon [f7 ?y]) 'c2y))
      (should (eq (lookup-key canon [f7 ?z]) 'c3z)))))

(ert-deftest purify-e2-keymap-canonicalize-ranges-and-order ()
  "Large canonicalization preserves char-range precedence and binding order."
  (let ((parent (purify-e2--make-pad-keymap 20 "p"))
        (child (make-sparse-keymap "Prompt")))
    (define-key parent [(?a . ?z)] 'parent-range)
    (define-key parent [(?0 . ?1)] 'parent-pair)
    (define-key child [(?a . ?f)] 'child-range)
    (define-key child [?0] 'child-zero)
    (define-key child [k-first] 'first-val)
    (define-key parent [k-first] 'shadowed-val)
    (set-keymap-parent child parent)
    (let ((canon (keymap-canonicalize child)))
      (should (equal (keymap-prompt canon) "Prompt"))
      (should (eq (lookup-key canon [?a]) 'child-range))
      (should (eq (lookup-key canon [?f]) 'child-range))
      (should (eq (lookup-key canon [?g]) 'parent-range))
      (should (eq (lookup-key canon [?0]) 'child-zero))
      (should (eq (lookup-key canon [?1]) 'parent-pair))
      (should (eq (lookup-key canon [k-first]) 'first-val))
      ;; Surviving keys keep first-appearance order: child keys precede parent-only.
      (let* ((keys (delq nil (mapcar (lambda (e) (and (consp e) (car e)))
                                     (cdr canon))))
             (pos-first (cl-position 'k-first keys))
             (pos-p0 (cl-position 'p-0 keys)))
        (should pos-first)
        (should pos-p0)
        (should (< pos-first pos-p0))))))

(ert-deftest purify-e2-keymap-canonicalize-hash-matches-linear ()
  "Hash canonicalizer produces exact same list order and merges as linear."
  (let* ((m1 (make-sparse-keymap))
         (m2 (make-sparse-keymap))
         (m3 (make-sparse-keymap))
         (raw (list (cons 'b 'b-low) (cons 'a m3) (cons 'c 'c-only)
                    (cons 'a m2) (cons 'b 'b-mid) (cons 'd 'd-only)
                    (cons 'a m1) (cons 'b 'b-high) (cons 'e nil)))
         ;; Reference linear algorithm from original `keymap-canonicalize'.
         (linear nil))
    (dolist (binding raw)
      (let* ((key (car binding))
             (oldbind (assq key linear)))
        (push (if (not oldbind)
                  binding
                (setq linear (delq oldbind linear))
                (cons key (keymap--merge-bindings (cdr binding) (cdr oldbind))))
              linear)))
    (let ((hashed (keymap--canonicalize-bindings
                   (mapcar (lambda (p) (cons (car p) (cdr p))) raw))))
      (should (equal hashed linear)))))

;;; S6-5c: define-keymap and defvar-keymap

(defun purify-e2--make-key-defs (n)
  "Build N unique key/command definition pairs."
  (let (defs)
    (dotimes (i n)
      (push (intern (format "purify-cmd-%d" i)) defs)
      (push (format "<purify-k-%d>" i) defs))
    defs))

(ert-deftest purify-e2-define-keymap-duplicates-and-menus ()
  "Both small and large `define-keymap' warn on duplicates and allow `:menu'."
  (dolist (n '(4 25))
    (let* ((base (purify-e2--make-key-defs n))
           (menu-defs (append base (list :menu '("M1" ["A" ignore])
                                         :menu '("M2" ["B" ignore]))))
           (dup-defs (append base (list "<purify-k-0>" 'override-cmd)))
           (messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (apply #'define-keymap menu-defs)
        (should-not messages)
        (let ((km (apply #'define-keymap dup-defs)))
          (should (= (length messages) 1))
          (should (string-match-p "Duplicate definition for key:" (car messages)))
          (should (eq (keymap-lookup km "<purify-k-0>") 'override-cmd)))))))

(ert-deftest purify-e2-defvar-keymap-duplicates-and-menus ()
  "Both small and large `defvar-keymap' error on duplicates and allow `:menu'."
  (dolist (n '(4 25))
    (let* ((base (purify-e2--make-key-defs n))
           (menu-defs (append base (list :menu '("M1" ["A" ignore])
                                         :menu '("M2" ["B" ignore]))))
           (dup-defs (append base (list "<purify-k-0>" 'override-cmd))))
      (should (consp (macroexpand-1 `(defvar-keymap purify-e2-ok ,@menu-defs))))
      (let ((err (should-error
                  (macroexpand-1 `(defvar-keymap purify-e2-dup ,@dup-defs)))))
        (should (equal (error-message-string err)
                       (format-message
                        "Duplicate definition for key '%s' in keymap '%s'"
                        "<purify-k-0>" 'purify-e2-dup))))))
  ;; Verify :repeat expansion still emits enter/continue/exit/hints properties.
  (let ((expanded (macroexpand-1
                   '(defvar-keymap purify-e2-rep
                      :doc "Rep"
                      :repeat (:enter (rep-enter)
                               :exit (rep-exit)
                               :continue (rep-cont)
                               :hints ((rep-a . "A")))
                      "a" #'rep-a
                      "b" #'rep-exit))))
    (should (eq (car expanded) 'progn))
    (should (member '(put 'rep-enter 'repeat-map 'purify-e2-rep) expanded))
    (should (member '(put #'rep-a 'repeat-map 'purify-e2-rep) expanded))
    (should-not (member '(put #'rep-exit 'repeat-map 'purify-e2-rep) expanded))
    (should (member '(put 'rep-a 'repeat-hint '"A") expanded))))

;;; S6-6: cl-sublis and cl-nsublis

(defun purify-e2--pad-alist (n &optional extra)
  "Build an alist with EXTRA followed by N filler symbol pairs."
  (let ((al nil))
    (dotimes (i n)
      (push (cons (intern (format "pad-k-%d" i))
                  (intern (format "pad-v-%d" i)))
            al))
    (append extra al)))

(ert-deftest purify-e2-cl-sublis-semantics-and-identity ()
  "Hash-indexed `cl-sublis' preserves first-match, nil, dots, and identity."
  (let* ((alist (purify-e2--pad-alist
                 20
                 (list (cons 'dup 'first)
                       (cons 'dup 'second)
                       (cons 'to-nil nil)
                       (cons 'to-nil 'not-this)
                       (cons 'tail 'new-tail)
                       nil
                       (cons nil 'not-nil))))
         (unchanged (list 'u1 'u2))
         (tree (list unchanged (cons 'dup 'tail) 'to-nil nil))
         (res (cl-sublis alist tree)))
    (should (equal res (list '(u1 u2) '(first . new-tail) nil nil)))
    ;; Unchanged subtree keeps exact `eq' identity.
    (should (eq (car res) unchanged))
    ;; Completely unchanged tree keeps exact `eq' identity.
    (should (eq (cl-sublis alist unchanged) unchanged))))

(ert-deftest purify-e2-cl-sublis-equal-hash-path ()
  "Non-destructive `cl-sublis' hashes `:test equal' for large alists."
  (let* ((alist (purify-e2--pad-alist
                 20
                 (list (cons (list 'a 1) 'hit-1)
                       (cons (list 'a 1) 'hit-2)
                       (cons "str" nil))))
         (unchanged (list 'keep 2))
         (tree (list unchanged (list 'a 1) (copy-sequence "str")))
         (res (cl-sublis alist tree :test #'equal)))
    (should (equal res '((keep 2) hit-1 nil)))
    (should (eq (car res) unchanged))))

(ert-deftest purify-e2-cl-sublis-key-and-test-not-bypass-hash ()
  "Non-identity `:key', `:test-not', and `:if' keep exact CL callback behavior."
  (let* ((key-calls 0)
         (alist (purify-e2--pad-alist 20 (list (cons 1 'one) (cons 2 'two))))
         (tree (list (cons 1 'a) (cons 2 'b) (cons 3 'c)))
         (res (cl-sublis alist tree
                         :key (lambda (x)
                                (setq key-calls (1+ key-calls))
                                (car-safe x)))))
    (should (equal res '(one two (3 . c))))
    (should (> key-calls 0)))
  (let* ((alist (purify-e2--pad-alist 20 (list (cons 'keep 'replaced))))
         (res (cl-sublis alist '(keep other) :test-not #'eq)))
    (should (eq res 'replaced))))

(ert-deftest purify-e2-cl-nsublis-eq-eql-and-shared-values ()
  "Hash-indexed `cl-nsublis' preserves nil, dots, first-match, and shared cells."
  (let* ((shared-val (list 'a))
         (key-cell (cons 10 20))
         (alist (purify-e2--pad-alist
                 20
                 (list (cons 'a 'b)
                       (cons 'use-shared shared-val)
                       (cons key-cell 'matched-cell)
                       (cons 'to-nil nil)
                       (cons 'to-nil 'late)
                       (cons 'dot 'dot-new))))
         (tree (list shared-val 'use-shared key-cell (cons 'to-nil 'dot)))
         (res (cl-nsublis alist tree :test #'eq)))
    (should (eq res tree))
    (should (equal res '((b) (b) matched-cell (nil . dot-new))))
    (should (eq (nth 0 res) shared-val))
    (should (eq (nth 1 res) shared-val))))

(ert-deftest purify-e2-cl-nsublis-shared-entry-and-key-callback ()
  "Destructive `cl-nsublis' keeps linear semantics for shared entries and `:key'."
  ;; E2-F1: mutating a cons cell shared with ALIST updates subsequent lookups.
  (let* ((entry (cons 'a 'x))
         (alist (cons entry (make-list 16 '(f . g))))
         (tree (list entry 'a)))
    (should (equal (cl-nsublis alist tree) '((x . x) a))))
  ;; E2-F3: `:key' callbacks fire identically above the 16-entry threshold.
  (let* ((key-calls 0)
         (alist (purify-e2--pad-alist 20 (list (cons 1 'one) (cons 2 'two))))
         (tree (list (cons 1 'a) (cons 2 'b) (cons 3 'c)))
         (res (cl-nsublis alist tree
                          :key (lambda (x)
                                 (setq key-calls (1+ key-calls))
                                 (car-safe x)))))
    (should (eq res tree))
    (should (equal res '(one two (3 . c))))
    (should (> key-calls 0))))

(ert-deftest purify-e2-cl-nsublis-equal-not-hash-corrupted ()
  "Destructive `cl-nsublis' with `:test equal' stays safe under in-place mutation."
  (let* ((inner (list 'a))
         (mutated-key (list inner))
         (alist (purify-e2--pad-alist
                 20
                 (list (cons 'a 'b)
                       (cons mutated-key 'hit-after-mutation))))
         ;; Visiting `inner' mutates it from (a) to (b), mutating `mutated-key'
         ;; from ((a)) to ((b)).  Then `((b))' must match `mutated-key' by `equal'.
         (tree (list inner (list (list 'b))))
         (res (cl-nsublis alist tree :test #'equal)))
    (should (equal inner '(b)))
    (should (equal mutated-key '((b))))
    (should (equal res '((b) hit-after-mutation)))))

;;; S6-8: ls-lisp-column-format

(ert-deftest purify-e2-ls-lisp-column-format-layout-and-properties ()
  "Vertical column layout, trimming, and filename text properties match ls -C."
  (let ((files (list (cons (propertize "a.el" 'face 'bold 'dired-filename t) nil)
                     (cons (propertize "bb.el" 'face 'italic) nil)
                     (cons (propertize "ccc.el" 'custom-prop 42) nil)
                     (cons (propertize "d.el" 'face 'underline) nil)
                     (cons (propertize "e.el" 'face 'bold) nil))))
    (with-temp-buffer
      (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 24)))
        ;; colwid = 6 + 2 = 8, ncols = 3, collen = 2:
        ;; row 0: a.el    ccc.el  e.el
        ;; row 1: bb.el   d.el
        (ls-lisp-column-format files))
      (should (equal (buffer-substring-no-properties (point-min) (point-max))
                     "a.el    ccc.el  e.el\nbb.el   d.el\n"))
      (goto-char (point-min))
      (should (eq (get-text-property (point) 'face) 'bold))
      (should (eq (get-text-property (point) 'dired-filename) t))
      (search-forward "ccc.el")
      (should (eql (get-text-property (match-beginning 0) 'custom-prop) 42))
      (search-forward "bb.el")
      (should (eq (get-text-property (match-beginning 0) 'face) 'italic))
      (search-forward "d.el")
      (should (eq (get-text-property (match-beginning 0) 'face) 'underline))))
  ;; Empty input inserts nothing.
  (with-temp-buffer
    (ls-lisp-column-format nil)
    (should (= (buffer-size) 0))))

(provide 'purify-e2-perf-tests)
;;; purify-e2-perf-tests.el ends here
