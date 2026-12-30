;;; romacs-lint-own.el --- Rules for Romacs's own Lisp  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; What Romacs asks of its own files and not of a package:
;;
;;   - no test for a primitive that every host of this tree has;
;;   - no `declare-function' for a library the file has loaded by then;
;;   - the XDG base directories are read in xdg.el, which knows that an empty
;;     or relative value counts as unset;
;;   - a harness decision outside its driver uses a driver property;
;;   - a function stub names a function the tree defines;
;;   - a predicate, whose name ends in -p, writes nothing.
;;
;; A memo is the one thing a predicate may write.  `with-memoization' says so
;; itself.  Any other is declared in the comment above the predicate, by the
;; variable that holds it, and covers that one:
;;
;;   ;; SMELL(impure-predicate): romacs-demo--last, the answer for the last frame
;;   (defun romacs-demo-shown-p (frame)

;;; Code:
(require 'cl-lib)
(require 'vc-git-environment)
(let ((file (and load-file-name (expand-file-name "romacs-lint-modules.el" (file-name-directory load-file-name)))))
  (require 'romacs-lint-modules (and file (file-exists-p file) file)))
(let ((file (and load-file-name (expand-file-name "romacs-lint-writes.el" (file-name-directory load-file-name)))))
  (require 'romacs-lint-writes (and file (file-exists-p file) file)))

;;;; Declarations

(defun romacs-lint-own--loads (form)
  "The libraries top-level FORM has loaded when the file runs, by name.
Not one that may be missing, nor one only a compiler loads."
  (pcase form
    (`(,(or 'progn 'eval-and-compile) . ,(and body (pred proper-list-p)))
     (mapcan #'romacs-lint-own--loads body))
    ((or `(require (quote ,feature)) `(require (quote ,feature) ,_) `(require (quote ,feature) ,_ nil))
     (list (symbol-name feature)))))

(defun romacs-lint-own--declaration (form loaded)
  "What is wrong with FORM when it declares a function of a LOADED library."
  (pcase form
    (`(declare-function ,function ,(and file (pred stringp)) . ,_)
     (let ((library (file-name-base file)))
       (and (not (string-suffix-p ".rs" file)) (member library loaded)
            (format "`declare-function' of `%s' says nothing: the file requires `%s' as it loads; fix: drop the declaration"
                    function library))))))

;;;; The environment

(defun romacs-lint-own--environment (form)
  "What is wrong with FORM when it reads an XDG base directory itself.
The first files of the bootstrap have only `getenv-internal', and no xdg.el.
XDG_RUNTIME_DIR is left out: a native peer that reads it must find the same
sockets, and several take any value."
  (pcase form
    (`(getenv ,(and name (pred stringp)
                    (rx bos "XDG_" (or (seq (or "CONFIG" "CACHE" "DATA" "STATE") "_HOME")
                                       (seq (or "CONFIG" "DATA") "_DIRS"))
                        eos))
              . ,_)
     (format "reads $%s itself, and an empty or relative value counts as unset; fix: require `xdg' and call `%s'"
             name (string-replace "_" "-" (downcase name))))))

(defun romacs-lint-own--git (call)
  "Literal Git launch arguments in CALL, including an explicit apply."
  (pcase call
    (`(,(or 'apply 'funcall) (,(or 'function 'quote) ,fn) . ,args)
     (and (memq fn '(call-process process-lines process-file)) (equal (car args) "git") args))
    (`(,(or 'call-process 'process-lines 'process-file) "git" . ,args) args)))

;;;; Predicates

(defun romacs-lint-own--predicate (form)
  "The name of the predicate top-level FORM defines, or nil."
  (pcase form
    (`(,(or 'defun 'cl-defun 'defsubst 'cl-defsubst 'cl-defmethod 'define-inline) ,(and name (pred symbolp)) . ,_)
     (and (string-suffix-p "-p" (symbol-name name)) name))))

(defun romacs-lint-own--parameters (form)
  "The names the definition FORM gives its arguments."
  (cl-loop for argument in (cl-find-if #'listp (cddr form))
           for name = (or (car-safe argument) argument)
           unless (memq name '(&optional &rest &key &aux)) collect name))

(defun romacs-lint-own--state (form)
  "The variables predicate FORM writes that outlive its call, each once.
Those are the special ones, and an argument whose value it changes.  One it
assigns anywhere may hold a value of its own by then, and is left out."
  (let ((parameters (romacs-lint-own--parameters form)) writes)
    (romacs-lint-writes-each
     (cddr form) (lambda (name _call changed) (cl-pushnew (cons name changed) writes :test #'equal)))
    (delete-dups
     (cl-loop for (name . changed) in (reverse writes)
              when (if (memq name parameters)
                       (and changed (not (member (list name) writes)))
                     (special-variable-p name))
              collect name))))

(defun romacs-lint-own--memos (predicate text)
  "The variables the comment above PREDICATE in TEXT declares to be its memos."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (when (re-search-forward (rx-to-string `(seq bol "(" (+ (any alpha "-")) (+ blank) ,(symbol-name predicate) symbol-end)) nil t)
      (let ((end (match-beginning 0)))
        (goto-char end)
        (while (and (zerop (forward-line -1)) (looking-at-p ";")))
        (cl-loop while (re-search-forward (rx "SMELL(impure-predicate): " (group (+ (not (any space ",.:;"))))) end t)
                 collect (intern (match-string 1)))))))

(defun romacs-lint-own--impure (form text)
  "What is wrong with top-level FORM of TEXT when it is a predicate that writes."
  (when-let* ((predicate (romacs-lint-own--predicate form))
              (written (romacs-lint-own--state form)))
    (cl-loop for name in (cl-set-difference written (romacs-lint-own--memos predicate text))
             collect (format "in %s: a predicate writes `%s'; fix: return the answer and let the caller write, or rename it for what it does; for a memo use `with-memoization', or put `SMELL(impure-predicate): %s, REASON' in the comment above it"
                             predicate name name))))

;;;; Agent drivers

(defconst romacs-lint-own--harness-names '(claude codex agy))

(defun romacs-lint-own--harness-test (form &optional pattern depth)
  "Look for a harness comparison in FORM, or a literal name in a PATTERN.
DEPTH is the number of enclosing backquotes still quoting FORM."
  (let ((depth (or depth 0)))
    (cond
     ((atom form) (and pattern (> depth 0) (memq form romacs-lint-own--harness-names)))
     ((eq (car form) '\`) (romacs-lint-own--harness-test (cadr form) pattern (1+ depth)))
     ((and (> depth 0) (memq (car form) '(\, \,@)))
      (romacs-lint-own--harness-test (cadr form) pattern (1- depth)))
     ;; In a backquoted pair even the tail can be literal or unquoted.
     ((> depth 0)
      (or (romacs-lint-own--harness-test (car form) pattern depth)
          (romacs-lint-own--harness-test (cdr form) pattern depth)))
     ((eq (car form) 'quote)
      (and pattern (cl-intersection (romacs-lint-loops-symbols (cadr form)) romacs-lint-own--harness-names)))
     (t (or (and (not pattern) (symbolp (car form)) (proper-list-p form)
                 (romacs-lint-own--harness-call form))
            (cl-loop while (consp form)
                     thereis (romacs-lint-own--harness-test (pop form) pattern)))))))

(defun romacs-lint-own--harness-call (call)
  "Whether CALL selects behavior by a literal harness symbol."
  (pcase (car call)
    ((or 'eq 'eql 'equal 'memq 'memql 'member 'cl-member)
     (romacs-lint-own--harness-test (cdr call) t))
    ((or 'pcase 'pcase-exhaustive 'cl-case 'cl-ecase)
     (cl-loop for clause in (cddr call) for pattern = (car-safe clause)
              thereis (romacs-lint-own--harness-test
                       (if (memq (car call) '(cl-case cl-ecase)) (list 'quote pattern) pattern) t)))))

;;;; Function stubs

(defun romacs-lint-own--stub-name (target)
  "Literal Romacs function named by TARGET.  Computed names are unknown."
  (pcase target
    (`(,(or 'quote 'function) ,(and name (pred symbolp)))
     (and (string-prefix-p "romacs-" (symbol-name name)) name))))

(defun romacs-lint-own--stub-targets (call test)
  "Literal function cells CALL replaces, excluding commands a TEST creates."
  (pcase call
    (`(,(or 'cl-letf 'cl-letf*) ,(and bindings (pred proper-list-p)) . ,_)
     (cl-loop for binding in bindings
              for name = (pcase binding
                           (`((symbol-function ,target) ,_) (romacs-lint-own--stub-name target)))
              when (and name (not (and test (eq (car-safe (cadr binding)) 'lambda)
                                       (string-prefix-p "romacs-test-" (symbol-name name)))))
              collect name))
    (`(,(or 'advice-add 'fset 'defalias) ,target ,_ . ,_)
     (when-let* ((name (romacs-lint-own--stub-name target))) (list name)))))

(defun romacs-lint-own--functions (forms test)
  "Function definitions in flattened FORMS, including generated accessors.
In a TEST file, an alias may itself be the replacement under review."
  (cl-loop for (_ . form) in forms
           append (pcase (car-safe form)
                    ('cl-defstruct (mapcar #'car (romacs-lint-modules-generated form)))
                    ('defalias (unless test (romacs-lint-modules--defined form)))
                    ((or 'defun 'defsubst 'defmacro 'cl-defun 'cl-defsubst 'cl-defmacro
                         'cl-defgeneric 'cl-defmethod 'define-inline 'define-derived-mode
                         'define-minor-mode 'define-globalized-minor-mode)
                     (list (cadr form))))))

(defun romacs-lint-own--patterns (name)
  "Text that can define NAME, including a struct whose accessors it generates."
  (let ((text (symbol-name name)))
    (cons text
          (cl-loop for at = (string-search "-" text 7) then (string-search "-" text (1+ at))
                   while at
                   for prefix = (substring text 0 at)
                   append (list (concat "(cl-defstruct (" prefix " ")
                                (concat "(cl-defstruct " prefix))))))

(defun romacs-lint-own--sources (names root)
  "Files under ROOT mentioning any of NAMES, including untracked sources."
  (with-temp-buffer
    (let* ((process-environment (append vc-git-redirecting-variables process-environment))
           (patterns (delete-dups (mapcan #'romacs-lint-own--patterns names)))
           (status (apply #'call-process "git" nil t nil "-C" root "grep" "--no-index" "--exclude-standard"
                          "--threads=2" "-l" "-z" "-F"
                          (append (cl-loop for pattern in patterns append (list "-e" pattern))
                                  '("--" "*.el" "*.rs")))))
      (unless (memq status '(0 1)) (error "Cannot check stub definitions: git grep exited %s" status))
      (split-string (buffer-string) "\0" t))))

(defun romacs-lint-own--primitives (file)
  "Names registered in Rust FILE by defsubr or the legacy registry."
  (with-temp-buffer
    (insert-file-contents file)
    (cl-loop while (re-search-forward
                    (rx (or (seq symbol-start "name") (seq bol (* blank) (+ alnum)))
                        (* blank) "=" (* blank) "\"" (group "romacs-" (+ (not "\""))) "\"" (* blank) ","
                        (* blank) (or "gnu" "("))
                    nil t)
             collect (intern-soft (match-string 1)))))

(defun romacs-lint-own--missing (names root)
  "Which NAMES no Lisp or Rust source under ROOT defines.
Search once for the file's unresolved targets.  A mention alone is no
definition, in particular the stub itself."
  (when names
    (let ((paths (romacs-lint-own--sources names root)))
      (while (and names paths)
        (let* ((path (pop paths))
               (file (expand-file-name path root))
               (defined (if (string-suffix-p ".rs" path)
                            (romacs-lint-own--primitives file)
                          (romacs-lint-own--functions
                           (romacs-lint-modules-flatten (romacs-lint-modules--file-forms file))
                           (string-prefix-p "test/" path)))))
          (setq names (cl-set-difference names defined))))
      names)))

(defun romacs-lint-own--stub-sites (forms lines file)
  "Unresolved (LINE . NAME) stubs in flattened FORMS of FILE with LINES.
Tests also install their own functions under their private prefix and
temporary commands under romacs-test-.  Only trust a loaded binding for
cl-letf: an fset, defalias or advice-add can itself have installed one."
  (let* ((test (string-match-p "/test/" file))
         (private (concat (file-name-base file) "--"))
         (local (romacs-lint-own--functions forms test)) sites)
    (pcase-dolist (`(,line . ,form) forms)
      (unless (or (and (not test) (memq (car-safe form) '(defalias fset)))
                  (string-match-p (rx "SMELL(phantom-stub):" (* blank) (not space))
                                  (romacs-lint-modules-comment line lines)))
        (romacs-lint-modules-each-call
         form (lambda (call)
                (when (memq (car call) '(defun cl-defun)) (push (cadr call) local))
                (dolist (name (romacs-lint-own--stub-targets call test))
                  (unless (or (and test (string-suffix-p "-tests--" private)
                                   (string-prefix-p private (symbol-name name)))
                              (and (memq (car call) '(cl-letf cl-letf*)) (fboundp name)
                                   (not (autoloadp (symbol-function name)))))
                    (push (cons line name) sites)))))))
    (cl-remove-if (lambda (site) (memq (cdr site) local)) (nreverse sites))))

(defun romacs-lint-own-stubs (forms text root file)
  "Warn about stubs of absent functions in FILE's flat FORMS under ROOT.
TEXT holds exceptions above the enclosing top-level form."
  (when (and root (string-match-p (rx "(" (* space) (or "cl-letf" "advice-add" "fset" "defalias")) text))
    (let* ((sites (romacs-lint-own--stub-sites forms (vconcat (split-string text "\n")) file))
           (missing (romacs-lint-own--missing (delete-dups (mapcar #'cdr sites)) root)))
      (cl-loop for (line . name) in sites when (memq name missing)
               collect (list line 'warning
                             (format "[phantom-stub] no function definition for `%s'; fix: remove the stub or target the function actually called, or explain above the form with SMELL(phantom-stub): REASON" name))))))

;;;; One file

(defun romacs-lint-own--guards (guards root)
  "Hints for those GUARDS of a primitive all hosts of ROOT have.
Each is (LINE WHERE FORM), WHERE naming the definition it is in."
  (let ((lasting (and guards (romacs-lint-guard-lasting
                              (delete-dups (mapcar (lambda (guard) (romacs-lint-guard-tested (nth 2 guard))) guards)) root))))
    (cl-loop for (line where form) in guards
             when (memq (romacs-lint-guard-tested form) lasting)
             collect (list line 'hint
                           (format "%s`%S' is always true: every host that may run this tree has the primitive; fix: drop the test and the code it rules out"
                                   where form)))))

(defun romacs-lint-own-findings (forms text root &optional file)
  "What FORMS, those of TEXT as (LINE . FORM), do that Romacs's own Lisp may not.
FILE belongs to the tree at ROOT.  Each finding is (LINE LEVEL WHAT)."
  (let* ((path (and file (romacs-lint-modules--relative file root)))
         (agent (and path (string-prefix-p "lisp/agents/" path)
                     (not (string-match-p (rx bos "lisp/agents/drivers/romacs-agent-"
                                              (or "claude" "codex" "agy") (any ".-")) path))))
         (loaded (mapcan (lambda (entry) (romacs-lint-own--loads (cdr entry))) forms))
         findings guards lines)
    (pcase-dolist (`(,line . ,form) (romacs-lint-modules-flatten forms))
      (let (git directory environment
            (where (romacs-lint-modules--naming "in %s: " (romacs-lint-modules--form-name form))))
        (romacs-lint-modules-each-call
         form (lambda (call)
                ;; Hint only for an explicit directory, and defer to a
                ;; definition that handles its own process environment.
                (pcase (car call)
                  ('default-directory (setq directory t))
                  ((or 'process-environment 'with-environment-variables 'setenv) (setq environment t)))
                (when-let* ((args (romacs-lint-own--git call)))
                  (setq git t directory (or directory (member "-C" args))))
                (when (romacs-lint-guard-tested call) (push (list line where call) guards))
                (when-let* ((what (or (romacs-lint-own--declaration call loaded) (romacs-lint-own--environment call))))
                  (push (list line 'warning (concat where what)) findings))))
        (when (and agent (romacs-lint-own--harness-test form))
          (unless lines (setq lines (vconcat (split-string text "\n"))))
          (unless (string-match-p (rx "SMELL(harness-name):" (* blank) (not space))
                                  (romacs-lint-modules-comment line lines))
            (push (list line 'warning
                        (concat where "tests a harness name; fix: ask the driver for the fact or explain the data use above the form with SMELL(harness-name): REASON"))
                  findings)))
        (when (and git directory (not environment))
          (push (list line 'hint
                      (concat where "a Git hook can redirect this command to another repository; fix: require `vc-git-environment' and prepend `vc-git-redirecting-variables' to `process-environment'"))
                findings)))
      (dolist (what (romacs-lint-own--impure form text)) (push (list line 'warning what) findings)))
    (append (nreverse findings) (romacs-lint-own--guards (nreverse guards) root))))

(provide 'romacs-lint-own)
;;; romacs-lint-own.el ends here
