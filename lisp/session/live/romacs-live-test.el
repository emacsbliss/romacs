;;; romacs-live-test.el --- Run the suites of live-loaded Lisp  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; `romacs-live-test' runs ERT suites from a Romacs source tree with its own
;; runner (`tools/test ert'): each suite file in a fresh process with a
;; private HOME, files in parallel, from a prepared batch world.  Nothing
;; runs in this session.  Modern trees run in a single `--json' invocation
;; and render structured cards into *romacs-live-tests*; older trees keep
;; the serial per-module adapter.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'warm-restart-paths)
(require 'romacs-desktop-view)
(require 'romacs-ui-card)

(defvar romacs-live-ledger)
(defvar romacs-live-last-source)
(declare-function romacs-mcp-defer "romacs-mcp-peer" (poll &optional deadline cleanup))
(declare-function romacs-mcp-check-instance "romacs-mcp-peer" (arguments))

(defcustom romacs-live-test-jobs nil
  "How many suite files `romacs-live-test' runs at once, or nil for default."
  :type '(choice (const :tag "Runner default" nil) natnum) :group 'romacs-live)

(defface romacs-live-test-pass '((t :inherit romacs-ui-success)) "Face for passing suite status.")
(defface romacs-live-test-fail '((t :inherit (bold romacs-ui-error))) "Face for failing suite or test status.")
(defface romacs-live-test-dim '((t :inherit romacs-ui-card-note)) "Face for suite timings, counts and notes.")

(defconst romacs-live-test--file-column 11 "Column where suite file paths start after the verdict.")
(defconst romacs-live-test--module-regexp "\\`[[:alnum:]_][[:alnum:]_.+-]*\\'" "Valid ERT module name.")
(defconst romacs-live-test--envelope-budget 98304 "Max UTF-8 bytes for MCP JSON payload (under 131,072 wire limit).")
(defconst romacs-live-test--file-statuses '("pass" "fail" "skip" "empty" "timeout" "incomplete")
  "Valid per-file status names emitted by the modern JSON runner.")

(defvar romacs-live-test--run nil "The run in progress, a plist, or nil.")
(defvar romacs-live-test-last nil
  "The last run's result plist (legacy and modern JSON fields).")

(defun romacs-live-test--obj (&rest pairs)
  "Return an `equal' hash table populated from alternating key-value PAIRS."
  (let ((table (make-hash-table :test #'equal)))
    (while pairs (puthash (pop pairs) (pop pairs) table))
    table))

(defun romacs-live-test--runner (tree)
  "The ERT command prefix for TREE.  Older trees have tools/test without ert."
  (or (when (and (stringp tree) (not (string-empty-p tree)))
        (let ((legacy (expand-file-name "tools/test-ert" tree))
              (tool (expand-file-name "tools/test" tree)))
          (cond ((file-readable-p legacy) (list "python3" "-B" legacy))
                ((file-readable-p tool) (list "python3" "-B" tool "ert")))))
      (user-error "Not a Romacs source tree with its runner: %s" tree)))

(defun romacs-live-test--modern-p (tree)
  "Non-nil when TREE's runner supports `--json' and `--allow-missing-modules'."
  (let ((runner (expand-file-name "tools/lib/ert_runner.py" tree)))
    (and (not (file-readable-p (expand-file-name "tools/test-ert" tree)))
         (file-readable-p (expand-file-name "tools/test" tree))
         (file-readable-p runner)
         (with-temp-buffer
           (insert-file-contents runner)
           (and (re-search-forward "['\"]--json['\"]" nil t)
                (progn (goto-char (point-min)) (re-search-forward "['\"]--allow-missing-modules['\"]" nil t))
                t)))))

(defun romacs-live-test-modules ()
  "The libraries the ledger holds live: what their suites test."
  (delete-dups
   (cl-loop for entry in (plist-get (bound-and-true-p romacs-live-ledger) :entries)
            for path = (plist-get entry :path)
            when (string-prefix-p "lisp/" path)
            collect (file-name-base path))))

;;; Validation, selection and commands

(defun romacs-live-test--bool (value label)
  "Return t for true, nil for nil/`:false', else signal `user-error' for LABEL."
  (unless (memq value '(nil t :false)) (user-error "%s must be a boolean: %S" label value))
  (eq value t))

(defun romacs-live-test--check-modules (modules)
  "Validate non-empty list MODULES of library names."
  (unless modules (user-error "No library to test: update from a source first, or name one"))
  (unless (cl-every (lambda (m) (and (stringp m) (string-match-p romacs-live-test--module-regexp m))) modules)
    (user-error "Library names are strings like romacs-live: %S" modules))
  modules)

(defun romacs-live-test--local-path (path tree label)
  "Validate non-empty local PATH for LABEL and resolve it against TREE."
  (unless (and (stringp path) (not (string-empty-p path)) (not (file-remote-p path)))
    (user-error "%s must be a non-empty local path: %S" label path))
  (let ((resolved (expand-file-name path tree)))
    (when (file-remote-p resolved) (user-error "%s must be a local path: %S" label path))
    resolved))

(defun romacs-live-test--parse-selection (arguments tree)
  "Extract and validate the single selection mode from ARGUMENTS against TREE."
  (cl-flet ((items (key)
              (let ((val (gethash key arguments)))
                (unless (or (vectorp val) (listp val)) (user-error "%s must be an array: %S" key val))
                (or (append val nil) (user-error "%s must not be empty" key)))))
    (let* ((has-mod (not (eq (gethash "modules" arguments :absent) :absent)))
           (has-rel (not (eq (gethash "related" arguments :absent) :absent)))
           (has-fil (not (eq (gethash "files" arguments :absent) :absent)))
           (changed (romacs-live-test--bool (gethash "changed" arguments) "changed"))
           (mods (when has-mod (romacs-live-test--check-modules (items "modules"))))
           (rels (when has-rel (mapcar (lambda (p) (romacs-live-test--local-path p tree "related")) (items "related"))))
           (fils (when has-fil (mapcar (lambda (p) (romacs-live-test--local-path p tree "files")) (items "files")))))
      (when (> (+ (if has-mod 1 0) (if changed 1 0) (if has-rel 1 0) (if has-fil 1 0)) 1)
        (user-error "Choose at most one selection among modules, changed, related, and files"))
      (cond (changed '(:kind changed))
            (has-rel (list :kind 'related :related rels))
            (has-fil (list :kind 'files :files fils))
            (has-mod (list :kind 'modules :modules mods))
            (t (list :kind 'modules :modules (romacs-live-test--check-modules (romacs-live-test-modules))))))))

(defun romacs-live-test--parse-mcp-spec (arguments tree)
  "Validate MCP ARGUMENTS against TREE and return a normalized run spec plist."
  (cl-flet ((opt-str (key)
              (let ((v (gethash key arguments :absent)))
                (unless (eq v :absent)
                  (unless (and (stringp v) (not (string-empty-p v))) (user-error "%s must be a non-empty string: %S" key v))
                  v)))
            (req-jobs (v)
              (unless (and (integerp v) (>= v 1)) (user-error "jobs must be a positive integer: %S" v))
              v))
    (let* ((spec (romacs-live-test--parse-selection arguments tree))
           (kind (plist-get spec :kind))
           (base (opt-str "base"))
           (transitive (romacs-live-test--bool (gethash "transitive" arguments) "transitive"))
           (selector (opt-str "selector"))
           (fail-fast (romacs-live-test--bool (gethash "failFast" arguments) "failFast"))
           (raw-jobs (gethash "jobs" arguments :absent))
           (jobs (if (eq raw-jobs :absent) (and romacs-live-test-jobs (req-jobs romacs-live-test-jobs)) (req-jobs raw-jobs)))
           (raw-bin (gethash "binary" arguments :absent))
           (binary (unless (eq raw-bin :absent) (romacs-live-test--local-path raw-bin tree "binary"))))
      (when (and base (not (eq kind 'changed))) (user-error "base requires changed=true"))
      (when (and transitive (not (memq kind '(changed related)))) (user-error "transitive requires changed or related"))
      (append spec (list :base base :transitive transitive :selector selector :fail-fast fail-fast :jobs jobs :binary binary)))))

(defun romacs-live-test--env (tree changed)
  "Runner `process-environment' for TREE; scrub Git overrides when CHANGED."
  (let ((scrub (if changed
                   "\\`\\(?:ROMACS_RUNTIME_ROOT\\|ROMACS_LISP_DIR\\|MODULE\\|TEST_FILES\\|SELECTOR\\|GIT_DIR\\|GIT_WORK_TREE\\|GIT_INDEX_FILE\\)="
                 "\\`\\(?:ROMACS_RUNTIME_ROOT\\|ROMACS_LISP_DIR\\|MODULE\\|TEST_FILES\\|SELECTOR\\)=")))
    (append (list (concat "ROMACS_RUNTIME_ROOT=" (directory-file-name tree))
                  (concat "ROMACS_LISP_DIR=" (expand-file-name "lisp" tree)))
            (cl-remove-if (lambda (e) (string-match-p scrub e)) process-environment))))

(defun romacs-live-test--modern-command (tree spec logs)
  "Build the single-invocation modern `--json' command for TREE, SPEC and LOGS."
  (let ((binary (or (plist-get spec :binary) (expand-file-name invocation-name invocation-directory)))
        (jobs (plist-get spec :jobs)) (selector (plist-get spec :selector))
        (base (plist-get spec :base)) (transitive (plist-get spec :transitive)))
    (append (romacs-live-test--runner tree)
            (list "--binary" binary "--json" "--logs" logs)
            (when jobs (list "--jobs" (number-to-string jobs)))
            (when (plist-get spec :fail-fast) '("--fail-fast"))
            (when selector (list "--selector" selector))
            (pcase (plist-get spec :kind)
              ('modules (append (cl-loop for m in (plist-get spec :modules) append (list "--module" m)) '("--allow-missing-modules")))
              ('changed (append '("--changed") (when base (list "--base" base)) (when transitive '("--transitive"))))
              ('related (append (cl-loop for p in (plist-get spec :related) append (list "--related" p)) (when transitive '("--transitive"))))
              ('files (cl-loop for p in (plist-get spec :files) append (list "--file" p)))))))

;;; Legacy line parsing and card styling

(defun romacs-live-test--failure (line)
  "The test the runner's LINE says failed, or nil."
  (and (string-match "\\` +FAILED +\\(?:[0-9]+/[0-9]+ +\\)?\\([^ ]+\\)" line) (match-string 1 line)))

(defun romacs-live-test--parse (line result)
  "RESULT, the run's plist, with the runner's LINE taken in."
  (cond ((string-match "\\`\\(PASS\\|FAIL\\|INCOMPLETE\\|TIMEOUT\\) +\\([^ ]+\\) +\\(.*\\)\\'" line)
         (plist-put result :files
                    (append (plist-get result :files)
                            (list (list :file (match-string 2 line) :tests (match-string 3 line)
                                        :status (pcase (match-string 1 line) ("PASS" 'pass) ("FAIL" 'fail) (_ 'incomplete)))))))
        ((romacs-live-test--failure line)
         (plist-put result :failed (delete-dups (append (plist-get result :failed) (list (romacs-live-test--failure line))))))
        (t result)))

(defun romacs-live-test--dim (regexp line)
  "Make what REGEXP matches in LINE dim, and return LINE."
  (when (string-match regexp line)
    (put-text-property (match-beginning 0) (match-end 0) 'face 'romacs-live-test-dim line))
  line)

(defun romacs-live-test--styled (line)
  "Style runner LINE for a card: verdict face, dim skipped/time, failure cross."
  (cond ((string-match "\\` +FAILED +\\(?:[0-9]+/[0-9]+ +\\)?\\(.*\\)" line)
         (concat (make-string romacs-live-test--file-column ?\s)
                 (propertize "✗ " 'face 'romacs-live-test-fail)
                 (romacs-live-test--dim " ([0-9][0-9.]* sec)" (match-string 1 line))))
        ((string-match "\\`\\(?:\\(PASS\\)\\|\\(SKIP\\|EMPTY\\)\\|FAIL\\|INCOMPLETE\\|TIMEOUT\\)\\_>" line)
         (let* ((face (cond ((match-beginning 1) 'romacs-live-test-pass)
                            ((match-beginning 2) 'romacs-live-test-dim) (t 'romacs-live-test-fail)))
                (word (propertize (match-string 0 line) 'face face))
                (rest (romacs-live-test--dim " [0-9][0-9.]*s\\'" (substring line (match-end 0)))))
           (concat word (replace-regexp-in-string
                         " skipped=[0-9]+\\_>"
                         (lambda (count) (propertize (format "  %s skipped " (substring count 9)) 'face 'romacs-live-test-dim))
                         rest))))
        (t (propertize line 'face 'romacs-live-test-dim))))

(defun romacs-live-test--append (text &optional apart)
  "Put TEXT at the end of *romacs-live-tests*, APART after a blank line."
  (when-let* ((buffer (get-buffer "*romacs-live-tests*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (save-excursion (goto-char (point-max)) (when apart (insert "\n")) (prog1 (point) (insert text)))))))

(defun romacs-live-test--head (module &optional meta verdict)
  "The head of MODULE's card, with META and VERDICT (STATE TONE)."
  (romacs-ui-card nil :id (list 'romacs-live-test module)
                  :head (romacs-ui-card-head module :state (car verdict) :state-tone (cadr verdict) :meta meta)))

(defun romacs-live-test--card-line (id text)
  "Append styled TEXT line to card ID."
  (romacs-live-test--append (romacs-ui-card text :id (list 'romacs-live-test id))))

(defun romacs-live-test--start-card (run module)
  "Start MODULE's card, RUN's next one, whose head alone is written anew."
  (let ((start (romacs-live-test--append (romacs-live-test--head module) 'apart)))
    (setf (plist-get run :meta) nil (plist-get run :failed) nil
          (plist-get run :head) (and start (set-marker (make-marker) start (get-buffer "*romacs-live-tests*"))))))

(defun romacs-live-test--show-head (run module &optional verdict)
  "Rewrite the head of MODULE's card in RUN with VERDICT."
  (when-let* ((head (plist-get run :head)) (buffer (marker-buffer head)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (save-excursion (goto-char head) (delete-region (point) (pos-bol 2))
                        (insert (romacs-live-test--head module (plist-get run :meta) verdict)))))))

(defun romacs-live-test--take (run module line)
  "Take runner LINE into RUN and show it on MODULE's card."
  (let ((case-fold-search nil))
    (setf (plist-get run :result) (romacs-live-test--parse line (plist-get run :result)))
    (if (string-match "\\`ERT module=\\S-+ files=\\([0-9]+\\) \\(?:.* \\)?jobs=\\([0-9]+\\)\\_>" line)
        (let ((nf (match-string 1 line)) (nj (match-string 2 line)))
          (setf (plist-get run :meta) (format "%s file%s, %s job%s" nf (if (equal nf "1") "" "s") nj (if (equal nj "1") "" "s")))
          (romacs-live-test--show-head run module))
      (unless (or (string-match-p "\\`[0-9]+ unexpected results?:\\'" line)
                  (and (string-match-p "\\` +FAILED +[^ ]+\\'" line)
                       (member (romacs-live-test--failure line) (plist-get run :failed))))
        (when-let* ((test (romacs-live-test--failure line))) (push test (plist-get run :failed)))
        (romacs-live-test--card-line module (romacs-live-test--styled (string-replace " skipped=0 " " " line)))))))

;;; Authoritative modern JSON parsing

(defun romacs-live-test--jstr (tbl key)
  "Return string for KEY in TBL, nil for absent/`:null', or `:invalid'."
  (let ((v (gethash key tbl :absent)))
    (cond ((or (eq v :absent) (eq v :null)) nil) ((stringp v) v) (t :invalid))))

(defun romacs-live-test--parse-counts (tbl)
  "Validate and extract runner counts hash table TBL as a plist, or nil."
  (when (hash-table-p tbl)
    (let ((out nil) (ok t))
      (dolist (p '(("selected" . :selected) ("started" . :started) ("completed" . :completed)
                   ("passed" . :passed) ("failed" . :failed) ("skipped" . :skipped)
                   ("failing_files" . :failing-files) ("timeouts" . :timeouts) ("incomplete" . :incomplete)))
        (let ((v (gethash (car p) tbl :absent)))
          (if (integerp v) (setq out (plist-put out (cdr p) v)) (setq ok nil))))
      (and ok out))))

(defun romacs-live-test--valid-rows-p (data)
  "Validate `files', `failures', `unstarted_files' and `module_files' in DATA."
  (and (vectorp (gethash "files" data)) (vectorp (gethash "failures" data))
       (vectorp (gethash "unstarted_files" data))
       (cl-every #'stringp (append (gethash "unstarted_files" data) nil))
       (cl-every (lambda (r)
                   (and (hash-table-p r) (stringp (gethash "file" r))
                        (member (gethash "status" r) romacs-live-test--file-statuses)
                        (let ((c (gethash "counts" r)))
                          (and (hash-table-p c) (integerp (gethash "selected" c))
                               (integerp (gethash "passed" c)) (integerp (gethash "skipped" c))))
                        (numberp (gethash "elapsed" r 0))
                        (not (eq (romacs-live-test--jstr r "reason") :invalid))
                        (not (eq (romacs-live-test--jstr r "log") :invalid))))
                 (append (gethash "files" data) nil))
       (cl-every (lambda (r)
                   (and (hash-table-p r) (stringp (gethash "file" r)) (stringp (gethash "test" r))
                        (stringp (gethash "outcome" r)) (memq (gethash "truncated" r :false) '(t :false))
                        (cl-every (lambda (k) (not (eq (romacs-live-test--jstr r k) :invalid)))
                                  '("reason" "condition" "backtrace" "log"))))
                 (append (gethash "failures" data) nil))
       (let ((mf (gethash "module_files" data)))
         (and (hash-table-p mf)
              (catch 'bad
                (maphash (lambda (k v)
                           (unless (and (stringp k) (vectorp v) (cl-every #'stringp (append v nil))) (throw 'bad nil)))
                         mf)
                t)))))

(defun romacs-live-test--pass-consistent-p (data counts)
  "Non-nil when a passing JSON payload DATA with COUNTS is consistent."
  (let ((files (gethash "files" data))
        (sel (gethash "selected_files" data))
        (done (gethash "completed_files" data)))
    (and (> (length files) 0) (> sel 0) (eql sel done) (eql sel (length files))
         (eql (length (gethash "unstarted_files" data)) 0)
         (eq (gethash "partial" data) :false) (eql (length (gethash "failures" data)) 0)
         (eql (plist-get counts :failing-files) 0) (eql (plist-get counts :timeouts) 0)
         (eql (plist-get counts :incomplete) 0) (> (plist-get counts :selected) (plist-get counts :skipped))
         (cl-every (lambda (r) (member (gethash "status" r) '("pass" "skip" "empty"))) (append files nil)))))

(defun romacs-live-test--parse-json (stdout proc-exit)
  "Parse and cross-check runner STDOUT JSON against PROC-EXIT."
  (if (string-blank-p stdout)
      (cons :error (format "runner exited %d with no JSON output" proc-exit))
    (condition-case err
        (let* ((data (json-parse-string stdout :object-type 'hash-table :array-type 'array
                                        :null-object :null :false-object :false))
               (expected (pcase proc-exit (0 "passed") (1 "failed") (2 "incomplete") (_ "interrupted")))
               (counts (and (hash-table-p data) (romacs-live-test--parse-counts (gethash "counts" data)))))
          (cond ((not (hash-table-p data)) (cons :error "runner JSON output is not an object"))
                ((not (eql (gethash "exit" data :absent) proc-exit))
                 (cons :error (format "runner JSON exit %S contradicts process exit %d" (gethash "exit" data) proc-exit)))
                ((not (equal (gethash "verdict" data) expected))
                 (cons :error (format "runner JSON verdict %S contradicts exit %d" (gethash "verdict" data) proc-exit)))
                ((not (and counts (integerp (gethash "selected_files" data)) (integerp (gethash "completed_files" data))
                           (numberp (gethash "elapsed" data)) (memq (gethash "partial" data) '(t :false))
                           (not (eq (romacs-live-test--jstr data "reason") :invalid))
                           (romacs-live-test--valid-rows-p data)))
                 (cons :error "runner JSON output is missing or has invalid required fields"))
                ((and (eql proc-exit 0) (not (romacs-live-test--pass-consistent-p data counts)))
                 (cons :error "runner JSON pass verdict contradicts reported files or counts"))
                (t (cons :ok data))))
      (error (cons :error (format "malformed runner JSON: %s" (error-message-string err)))))))

(defun romacs-live-test--modern-files (raw-files)
  "Convert runner JSON RAW-FILES vector into internal file plists."
  (mapcar (lambda (row)
            (let* ((c (gethash "counts" row)) (p (gethash "passed" c))
                   (s (gethash "selected" c)) (k (gethash "skipped" c)) (el (gethash "elapsed" row 0.0)))
              (list :file (gethash "file" row) :status (intern (gethash "status" row))
                    :tests (format "%d/%d skipped=%d %.1fs" p s k el)
                    :counts (list :selected s :passed p :skipped k) :elapsed el
                    :reason (romacs-live-test--jstr row "reason") :log (romacs-live-test--jstr row "log"))))
          (append raw-files nil)))

(defun romacs-live-test--modern-failures (raw-failures files)
  "Convert runner JSON RAW-FAILURES into internal failure plists with logs."
  (let ((logs (make-hash-table :test #'equal)))
    (dolist (f files) (when-let* ((log (plist-get f :log))) (puthash (plist-get f :file) log logs)))
    (mapcar (lambda (row)
              (let ((file (gethash "file" row)))
                (list :file file :test (gethash "test" row) :outcome (gethash "outcome" row)
                      :reason (or (romacs-live-test--jstr row "reason") "")
                      :condition (romacs-live-test--jstr row "condition")
                      :backtrace (romacs-live-test--jstr row "backtrace")
                      :truncated (eq (gethash "truncated" row :false) t)
                      :log (or (romacs-live-test--jstr row "log") (gethash file logs)))))
            (append raw-failures nil))))

(defun romacs-live-test--broken-modern (run why stderr proc-exit)
  "Construct a broken modern result plist for RUN with WHY, STDERR and PROC-EXIT."
  (let ((note (if (and stderr (not (string-empty-p stderr))) (format "%s (%s)" why (car (split-string stderr "\n"))) why))
        (exit (if (and (integerp proc-exit) (/= proc-exit 0)) proc-exit 2))
        (elapsed (- (float-time) (plist-get run :start))))
    (list :mode 'modern :tree (plist-get run :tree) :spec (plist-get run :spec) :modules (plist-get run :modules)
          :logs (plist-get run :logs) :seconds (round elapsed) :elapsed-ms (round (* 1000 elapsed))
          :exit exit :verdict "incomplete" :passed nil :broken t :no-suites nil :reason note :partial nil
          :counts nil :files nil :failed nil :failures nil :unstarted-files nil
          :module-files (make-hash-table :test #'equal) :truncated nil)))

(defun romacs-live-test--modern-result (run stdout stderr proc-exit)
  "Build RUN's modern result plist from STDOUT, STDERR and PROC-EXIT."
  (let ((parsed (romacs-live-test--parse-json stdout proc-exit)))
    (if (eq (car parsed) :error)
        (romacs-live-test--broken-modern run (cdr parsed) stderr proc-exit)
      (let* ((data (cdr parsed)) (spec (plist-get run :spec)) (mods (plist-get spec :modules))
             (mf (gethash "module_files" data))
             (files (romacs-live-test--modern-files (gethash "files" data)))
             (failures (romacs-live-test--modern-failures (gethash "failures" data) files))
             (verdict (gethash "verdict" data)) (elapsed (gethash "elapsed" data))
             (no-suites (and (eq (plist-get spec :kind) 'modules) mods (eql proc-exit 2)
                             (equal verdict "incomplete") (eql (gethash "selected_files" data) 0) (null files)
                             (cl-every (lambda (m) (let ((v (gethash m mf :absent))) (and (vectorp v) (eql (length v) 0)))) mods))))
        (list :mode 'modern :tree (plist-get run :tree) :spec spec :modules mods :logs (plist-get run :logs)
              :seconds (round elapsed) :elapsed-ms (round (* 1000 elapsed)) :exit proc-exit :verdict verdict
              :passed (and (equal verdict "passed") (eql proc-exit 0))
              :broken (and (not no-suites) (not (member verdict '("passed" "failed"))))
              :no-suites no-suites :reason (romacs-live-test--jstr data "reason")
              :partial (eq (gethash "partial" data) t) :counts (romacs-live-test--parse-counts (gethash "counts" data))
              :files files :failed (delete-dups (mapcar (lambda (f) (plist-get f :test)) failures))
              :failures failures :unstarted-files (append (gethash "unstarted_files" data) nil)
              :module-files mf :truncated (cl-some (lambda (f) (plist-get f :truncated)) failures))))))

;;; Modern card rendering

(defun romacs-live-test--card-verdict (files failures unstarted explicitly-empty result)
  "Return (STATE TONE) tag for a modern card."
  (let ((failing (cl-count-if-not (lambda (f) (memq (plist-get f :status) '(pass skip empty))) files)))
    (cond ((and (null files) (null unstarted) explicitly-empty) '("no suites" muted))
          ((> (length failures) 0) (list (format "✗ %d failed" (length failures)) 'error))
          ((> failing 0) '("✗ failed" error))
          ((or (plist-get result :broken) (and (null files) (not (plist-get result :passed)))) '("✗ runner failed" error))
          ((not (plist-get result :passed)) '("✗ incomplete" error))
          (t '("✓ passed" success)))))

(defun romacs-live-test--render-card (title verdict files failures unstarted &optional note)
  "Append one structured modern card to *romacs-live-tests*."
  (let* ((total (+ (length files) (length unstarted)))
         (meta (when (> total 0)
                 (concat (format "%d file%s" total (if (= total 1) "" "s"))
                         (if unstarted (format ", %d unstarted" (length unstarted)) "")))))
    (romacs-live-test--append (romacs-live-test--head title meta verdict) 'apart)
    (dolist (file files)
      (let ((line (format "%-10s %s  %s" (upcase (symbol-name (plist-get file :status)))
                          (plist-get file :file) (plist-get file :tests))))
        (romacs-live-test--card-line title (romacs-live-test--styled (string-replace " skipped=0 " " " line))))
      (dolist (failure failures)
        (when (equal (plist-get failure :file) (plist-get file :file))
          (let ((why (plist-get failure :reason)))
            (romacs-live-test--card-line
             title (concat (make-string romacs-live-test--file-column ?\s) (propertize "✗ " 'face 'romacs-live-test-fail)
                           (plist-get failure :test)
                           (if (and why (not (string-empty-p why)))
                               (propertize (concat "  " (car (split-string why "\n"))) 'face 'romacs-live-test-dim) ""))))))
      (when-let* ((why (plist-get file :reason)) ((not (string-empty-p why))))
        (romacs-live-test--card-line title (propertize (concat (make-string romacs-live-test--file-column ?\s) why)
                                                       'face 'romacs-live-test-dim))))
    (dolist (path unstarted)
      (romacs-live-test--card-line title (propertize (format "%-10s %s" "UNSTARTED" path) 'face 'romacs-live-test-dim)))
    (when (and note (not (string-empty-p note)) (null files) (null unstarted))
      (romacs-live-test--card-line title (propertize note 'face 'romacs-live-test-dim)))))

(defun romacs-live-test--selection-title (spec)
  "Return the card heading for SPEC."
  (pcase (plist-get spec :kind)
    ('modules (string-join (plist-get spec :modules) ", "))
    ('changed (if-let* ((base (plist-get spec :base))) (format "changed (%s)" base) "changed"))
    ('related "related") ('files "files") (_ "suites")))

(defun romacs-live-test--render-modern (result)
  "Render modern RESULT's cards and result card into *romacs-live-tests*."
  (when-let* ((buffer (get-buffer "*romacs-live-tests*")))
    (with-current-buffer buffer (let ((inhibit-read-only t)) (erase-buffer)))
    (let ((spec (plist-get result :spec)) (files (plist-get result :files)) (by-file (make-hash-table :test #'equal)))
      (dolist (f files) (puthash (plist-get f :file) f by-file))
      (if (eq (plist-get spec :kind) 'modules)
          (dolist (mod (plist-get result :modules))
            (let* ((raw (gethash mod (plist-get result :module-files) :absent))
                   (empty (and (vectorp raw) (eql (length raw) 0)))
                   (paths (and (vectorp raw) (append raw nil)))
                   (mfiles (delq nil (mapcar (lambda (p) (gethash p by-file)) paths)))
                   (munst (cl-remove-if-not (lambda (p) (member p paths)) (plist-get result :unstarted-files)))
                   (mfails (cl-remove-if-not (lambda (f) (member (plist-get f :file) paths)) (plist-get result :failures))))
              (romacs-live-test--render-card
               mod (romacs-live-test--card-verdict mfiles mfails munst empty result)
               mfiles mfails munst (unless empty (plist-get result :reason)))))
        (let ((unst (plist-get result :unstarted-files)) (fails (plist-get result :failures)))
          (romacs-live-test--render-card
           (romacs-live-test--selection-title spec)
           (romacs-live-test--card-verdict files fails unst nil result)
           files fails unst (plist-get result :reason)))))
    (romacs-live-test--show-result result)
    (romacs-live-test--to-title)))

;;; Process lifecycle, cancellation and completion

(defun romacs-live-test--drop-buffers (run)
  "Release buffers and head marker owned by RUN."
  (when-let* ((head (plist-get run :head))) (set-marker head nil))
  (dolist (key '(:stdout-buf :stderr-buf))
    (when-let* ((buf (plist-get run key)))
      (setf (plist-get run key) nil)
      (when (buffer-live-p buf)
        (when-let* ((p (get-buffer-process buf))) (when (process-live-p p) (delete-process p)))
        (kill-buffer buf)))))

(defun romacs-live-test--cancel (run)
  "Cancel RUN idempotently: stop process, block continuation, clear reservation."
  (unless (or (plist-get run :cancelled) (plist-get run :finished))
    (setf (plist-get run :cancelled) t (plist-get run :pending) nil)
    (when (eq romacs-live-test--run run) (setq romacs-live-test--run nil))
    (when-let* ((p (plist-get run :process)))
      (setf (plist-get run :process) nil)
      (when (process-live-p p) (delete-process p)))
    (romacs-live-test--drop-buffers run)))

(defun romacs-live-test--complete (run result)
  "Finish RUN once with RESULT, ignoring cancelled or already finished runs."
  (unless (or (plist-get run :cancelled) (plist-get run :finished))
    (setf (plist-get run :finished) t (plist-get run :process) nil)
    (when (eq romacs-live-test--run run) (setq romacs-live-test--run nil))
    (setq romacs-live-test-last result)
    (romacs-live-test--drop-buffers run)
    (if (eq (plist-get run :mode) 'modern) (romacs-live-test--render-modern result)
      (romacs-live-test--show-result result))
    (when-let* ((cb (plist-get run :callback))) (setf (plist-get run :callback) nil) (funcall cb result))))

(defun romacs-live-test--launch-modern (run)
  "Start the single modern `--json' runner process for RUN."
  (let* ((tree (plist-get run :tree)) (spec (plist-get run :spec))
         (out (generate-new-buffer " *romacs-live-test-out*" t))
         (err (generate-new-buffer " *romacs-live-test-err*" t))
         (default-directory (file-name-as-directory tree))
         (process-environment (romacs-live-test--env tree (eq (plist-get spec :kind) 'changed))))
    (setf (plist-get run :stdout-buf) out (plist-get run :stderr-buf) err)
    (romacs-live-test--append (romacs-live-test--head (romacs-live-test--selection-title spec) nil '("running" muted)) 'apart)
    (condition-case failure
        (setf (plist-get run :process)
              (make-process
               :name "romacs-live-test" :buffer out :stderr err :noquery t :connection-type 'pipe
               :command (romacs-live-test--modern-command tree spec (plist-get run :logs))
               :sentinel (lambda (process _event)
                           (unless (process-live-p process)
                             (if (or (plist-get run :cancelled) (plist-get run :finished))
                                 (romacs-live-test--drop-buffers run)
                               (let ((stdout (if (buffer-live-p out) (with-current-buffer out (buffer-string)) ""))
                                     (stderr (if (buffer-live-p err) (string-trim (with-current-buffer err (buffer-string))) ""))
                                     (exit (if (eq (process-status process) 'exit) (process-exit-status process)
                                             (+ 128 (process-exit-status process)))))
                                 (romacs-live-test--complete run (romacs-live-test--modern-result run stdout stderr exit))))))))
      (error (romacs-live-test--complete
              run (romacs-live-test--broken-modern run (format "the runner did not start: %s" (error-message-string failure)) "" 2))))))

(defun romacs-live-test--next (run)
  "Run RUN's next module in legacy mode, or finish RUN when none is left."
  (unless (or (plist-get run :cancelled) (plist-get run :finished))
    (when-let* ((head (plist-get run :head))) (set-marker head nil))
    (let ((module (pop (plist-get run :pending))))
      (if (null module)
          (let ((elapsed (- (float-time) (plist-get run :start))))
            (romacs-live-test--complete
             run (append (list :mode 'legacy :tree (plist-get run :tree) :modules (plist-get run :modules)
                               :logs (plist-get run :logs) :exits (reverse (plist-get run :exits))
                               :seconds (round elapsed) :elapsed-ms (round (* 1000 elapsed)))
                         (plist-get run :result))))
        (let* ((tree (plist-get run :tree)) (logs (expand-file-name module (plist-get run :logs)))
               (default-directory (file-name-as-directory tree))
               (process-environment (romacs-live-test--env tree nil)))
          (romacs-live-test--start-card run module)
          (condition-case err
              (setf (plist-get run :process) (romacs-live-test--launch run module tree logs))
            (error (romacs-live-test--card-line module (romacs-live-test--styled (format "%s: the runner did not start: %s" module (error-message-string err))))
                   (romacs-live-test--end-module run (list module 'unstarted 0 0 nil)))))))))

(defun romacs-live-test--end-module (run exit)
  "Record EXIT for legacy RUN, show its verdict, and advance to the next module."
  (unless (or (plist-get run :cancelled) (plist-get run :finished))
    (setf (plist-get run :process) nil)
    (push exit (plist-get run :exits))
    (romacs-live-test--show-head run (car exit) (romacs-live-test--verdict exit (length (plist-get run :failed))))
    (romacs-live-test--next run)))

(defun romacs-live-test--launch (run module tree logs)
  "Start legacy RUN's runner on MODULE from TREE, its logs in LOGS."
  (let* ((seen (length (plist-get (plist-get run :result) :files))) (none nil)
         (jobs (or (plist-get (plist-get run :spec) :jobs) romacs-live-test-jobs))
         (cmd (append (romacs-live-test--runner tree)
                      (list "--binary" (expand-file-name invocation-name invocation-directory) "--module" module)
                      (when jobs (list "--jobs" (number-to-string jobs))) (list "--logs" logs)))
         (process (make-process
                   :name (format "romacs-live-test-%s" module) :noquery t :connection-type 'pipe :command cmd
                   :filter (lambda (_process lines)
                             (unless (or (plist-get run :cancelled) (plist-get run :finished))
                               (dolist (line lines)
                                 (when (string-match-p "No suites selected" line) (setq none t))
                                 (romacs-live-test--take run module line))))
                   :sentinel (lambda (process _event)
                               (unless (or (process-live-p process) (plist-get run :cancelled) (plist-get run :finished))
                                 (let ((files (nthcdr seen (plist-get (plist-get run :result) :files))))
                                   (romacs-live-test--end-module
                                    run (list module (process-exit-status process) (length files)
                                              (cl-count-if-not (lambda (f) (eq (plist-get f :status) 'pass)) files) none))))))))
    (set-process-framing process 'lines)
    process))

;;; Verdicts and summaries

(defun romacs-live-test--broken-p (exit)
  "Whether legacy EXIT indicates the runner failed."
  (pcase-let ((`(,_ ,code ,files ,failing ,none) exit))
    (not (pcase code (0 (zerop failing)) (1 (> failing 0)) (2 (and none (zerop files)))))))

(defun romacs-live-test--broken (result)
  "The modules whose runner failed in legacy RESULT."
  (mapcar #'car (seq-filter #'romacs-live-test--broken-p (plist-get result :exits))))

(defun romacs-live-test--verdict (exit failed)
  "How legacy EXIT did with FAILED tests, as (STATE TONE)."
  (pcase-let ((`(,_ ,_ ,files ,failing ,_) exit))
    (cond ((romacs-live-test--broken-p exit) '("✗ runner failed" error))
          ((> failed 0) (list (format "✗ %d failed" failed) 'error))
          ((> failing 0) '("✗ failed" error)) ((zerop files) '("no suites" muted)) (t '("✓ passed" success)))))

(defun romacs-live-test-passed-p (result)
  "Whether RESULT's run passed."
  (if (eq (plist-get result :mode) 'modern)
      (and (plist-get result :passed) t)
    (and (plist-get result :files)
         (cl-every (lambda (f) (eq (plist-get f :status) 'pass)) (plist-get result :files))
         (null (romacs-live-test--broken result)))))

(defun romacs-live-test-summary (result)
  "One line saying how RESULT's run went."
  (let* ((time (if (eql (plist-get result :seconds) 0) "<1 s" (format "%s s" (plist-get result :seconds))))
         (files (plist-get result :files)) (failed (plist-get result :failed)))
    (if (eq (plist-get result :mode) 'modern)
        (let ((failing (cl-count-if-not (lambda (f) (memq (plist-get f :status) '(pass skip empty))) files))
              (reason (plist-get result :reason)) (unstarted (length (plist-get result :unstarted-files))))
          (cond ((plist-get result :no-suites) (format "No suite ran for %s" (string-join (plist-get result :modules) ", ")))
                ((plist-get result :passed) (format "%d suite files passed in %s" (length files) time))
                ((equal (plist-get result :verdict) "failed")
                 (format "%d of %d suite files failed in %s%s%s" failing (length files) time
                         (if (> unstarted 0) (format " (%d unstarted)" unstarted) "")
                         (if failed (concat ": " (string-join failed ", ")) (if reason (concat ": " reason) ""))))
                (t (format "The runner failed%s%s" (if reason (concat ": " reason) "")
                           (if failed (concat "; failed: " (string-join failed ", ")) "")))))
      (let ((failing (cl-count-if-not (lambda (f) (eq (plist-get f :status) 'pass)) files))
            (broken (romacs-live-test--broken result)))
        (cond (broken (format "The runner failed for %s%s" (string-join broken ", ")
                              (if failed (concat "; failed: " (string-join failed ", ")) "")))
              ((null files) (format "No suite ran for %s" (string-join (plist-get result :modules) ", ")))
              ((zerop failing) (format "%d suite files passed in %s" (length files) time))
              (t (format "%d of %d suite files failed in %s: %s" failing (length files) time (string-join failed ", "))))))))

(defun romacs-live-test--show-result (result)
  "Show RESULT on a card of its own under the suite cards."
  (let ((passed (romacs-live-test-passed-p result)))
    (romacs-live-test--append
     (romacs-ui-card (romacs-live-test-summary result)
                     :head (romacs-ui-card-head "Result" :state (if passed "✓ passed" "✗ failed")
                                                :state-tone (if passed 'success 'error))) 'apart)))

;;; Starting runs and interactive entry points

(defun romacs-live-test-start (tree modules callback)
  "Run MODULES' suites from TREE, calling CALLBACK with the result."
  (warm-restart-locally
    (romacs-live-test--runner tree) (romacs-live-test--check-modules modules)
    (when (and romacs-live-test-jobs (not (and (integerp romacs-live-test-jobs) (>= romacs-live-test-jobs 1))))
      (user-error "jobs must be a positive integer: %S" romacs-live-test-jobs))
    (romacs-live-test--begin-spec (expand-file-name tree)
                                  (list :kind 'modules :modules modules :jobs romacs-live-test-jobs) callback)))

(defun romacs-live-test--begin-spec (tree spec callback)
  "Validate capability for TREE and SPEC, reserve the run, and launch it."
  (romacs-live-test--runner tree)
  (let ((modern (romacs-live-test--modern-p tree)))
    (unless modern
      (let ((bad (delq nil (list (unless (eq (plist-get spec :kind) 'modules) (symbol-name (plist-get spec :kind)))
                                 (and (plist-get spec :selector) "selector") (and (plist-get spec :fail-fast) "failFast")
                                 (and (plist-get spec :binary) "binary") (and (plist-get spec :transitive) "transitive")
                                 (and (plist-get spec :base) "base")))))
        (when bad (user-error "This source tree's runner does not support %s; update the tree or pass only modules"
                              (string-join bad ", ")))))
    (when romacs-live-test--run (user-error "A test run is already going"))
    (with-current-buffer (get-buffer-create "*romacs-live-tests*")
      (romacs-live-test-mode) (let ((inhibit-read-only t)) (erase-buffer)))
    (let* ((modules (plist-get spec :modules))
           (run (list :mode (if modern 'modern 'legacy) :tree tree :spec spec :modules modules
                      :pending (copy-sequence modules) :logs (make-temp-file "romacs-live-tests-" t)
                      :start (float-time) :callback callback :process nil :stdout-buf nil :stderr-buf nil
                      :cancelled nil :finished nil :result nil :exits nil :head nil :meta nil :failed nil)))
      (setq romacs-live-test--run run)
      (if modern (romacs-live-test--launch-modern run) (romacs-live-test--next run))
      (romacs-live-test--to-title)
      run)))

(defun romacs-live-test--to-title ()
  "Put point on the first card's title in each window showing *romacs-live-tests*."
  (when-let* ((buffer (get-buffer "*romacs-live-tests*")))
    (with-current-buffer buffer (goto-char (point-min)) (romacs-desktop-view-goto (pos-bol 2)))))

(defun romacs-live-test--default-tree ()
  "The tree the last update came from, when it was a worktree."
  (let ((source (bound-and-true-p romacs-live-last-source)))
    (and (eq (plist-get source :kind) 'worktree) (plist-get source :directory))))

(define-derived-mode romacs-live-test-mode special-mode "Live tests"
  "The runner's report of a `romacs-live-test' run.")

;;;###autoload
(defun romacs-live-test (tree modules)
  "Run the ERT suites of the libraries the session runs live, from TREE.
TREE is the source tree they came from (the last update's worktree by
default); MODULES the libraries, by default the ledger's.  With a prefix
argument, ask for both."
  (interactive
   (let* ((default (romacs-live-test--default-tree))
          (tree (if (or current-prefix-arg (not default)) (read-directory-name "Source tree: " default nil t) default))
          (modules (romacs-live-test-modules)))
     (list tree (if (or current-prefix-arg (not modules))
                    (split-string (read-string (format-prompt "Libraries" (string-join modules " "))
                                               nil nil (string-join modules " ")))
                  modules))))
  (romacs-live-test-start tree modules (lambda (result) (message "%s" (romacs-live-test-summary result))))
  (display-buffer "*romacs-live-tests*"))

;;; MCP response encoding and envelope budget

(defun romacs-live-test--counts-object (result)
  "Build the structured counts JSON object for RESULT."
  (let* ((c (plist-get result :counts)) (files (plist-get result :files))
         (failing (if c (plist-get c :failing-files) (cl-count-if (lambda (f) (eq (plist-get f :status) 'fail)) files)))
         (incomp (if c (plist-get c :incomplete) (cl-count-if (lambda (f) (eq (plist-get f :status) 'incomplete)) files))))
    (romacs-live-test--obj
     "selected" (or (plist-get c :selected) 0) "started" (or (plist-get c :started) 0)
     "completed" (or (plist-get c :completed) 0) "passed" (or (plist-get c :passed) 0)
     "failed" (or (plist-get c :failed) (length (plist-get result :failed)))
     "skipped" (or (plist-get c :skipped) 0) "failingFiles" failing
     "timeouts" (or (plist-get c :timeouts) 0) "incomplete" incomp)))

(defun romacs-live-test--payload-bytes (table)
  "UTF-8 byte length of TABLE as raw JSON and MCP double-encoded JSON text."
  (let* ((inner (json-serialize table :false-object :false :null-object :null))
         (text (if (multibyte-string-p inner) inner (decode-coding-string inner 'utf-8)))
         (wrapped (json-serialize text :false-object :false :null-object :null)))
    (max (length (encode-coding-string text 'utf-8)) (length (encode-coding-string wrapped 'utf-8)))))

(defun romacs-live-test--fit-envelope (table)
  "Trim failure details and vectors in TABLE to fit the envelope budget."
  (cl-flet ((over () (> (romacs-live-test--payload-bytes table) romacs-live-test--envelope-budget))
            (cap-vec (key)
              (let* ((vec (gethash key table)) (n (length vec)))
                (while (and (> n 0) (> (romacs-live-test--payload-bytes table) romacs-live-test--envelope-budget))
                  (setq n (/ n 2) vec (cl-subseq vec 0 n))
                  (puthash key vec table) (puthash "truncated" t table))))
            (cap-summary (lim)
              (let ((s (gethash "summary" table)))
                (when (and (stringp s) (> (length s) lim))
                  (puthash "summary" (concat (substring s 0 lim) "...") table) (puthash "truncated" t table)))))
    (let ((failures (gethash "failures" table)))
      (dolist (step '(("backtrace" . 2000) ("backtrace" . 500) ("backtrace" . 120) ("backtrace" . nil)
                      ("condition" . 1000) ("condition" . 250) ("condition" . nil) ("reason" . 250) ("reason" . 80)))
        (when (over)
          (let ((changed nil))
            (dotimes (i (length failures))
              (let* ((row (aref failures i)) (val (gethash (car step) row :null)) (lim (cdr step)))
                (when (and (stringp val) (or (null lim) (> (length val) lim)))
                  (puthash (car step) (if lim (concat (substring val 0 lim) "...") :null) row)
                  (puthash "truncated" t row) (setq changed t))))
            (when changed (puthash "truncated" t table))))))
    (cap-vec "failures") (cap-vec "unstartedFiles")
    (when (over) (cap-summary 500))
    (cap-vec "files") (cap-vec "failed")
    (when (over) (cap-summary 200)))
  table)

(defun romacs-live-test--mcp-table (result)
  "Build the bounded, backward-compatible MCP response table for RESULT."
  (let* ((modern (eq (plist-get result :mode) 'modern))
         (ev (cond (modern (cons (plist-get result :exit) (plist-get result :verdict)))
                   ((romacs-live-test-passed-p result) '(0 . "passed"))
                   ((or (romacs-live-test--broken result) (null (plist-get result :files))) '(2 . "incomplete"))
                   (t '(1 . "failed"))))
         (files (vconcat (mapcar (lambda (f)
                                   (romacs-live-test--obj "file" (plist-get f :file) "status" (symbol-name (plist-get f :status))
                                                          "tests" (plist-get f :tests)))
                                 (plist-get result :files))))
         (failures (vconcat (mapcar (lambda (f)
                                      (romacs-live-test--obj
                                       "file" (plist-get f :file) "test" (plist-get f :test) "outcome" (plist-get f :outcome)
                                       "reason" (or (plist-get f :reason) "") "condition" (or (plist-get f :condition) :null)
                                       "backtrace" (or (plist-get f :backtrace) :null)
                                       "truncated" (if (plist-get f :truncated) t :false) "log" (or (plist-get f :log) :null)))
                                    (plist-get result :failures))))
         (table (romacs-live-test--obj
                 "summary" (romacs-live-test-summary result) "passed" (if (romacs-live-test-passed-p result) t :false)
                 "files" files "failed" (vconcat (plist-get result :failed)) "logs" (plist-get result :logs)
                 "exit" (car ev) "verdict" (cdr ev) "counts" (romacs-live-test--counts-object result)
                 "elapsedMs" (or (plist-get result :elapsed-ms) (* 1000 (or (plist-get result :seconds) 0)))
                 "partial" (if (plist-get result :partial) t :false)
                 "unstartedFiles" (vconcat (plist-get result :unstarted-files))
                 "failures" failures "truncated" (if (plist-get result :truncated) t :false))))
    (romacs-live-test--fit-envelope table)))

;;;###autoload
(defun romacs-live-test-mcp (arguments)
  "The `romacs_live_test' tool: ARGUMENTS select suites and runner options."
  (romacs-mcp-check-instance arguments)
  (let ((done nil) (run nil))
    (warm-restart-locally
      (let* ((raw-tree (gethash "worktree" arguments :absent))
             (tree (if (eq raw-tree :absent)
                       (or (romacs-live-test--default-tree)
                           (user-error "Give worktree: the source tree the suites come from"))
                     (romacs-live-test--local-path raw-tree default-directory "worktree")))
             (spec (romacs-live-test--parse-mcp-spec arguments tree)))
        (setq run (romacs-live-test--begin-spec
                   tree spec (lambda (result) (setq done (list (romacs-live-test--mcp-table result))))))))
    (romacs-mcp-defer (lambda () done) nil (lambda () (romacs-live-test--cancel run)))))

(provide 'romacs-live-test)
;;; romacs-live-test.el ends here
