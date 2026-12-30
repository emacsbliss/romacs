;;; romacs-live-test-json.el --- JSON validation and MCP envelope for live tests  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Pure-data JSON validation, pass-verdict consistency checks, modern result
;; construction, and bounded MCP response encoding for `romacs-live-test'.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)

(defconst romacs-live-test-json--envelope-budget 98304
  "Max UTF-8 bytes for MCP JSON payload (under 131,072 wire limit).")
(defconst romacs-live-test-json--file-statuses '("pass" "fail" "skip" "empty" "timeout" "incomplete")
  "Valid per-file status names emitted by the modern JSON runner.")
(defconst romacs-live-test-json--count-keys
  '(("selected" . :selected) ("started" . :started) ("completed" . :completed)
    ("passed" . :passed) ("failed" . :failed) ("skipped" . :skipped))
  "Per-file count keys emitted by the modern JSON runner.")
(defconst romacs-live-test-json--agg-keys
  (append romacs-live-test-json--count-keys
          '(("failing_files" . :failing-files) ("timeouts" . :timeouts) ("incomplete" . :incomplete)))
  "Aggregate count keys emitted by the modern JSON runner.")

(defun romacs-live-test-json--obj (&rest pairs)
  "Return an `equal' hash table populated from alternating key-value PAIRS."
  (let ((table (make-hash-table :test #'equal)))
    (while pairs (puthash (pop pairs) (pop pairs) table))
    table))

(defun romacs-live-test-json--jstr (tbl key)
  "Return string for KEY in TBL, nil for absent/`:null', or `:invalid'."
  (let ((v (gethash key tbl :absent)))
    (cond ((or (eq v :absent) (eq v :null)) nil) ((stringp v) v) (t :invalid))))

(defun romacs-live-test-json--read-counts (tbl keys)
  "Validate nonnegative integer KEYS in hash table TBL as a plist, or nil."
  (when (hash-table-p tbl)
    (let ((out nil) (ok t))
      (dolist (p keys)
        (let ((v (gethash (car p) tbl :absent)))
          (if (and (integerp v) (>= v 0))
              (setq out (plist-put out (cdr p) v))
            (setq ok nil))))
      (and ok out))))

(defun romacs-live-test-json--valid-rows-p (data)
  "Validate `files', `failures', `unstarted_files' and `module_files' in DATA."
  (and (vectorp (gethash "files" data)) (vectorp (gethash "failures" data))
       (vectorp (gethash "unstarted_files" data))
       (cl-every #'stringp (append (gethash "unstarted_files" data) nil))
       (cl-every (lambda (r)
                   (and (hash-table-p r) (stringp (gethash "file" r))
                        (member (gethash "status" r) romacs-live-test-json--file-statuses)
                        (romacs-live-test-json--read-counts (gethash "counts" r) romacs-live-test-json--count-keys)
                        (numberp (gethash "elapsed" r 0))
                        (not (eq (romacs-live-test-json--jstr r "reason") :invalid))
                        (not (eq (romacs-live-test-json--jstr r "log") :invalid))))
                 (append (gethash "files" data) nil))
       (cl-every (lambda (r)
                   (and (hash-table-p r) (stringp (gethash "file" r)) (stringp (gethash "test" r))
                        (stringp (gethash "outcome" r)) (memq (gethash "truncated" r :false) '(t :false))
                        (cl-every (lambda (k) (not (eq (romacs-live-test-json--jstr r k) :invalid)))
                                  '("reason" "condition" "backtrace" "log"))))
                 (append (gethash "failures" data) nil))
       (let ((w (gethash "warnings" data :absent)))
         (or (eq w :absent) (and (vectorp w) (cl-every #'stringp (append w nil)))))
       (let ((mf (gethash "module_files" data)))
         (and (hash-table-p mf)
              (catch 'bad
                (maphash (lambda (k v)
                           (unless (and (stringp k) (vectorp v) (cl-every #'stringp (append v nil))) (throw 'bad nil)))
                         mf)
                t)))))

(defun romacs-live-test-json--row-pass-ok-p (row)
  "Non-nil when file ROW has status and counts valid for a passing run."
  (let* ((status (gethash "status" row))
         (c (romacs-live-test-json--read-counts (gethash "counts" row) romacs-live-test-json--count-keys))
         (sel (plist-get c :selected)) (st (plist-get c :started)) (comp (plist-get c :completed))
         (pass (plist-get c :passed)) (fail (plist-get c :failed)) (skip (plist-get c :skipped)))
    (and c (eql st sel) (eql comp sel) (eql (+ pass fail skip) comp)
         (pcase status
           ("empty" (eql sel 0))
           ("skip" (and (> sel 0) (eql skip sel)))
           ("pass" (and (> sel 0) (< skip sel) (> (+ pass fail) 0)))
           (_ nil)))))

(defun romacs-live-test-json--pass-consistent-p (data counts)
  "Non-nil when passing JSON payload DATA with COUNTS is internally consistent."
  (let* ((files (append (gethash "files" data) nil))
         (sel (gethash "selected_files" data)) (done (gethash "completed_files" data))
         (a-sel (plist-get counts :selected)) (a-st (plist-get counts :started))
         (a-comp (plist-get counts :completed)) (a-pass (plist-get counts :passed))
         (a-fail (plist-get counts :failed)) (a-skip (plist-get counts :skipped))
         (s-sel 0) (s-st 0) (s-comp 0) (s-pass 0) (s-fail 0) (s-skip 0) (ran-body nil) (rows-ok t))
    (dolist (row files)
      (if (not (romacs-live-test-json--row-pass-ok-p row))
          (setq rows-ok nil)
        (let ((c (gethash "counts" row)))
          (cl-incf s-sel (gethash "selected" c)) (cl-incf s-st (gethash "started" c))
          (cl-incf s-comp (gethash "completed" c)) (cl-incf s-pass (gethash "passed" c))
          (cl-incf s-fail (gethash "failed" c)) (cl-incf s-skip (gethash "skipped" c))
          (when (> (- (gethash "completed" c) (gethash "skipped" c)) 0) (setq ran-body t)))))
    (and rows-ok ran-body (> (length files) 0) (> sel 0) (eql sel done) (eql sel (length files))
         (eql (length (gethash "unstarted_files" data)) 0)
         (eq (gethash "partial" data) :false) (eql (length (gethash "failures" data)) 0)
         (eql (plist-get counts :failing-files) 0) (eql (plist-get counts :timeouts) 0)
         (eql (plist-get counts :incomplete) 0)
         (> a-sel 0) (eql a-st a-sel) (eql a-comp a-sel) (> a-comp a-skip)
         (eql (+ a-pass a-fail a-skip) a-comp) (> (+ a-pass a-fail) 0)
         (eql s-sel a-sel) (eql s-st a-st) (eql s-comp a-comp)
         (eql s-pass a-pass) (eql s-fail a-fail) (eql s-skip a-skip))))

(defun romacs-live-test-json-parse (stdout proc-exit)
  "Parse and cross-check runner STDOUT JSON against PROC-EXIT."
  (if (string-blank-p stdout)
      (cons :error (format "runner exited %d with no JSON output" proc-exit))
    (condition-case err
        (let* ((data (json-parse-string stdout :object-type 'hash-table :array-type 'array
                                        :null-object :null :false-object :false))
               (expected (pcase proc-exit (0 "passed") (1 "failed") (2 "incomplete") (_ "interrupted")))
               (counts (and (hash-table-p data)
                            (romacs-live-test-json--read-counts (gethash "counts" data) romacs-live-test-json--agg-keys))))
          (cond ((not (hash-table-p data)) (cons :error "runner JSON output is not an object"))
                ((not (eql (gethash "exit" data :absent) proc-exit))
                 (cons :error (format "runner JSON exit %S contradicts process exit %d" (gethash "exit" data) proc-exit)))
                ((not (equal (gethash "verdict" data) expected))
                 (cons :error (format "runner JSON verdict %S contradicts exit %d" (gethash "verdict" data) proc-exit)))
                ((not (and counts (integerp (gethash "selected_files" data)) (integerp (gethash "completed_files" data))
                           (>= (gethash "selected_files" data) 0) (>= (gethash "completed_files" data) 0)
                           (numberp (gethash "elapsed" data)) (memq (gethash "partial" data) '(t :false))
                           (not (eq (romacs-live-test-json--jstr data "reason") :invalid))
                           (romacs-live-test-json--valid-rows-p data)))
                 (cons :error "runner JSON output is missing or has invalid required fields"))
                ((and (eql proc-exit 0) (not (romacs-live-test-json--pass-consistent-p data counts)))
                 (cons :error "runner JSON pass verdict contradicts reported files or counts"))
                (t (cons :ok data))))
      (error (cons :error (format "malformed runner JSON: %s" (error-message-string err)))))))

(defun romacs-live-test-json--missing-modules (spec caps data proc-exit)
  "Return missing module names when PROC-EXIT 2 reports missing module suites."
  (let ((mods (plist-get spec :modules)) (mf (gethash "module_files" data))
        (reason (romacs-live-test-json--jstr data "reason")))
    (when (and (eq (plist-get spec :kind) 'modules) mods (eql proc-exit 2)
               (equal (gethash "verdict" data) "incomplete")
               (eql (gethash "selected_files" data) 0) (eql (length (gethash "files" data)) 0))
      (cond
       ((cl-every (lambda (m) (let ((v (gethash m mf :absent))) (and (vectorp v) (eql (length v) 0)))) mods)
        mods)
       ((and (not (plist-get caps :allow-missing-modules)) (stringp reason)
             (string-match "\\`No suites for module(s) \\([^;]+\\)" reason))
        (let ((named (split-string (match-string 1 reason) ", " t)))
          (when (and named (cl-every (lambda (m) (member m mods)) named)) named)))))))

(defun romacs-live-test-json--files (raw-files)
  "Convert runner JSON RAW-FILES vector into internal file plists."
  (mapcar (lambda (row)
            (let* ((c (gethash "counts" row)) (p (gethash "passed" c))
                   (s (gethash "selected" c)) (k (gethash "skipped" c)) (el (gethash "elapsed" row 0.0)))
              (list :file (gethash "file" row) :status (intern (gethash "status" row))
                    :tests (format "%d/%d skipped=%d %.1fs" p s k el)
                    :counts (list :selected s :passed p :skipped k) :elapsed el
                    :reason (romacs-live-test-json--jstr row "reason")
                    :log (romacs-live-test-json--jstr row "log"))))
          (append raw-files nil)))

(defun romacs-live-test-json--failures (raw-failures files)
  "Convert runner JSON RAW-FAILURES into internal failure plists with logs."
  (let ((logs (make-hash-table :test #'equal)))
    (dolist (f files) (when-let* ((log (plist-get f :log))) (puthash (plist-get f :file) log logs)))
    (mapcar (lambda (row)
              (let ((file (gethash "file" row)))
                (list :file file :test (gethash "test" row) :outcome (gethash "outcome" row)
                      :reason (or (romacs-live-test-json--jstr row "reason") "")
                      :condition (romacs-live-test-json--jstr row "condition")
                      :backtrace (romacs-live-test-json--jstr row "backtrace")
                      :truncated (eq (gethash "truncated" row :false) t)
                      :log (or (romacs-live-test-json--jstr row "log") (gethash file logs)))))
            (append raw-failures nil))))

(defun romacs-live-test-json--empty-modules (spec data)
  "Return requested modules in SPEC whose `module_files' entry is empty in DATA."
  (when (eq (plist-get spec :kind) 'modules)
    (let ((mf (gethash "module_files" data)))
      (cl-remove-if-not (lambda (m)
                          (let ((v (gethash m mf :absent)))
                            (and (vectorp v) (eql (length v) 0))))
                        (plist-get spec :modules)))))

(defun romacs-live-test-json--stderr-lines (stderr prefix)
  "Return deduplicated trimmed STDERR lines starting with PREFIX (stripped)."
  (when (and (stringp stderr) (not (string-empty-p stderr)))
    (let ((out nil))
      (dolist (line (split-string stderr "\n" t))
        (let ((trimmed (string-trim line)))
          (when (string-prefix-p prefix trimmed)
            (push (string-trim (substring trimmed (length prefix))) out))))
      (delete-dups (nreverse out)))))

(defun romacs-live-test-json-broken (run why stderr proc-exit)
  "Construct a broken modern result plist for RUN with WHY, STDERR and PROC-EXIT."
  (let ((note (if (and stderr (not (string-empty-p stderr))) (format "%s (%s)" why (car (split-string stderr "\n"))) why))
        (exit (if (and (integerp proc-exit) (/= proc-exit 0)) proc-exit 2))
        (elapsed (- (float-time) (plist-get run :start))))
    (list :mode 'modern :tree (plist-get run :tree) :spec (plist-get run :spec) :modules (plist-get run :modules)
          :logs (plist-get run :logs) :seconds (round elapsed) :elapsed-ms (round (* 1000 elapsed))
          :exit exit :verdict "incomplete" :passed nil :broken t :no-suites nil :missing-modules nil
          :reason note :warnings (romacs-live-test-json--stderr-lines stderr "ERT WARNING:") :partial nil
          :counts nil :files nil :failed nil :failures nil :unstarted-files nil
          :module-files (make-hash-table :test #'equal) :truncated nil)))

(defun romacs-live-test-json-result (run stdout stderr proc-exit)
  "Build RUN's modern result plist from STDOUT, STDERR and PROC-EXIT."
  (let ((parsed (romacs-live-test-json-parse stdout proc-exit)))
    (if (eq (car parsed) :error)
        (romacs-live-test-json-broken run (cdr parsed) stderr proc-exit)
      (let* ((data (cdr parsed)) (spec (plist-get run :spec)) (mods (plist-get spec :modules))
             (files (romacs-live-test-json--files (gethash "files" data)))
             (failures (romacs-live-test-json--failures (gethash "failures" data) files))
             (verdict (gethash "verdict" data)) (elapsed (gethash "elapsed" data))
             (passed (and (equal verdict "passed") (eql proc-exit 0)))
             (no-suites (romacs-live-test-json--missing-modules spec (plist-get run :caps) data proc-exit))
             (missing-mods (or no-suites (romacs-live-test-json--empty-modules spec data)))
             (raw-warn (gethash "warnings" data :absent))
             (warnings (delete-dups (append (when (vectorp raw-warn) (append raw-warn nil))
                                            (romacs-live-test-json--stderr-lines stderr "ERT WARNING:"))))
             (inc-notes (unless passed (romacs-live-test-json--stderr-lines stderr "ERT incomplete:")))
             (reason (or (romacs-live-test-json--jstr data "reason")
                         (when inc-notes (string-join inc-notes "; ")))))
        (list :mode 'modern :tree (plist-get run :tree) :spec spec :modules mods :logs (plist-get run :logs)
              :seconds (round elapsed) :elapsed-ms (round (* 1000 elapsed)) :exit proc-exit :verdict verdict
              :passed passed
              :broken (and (not no-suites) (not (member verdict '("passed" "failed"))))
              :no-suites no-suites :missing-modules missing-mods :reason reason :warnings warnings
              :partial (eq (gethash "partial" data) t)
              :counts (romacs-live-test-json--read-counts (gethash "counts" data) romacs-live-test-json--agg-keys)
              :files files :failed (delete-dups (mapcar (lambda (f) (plist-get f :test)) failures))
              :failures failures :unstarted-files (append (gethash "unstarted_files" data) nil)
              :module-files (gethash "module_files" data)
              :truncated (cl-some (lambda (f) (plist-get f :truncated)) failures))))))

;;; Bounded MCP response encoding

(defun romacs-live-test-json--counts-object (result)
  "Build the structured counts JSON object for RESULT."
  (let* ((c (plist-get result :counts)) (files (plist-get result :files))
         (failing (if c (plist-get c :failing-files) (cl-count-if (lambda (f) (eq (plist-get f :status) 'fail)) files)))
         (incomp (if c (plist-get c :incomplete) (cl-count-if (lambda (f) (eq (plist-get f :status) 'incomplete)) files))))
    (romacs-live-test-json--obj
     "selected" (or (plist-get c :selected) 0) "started" (or (plist-get c :started) 0)
     "completed" (or (plist-get c :completed) 0) "passed" (or (plist-get c :passed) 0)
     "failed" (or (plist-get c :failed) (length (plist-get result :failed)))
     "skipped" (or (plist-get c :skipped) 0) "failingFiles" failing
     "timeouts" (or (plist-get c :timeouts) 0) "incomplete" incomp)))

(defun romacs-live-test-json--concise-reason (reason condition)
  "Avoid repeating CONDITION verbatim inside REASON; keep first line concise."
  (let ((text (or reason "")))
    (if (not (and (stringp condition) (not (string-empty-p condition))
                  (or (equal text condition) (string-prefix-p condition text) (> (length text) 160))))
        text
      (let ((line (car (split-string text "\n"))))
        (if (> (length line) 160) (concat (substring line 0 160) "...") line)))))

(defun romacs-live-test-json--str-cost (val)
  "Conservative UTF-8 byte estimate for VAL in double-encoded MCP JSON."
  (if (stringp val) (+ 6 (* 2 (string-bytes val))) 12))

(defun romacs-live-test-json--take-budget (items budget cost-fn &optional min-keep)
  "Take prefix of ITEMS whose COST-FN sum stays within BUDGET.
Return (KEPT . TRUNCATED-P), keeping at least MIN-KEEP items when present."
  (let ((kept nil) (used 0) (count 0) (trunc nil) (floor (or min-keep 0)))
    (dolist (item items)
      (let ((cost (funcall cost-fn item)))
        (if (and (not trunc) (or (< count floor) (<= (+ used cost) budget)))
            (progn (push item kept) (cl-incf used cost) (cl-incf count))
          (setq trunc t))))
    (cons (nreverse kept) trunc)))

(defun romacs-live-test-json--failure-obj (f)
  "Build one JSON failure object for plist F with concise non-duplicate reason."
  (let* ((cond-str (plist-get f :condition))
         (reason (romacs-live-test-json--concise-reason (plist-get f :reason) cond-str)))
    (romacs-live-test-json--obj
     "file" (plist-get f :file) "test" (plist-get f :test) "outcome" (plist-get f :outcome)
     "reason" reason "condition" (or cond-str :null) "backtrace" (or (plist-get f :backtrace) :null)
     "truncated" (if (plist-get f :truncated) t :false) "log" (or (plist-get f :log) :null))))

(defun romacs-live-test-json--file-obj (f)
  "Build one JSON file object for plist F, preserving per-file reason and log."
  (romacs-live-test-json--obj
   "file" (plist-get f :file) "status" (symbol-name (plist-get f :status))
   "tests" (plist-get f :tests) "reason" (or (plist-get f :reason) :null)
   "log" (or (plist-get f :log) :null)))

(defun romacs-live-test-json--payload-bytes (table)
  "UTF-8 byte length of TABLE as raw JSON and MCP double-encoded JSON text."
  (let* ((inner (json-serialize table :false-object :false :null-object :null))
         (text (if (multibyte-string-p inner) inner (decode-coding-string inner 'utf-8)))
         (wrapped (json-serialize text :false-object :false :null-object :null)))
    (max (length (encode-coding-string text 'utf-8)) (length (encode-coding-string wrapped 'utf-8)))))

(defun romacs-live-test-json--prioritize-files (files)
  "Stable-partition FILES so adverse rows precede `pass', `skip' and `empty'."
  (let (adverse benign)
    (dolist (f files)
      (if (memq (plist-get f :status) '(pass skip empty)) (push f benign) (push f adverse)))
    (nconc (nreverse adverse) (nreverse benign))))

(defun romacs-live-test-json--fit-envelope (table)
  "Verify exact wire budget of pre-budgeted TABLE, shrinking summary first."
  (cl-flet ((over () (> (romacs-live-test-json--payload-bytes table) romacs-live-test-json--envelope-budget))
            (cap-vec (key)
              (let* ((vec (gethash key table)) (n (length vec)))
                (while (and (> n 0) (> (romacs-live-test-json--payload-bytes table) romacs-live-test-json--envelope-budget))
                  (setq n (/ n 2) vec (cl-subseq vec 0 n))
                  (puthash key vec table) (puthash "truncated" t table))))
            (cap-summary (lim)
              (let ((s (gethash "summary" table)))
                (when (and (stringp s) (> (length s) lim))
                  (puthash "summary" (concat (substring s 0 lim) "...") table) (puthash "truncated" t table)))))
    (when (over)
      (cap-summary 500)
      (when (over) (cap-vec "failed"))
      (let ((failures (gethash "failures" table)))
        (dolist (step '(("backtrace" . 1000) ("backtrace" . nil) ("condition" . 500) ("condition" . nil) ("reason" . 120)))
          (when (over)
            (dotimes (i (length failures))
              (let* ((row (aref failures i)) (val (gethash (car step) row :null)) (lim (cdr step)))
                (when (and (stringp val) (or (null lim) (> (length val) lim)))
                  (puthash (car step) (if lim (concat (substring val 0 lim) "...") :null) row)
                  (puthash "truncated" t row) (puthash "truncated" t table)))))))
      (dolist (key '("warnings" "unstartedFiles" "missingModules" "failures" "files"))
        (when (over) (cap-vec key)))
      (when (over) (cap-summary 240))))
  table)

(defun romacs-live-test-json--failure-cost (f)
  "Conservative wire-byte estimate for failure plist F."
  (+ 128 (romacs-live-test-json--str-cost (plist-get f :file))
     (romacs-live-test-json--str-cost (plist-get f :test))
     (romacs-live-test-json--str-cost (romacs-live-test-json--concise-reason
                                       (plist-get f :reason) (plist-get f :condition)))
     (romacs-live-test-json--str-cost (plist-get f :condition))
     (romacs-live-test-json--str-cost (plist-get f :backtrace))
     (romacs-live-test-json--str-cost (plist-get f :log))))

(defun romacs-live-test-json--file-cost (f)
  "Conservative wire-byte estimate for file plist F."
  (+ 96 (romacs-live-test-json--str-cost (plist-get f :file))
     (romacs-live-test-json--str-cost (plist-get f :tests))
     (romacs-live-test-json--str-cost (plist-get f :reason))
     (romacs-live-test-json--str-cost (plist-get f :log))))

(defun romacs-live-test-json-mcp-table (result summary passed broken)
  "Build the bounded, backward-compatible MCP response table for RESULT.
SUMMARY, PASSED and BROKEN are the computed summary string, pass flag and
legacy broken-module list."
  (let* ((modern (eq (plist-get result :mode) 'modern))
         (ev (cond (modern (cons (plist-get result :exit) (plist-get result :verdict)))
                   (passed '(0 . "passed"))
                   ((or broken (null (plist-get result :files))) '(2 . "incomplete"))
                   (t '(1 . "failed"))))
         (sum-trunc (and (stringp summary) (> (length summary) 600)))
         (sum-text (if sum-trunc (concat (substring summary 0 600) "...") summary))
         (fb (romacs-live-test-json--take-budget (plist-get result :failures) 64000 #'romacs-live-test-json--failure-cost 1))
         (flb (romacs-live-test-json--take-budget
               (romacs-live-test-json--prioritize-files (plist-get result :files))
               (if (plist-get result :failures) 20000 48000) #'romacs-live-test-json--file-cost 1))
         (fdb (romacs-live-test-json--take-budget (plist-get result :failed) 8000 #'romacs-live-test-json--str-cost))
         (unb (romacs-live-test-json--take-budget (plist-get result :unstarted-files) 4000 #'romacs-live-test-json--str-cost))
         (wrb (romacs-live-test-json--take-budget (plist-get result :warnings) 4000 #'romacs-live-test-json--str-cost))
         (mmb (romacs-live-test-json--take-budget (plist-get result :missing-modules) 2000 #'romacs-live-test-json--str-cost))
         (truncated (or (plist-get result :truncated) sum-trunc (cdr fb) (cdr flb) (cdr fdb) (cdr unb) (cdr wrb) (cdr mmb)))
         (table (romacs-live-test-json--obj
                 "summary" sum-text "passed" (if passed t :false)
                 "files" (vconcat (mapcar #'romacs-live-test-json--file-obj (car flb)))
                 "failed" (vconcat (car fdb)) "logs" (plist-get result :logs)
                 "exit" (car ev) "verdict" (cdr ev) "counts" (romacs-live-test-json--counts-object result)
                 "elapsedMs" (or (plist-get result :elapsed-ms) (* 1000 (or (plist-get result :seconds) 0)))
                 "partial" (if (plist-get result :partial) t :false)
                 "unstartedFiles" (vconcat (car unb)) "missingModules" (vconcat (car mmb))
                 "warnings" (vconcat (car wrb))
                 "failures" (vconcat (mapcar #'romacs-live-test-json--failure-obj (car fb)))
                 "truncated" (if truncated t :false))))
    (romacs-live-test-json--fit-envelope table)))

(provide 'romacs-live-test-json)
;;; romacs-live-test-json.el ends here
