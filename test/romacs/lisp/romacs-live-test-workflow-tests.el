;;; romacs-live-test-workflow-tests.el --- Workflow regressions for romacs-live-test  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Regressions for graceful SIGTERM cancellation with real ERT runner cleanup,
;; main-VM responsiveness under large CJK failure sets, and structured
;; warnings/incomplete explanations/per-file diagnostics in `romacs_live_test'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'romacs-live-test)
(require 'romacs-live-test-json)
(require 'romacs-mcp)

(defun romacs-live-test-wf--args (&rest pairs)
  "Build an `equal' hash table from alternating PAIRS."
  (let ((table (make-hash-table :test #'equal)))
    (while pairs (puthash (pop pairs) (pop pairs) table))
    table))

(defconst romacs-live-test-wf--file (or load-file-name buffer-file-name)
  "Source path of this test file captured at load time.")

(defun romacs-live-test-wf--repo-root ()
  "Return the Romacs checkout root containing `tools/test'."
  (or (getenv "ROMACS_RUNTIME_ROOT")
      (locate-dominating-file (or romacs-live-test-wf--file default-directory) "tools/test")))

(ert-deftest romacs-live-test-cancel-graceful-sigterm-cleans-real-runner ()
  "Cancelling a live modern run sends SIGTERM so the runner stops children and cleans temp dirs."
  (let* ((root (romacs-live-test-wf--repo-root))
         (binary (expand-file-name invocation-name invocation-directory))
         (scratch (make-temp-file "romacs-live-cancel-" t))
         (tmpdir (expand-file-name "tmp" scratch))
         (pid-file (expand-file-name "child.pid" scratch))
         (marker (expand-file-name "survived.txt" scratch))
         (suite (expand-file-name "slow-cancel-tests.el" scratch))
         (world-store (getenv "ROMACS_WORLD_STORE"))
         (test-store (and world-store (not (string-empty-p world-store))
                          (directory-file-name (file-name-directory (directory-file-name world-store)))))
         (process-environment (append (list (concat "TMPDIR=" tmpdir))
                                      (when test-store (list (concat "ROMACS_TEST_STORE=" test-store)))
                                      process-environment))
         (romacs-live-test--run nil))
    (make-directory tmpdir t)
    (with-temp-file suite
      (insert (format "(require 'ert)\n(ert-deftest slow-cancel-child ()\n  (with-temp-file %S (insert (number-to-string (emacs-pid))))\n  (sleep-for 6)\n  (with-temp-file %S (insert \"survived\")))\n"
                      pid-file marker)))
    (unwind-protect
        (let* ((deferred (romacs-live-test-mcp
                          (romacs-live-test-wf--args "worktree" root "files" (vector suite) "binary" binary)))
               (cleanup (nth 3 deferred))
               (proc (plist-get romacs-live-test--run :process))
               (pid nil))
          (with-timeout (30 (error "Real ERT child never wrote PID"))
            (while (not (and (file-readable-p pid-file)
                             (not (string-empty-p (setq pid (string-trim (with-temp-buffer (insert-file-contents pid-file) (buffer-string))))))))
              (accept-process-output nil 0.05)))
          (funcall cleanup)
          (should-not romacs-live-test--run)
          (with-timeout (10 (error "Runner did not exit after SIGTERM"))
            (while (process-live-p proc) (accept-process-output nil 0.05)))
          (should-not (zerop (call-process "kill" nil nil nil "-0" pid)))
          (should-not (file-exists-p marker))
          (should-not (directory-files tmpdir nil "\\`romacs-ert-")))
      (when (get-buffer "*romacs-live-tests*") (kill-buffer "*romacs-live-tests*"))
      (delete-directory scratch t))))

(ert-deftest romacs-live-test-cancel-waits-for-delayed-cleanup-scan ()
  "Modern cancel grace covers an in-flight `wait_host' scan plus delayed cleanup."
  (let* ((tree (make-temp-file "romacs-live-delay-" t))
         (runner (expand-file-name "tools/test" tree))
         (ert-lib (expand-file-name "tools/lib/ert_runner.py" tree))
         (started (expand-file-name "started" tree))
         (cleaned (expand-file-name "cleaned" tree))
         (orig-run-at-time (symbol-function 'run-at-time))
         (grace-armed nil)
         (romacs-live-test--run nil))
    (make-directory (expand-file-name "tools/lib" tree) t)
    (with-temp-file ert-lib (insert "FLAGS = ('--json', '--allow-missing-modules')\n"))
    (with-temp-file runner
      (insert (format "#!/usr/bin/env python3\nimport pathlib, signal, sys, time\ngot_term = False\ndef on_term(_s, _f):\n    global got_term\n    got_term = True\nsignal.signal(signal.SIGTERM, on_term)\npathlib.Path(%S).write_text('in-flight-poll')\nend = time.monotonic() + 1.2\nwhile time.monotonic() < end:\n    time.sleep(0.05)\nif got_term:\n    time.sleep(1.3)\n    pathlib.Path(%S).write_text('ok')\n    sys.exit(143)\ntime.sleep(30)\n"
                      started cleaned)))
    (set-file-modes runner #o755)
    (unwind-protect
        (let* ((deferred (romacs-live-test-mcp
                          (romacs-live-test-wf--args "worktree" tree "modules" ["alpha"])))
               (cleanup (nth 3 deferred))
               (proc (plist-get romacs-live-test--run :process)))
          (should (eq (plist-get romacs-live-test--run :mode) 'modern))
          (with-timeout (10 (error "Delayed-cleanup runner never started"))
            (while (not (file-exists-p started)) (accept-process-output nil 0.05)))
          (cl-letf (((symbol-function 'run-at-time)
                     (lambda (time repeat fn &rest args)
                       (when (numberp time) (setq grace-armed time))
                       (apply orig-run-at-time time repeat fn args))))
            (funcall cleanup))
          (should (and (numberp grace-armed) (>= grace-armed 15.0)))
          (should-not romacs-live-test--run)
          (with-timeout (10 (error "Delayed-cleanup runner never exited"))
            (while (process-live-p proc) (accept-process-output nil 0.05)))
          (should (file-exists-p cleaned)))
      (when (get-buffer "*romacs-live-tests*") (kill-buffer "*romacs-live-tests*"))
      (delete-directory tree t))))

(defun romacs-live-test-wf--assert-wire (tbl)
  "Assert TBL fits under `romacs-mcp--output-limit' through `romacs-mcp--wire'."
  (let ((wire (romacs-mcp--wire (romacs-agent-rpc-result 1 (romacs-mcp--result tbl nil t)) t)))
    (should (cdr wire))
    (should (< (string-bytes (car wire)) romacs-mcp--output-limit))))

(ert-deftest romacs-live-test-large-cjk-failures-fast-and-preserves-evidence ()
  "1,000 long-named CJK failures stay fast, under MCP wire cap, and keep diagnostics."
  (let* ((cjk (make-string 3000 ?漢))
         (prefix (make-string 95 ?a))
         (names (cl-loop for i below 1000 collect (format "%s-huge-fail-%04d" prefix i)))
         (failures (cl-loop for name in names
                            collect (list :file "test/huge-tests.el" :test name
                                          :outcome "failed" :reason cjk :condition cjk :backtrace cjk
                                          :truncated nil :log "/tmp/huge.log")))
         (result (list :mode 'modern :tree "/tmp/wt" :spec '(:kind files) :modules nil :logs "/tmp/logs"
                       :seconds 1 :elapsed-ms 1000 :exit 1 :verdict "failed" :passed nil :broken nil
                       :no-suites nil :missing-modules nil :reason nil :warnings nil :partial nil
                       :counts '(:selected 1000 :started 1000 :completed 1000 :passed 0 :failed 1000
                                           :skipped 0 :failing-files 1 :timeouts 0 :incomplete 0)
                       :files '((:file "test/huge-tests.el" :status fail :tests "0/1000 skipped=0 1.0s"
                                       :reason nil :log "/tmp/huge.log"))
                       :failed names :failures failures :unstarted-files nil
                       :module-files (make-hash-table :test #'equal) :truncated nil))
         (t0 (float-time))
         (summary (romacs-live-test-summary result))
         (tbl (romacs-live-test-json-mcp-table result summary nil nil))
         (elapsed (- (float-time) t0))
         (kept (gethash "failures" tbl))
         (huge-sum-tbl (romacs-live-test-json-mcp-table result (make-string 120000 ?x) nil nil)))
    (should (< elapsed 0.5))
    (romacs-live-test-wf--assert-wire tbl)
    (should (string-match-p "\\+995 more" summary))
    (should (eq (gethash "truncated" tbl) t))
    (should (> (length kept) 0))
    (should (= (length (gethash "files" tbl)) 1))
    (let ((first (aref kept 0)))
      (should (stringp (gethash "condition" first)))
      (should (stringp (gethash "backtrace" first)))
      (should (<= (length (gethash "reason" first)) 164)))
    (should (> (length (gethash "failures" huge-sum-tbl)) 0))
    (should (= (length (gethash "files" huge-sum-tbl)) 1))
    (romacs-live-test-wf--assert-wire huge-sum-tbl)))

(ert-deftest romacs-live-test-non-passing-files-prioritized-in-envelope ()
  "Late adverse file rows (timeout/incomplete) survive envelope truncation ahead of passing rows."
  (let* ((passing (cl-loop for i below 200
                           collect (list :file (format "test/romacs/lisp/pass-suite-number-%03d-tests.el" i)
                                         :status 'pass :tests "5/5 skipped=0 0.2s"
                                         :reason nil :log (format "/tmp/logs/pass-%03d.log" i))))
         (timeout-row (list :file "test/romacs/lisp/zz-timed-out-tests.el"
                            :status 'timeout :tests "0/0 skipped=0 120.0s"
                            :reason "no result within 120s" :log "/tmp/logs/zz-timed-out.log"))
         (result (list :mode 'modern :tree "/tmp/wt" :spec '(:kind related) :modules nil :logs "/tmp/logs"
                       :seconds 120 :elapsed-ms 120000 :exit 1 :verdict "failed" :passed nil :broken nil
                       :no-suites nil :missing-modules nil :reason nil :warnings nil :partial nil
                       :counts '(:selected 1000 :started 1000 :completed 1000 :passed 1000 :failed 0
                                           :skipped 0 :failing-files 0 :timeouts 1 :incomplete 0)
                       :files (append passing (list timeout-row)) :failed nil :failures nil
                       :unstarted-files nil :module-files (make-hash-table :test #'equal) :truncated nil))
         (tbl (romacs-live-test-json-mcp-table result (romacs-live-test-summary result) nil nil))
         (rows (append (gethash "files" tbl) nil))
         (found (cl-find "test/romacs/lisp/zz-timed-out-tests.el" rows
                         :key (lambda (r) (gethash "file" r)) :test #'equal)))
    (should (eq (gethash "truncated" tbl) t))
    (should (< (length rows) 201))
    (should found)
    (should (equal (gethash "status" found) "timeout"))
    (should (equal (gethash "reason" found) "no result within 120s"))
    (should (equal (gethash "log" found) "/tmp/logs/zz-timed-out.log"))
    (romacs-live-test-wf--assert-wire tbl)))

(ert-deftest romacs-live-test-preserves-warnings-incomplete-reason-and-file-details ()
  "Valid JSON preserves cleanup warnings, incomplete explanations, and per-file reason/log."
  (let* ((run (list :mode 'modern :tree "/tmp/wt" :spec '(:kind related :related ("lisp/a.el"))
                    :modules nil :logs "/tmp/logs" :start (float-time) :caps '(:json t)))
         (pass-json (json-serialize
                     '((verdict . "passed") (exit . 0) (partial . :false) (reason . :null) (elapsed . 0.2)
                       (selected_files . 1) (completed_files . 1) (unstarted_files . []) (module_files . #s(hash-table))
                       (warnings . ["host 42 cleanup: ps scan failed"])
                       (counts . ((selected . 1) (started . 1) (completed . 1) (passed . 1) (failed . 0)
                                  (skipped . 0) (failing_files . 0) (timeouts . 0) (incomplete . 0)))
                       (files . [((file . "test/a-tests.el") (status . "pass") (elapsed . 0.2)
                                  (reason . :null) (log . "/tmp/logs/a.log")
                                  (counts . ((selected . 1) (started . 1) (completed . 1) (passed . 1) (failed . 0) (skipped . 0))))])
                       (failures . []))))
         (inc-json (json-serialize
                    '((verdict . "incomplete") (exit . 2) (partial . :false) (reason . :null) (elapsed . 0.3)
                      (selected_files . 1) (completed_files . 1) (unstarted_files . []) (module_files . #s(hash-table))
                      (counts . ((selected . 1) (started . 1) (completed . 1) (passed . 1) (failed . 0)
                                 (skipped . 0) (failing_files . 0) (timeouts . 0) (incomplete . 0)))
                      (files . [((file . "test/a-tests.el") (status . "incomplete") (elapsed . 0.3)
                                 (reason . "abnormal ERT process exit") (log . "/tmp/logs/a.log")
                                 (counts . ((selected . 1) (started . 1) (completed . 1) (passed . 1) (failed . 0) (skipped . 0))))])
                      (failures . []))))
         (r-pass (romacs-live-test-json-result run pass-json "ERT WARNING: stderr cleanup note\n" 0))
         (t-pass (romacs-live-test-json-mcp-table r-pass (romacs-live-test-summary r-pass) t nil))
         (r-inc (romacs-live-test-json-result run inc-json "ERT incomplete: no related suites for lisp/unmapped.el\n" 2))
         (t-inc (romacs-live-test-json-mcp-table r-inc (romacs-live-test-summary r-inc) nil nil)))
    (should (equal (append (gethash "warnings" t-pass) nil)
                   '("host 42 cleanup: ps scan failed" "stderr cleanup note")))
    (should (string-match-p "no related suites for lisp/unmapped.el" (gethash "summary" t-inc)))
    (let ((f0 (aref (gethash "files" t-inc) 0)))
      (should (equal (gethash "reason" f0) "abnormal ERT process exit"))
      (should (equal (gethash "log" f0) "/tmp/logs/a.log")))))

(provide 'romacs-live-test-workflow-tests)
;;; romacs-live-test-workflow-tests.el ends here
