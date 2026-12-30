;;; romacs-live-test-tests.el --- Running live Lisp's suites  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A fake tree's tools/test ert prints what the real runner prints for each
;; module it is given, so the run's plumbing (one runner a module, in
;; order; its lines parsed and shown; the result handed back) is tested
;; without a world or a host.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'romacs-live-test)
(require 'romacs-live-test-json)

(defvar romacs-live-ledger)

(defun romacs-live-test-tests--tree (script)
  "A fake Romacs tree whose tools/test ert runs the Python SCRIPT."
  (let* ((tree (file-name-as-directory (make-temp-file "romacs-live-test-" t)))
         (runner (expand-file-name "tools/test" tree)))
    (make-directory (file-name-directory runner) t)
    (with-temp-file runner
      (insert "import sys\nassert sys.argv[1] == 'ert'\n"
              "module = sys.argv[sys.argv.index('--module') + 1]\n" script))
    tree))

(defun romacs-live-test-tests--run (tree modules)
  "Run MODULES from TREE; the result, waiting for it."
  (let ((result :none) (romacs-live-test--run nil))
    (romacs-live-test-start tree modules (lambda (r) (setq result r)))
    (with-timeout (30 (error "The run did not end"))
      (while (eq result :none) (accept-process-output nil 0.05)))
    result))

(ert-deftest romacs-live-test-prefers-the-old-trees-runner ()
  "An older tools/test exists but has no ert subcommand."
  (let ((tree (romacs-live-test-tests--tree "sys.exit(2)\n")))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "tools/test-ert" tree)
            (insert "import sys\nassert sys.argv[1] == '--binary'\n"
                    "print('PASS       test/alpha-tests.el  1/1 skipped=0 0.1s')\n"))
          (should (romacs-live-test-passed-p (romacs-live-test-tests--run tree '("alpha")))))
      (delete-directory tree t))))

(ert-deftest romacs-live-test-runs-each-module-and-reads-the-runner ()
  (let* ((tree (romacs-live-test-tests--tree
                (concat "if module == 'alpha':\n"
                        "    print('ERT module=alpha files=1 selector=(not (tag :x)) jobs=4 timeout=600s host=/h')\n"
                        "    print('PASS       test/romacs/lisp/alpha-tests.el  3/3 skipped=0 0.1s')\n"
                        "    print('ERT complete: files=1 passed=3')\n"
                        "else:\n"
                        "    print('FAIL       test/romacs/lisp/beta-tests.el  1/2 skipped=0 0.1s')\n"
                        "    print('   FAILED  2/2  beta-breaks (0.01 sec) at x')\n"
                        "    print('1 unexpected results:')\n"
                        "    print('   FAILED  beta-breaks')\n"
                        "    print('ERT complete: files=1 failed=1')\n"
                        "    sys.exit(1)\n")))
         (buffer (get-buffer-create "*romacs-live-tests*")))
    (unwind-protect
        (let ((result (romacs-live-test-tests--run tree '("alpha" "beta"))))
          (should (equal (mapcar (lambda (f) (list (plist-get f :file) (plist-get f :status))) (plist-get result :files))
                         '(("test/romacs/lisp/alpha-tests.el" pass) ("test/romacs/lisp/beta-tests.el" fail))))
          (should (equal (plist-get result :failed) '("beta-breaks")))
          (should (string-match-p "1 of 2 suite files failed.*beta-breaks" (romacs-live-test-summary result)))
          (should (equal romacs-live-test-last result))
          (with-current-buffer buffer
            (should (= (line-number-at-pos) 2)) ; Its first card's title.
            (should (string-match-p "^alpha   ✓ passed  +1 file, 4 jobs\nPASS .*  3/3 0.1s\n" (buffer-string)))
            (should (string-match-p "^beta   ✗ 1 failed \nFAIL       .*\n           ✗ beta-breaks (0.01 sec) at x\nERT complete"
                                    (buffer-string)))
            (goto-char (point-min))
            (search-forward "FAIL ")
            (should (eq (get-text-property (match-beginning 0) 'face) 'romacs-live-test-fail))
            (should-not (get-text-property (search-forward "beta-tests.el") 'face))))
      (kill-buffer buffer)
      (delete-directory tree t))))

(ert-deftest romacs-live-test-counts-failures-by-module ()
  "A test of the same name failing in two libraries counts in both, and what a
failed suite's tests print themselves counts in none."
  (let ((tree (romacs-live-test-tests--tree
               (concat "print('FAIL       test/' + module + '-tests.el  0/1 skipped=0 0.1s')\n"
                       "print('timeout waiting for the server')\n"
                       "print('  failed to connect')\n"
                       "print('   FAILED  1/1  shared-name (0.01 sec) at x')\n"
                       "print('1 unexpected results:')\n"
                       "print('   FAILED  shared-name')\n"
                       "sys.exit(1)\n"))))
    (unwind-protect
        (let ((result (romacs-live-test-tests--run tree '("alpha" "beta"))))
          (should (equal (mapcar (lambda (f) (plist-get f :file)) (plist-get result :files))
                         '("test/alpha-tests.el" "test/beta-tests.el")))
          (should (equal (plist-get result :failed) '("shared-name")))
          (with-current-buffer "*romacs-live-tests*"
            (should (string-match-p "^alpha   ✗ 1 failed" (buffer-string)))
            (should (string-match-p "^beta   ✗ 1 failed" (buffer-string)))
            (should (= (how-many "✗ shared-name" (point-min) (point-max)) 2))))
      (when (get-buffer "*romacs-live-tests*") (kill-buffer "*romacs-live-tests*"))
      (delete-directory tree t))))

(ert-deftest romacs-live-test-keeps-a-marker-only-for-the-head-in-use ()
  (let ((tree (romacs-live-test-tests--tree "print('one')\nprint('two')\nprint('three')\n"))
        (append (symbol-function 'romacs-live-test--append)) (run nil) (markers 0))
    (unwind-protect
        (cl-letf (((symbol-function 'romacs-live-test--append)
                   (lambda (&rest args)
                     (setq run (or run romacs-live-test--run))
                     (let ((at (apply append args))) (when (markerp at) (cl-incf markers)) at))))
          (romacs-live-test-tests--run tree '("alpha"))
          (should (<= markers 1))
          (should-not (marker-buffer (plist-get run :head))))
      (when (get-buffer "*romacs-live-tests*") (kill-buffer "*romacs-live-tests*"))
      (delete-directory tree t))))

(ert-deftest romacs-live-test-a-run-over-at-once-may-lose-its-buffer ()
  (let ((tree (romacs-live-test-tests--tree "")) (romacs-live-test--run nil) (result nil))
    (unwind-protect
        (cl-letf (((symbol-function 'romacs-live-test--launch) (lambda (&rest _) (error "No runner"))))
          (romacs-live-test-start tree '("alpha")
                                  (lambda (r) (setq result r) (kill-buffer "*romacs-live-tests*")))
          (should result))
      (when (get-buffer "*romacs-live-tests*") (kill-buffer "*romacs-live-tests*"))
      (delete-directory tree t))))

(ert-deftest romacs-live-test-only-counts-and-times-are-dim ()
  (cl-flet ((dim (line) (let ((shown (romacs-live-test--styled line)))
                          (apply #'concat (seq-map-indexed
                                           (lambda (char i)
                                             (if (eq (get-text-property i 'face shown) 'romacs-live-test-dim) (string char) ""))
                                           shown)))))
    (should (equal (dim "   FAILED  1/4  draws-3-surfaces (0.001 sec) at 3surfaces.el:4") " (0.001 sec)"))
    (should (equal (dim "   FAILED  draws at 3surfaces.el:4") ""))
    (should (equal (dim "FAIL       test/5 skipped-tests.el  1/4 skipped=2 2.5s") "  2 skipped  2.5s"))))

(ert-deftest romacs-live-test-says-when-no-suite-ran ()
  (let ((tree (romacs-live-test-tests--tree "print('tools/test ert: error: No suites selected', file=sys.stderr)\nsys.exit(2)\n")))
    (unwind-protect
        (let ((result (romacs-live-test-tests--run tree '("none"))))
          (should-not (plist-get result :files))
          (should (equal (romacs-live-test-summary result) "No suite ran for none")))
      (delete-directory tree t))))

(ert-deftest romacs-live-test-a-failing-runner-is-no-pass ()
  ;; tools/test ert prints PASS rows for a suite whose tests were all skipped
  ;; and still exits 1: the exit decides.
  (let ((tree (romacs-live-test-tests--tree
               "print('PASS       test/romacs/lisp/alpha-tests.el  0/0 skipped=3 0.1s')\nsys.exit(1)\n")))
    (unwind-protect
        (let ((result (romacs-live-test-tests--run tree '("alpha"))))
          (should-not (romacs-live-test-passed-p result))
          (should (string-match-p "runner failed for alpha" (romacs-live-test-summary result))))
      (delete-directory tree t))))

(ert-deftest romacs-live-test-a-runner-error-is-no-missing-suite ()
  ;; Exit 2 is also the runner refusing its arguments: only its own word
  ;; makes a library one with no suites.
  (let ((tree (romacs-live-test-tests--tree
               (concat "if module == 'odd':\n"
                       "    print('tools/test ert: error: argument --module: expected one argument', file=sys.stderr)\n"
                       "    sys.exit(2)\n"
                       "if module == 'none':\n"
                       "    print('tools/test ert: error: No suites selected; tools/test ert --list names the modules', file=sys.stderr)\n"
                       "    sys.exit(2)\n"
                       "print('PASS       test/romacs/lisp/alpha-tests.el  1/1 skipped=0 0.1s')\n"))))
    (unwind-protect
        (progn
          (should-not (romacs-live-test-passed-p (romacs-live-test-tests--run tree '("odd" "alpha"))))
          (should (romacs-live-test-passed-p (romacs-live-test-tests--run tree '("none" "alpha"))))
          (should-error (romacs-live-test-start tree '("-foo") #'ignore) :type 'user-error))
      (delete-directory tree t))))

(ert-deftest romacs-live-test-the-runner-sees-the-trees-lisp-and-no-selection ()
  (let ((tree (romacs-live-test-tests--tree
               (concat "import os\n"
                       "ok = os.environ.get('ROMACS_LISP_DIR', '').endswith('/lisp') and 'TEST_FILES' not in os.environ"
                       " and 'SELECTOR' not in os.environ\n"
                       "print(('PASS' if ok else 'FAIL') + '       test/romacs/lisp/alpha-tests.el  1/1 skipped=0 0.1s')\n"
                       "sys.exit(0 if ok else 1)\n")))
        (process-environment (append '("TEST_FILES=elsewhere-tests.el" "SELECTOR=t" "ROMACS_LISP_DIR=/base/lisp")
                                     process-environment)))
    (unwind-protect
        (should (romacs-live-test-passed-p (romacs-live-test-tests--run tree '("alpha"))))
      (delete-directory tree t))))

(ert-deftest romacs-live-test-a-bad-name-reserves-nothing-and-a-busy-run-keeps-its-report ()
  (let ((tree (romacs-live-test-tests--tree "print('x')\n"))
        (romacs-live-test--run nil))
    (unwind-protect
        (progn
          (should-error (romacs-live-test-start tree '(42) #'ignore) :type 'user-error)
          (should-not romacs-live-test--run)
          (with-current-buffer (get-buffer-create "*romacs-live-tests*")
            (let ((inhibit-read-only t)) (erase-buffer) (insert "the running report")))
          (let ((romacs-live-test--run '(:busy t)))
            (should-error (romacs-live-test-start tree '("alpha") #'ignore) :type 'user-error))
          (should (equal (with-current-buffer "*romacs-live-tests*" (buffer-string)) "the running report")))
      (kill-buffer "*romacs-live-tests*")
      (delete-directory tree t))))

(ert-deftest romacs-live-test-takes-the-ledgers-libraries-and-a-real-tree ()
  (let ((romacs-live-ledger '(:entries ((:path "lisp/agents/romacs-agent-ui.el") (:path "/elsewhere/x.el")
                                        (:path "lisp/session/live/romacs-live.el")))))
    (should (equal (romacs-live-test-modules) '("romacs-agent-ui" "romacs-live"))))
  (should-error (romacs-live-test-start temporary-file-directory '("x") #'ignore) :type 'user-error))

(ert-deftest romacs-live-test-the-tool-answers-with-the-run ()
  (require 'romacs-mcp)
  (let* ((tree (romacs-live-test-tests--tree
                "print('PASS       test/romacs/lisp/alpha-tests.el  3/3 skipped=0 0.1s')\n"))
         (arguments (make-hash-table :test #'equal))
         (romacs-live-test--run nil))
    (unwind-protect
        (progn
          (puthash "worktree" tree arguments)
          (puthash "modules" ["alpha"] arguments)
          (let* ((poll (nth 1 (romacs-live-test-mcp arguments)))
                 (value nil))
            (with-timeout (30 (error "The tool did not answer"))
              (while (not (setq value (funcall poll))) (accept-process-output nil 0.05)))
            (let ((json (json-parse-string (json-serialize (car value)))))
              (should (eq (gethash "passed" json) t))
              (should (equal (gethash "file" (aref (gethash "files" json) 0)) "test/romacs/lisp/alpha-tests.el")))))
      (delete-directory tree t))))

;;; Modern single-process JSON runner tests

(defun romacs-live-test-tests--modern-tree (script &optional no-allow-missing)
  "Create a fake modern Romacs tree whose tools/test ert runs Python SCRIPT.
When NO-ALLOW-MISSING is non-nil, omit `--allow-missing-modules' (Batch 1)."
  (let* ((tree (file-name-as-directory (make-temp-file "romacs-live-test-modern-" t)))
         (tool (expand-file-name "tools/test" tree))
         (runner (expand-file-name "tools/lib/ert_runner.py" tree)))
    (make-directory (file-name-directory runner) t)
    (with-temp-file runner
      (insert "parser.add_argument('--json', action='store_true')\n")
      (unless no-allow-missing
        (insert "parser.add_argument('--allow-missing-modules', action='store_true')\n")))
    (with-temp-file tool
      (insert "import json, os, pathlib, sys\nassert sys.argv[1] == 'ert'\n"
              "count = pathlib.Path(os.environ['ROMACS_RUNTIME_ROOT']) / 'invocations.txt'\n"
              "with count.open('a') as f: f.write(json.dumps(sys.argv[2:]) + '\\n')\n"
              "def mkrow(f, st='pass', sel=1, stn=None, comp=None, p=1, fl=0, sk=0, log=None):\n"
              "    c = dict(selected=sel, started=sel if stn is None else stn, completed=sel if comp is None else comp, passed=p, failed=fl, skipped=sk)\n"
              "    r = dict(file=f, status=st, elapsed=0.1, counts=c)\n"
              "    if log: r['log'] = log\n"
              "    return r\n"
              "def emit(files, code=0, verdict='passed', failures=(), mf=None, reason=None, partial=False, unstarted=(), sel_files=None):\n"
              "    ks = ('selected', 'started', 'completed', 'passed', 'failed', 'skipped')\n"
              "    cnt = {k: sum(r['counts'][k] for r in files) for k in ks}\n"
              "    cnt.update(failing_files=sum(r['status']=='fail' for r in files), timeouts=sum(r['status']=='timeout' for r in files), incomplete=sum(r['status']=='incomplete' for r in files))\n"
              "    out = dict(verdict=verdict, exit=code, partial=partial, reason=reason, elapsed=0.1, selected_files=len(files) if sel_files is None else sel_files,\n"
              "               completed_files=len(files), unstarted_files=list(unstarted), module_files=mf or {}, counts=cnt, files=files, failures=list(failures))\n"
              "    print(json.dumps(out)); sys.exit(code)\n"
              script))
    tree))

(defun romacs-live-test-tests--args (&rest pairs)
  "Build an `equal' MCP arguments hash table from alternating PAIRS."
  (let ((table (make-hash-table :test #'equal)))
    (while pairs (puthash (pop pairs) (pop pairs) table))
    table))

(defun romacs-live-test-tests--mcp-run (arguments)
  "Run `romacs-live-test-mcp' on ARGUMENTS, waiting for its parsed JSON."
  (require 'romacs-mcp)
  (let* ((deferred (romacs-live-test-mcp arguments))
         (poll (nth 1 deferred))
         (value nil))
    (with-timeout (30 (error "Modern MCP run did not answer"))
      (while (not (setq value (funcall poll))) (accept-process-output nil 0.05)))
    (json-parse-string (json-serialize (car value) :false-object :false :null-object :null)
                       :object-type 'hash-table :array-type 'array :null-object :null :false-object :false)))

(defun romacs-live-test-tests--invocations (tree)
  "Return list of argv vectors recorded by the fake modern runner in TREE."
  (let ((file (expand-file-name "invocations.txt" tree)))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (mapcar (lambda (line) (json-parse-string line :array-type 'list))
                (split-string (buffer-string) "\n" t))))))

(ert-deftest romacs-live-test-modern-multi-module-union-and-missing ()
  "Multi-module runs invoke the runner once with `--allow-missing-modules'."
  (let ((tree (romacs-live-test-tests--modern-tree
               (concat
                "mods = [sys.argv[i + 1] for i in range(len(sys.argv)) if sys.argv[i] == '--module']\n"
                "assert '--json' in sys.argv and '--allow-missing-modules' in sys.argv\n"
                "assert '--jobs' not in sys.argv\n"
                "if mods == ['none', 'alpha']:\n"
                "    out = dict(verdict='passed', exit=0, partial=False, reason=None, elapsed=0.25,\n"
                "               selected_files=1, completed_files=1, unstarted_files=[],\n"
                "               module_files={'none': [], 'alpha': ['test/alpha-tests.el']},\n"
                "               counts=dict(selected=2, started=2, completed=2, passed=2, failed=0, skipped=0, failing_files=0, timeouts=0, incomplete=0),\n"
                "               files=[dict(file='test/alpha-tests.el', status='pass', elapsed=0.2, log='/tmp/a.log',\n"
                "                           counts=dict(selected=2, started=2, completed=2, passed=2, failed=0, skipped=0))],\n"
                "               failures=[])\n"
                "    print(json.dumps(out)); sys.exit(0)\n"
                "if mods == ['odd', 'alpha']:\n"
                "    out = dict(verdict='failed', exit=1, partial=False, reason=None, elapsed=0.3,\n"
                "               selected_files=2, completed_files=2, unstarted_files=[],\n"
                "               module_files={'odd': ['test/odd-tests.el'], 'alpha': ['test/alpha-tests.el']},\n"
                "               counts=dict(selected=2, started=2, completed=2, passed=1, failed=1, skipped=0, failing_files=1, timeouts=0, incomplete=0),\n"
                "               files=[dict(file='test/odd-tests.el', status='fail', elapsed=0.1, log='/tmp/odd.log',\n"
                "                           counts=dict(selected=1, started=1, completed=1, passed=0, failed=1, skipped=0)),\n"
                "                      dict(file='test/alpha-tests.el', status='pass', elapsed=0.1, log='/tmp/a.log',\n"
                "                           counts=dict(selected=1, started=1, completed=1, passed=1, failed=0, skipped=0))],\n"
                "               failures=[dict(file='test/odd-tests.el', test='odd-breaks', outcome='failed', reason='boom')])\n"
                "    print(json.dumps(out)); sys.exit(1)\n"
                "if mods == ['romacs-live-tour-none']:\n"
                "    out = dict(verdict='incomplete', exit=2, partial=False, reason='No suites selected', elapsed=0.05,\n"
                "               selected_files=0, completed_files=0, unstarted_files=[],\n"
                "               module_files={'romacs-live-tour-none': []},\n"
                "               counts=dict(selected=0, started=0, completed=0, passed=0, failed=0, skipped=0, failing_files=0, timeouts=0, incomplete=0),\n"
                "               files=[], failures=[])\n"
                "    print(json.dumps(out)); sys.exit(2)\n"
                "out = dict(verdict='incomplete', exit=2, partial=False, reason='Prebuilt host missing', elapsed=0.05,\n"
                "           selected_files=1, completed_files=0, unstarted_files=['test/alpha-tests.el'],\n"
                "           module_files={'alpha': ['test/alpha-tests.el']},\n"
                "           counts=dict(selected=0, started=0, completed=0, passed=0, failed=0, skipped=0, failing_files=0, timeouts=0, incomplete=0),\n"
                "           files=[], failures=[])\n"
                "print(json.dumps(out)); sys.exit(2)\n")))
        (romacs-live-test--run nil)
        (romacs-live-test-jobs nil))
    (unwind-protect
        (progn
          (let ((json (romacs-live-test-tests--mcp-run
                       (romacs-live-test-tests--args "worktree" tree "modules" ["none" "alpha"]))))
            (should (= (length (romacs-live-test-tests--invocations tree)) 1))
            (should (eq (gethash "passed" json) t))
            (should (= (gethash "exit" json) 0))
            (should (equal (gethash "verdict" json) "passed"))
            (should (equal (append (gethash "missingModules" json) nil) '("none")))
            (should (string-match-p "no suites for none" (gethash "summary" json)))
            (with-current-buffer "*romacs-live-tests*"
              (should (= (line-number-at-pos) 2))
              (should (string-match-p "^none   no suites" (buffer-string)))
              (should (string-match-p "^alpha   ✓ passed" (buffer-string)))
              (should (string-match-p "^PASS       test/alpha-tests.el" (buffer-string)))))
          (let ((json (romacs-live-test-tests--mcp-run
                       (romacs-live-test-tests--args "worktree" tree "modules" ["odd" "alpha"]))))
            (should (eq (gethash "passed" json) :false))
            (should (= (gethash "exit" json) 1))
            (should (equal (gethash "verdict" json) "failed")))
          (let ((json (romacs-live-test-tests--mcp-run
                       (romacs-live-test-tests--args "worktree" tree "modules" ["romacs-live-tour-none"]))))
            (should (eq (gethash "passed" json) :false))
            (should (= (gethash "exit" json) 2))
            (should (equal (gethash "summary" json) "No suite ran for romacs-live-tour-none")))
          (let ((json (romacs-live-test-tests--mcp-run
                       (romacs-live-test-tests--args "worktree" tree "modules" ["alpha"]))))
            (should (eq (gethash "passed" json) :false))
            (should (= (gethash "exit" json) 2))
            (should (string-match-p "Prebuilt host missing" (gethash "summary" json)))
            (should-not (string-prefix-p "No suite ran" (gethash "summary" json)))))
      (when (get-buffer "*romacs-live-tests*") (kill-buffer "*romacs-live-tests*"))
      (delete-directory tree t))))

(ert-deftest romacs-live-test-modern-selections-env-and-validation ()
  "Selections, `:false' values, env scrubbing and pre-reservation validation."
  (let ((tree (romacs-live-test-tests--modern-tree
               (concat
                "if '--changed' in sys.argv:\n"
                "    for k in ('GIT_DIR', 'GIT_WORK_TREE', 'GIT_INDEX_FILE', 'MODULE', 'TEST_FILES', 'SELECTOR'):\n"
                "        assert k not in os.environ, k\n"
                "assert os.environ['ROMACS_LISP_DIR'].endswith('/lisp')\n"
                "out = dict(verdict='passed', exit=0, partial=False, reason=None, elapsed=0.1,\n"
                "           selected_files=1, completed_files=1, unstarted_files=[], module_files={},\n"
                "           counts=dict(selected=1, started=1, completed=1, passed=1, failed=0, skipped=0, failing_files=0, timeouts=0, incomplete=0),\n"
                "           files=[dict(file='test/a-tests.el', status='pass', elapsed=0.1,\n"
                "                       counts=dict(selected=1, started=1, completed=1, passed=1, failed=0, skipped=0))],\n"
                "           failures=[])\n"
                "print(json.dumps(out))\n")))
        (legacy-tree (romacs-live-test-tests--tree
                      "print('PASS       test/a-tests.el  1/1 skipped=0 0.1s')\n"))
        (process-environment (append '("GIT_DIR=/bad" "GIT_WORK_TREE=/bad" "GIT_INDEX_FILE=/bad"
                                       "MODULE=x" "TEST_FILES=y" "SELECTOR=z")
                                     process-environment))
        (romacs-live-test--run nil)
        (romacs-live-ledger '(:entries ((:path "lisp/session/live/alpha.el")))))
    (unwind-protect
        (progn
          (let ((json (romacs-live-test-tests--mcp-run
                       (romacs-live-test-tests--args
                        "worktree" tree "changed" t "base" "main" "transitive" t
                        "selector" "(tag :fast)" "failFast" t "jobs" 3 "binary" "bin/fake-host"))))
            (should (eq (gethash "passed" json) t))
            (let ((argv (car (last (romacs-live-test-tests--invocations tree)))))
              (should (member "--changed" argv))
              (should (equal (cadr (member "--base" argv)) "main"))
              (should (member "--transitive" argv))
              (should (equal (cadr (member "--selector" argv)) "(tag :fast)"))
              (should (member "--fail-fast" argv))
              (should (equal (cadr (member "--jobs" argv)) "3"))
              (should (equal (cadr (member "--binary" argv)) (expand-file-name "bin/fake-host" tree)))))
          (should (eq (gethash "passed"
                               (romacs-live-test-tests--mcp-run
                                (romacs-live-test-tests--args "worktree" tree "related" ["lisp/a.el"] "transitive" t)))
                      t))
          (let ((argv (car (last (romacs-live-test-tests--invocations tree)))))
            (should (equal (cadr (member "--related" argv)) (expand-file-name "lisp/a.el" tree)))
            (should (member "--transitive" argv)))
          (should (eq (gethash "passed"
                               (romacs-live-test-tests--mcp-run
                                (romacs-live-test-tests--args "worktree" tree "files" ["test/a-tests.el"] "transitive" :false)))
                      t))
          (should (eq (gethash "passed"
                               (romacs-live-test-tests--mcp-run
                                (romacs-live-test-tests--args "worktree" tree "changed" :false "failFast" :false)))
                      t))
          (should (eq (gethash "passed"
                               (romacs-live-test-tests--mcp-run
                                (romacs-live-test-tests--args "worktree" legacy-tree "modules" ["alpha"]
                                                              "changed" :false "transitive" :false "failFast" :false)))
                      t))
          (with-current-buffer (get-buffer-create "*romacs-live-tests*")
            (let ((inhibit-read-only t)) (erase-buffer) (insert "preserved")))
          (dolist (bad (list (romacs-live-test-tests--args "worktree" tree "modules" [])
                             (romacs-live-test-tests--args "worktree" tree "related" [])
                             (romacs-live-test-tests--args "worktree" tree "files" [])
                             (romacs-live-test-tests--args "worktree" tree "modules" ["a"] "changed" t)
                             (romacs-live-test-tests--args "worktree" tree "related" ["lisp/a.el"] "files" ["test/a-tests.el"])
                             (romacs-live-test-tests--args "worktree" tree "base" "main")
                             (romacs-live-test-tests--args "worktree" tree "changed" :false "base" "main")
                             (romacs-live-test-tests--args "worktree" tree "files" ["test/a-tests.el"] "transitive" t)
                             (romacs-live-test-tests--args "worktree" tree "modules" ["a"] "jobs" 0)
                             (romacs-live-test-tests--args "worktree" tree "modules" ["a"] "binary" "")
                             (romacs-live-test-tests--args "worktree" tree "files" [""])
                             (romacs-live-test-tests--args "worktree" legacy-tree "changed" t)
                             (romacs-live-test-tests--args "worktree" legacy-tree "modules" ["a"] "selector" "t")
                             (romacs-live-test-tests--args "worktree" legacy-tree "modules" ["a"] "failFast" t)
                             (romacs-live-test-tests--args "worktree" legacy-tree "modules" ["a"] "binary" "/bin/true")))
            (should-error (romacs-live-test-mcp bad) :type 'user-error)
            (should-not romacs-live-test--run))
          (should (equal (with-current-buffer "*romacs-live-tests*" (buffer-string)) "preserved")))
      (when (get-buffer "*romacs-live-tests*") (kill-buffer "*romacs-live-tests*"))
      (delete-directory tree t)
      (delete-directory legacy-tree t))))

(ert-deftest romacs-live-test-modern-stderr-and-malformed-json ()
  "Stderr noise never corrupts valid JSON; malformed JSON fails once without legacy fallback."
  (let ((tree (romacs-live-test-tests--modern-tree
               (concat
                "mode = sys.argv[sys.argv.index('--module') + 1]\n"
                "print('ERT WARNING: noisy stderr notice', file=sys.stderr)\n"
                "if mode == 'noisy':\n"
                "    out = dict(verdict='passed', exit=0, partial=False, reason=None, elapsed=0.1,\n"
                "               selected_files=1, completed_files=1, unstarted_files=[],\n"
                "               module_files={'noisy': ['test/n-tests.el']},\n"
                "               counts=dict(selected=1, started=1, completed=1, passed=1, failed=0, skipped=0, failing_files=0, timeouts=0, incomplete=0),\n"
                "               files=[dict(file='test/n-tests.el', status='pass', elapsed=0.1,\n"
                "                           counts=dict(selected=1, started=1, completed=1, passed=1, failed=0, skipped=0))],\n"
                "               failures=[])\n"
                "    print(json.dumps(out)); sys.exit(0)\n"
                "if mode == 'broken':\n"
                "    print('{not-valid-json'); sys.exit(0)\n"
                "out = dict(verdict='passed', exit=0, partial=False, reason=None, elapsed=0.1,\n"
                "           selected_files=1, completed_files=1, unstarted_files=[], module_files={},\n"
                "           counts=dict(selected=1, started=1, completed=1, passed=1, failed=0, skipped=0, failing_files=0, timeouts=0, incomplete=0),\n"
                "           files=[dict(file='test/x-tests.el', status='pass', elapsed=0.1,\n"
                "                       counts=dict(selected=1, started=1, completed=1, passed=1, failed=0, skipped=0))],\n"
                "           failures=[])\n"
                "print(json.dumps(out)); sys.exit(1)\n")))
        (romacs-live-test--run nil))
    (unwind-protect
        (progn
          (let ((json (romacs-live-test-tests--mcp-run
                       (romacs-live-test-tests--args "worktree" tree "modules" ["noisy"]))))
            (should (eq (gethash "passed" json) t)))
          (let* ((before (length (romacs-live-test-tests--invocations tree)))
                 (json (romacs-live-test-tests--mcp-run
                        (romacs-live-test-tests--args "worktree" tree "modules" ["broken"]))))
            (should (= (- (length (romacs-live-test-tests--invocations tree)) before) 1))
            (should (eq (gethash "passed" json) :false))
            (should (equal (gethash "verdict" json) "incomplete")))
          (let ((json (romacs-live-test-tests--mcp-run
                       (romacs-live-test-tests--args "worktree" tree "modules" ["mismatch"]))))
            (should (eq (gethash "passed" json) :false))
            (should (equal (gethash "verdict" json) "incomplete"))))
      (when (get-buffer "*romacs-live-tests*") (kill-buffer "*romacs-live-tests*"))
      (delete-directory tree t))))

(ert-deftest romacs-live-test-modern-verdicts-and-contradictory-pass-rejection ()
  "Authoritative verdicts accept expected-fail/skip+pass and reject contradictory pass payloads."
  (let ((tree (romacs-live-test-tests--modern-tree
               (concat
                "mode = sys.argv[sys.argv.index('--module') + 1]\n"
                "ok_row = dict(file='test/a-tests.el', status='pass', elapsed=0.1,\n"
                "              counts=dict(selected=1, started=1, completed=1, passed=1, failed=0, skipped=0))\n"
                "base = dict(verdict='passed', exit=0, partial=False, reason=None, elapsed=0.1,\n"
                "            selected_files=1, completed_files=1, unstarted_files=[], module_files={mode: ['test/a-tests.el']},\n"
                "            counts=dict(selected=1, started=1, completed=1, passed=1, failed=0, skipped=0, failing_files=0, timeouts=0, incomplete=0),\n"
                "            files=[ok_row], failures=[])\n"
                "if mode == 'expected-fail':\n"
                "    base['counts'] = dict(selected=2, started=2, completed=2, passed=0, failed=1, skipped=1, failing_files=0, timeouts=0, incomplete=0)\n"
                "    base['files'] = [dict(file='test/a-tests.el', status='pass', elapsed=0.1, counts=dict(selected=1, started=1, completed=1, passed=0, failed=1, skipped=0)),\n"
                "                     dict(file='test/b-tests.el', status='skip', elapsed=0.1, counts=dict(selected=1, started=1, completed=1, passed=0, failed=0, skipped=1)),\n"
                "                     dict(file='test/c-tests.el', status='empty', elapsed=0.0, counts=dict(selected=0, started=0, completed=0, passed=0, failed=0, skipped=0))]\n"
                "    base['selected_files'] = base['completed_files'] = 3\n"
                "    print(json.dumps(base)); sys.exit(0)\n"
                "if mode == 'unexpected-pass':\n"
                "    base.update(verdict='failed', exit=1,\n"
                "                counts=dict(selected=1, started=1, completed=1, passed=1, failed=0, skipped=0, failing_files=1, timeouts=0, incomplete=0),\n"
                "                files=[dict(file='test/a-tests.el', status='fail', elapsed=0.1, counts=dict(selected=1, started=1, completed=1, passed=1, failed=0, skipped=0))],\n"
                "                failures=[dict(file='test/a-tests.el', test='upass', outcome='passed', reason='unexpected passed')])\n"
                "    print(json.dumps(base)); sys.exit(1)\n"
                "if mode == 'all-skipped':\n"
                "    base.update(verdict='incomplete', exit=2,\n"
                "                counts=dict(selected=2, started=2, completed=2, passed=0, failed=0, skipped=2, failing_files=0, timeouts=0, incomplete=0),\n"
                "                files=[dict(file='test/a-tests.el', status='skip', elapsed=0.1, counts=dict(selected=2, started=2, completed=2, passed=0, failed=0, skipped=2))])\n"
                "    print(json.dumps(base)); sys.exit(2)\n"
                "if mode == 'fail-fast':\n"
                "    base.update(verdict='failed', exit=1, partial=True, unstarted_files=['test/b-tests.el'],\n"
                "                selected_files=2, completed_files=1, module_files={mode: ['test/a-tests.el', 'test/b-tests.el']},\n"
                "                counts=dict(selected=1, started=1, completed=1, passed=0, failed=1, skipped=0, failing_files=1, timeouts=0, incomplete=0),\n"
                "                files=[dict(file='test/a-tests.el', status='fail', elapsed=0.1, counts=dict(selected=1, started=1, completed=1, passed=0, failed=1, skipped=0))],\n"
                "                failures=[dict(file='test/a-tests.el', test='ff-fail', outcome='failed', reason='boom')])\n"
                "    print(json.dumps(base)); sys.exit(1)\n"
                "if mode == 'bad-zero-files':\n"
                "    base.update(selected_files=0, completed_files=0, files=[])\n"
                "elif mode == 'bad-unstarted':\n"
                "    base.update(unstarted_files=['test/b-tests.el'])\n"
                "elif mode == 'bad-partial':\n"
                "    base.update(partial=True)\n"
                "elif mode == 'bad-failing-row':\n"
                "    base['files'] = [dict(file='test/a-tests.el', status='fail', elapsed=0.1, counts=dict(selected=1, started=1, completed=1, passed=0, failed=1, skipped=0))]\n"
                "elif mode == 'bad-incomplete-count':\n"
                "    base['counts']['incomplete'] = 1\n"
                "elif mode == 'bad-all-skipped-pass':\n"
                "    base['counts']['skipped'] = base['counts']['selected']\n"
                "elif mode == 'bad-selected-mismatch':\n"
                "    base.update(selected_files=2, completed_files=1)\n"
                "elif mode == 'bad-unstarted-row':\n"
                "    zero = dict(selected=1, started=0, completed=0, passed=0, failed=0, skipped=0)\n"
                "    base['counts'] = dict(zero, failing_files=0, timeouts=0, incomplete=0)\n"
                "    base['files'] = [dict(file='test/a-tests.el', status='pass', elapsed=0.1, counts=zero)]\n"
                "elif mode == 'bad-empty-row-vs-agg':\n"
                "    base['files'] = [dict(file='test/a-tests.el', status='empty', elapsed=0.0,\n"
                "                          counts=dict(selected=0, started=0, completed=0, passed=0, failed=0, skipped=0))]\n"
                "print(json.dumps(base)); sys.exit(0)\n")))
        (romacs-live-test--run nil))
    (unwind-protect
        (progn
          (should (eq (gethash "passed" (romacs-live-test-tests--mcp-run
                                         (romacs-live-test-tests--args "worktree" tree "modules" ["expected-fail"]))) t))
          (should (eq (gethash "passed" (romacs-live-test-tests--mcp-run
                                         (romacs-live-test-tests--args "worktree" tree "modules" ["unexpected-pass"]))) :false))
          (should (eq (gethash "passed" (romacs-live-test-tests--mcp-run
                                         (romacs-live-test-tests--args "worktree" tree "modules" ["all-skipped"]))) :false))
          (let ((ff (romacs-live-test-tests--mcp-run
                     (romacs-live-test-tests--args "worktree" tree "modules" ["fail-fast"] "failFast" t))))
            (should (eq (gethash "passed" ff) :false))
            (should (eq (gethash "partial" ff) t))
            (should (equal (gethash "unstartedFiles" ff) ["test/b-tests.el"]))
            (with-current-buffer "*romacs-live-tests*"
              (should (string-match-p "UNSTARTED  test/b-tests.el" (buffer-string)))))
          (dolist (bad '("bad-zero-files" "bad-unstarted" "bad-partial" "bad-failing-row"
                         "bad-incomplete-count" "bad-all-skipped-pass" "bad-selected-mismatch"
                         "bad-unstarted-row" "bad-empty-row-vs-agg"))
            (let ((json (romacs-live-test-tests--mcp-run
                         (romacs-live-test-tests--args "worktree" tree "modules" (vector bad)))))
              (should (eq (gethash "passed" json) :false))
              (should (equal (gethash "verdict" json) "incomplete")))))
      (when (get-buffer "*romacs-live-tests*") (kill-buffer "*romacs-live-tests*"))
      (delete-directory tree t))))

(ert-deftest romacs-live-test-modern-shared-failure-and-envelope-bounds ()
  "Distinct file failures render on both cards; oversized backtraces and file/failed lists stay < 131,072 wire bytes."
  (require 'romacs-mcp)
  (let ((tree (romacs-live-test-tests--modern-tree
               (concat
                "mode = sys.argv[sys.argv.index('--module') + 1]\n"
                "if mode == 'shared':\n"
                "    out = dict(verdict='failed', exit=1, partial=False, reason=None, elapsed=0.2,\n"
                "               selected_files=2, completed_files=2, unstarted_files=[],\n"
                "               module_files={'shared': ['test/a-tests.el'], 'other': ['test/b-tests.el']},\n"
                "               counts=dict(selected=2, started=2, completed=2, passed=0, failed=2, skipped=0, failing_files=2, timeouts=0, incomplete=0),\n"
                "               files=[dict(file='test/a-tests.el', status='fail', elapsed=0.1, log='/tmp/a.log',\n"
                "                           counts=dict(selected=1, started=1, completed=1, passed=0, failed=1, skipped=0)),\n"
                "                      dict(file='test/b-tests.el', status='fail', elapsed=0.1, log='/tmp/b.log',\n"
                "                           counts=dict(selected=1, started=1, completed=1, passed=0, failed=1, skipped=0))],\n"
                "               failures=[dict(file='test/a-tests.el', test='shared-name', outcome='failed', reason='err-a',\n"
                "                              condition='(error \"a\")', backtrace='bt-a', truncated=True),\n"
                "                         dict(file='test/b-tests.el', test='shared-name', outcome='failed', reason='err-b',\n"
                "                              condition='(error \"b\")', backtrace='bt-b', truncated=False)])\n"
                "    print(json.dumps(out)); sys.exit(1)\n"
                "if mode == 'unicode-bt':\n"
                "    bt = ('\\\"\\\\\\u001b\\n😀' * 8000)\n"
                "    out = dict(verdict='failed', exit=1, partial=False, reason=None, elapsed=0.2,\n"
                "               selected_files=1, completed_files=1, unstarted_files=[], module_files={'unicode-bt': ['test/u-tests.el']},\n"
                "               counts=dict(selected=2, started=2, completed=2, passed=0, failed=2, skipped=0, failing_files=1, timeouts=0, incomplete=0),\n"
                "               files=[dict(file='test/u-tests.el', status='fail', elapsed=0.1, log='/tmp/u.log',\n"
                "                           counts=dict(selected=2, started=2, completed=2, passed=0, failed=2, skipped=0))],\n"
                "               failures=[dict(file='test/u-tests.el', test='u-1', outcome='failed', reason='r', condition=bt, backtrace=bt),\n"
                "                         dict(file='test/u-tests.el', test='u-2', outcome='failed', reason='r', condition=bt, backtrace=bt)])\n"
                "    print(json.dumps(out)); sys.exit(1)\n"
                "files = [dict(file=f'test/romacs/lisp/very-long-suite-name-{i:04d}-tests.el', status='fail', elapsed=0.1,\n"
                "              counts=dict(selected=1, started=1, completed=1, passed=0, failed=1, skipped=0)) for i in range(1500)]\n"
                "fails = [dict(file=f'test/romacs/lisp/very-long-suite-name-{i:04d}-tests.el',\n"
                "              test=f'very-long-failing-test-name-{i:04d}', outcome='failed', reason='boom') for i in range(1500)]\n"
                "out = dict(verdict='failed', exit=1, partial=False, reason=None, elapsed=1.0,\n"
                "           selected_files=1500, completed_files=1500, unstarted_files=[], module_files={'huge-files': [r['file'] for r in files]},\n"
                "           counts=dict(selected=1500, started=1500, completed=1500, passed=0, failed=1500, skipped=0, failing_files=1500, timeouts=0, incomplete=0),\n"
                "           files=files, failures=fails)\n"
                "print(json.dumps(out)); sys.exit(1)\n")))
        (romacs-live-test--run nil))
    (unwind-protect
        (progn
          (let ((json (romacs-live-test-tests--mcp-run
                       (romacs-live-test-tests--args "worktree" tree "modules" ["shared" "other"]))))
            (should (equal (gethash "failed" json) ["shared-name"]))
            (should (= (length (gethash "failures" json)) 2))
            (should (equal (gethash "log" (aref (gethash "failures" json) 0)) "/tmp/a.log"))
            (should (equal (gethash "log" (aref (gethash "failures" json) 1)) "/tmp/b.log"))
            (should (eq (gethash "truncated" json) t))
            (with-current-buffer "*romacs-live-tests*"
              (should (= (how-many "✗ shared-name" (point-min) (point-max)) 2))))
          (dolist (case '("unicode-bt" "huge-files"))
            (let* ((json (romacs-live-test-tests--mcp-run
                          (romacs-live-test-tests--args "worktree" tree "modules" (vector case))))
                   (rpc (romacs-agent-rpc-result 1 (romacs-mcp--result json nil t)))
                   (wire (romacs-mcp--wire rpc t)))
              (should (cdr wire))
              (should (< (string-bytes (car wire)) romacs-mcp--output-limit))
              (should (eq (gethash "truncated" json) t))
              (should (eq (gethash "passed" json) :false))
              (should (= (gethash "exit" json) 1))
              (should (equal (gethash "verdict" json) "failed"))
              (should (stringp (gethash "summary" json)))
              (should (hash-table-p (gethash "counts" json)))
              (should (stringp (gethash "logs" json))))))
      (when (get-buffer "*romacs-live-tests*") (kill-buffer "*romacs-live-tests*"))
      (delete-directory tree t))))

(ert-deftest romacs-live-test-cancellation-and-stale-sentinel-isolation ()
  "Cancelling run 1 stops its process and cannot clobber run 2."
  (require 'romacs-mcp)
  (let ((tree (romacs-live-test-tests--modern-tree
               (concat "import time\nmode = sys.argv[sys.argv.index('--module') + 1]\n"
                       "if mode == 'slow': time.sleep(30)\n"
                       "emit([mkrow('test/fast-tests.el')], mf={mode: ['test/fast-tests.el']})\n")))
        (legacy-tree (romacs-live-test-tests--tree
                      (concat "import os, pathlib, time\n"
                              "p = pathlib.Path(os.environ['ROMACS_RUNTIME_ROOT']) / 'ran.txt'\n"
                              "with p.open('a') as f:\n"
                              "    f.write(module + '\\n')\n"
                              "    f.flush()\n"
                              "if module == 'first': time.sleep(30)\n")))
        (romacs-live-test--run nil))
    (unwind-protect
        (progn
          (let* ((d1 (romacs-live-test-mcp (romacs-live-test-tests--args "worktree" tree "modules" ["slow"])))
                 (poll1 (nth 1 d1)) (cleanup1 (nth 3 d1))
                 (proc1 (plist-get romacs-live-test--run :process)))
            (should (functionp cleanup1))
            (should (process-live-p proc1))
            (funcall cleanup1)
            (should-not romacs-live-test--run)
            (let ((json2 (romacs-live-test-tests--mcp-run
                          (romacs-live-test-tests--args "worktree" tree "modules" ["fast"]))))
              (accept-process-output nil 0.1)
              (should (eq (gethash "passed" json2) t))
              (should-not (funcall poll1))
              (should (equal (plist-get romacs-live-test-last :modules) '("fast")))
              (with-current-buffer "*romacs-live-tests*"
                (should (string-match-p "test/fast-tests.el" (buffer-string))))))
          ;; Legacy multi-module cancellation: verify module 1 started, then cancel before module 2.
          (let* ((d3 (romacs-live-test-mcp (romacs-live-test-tests--args "worktree" legacy-tree "modules" ["first" "second"])))
                 (cleanup3 (nth 3 d3))
                 (ran (expand-file-name "ran.txt" legacy-tree)))
            (with-timeout (10 (error "Legacy first module never started"))
              (while (not (and (file-readable-p ran)
                               (string-match-p "first" (with-temp-buffer (insert-file-contents ran) (buffer-string)))))
                (accept-process-output nil 0.05)))
            (funcall cleanup3)
            (accept-process-output nil 0.15)
            (should-not romacs-live-test--run)
            (let ((seen (with-temp-buffer (insert-file-contents ran) (buffer-string))))
              (should (string-match-p "\\`first\n\\'" seen)))))
      (when (get-buffer "*romacs-live-tests*") (kill-buffer "*romacs-live-tests*"))
      (delete-directory tree t)
      (delete-directory legacy-tree t))))

(ert-deftest romacs-live-test-mcp-schema-and-killed-buffer ()
  "Registered `romacs_live_test' schema is closed and tolerates a killed buffer."
  (require 'romacs-mcp-dev)
  (let ((romacs-mcp-tools nil) (romacs-live-test--run nil)
        (tree (romacs-live-test-tests--modern-tree "emit([mkrow('test/a-tests.el')], mf={'a': ['test/a-tests.el']})\n")))
    (unwind-protect
        (progn
          (romacs-mcp-enable-dev-tools)
          (let* ((tool (alist-get "romacs_live_test" romacs-mcp-tools nil nil #'equal))
                 (schema (plist-get tool :schema))
                 (props (gethash "properties" schema)))
            (should (eq (gethash "additionalProperties" schema) :false))
            (should (= (hash-table-count props) 12))
            (dolist (pair '(("instance" . "string") ("worktree" . "string") ("modules" . "array")
                            ("changed" . "boolean") ("base" . "string") ("related" . "array")
                            ("files" . "array") ("transitive" . "boolean") ("selector" . "string")
                            ("failFast" . "boolean") ("jobs" . "integer") ("binary" . "string")))
              (should (equal (gethash "type" (gethash (car pair) props)) (cdr pair))))
            (dolist (arr '("modules" "related" "files"))
              (should (equal (gethash "type" (gethash "items" (gethash arr props))) "string")))
            (should-error
             (romacs-mcp--call (romacs-live-test-tests--args
                                "name" "romacs_live_test"
                                "arguments" (romacs-live-test-tests--args "bogus" t)) t)
             :type 'romacs-mcp-protocol-error)
            (should-error
             (romacs-mcp--call (romacs-live-test-tests--args
                                "name" "romacs_live_test"
                                "arguments" (romacs-live-test-tests--args "jobs" "4")) t)
             :type 'romacs-mcp-protocol-error)
            (let* ((deferred (romacs-mcp--call (romacs-live-test-tests--args
                                                "name" "romacs_live_test"
                                                "arguments" (romacs-live-test-tests--args "worktree" tree "modules" ["a"])) t))
                   (poll (nth 1 deferred)) (value nil))
              (when (get-buffer "*romacs-live-tests*") (kill-buffer "*romacs-live-tests*"))
              (with-timeout (30 (error "Dispatched MCP call did not finish"))
                (while (not (setq value (funcall poll))) (accept-process-output nil 0.05)))
              (should (eq (gethash "passed" (car value)) t)))))
      (when (get-buffer "*romacs-live-tests*") (kill-buffer "*romacs-live-tests*"))
      (delete-directory tree t))))

(ert-deftest romacs-live-test-batch1-json-only-runner ()
  "Batch 1 `--json' runners stay modern and handle strict missing modules."
  (let ((tree (romacs-live-test-tests--modern-tree
               (concat
                "assert '--json' in sys.argv and '--allow-missing-modules' not in sys.argv\n"
                "mods = [sys.argv[i + 1] for i in range(len(sys.argv)) if sys.argv[i] == '--module']\n"
                "if '--file' in sys.argv: emit([mkrow('test/f-tests.el')])\n"
                "if 'subr-x' in mods:\n"
                "    mf = {m: ([] if m == 'subr-x' else [f'test/{m}-tests.el']) for m in mods}\n"
                "    emit([], code=2, verdict='incomplete', mf=mf,\n"
                "         reason='No suites for module(s) subr-x; make check-list names the modules')\n"
                "emit([mkrow(f'test/{m}-tests.el') for m in mods], mf={m: [f'test/{m}-tests.el'] for m in mods})\n")
               t))
        (romacs-live-test--run nil))
    (unwind-protect
        (progn
          (let ((json (romacs-live-test-tests--mcp-run
                       (romacs-live-test-tests--args "worktree" tree "files" ["test/f-tests.el"] "binary" "bin/host"))))
            (should (eq (gethash "passed" json) t))
            (let ((argv (car (last (romacs-live-test-tests--invocations tree)))))
              (should (equal (cadr (member "--binary" argv)) (expand-file-name "bin/host" tree)))
              (should-not (member "--allow-missing-modules" argv))))
          (let ((json (romacs-live-test-tests--mcp-run
                       (romacs-live-test-tests--args "worktree" tree "modules" ["alpha" "beta"]))))
            (should (eq (gethash "passed" json) t))
            (should (= (gethash "completed" (gethash "counts" json)) 2)))
          (dolist (mods '(["subr-x"] ["subr-x" "alpha"]))
            (let* ((before (length (romacs-live-test-tests--invocations tree)))
                   (json (romacs-live-test-tests--mcp-run
                          (romacs-live-test-tests--args "worktree" tree "modules" mods))))
              (should (= (- (length (romacs-live-test-tests--invocations tree)) before) 1))
              (should (eq (gethash "passed" json) :false))
              (should (= (gethash "exit" json) 2))
              (should (equal (gethash "summary" json) "No suite ran for subr-x")))))
      (when (get-buffer "*romacs-live-tests*") (kill-buffer "*romacs-live-tests*"))
      (delete-directory tree t))))

(ert-deftest romacs-live-test-reentrant-mode-hook-rejected ()
  "Nested start from `romacs-live-test-mode-hook' is rejected as busy."
  (let ((tree (romacs-live-test-tests--modern-tree
               (concat "m = sys.argv[sys.argv.index('--module') + 1]\n"
                       "emit([mkrow(f'test/{m}-tests.el')], mf={m: [f'test/{m}-tests.el']})\n")))
        (romacs-live-test--run nil)
        (nested-err nil))
    (unwind-protect
        (progn
          (let ((romacs-live-test-mode-hook
                 (list (lambda ()
                         (condition-case err
                             (romacs-live-test-start tree '("nested") #'ignore)
                           (user-error (setq nested-err (error-message-string err))))))))
            (let ((result (romacs-live-test-tests--run tree '("outer"))))
              (should (equal nested-err "A test run is already going"))
              (should (= (length (romacs-live-test-tests--invocations tree)) 1))
              (should (equal (plist-get result :modules) '("outer")))
              (should (equal (plist-get romacs-live-test-last :modules) '("outer")))))
          ;; An uncaught hook error releases the reservation via unwind-protect.
          (let ((romacs-live-test-mode-hook (list (lambda () (error "hook failed")))))
            (should-error (romacs-live-test-start tree '("boom") #'ignore))
            (should-not romacs-live-test--run))
          (should (romacs-live-test-passed-p (romacs-live-test-tests--run tree '("after")))))
      (when (get-buffer "*romacs-live-tests*") (kill-buffer "*romacs-live-tests*"))
      (delete-directory tree t))))

(provide 'romacs-live-test-tests)
;;; romacs-live-test-tests.el ends here
