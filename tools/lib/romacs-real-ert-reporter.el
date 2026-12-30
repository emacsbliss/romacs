;;; romacs-real-ert-reporter.el --- Observer of GNU ERT batch execution

(require 'nadvice)
(defvar ert-scoreboard-selector t)
(defvar ert-scoreboard--suite-file nil)
(defvar ert-scoreboard--void-functions nil)
(defvar ert-scoreboard--observing nil)
(defvar ert-scoreboard--cpu-start 0)
(defun ert-scoreboard--cpu ()
  "The CPU seconds this process has used, without its children's."
  (float-time (get-internal-run-time)))
(defun ert-scoreboard--json (value)
  "Return the native encoding of VALUE, or nil if unavailable."
  (condition-case nil
      (decode-coding-string (json-serialize value) 'utf-8 t)
    ((error quit) nil)))
(defun ert-scoreboard--name (symbol)
  "SYMBOL's name, or its characters' codes where JSON cannot hold it.
A name that reads as such codes is given as its own, so no two are one."
  (let ((name (symbol-name symbol)))
    (if (and (not (string-prefix-p "#codes " name))
             (or (ert-scoreboard--json name)
                 (ignore-errors (with-temp-buffer (json-insert name) t))))
        name
      (concat "#codes " (unless (multibyte-string-p name) "unibyte ")
              (mapconcat #'number-to-string name " ")))))
(defun ert-scoreboard--audit-error (_describe condition type _exclude)
  (when (and (eq (car-safe condition) 'void-function)
             (not (memq 'void-function (if (listp type) type (list type)))))
    (push (ert-scoreboard--name (cadr condition)) ert-scoreboard--void-functions)))
(defun ert-scoreboard--bounded (text limit)
  "Take at most LIMIT bytes of TEXT without splitting a character."
  (if (<= (string-bytes text) limit) text
    (with-temp-buffer
      (insert (substring-no-properties text 0 (min limit (length text))))
      (buffer-substring-no-properties (point-min) (byte-to-position (1+ limit))))))
(defun ert-scoreboard--backtrace (frames)
  "Render up to twelve FRAMES without the batch display's column limit."
  (let ((backtrace-line-length nil)
        (print-level ert-batch-print-level)
        (print-length ert-batch-print-length))
    (string-trim-right (backtrace-to-string (seq-take frames 12)))))
(defun ert-scoreboard--diagnostics (result)
  "Return optional details of an unexpected RESULT, even without frames."
  (when (ert-test-result-with-condition-p result)
    (let* ((report (or (ert-test-result-with-condition-report result)
                       (ert-report-condition (ert-test-result-with-condition-condition result))))
           (frames (ert-report-frames (ert-test-result-with-condition-backtrace result)))
           (trace (when frames (ert-scoreboard--backtrace frames)))
           (condition (ert-scoreboard--bounded report 2048))
           (backtrace (when trace (ert-scoreboard--bounded trace 4096))))
      (append (list :condition condition)
              (when backtrace (list :backtrace backtrace))
              (when (or (length> frames 12) (not (eq report condition)) (not (eq trace backtrace)))
                (list :truncated t))))))
(defun ert-scoreboard--fallback (value)
  "Encode the mandatory event plist VALUE using the Lisp JSON printer."
  (require 'json)
  (let ((json-false :false)
        (json-encoding-pretty-print nil)
        (json-encoding-separator ",")
        (json-encoding-object-sort-predicate nil))
    (json-encode-plist value)))
(defun ert-scoreboard--emit (value &optional details)
  "Drop unavailable DETAILS and retry VALUE once before switching encoders."
  (message "ERT-SCOREBOARD %s"
           (or (and details (ert-scoreboard--json (append value details)))
               (ert-scoreboard--json value)
               (ert-scoreboard--json value)
               (ert-scoreboard--fallback value))))
(defun ert-scoreboard--result (test result)
  (let ((expected (ert-test-result-expected-p test result)))
    (ert-scoreboard--emit
     (nconc
      (when ert-scoreboard--suite-file
        (list :defined_here (if (equal (ert-test-file-name test) ert-scoreboard--suite-file)
                                t :false)
              :cpu (- (ert-scoreboard--cpu) ert-scoreboard--cpu-start)))
      (list :event "result" :test (ert-scoreboard--name (ert-test-name test))
            :outcome (cond ((ert-test-passed-p result) "passed")
                           ((ert-test-skipped-p result) "skipped")
                           ((ert-test-quit-p result) "quit")
                           ((ert-test-failed-p result) "failed")
                           (t "unknown"))
            :as_expected (if expected t :false)
            :vacuous_void_function (vconcat (reverse ert-scoreboard--void-functions))))
     (unless (or expected (ert-test-skipped-p result))
       (condition-case nil (ert-scoreboard--diagnostics result)
         ((error quit) nil))))))
(defun ert-scoreboard--observe (original selector listener &rest args)
  (if ert-scoreboard--observing
      (apply original selector listener args)
    (let ((ert-scoreboard--observing t))
      (apply original selector
             (lambda (event &rest values)
               (cond
                ((eq event 'run-started)
                 (ert-scoreboard--emit
                  (list :event "selected"
                        :names (vconcat (mapcar (lambda (test)
                                                (ert-scoreboard--name (ert-test-name test)))
                                              (ert--stats-tests (car values)))))))
                ((eq event 'test-started)
                 (setq ert-scoreboard--void-functions nil)
                 (ert-scoreboard--emit
                  (list :event "started" :test
                        (ert-scoreboard--name (ert-test-name (nth 1 values)))))
                 (setq ert-scoreboard--cpu-start (ert-scoreboard--cpu)))
                ((eq event 'test-ended)
                 (ert-scoreboard--result (nth 1 values) (nth 2 values))))
               (if (eq event 'test-ended)
                   (condition-case nil
                       (apply listener event values)
                     ((error quit) (message "ERT warning: could not display test result")))
                 (apply listener event values)))
             args))))
(unwind-protect
    (progn
      (advice-add 'ert--should-error-handle-error :before #'ert-scoreboard--audit-error)
      (advice-add 'ert-run-tests :around #'ert-scoreboard--observe)
      (let* ((load-file-name nil) (load-true-file-name nil) (load-in-progress nil)
             (current-load-list nil) (ert-quiet nil)
             (ert-scoreboard--void-functions nil)
             (stats (ert-run-tests-batch ert-scoreboard-selector))
             (empty (zerop (ert-stats-total stats))))
        (when (and empty (not ert-scoreboard--suite-file))
          (error "Real ERT selected no tests"))
        (ert-scoreboard--emit (list :event (if empty "empty" "done")))
        (if (zerop (ert-stats-completed-unexpected stats)) 0 1)))
  (advice-remove 'ert-run-tests #'ert-scoreboard--observe)
  (advice-remove 'ert--should-error-handle-error #'ert-scoreboard--audit-error))
