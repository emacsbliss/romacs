;;; romacs-agent-browser-call-tests.el --- Browser calls and their replies  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-agent-test-state))
(require 'romacs-test-cef)
(require 'romacs-agent-browser)
(require 'romacs-browser-read)

(defun romacs-agent-browser-call-tests--run (handler &rest pairs)
  "Drive HANDLER with PAIRS until the reply or its error."
  (let ((job (funcall handler (apply #'romacs-mcp--object pairs))))
    (if (not (eq (car-safe job) 'romacs-mcp--deferred))
        job
      (let ((end (+ (float-time) 35)) reply)
        (unwind-protect
            (while (not (setq reply (funcall (nth 1 job))))
              (when (> (float-time) end) (error "Missing browser reply"))
              (romacs--browser-dispatch)
              (sleep-for 0.02))
          (when (nth 3 job) (funcall (nth 3 job))))
        (car reply)))))

(ert-deftest romacs-agent-browser-question-before-send ()
  "A page already asking interrupts both tools without automatic replay."
  (let ((calls 0))
    (cl-letf (((symbol-function 'romacs-browser-page-buffer) (lambda (_) (current-buffer)))
              ((symbol-function 'romacs-browser-page-state) (lambda (_) '(:title "a")))
              ((symbol-function 'romacs-browser--call)
               (lambda (&rest _) (cl-incf calls) (signal 'romacs-browser-asking '(7)))))
      (dolist (handler '(romacs-agent-browser--eval romacs-agent-browser--cdp))
        (let ((err (should-error (romacs-agent-browser-call-tests--run
                                  handler "page" 7 "expression" "1" "method" "Page.reload") :type 'user-error)))
          (should (string-match-p "Check for effects before retrying" (cadr err)))))
      (should (= calls 2)))))

(ert-deftest romacs-agent-browser-eval-keeps-primitives-and-timeout ()
  "Do not replace a false, null, empty or non-JSON throw with generic text."
  (dolist (pair '(("value\":false" . "false") ("value\":null" . "null") ("value\":0" . "0")
                  ("value\":\"\"" . "") ("unserializableValue\":\"NaN\"" . "NaN")))
    (let (deadline)
      (cl-letf (((symbol-function 'romacs-browser-page-buffer) (lambda (_) (current-buffer)))
                ((symbol-function 'romacs-browser-page-state) (lambda (_) '(:title "a")))
                ((symbol-function 'romacs-browser--call)
                 (lambda (_page _method _params &optional timeout)
                   (setq deadline timeout)
                   (format "{\"exceptionDetails\":{\"text\":\"Uncaught\",\"exception\":{\"%s}}}" (car pair)))))
        (let ((err (should-error (romacs-agent-browser-call-tests--run
                                  #'romacs-agent-browser--eval "page" 7 "expression" "throw 0") :type 'user-error)))
          (should (equal (cadr err) (concat "The script threw: " (cdr pair))))
          (should (equal deadline 10)))))))

(defun romacs-agent-browser-call-tests--question (page handler)
  "Interrupt HANDLER on PAGE. Its effects and dismissal occur just once."
  (let* ((js "window.count=(window.count||0)+1;confirm('plum')")
         (evalp (eq handler 'romacs-agent-browser--eval))
         (args (if evalp (list "expression" js)
                 (list "method" "Runtime.evaluate" "params" (romacs-mcp--object "expression" js))))
         (err (should-error (apply #'romacs-agent-browser-call-tests--run handler "page" page args)
                            :type 'user-error)))
    (should (string-match-p "No result is available. Check for effects" (cadr err)))
    (romacs--browser-dispatch)
    (should (= (if evalp 1 2) (gethash "value" (romacs-agent-browser-call-tests--run
                                               #'romacs-agent-browser--eval "page" page "expression" "count"))))
    (let ((snapshot (lambda () (gethash "earlier" (romacs-agent-browser-call-tests--run
                                                   #'romacs-agent-browser--snapshot "page" page)))))
      (let ((line (funcall snapshot)))
        (should (string-match-p "confirm: plum (dismissed)" line))
        (should-not (string-match-p "\n" line)))
      (should-not (funcall snapshot)))))

(defun romacs-agent-browser-call-tests--journey (page)
  "Exercise the actual page PAGE through all three DevTools consumers."
  (let ((run (lambda (js) (gethash "value" (romacs-agent-browser-call-tests--run
                                            #'romacs-agent-browser--eval "page" page "expression" js)))))
    (pcase-dolist (`(,script . ,reason) '(("throw 'persimmon'" . "persimmon")
                                         ("Promise.reject('citrus')" . "citrus")
                                         ("throw new Error('lime')" . "Error: lime.*\n.*at ")))
      (let ((err (should-error (funcall run script) :type 'user-error)))
        (should (string-match-p (concat "The script threw: " reason) (cadr err)))))
    (should (equal "NaN" (funcall run "Promise.resolve(NaN)")))
    (should (equal [0 :false :null ""] (funcall run "[0,false,null,'']"))))
  (let* ((params (romacs-mcp--object "expression" "6*7"))
         (reply (romacs-agent-browser-call-tests--run #'romacs-agent-browser--cdp "page" page
                                                      "method" "Runtime.evaluate" "params" params)))
    (should (= 42 (gethash "value" (gethash "result" reply)))))
  (let ((file (gethash "path" (romacs-agent-browser-call-tests--run #'romacs-agent-browser--screenshot "page" page))))
    (unwind-protect
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally file nil 0 8)
          (should (equal (buffer-string) (unibyte-string 137 80 78 71 13 10 26 10))))
      (delete-file file)))
  (dolist (handler '(romacs-agent-browser--eval romacs-agent-browser--cdp))
    (romacs-agent-browser-call-tests--question page handler)))

(ert-deftest romacs-agent-browser-calls-on-cef ()
  "Loopback only. Check promise, exception, CDP, PNG and question semantics."
  (let* ((romacs-browser-helper-program (romacs-test-cef-required))
         (romacs-browser-cef-path (list (romacs-test-cef-directory)))
         (server (make-network-process
                  :name "browser-call-test" :server t :noquery t :family 'ipv4 :host "127.0.0.1" :service t
                  :filter (lambda (peer _)
                            (process-send-string peer (concat "HTTP/1.0 200 OK\r\nContent-Type: text/html\r\n"
                                                              "Content-Length: 17\r\n\r\n<title>OK</title>"))
                            (process-send-eof peer))))
         (url (format "http://127.0.0.1:%s/" (process-contact server :service))) page)
    (unwind-protect
        (progn
          (setq page (gethash "page" (romacs-agent-browser-call-tests--run #'romacs-agent-browser--open "url" url)))
          (romacs-agent-browser-call-tests--journey page))
      (delete-process server)
      (when-let* ((buffer (and page (romacs-agent-browser--buffer page)))) (kill-buffer buffer))
      (romacs-browser-shutdown)
      (romacs--browser-dispatch))))

(provide 'romacs-agent-browser-call-tests)
;;; romacs-agent-browser-call-tests.el ends here
