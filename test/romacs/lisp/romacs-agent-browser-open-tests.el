;;; romacs-agent-browser-open-tests.el --- Page events during display -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(require 'romacs-agent-browser)
(require 'romacs-browser-read)

(defvar romacs-browser-popup-claim-functions)
(defvar romacs-browser-dialogs-claim-functions)

(ert-deftest romacs-agent-browser-open-hears-load-during-show ()
  (let ((romacs-agent-browser--watches nil)
        (romacs-agent-browser--opened (make-hash-table))
        (romacs-agent-browser--owners (make-hash-table))
        (romacs-browser-page-functions nil)
        (romacs-browser-popup-claim-functions nil)
        (romacs-browser-dialogs-claim-functions nil)
        (romacs-agent-browser--timer nil)
        buffer)
    (cl-letf (((symbol-function 'romacs-browser-open-page) (lambda (_ b) (setq buffer b) 42))
              ((symbol-function 'romacs-browser-close-page) #'ignore)
              ((symbol-function 'romacs-agent-browser--show)
               (lambda (page) (run-hook-with-args 'romacs-browser-page-functions page 'load-finished nil)))
              ((symbol-function 'romacs-browser-load-ended) #'always)
              ((symbol-function 'romacs-browser-page-state) (lambda (_) '(:url "u")))
              ((symbol-function 'romacs-browser-read-head) (lambda (&rest _) (error "No document"))))
      (unwind-protect
          (progn
            (should (equal (gethash "note" (romacs-agent-browser--open
                                           (romacs-mcp--object "url" "http://127.0.0.1/" "show" t)))
                           "The page could not be read: No document"))
            (should-not romacs-agent-browser--watches))
        (when (timerp romacs-agent-browser--timer) (cancel-timer romacs-agent-browser--timer))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(provide 'romacs-agent-browser-open-tests)
;;; romacs-agent-browser-open-tests.el ends here
