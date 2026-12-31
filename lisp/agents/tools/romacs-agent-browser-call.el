;;; romacs-agent-browser-call.el --- One deferred browser call  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The peer owns cancellation and the alarm.  Each poll checks the same
;; ticket until a wake or the absolute deadline yields an answer.

;;; Code:

(require 'romacs-mcp)

(declare-function romacs-browser-send "romacs-browser" (page method params))
(declare-function romacs-browser-take-reply "romacs-browser" (ticket))
(declare-function romacs-browser-cancel "romacs-browser" (ticket))
(defvar romacs-browser-replies-ready-hook)

(add-hook 'romacs-browser-replies-ready-hook #'romacs-mcp-deferred-wake)

(defun romacs-agent-browser--call (page method params timeout &optional finish)
  "Defer METHOD with PARAMS on PAGE for up to TIMEOUT seconds.
Apply FINISH to the decoded reply, or return the reply itself."
  (let (ticket end json)
    (romacs-mcp-defer
     (lambda ()
       (condition-case nil
           (progn
             ;; Start only after the peer owns cleanup.  Publish the ticket
             ;; and save a taken answer before allowing quit.
             (let ((inhibit-quit t))
               (unless end
                 (setq end (+ (float-time) timeout)
                       ticket (romacs-browser-send page method params)))
               (when (and ticket (setq json (romacs-browser-take-reply ticket)))
                 (setq ticket nil)
                 ;; A nonlocal exit from FINISH will retry this poll.
                 (romacs-mcp-deferred-retime (float-time))))
             (cond (json (let ((reply (json-parse-string json :object-type 'hash-table
                                                         :null-object :null :false-object :false)))
                           (list (if finish (funcall finish reply) reply))))
                   ((>= (float-time) end) (error "Timed out waiting for the browser"))
                   (t (romacs-mcp-deferred-retime end) nil)))
         (romacs-browser-asking
          (user-error "A page question interrupted this call. No result is available. Check for effects before retrying."))
         (quit (user-error "Browser call interrupted"))))
     (float-time)
     (lambda () (when ticket (romacs-browser-cancel (prog1 ticket (setq ticket nil))))))))

(provide 'romacs-agent-browser-call)
;;; romacs-agent-browser-call.el ends here
