;;; romacs-browser-lifecycle.el --- Page and helper lifetimes  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Purity: core

;;; Commentary:
;; Page events and helper replies determine which worlds and adblock
;; settings still apply.  The browser and adblock libraries carry out
;; those decisions.

;;; Code:

(require 'cl-lib)

(defun romacs-browser--event-plan (type released)
  "Cleanup in delivery order for TYPE on a page whose owner is RELEASED."
  (pcase type
    ('closed '(detach forget))
    ('crashed '(forget))
    ('dead (if released '(reclose forget) '(forget)))
    ('start-failed (and released '(reclose)))))

(defun romacs-browser--world-step (event held current &optional keep made)
  "Return (ACTION . VALUE) for EVENT on world cell HELD, now CURRENT.
Pending cells count installers.  Installed cells hold a context and token.
KEEP forbids installation or retry.  MADE is one installer's result."
  (cond
   ((eq event 'begin)
    (cond ((car current) (cons 'reuse current))
          (keep '(refuse))
          (current (cons 'join (1+ (cdr current))))
          (t (cons 'create (cons nil 1)))))
   ((eq event 'unwind)
    (cond ((car held) '(retain))
          ((and (eq held current) (= (cdr held) 1)) '(remove . 0))
          (t (cons 'decrement (1- (cdr held))))))
   ((and (eq event 'lost) keep) '(refuse))
   ((not (eq held current)) '(stale))
   ((eq event 'lost) '(replace))
   ((and (eq event 'installed) (not (car held))) (cons 'publish made))
   (t (cons 'reuse held))))

(defun romacs-browser-adblock--config-step (event attempt sent)
  "Deduplicate ATTEMPT by value, but roll back only the same SENT stamp."
  (pcase event
    ('configure (if (equal attempt sent) 'skip 'send))
    ('failed (if (eq attempt sent) 'rollback 'keep))))

(defun romacs-browser-adblock--status-step (event page current &optional state)
  "Badge action for EVENT from PAGE when CURRENT is shown.
For a reply, STATE is the page state read after the wait."
  (pcase event
    ((or 'dead 'start-failed 'crashed 'closed) 'clear)
    ('load-finished 'defer)
    ('reply (and (eq page current) state (not (plist-get state :dead)) 'publish))))

(provide 'romacs-browser-lifecycle)
;;; romacs-browser-lifecycle.el ends here
