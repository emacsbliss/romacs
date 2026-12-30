;;; romacs-mail-core-tests.el --- What each event does to the mail connection -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'romacs-mail-core)

(defun romacs-mail-core-tests--each (cases event-of)
  "Check each of CASES, (FACTS . EFFECTS), on the event EVENT-OF gives for it."
  (pcase-dolist (`(,facts . ,effects) cases)
    (ert-info ((format "%S" facts))
      (should (equal (romacs-mail-core-transition facts (funcall event-of facts)) effects)))))

;;; One event

(ert-deftest romacs-mail-core-drop-leaves-by-how-far-the-connection-got ()
  "Every `:retiring' by `:hello' by `:refused'."
  (romacs-mail-core-tests--each
   '(((:retiring nil :hello nil :refused nil) (leave reconnect))
     ((:retiring nil :hello nil :refused "upgrading") (leave interrupted))
     ((:retiring nil :hello nil :refused "unavailable") (leave nil))
     ((:retiring nil :hello nil :refused "outdated") (leave nil))
     ((:retiring nil :hello t :refused nil) (leave reconnect))
     ((:retiring nil :hello t :refused "upgrading") (leave reconnect))
     ((:retiring nil :hello t :refused "unavailable") (leave reconnect))
     ((:retiring nil :hello t :refused "outdated") (leave reconnect))
     ((:retiring t :hello nil :refused nil) (leave hand-over))
     ((:retiring t :hello nil :refused "upgrading") (leave hand-over))
     ((:retiring t :hello nil :refused "unavailable") (leave hand-over))
     ((:retiring t :hello nil :refused "outdated") (leave hand-over))
     ((:retiring t :hello t :refused nil) (leave hand-over))
     ((:retiring t :hello t :refused "upgrading") (leave hand-over))
     ((:retiring t :hello t :refused "unavailable") (leave hand-over))
     ((:retiring t :hello t :refused "outdated") (leave hand-over)))
   (lambda (_) '(dropped))))

(ert-deftest romacs-mail-core-served-says-before-it-asks-and-announces-last ()
  "Any refusal is said to be over, and only a reconnection is announced."
  (romacs-mail-core-tests--each
   '(((:hello t :refused nil :known nil) (ready) (configure) (send-queued))
     ((:hello t :refused nil :known t) (ready) (configure) (send-queued) (announce))
     ((:hello t :refused "upgrading" :known nil) (say-upgraded) (ready) (configure) (send-queued))
     ((:hello t :refused "upgrading" :known t)
      (say-upgraded) (ready) (configure) (send-queued) (announce))
     ((:hello t :refused "unavailable" :known t)
      (say-upgraded) (ready) (configure) (send-queued) (announce)))
   (lambda (_) '(taken served))))

(ert-deftest romacs-mail-core-handshake-asks-nothing-of-an-outdated-daemon ()
  (let ((facts '(:hello t :refused nil :known t)))
    (should (equal (romacs-mail-core-transition facts '(greeted t)) '((introduce))))
    (should (equal (romacs-mail-core-transition facts '(greeted nil)) '((refuse-outdated))))
    (should (equal (romacs-mail-core-transition facts '(taken failed)) '((refuse-outdated))))
    (should (equal (romacs-mail-core-transition facts '(taken retires)) '((retire))))))

(ert-deftest romacs-mail-core-absent-daemon-is-tried-longer-once-started ()
  "The 200th attempt ends the quick ones and the 500th the slow ones."
  (romacs-mail-core-tests--each
   '(((:attempts 1 :spawned nil) (retry 0.05))
     ((:attempts 1 :spawned t) (retry 0.05))
     ((:attempts 200 :spawned nil) (retry 0.05))
     ((:attempts 200 :spawned t) (retry 0.05))
     ((:attempts 201 :spawned nil))
     ((:attempts 201 :spawned t) (retry 1) (say-waiting))
     ((:attempts 202 :spawned t) (retry 1))
     ((:attempts 500 :spawned nil))
     ((:attempts 500 :spawned t) (retry 1))
     ((:attempts 501 :spawned t)))
   (lambda (_) '(absent))))

;;; Many events

(defun romacs-mail-core-tests--apply (facts effects)
  "FACTS after EFFECTS, as `romacs-mail' changes them.
`:asked' is whether `client' awaits its answer: a drop fails it, and a
daemon that failed it is known."
  (let ((facts (copy-sequence facts)))
    (dolist (effect effects facts)
      (pcase effect
        ('(introduce) (setq facts (plist-put facts :asked t)))
        ('(refuse-outdated) (setq facts (plist-put (plist-put (plist-put facts :refused "outdated") :known t) :asked nil)))
        ('(retire) (setq facts (plist-put (plist-put facts :retiring t) :asked nil)))
        ('(ready) (setq facts (plist-put (plist-put (plist-put facts :refused nil) :known t) :asked nil)))
        (`(leave ,_) (setq facts (list :attempts 0 :known (or (plist-get facts :known) (plist-get facts :asked)))))))))

(defun romacs-mail-core-tests--told (facts event)
  "FACTS with what `romacs-mail' notes as EVENT comes, before it asks.
The event (refused KIND) is the daemon's word before its hello."
  (let ((facts (copy-sequence facts)))
    (pcase event
      (`(refused ,kind) (plist-put (plist-put facts :refused kind) :known t))
      (`(greeted ,_) (plist-put facts :hello t))
      ('(absent) (plist-put facts :attempts (1+ (plist-get facts :attempts))))
      (_ facts))))

(defun romacs-mail-core-tests--run (events)
  "The effects of each of EVENTS in turn, from a first connection."
  (let ((facts '(:attempts 0 :spawned t)))
    (mapcar (lambda (event)
              (setq facts (romacs-mail-core-tests--told facts event))
              (let ((effects (romacs-mail-core-transition facts event)))
                (setq facts (romacs-mail-core-tests--apply facts effects))
                effects))
            events)))

(ert-deftest romacs-mail-core-upgrade-then-drop-then-reconnect ()
  (should (equal (romacs-mail-core-tests--run
                  '((refused "upgrading") (greeted t) (taken served) (dropped)
                    (greeted t) (taken served)))
                 '(nil ((introduce))
                       ((say-upgraded) (ready) (configure) (send-queued) (announce))
                       ((leave reconnect))
                       ((introduce))
                       ((ready) (configure) (send-queued) (announce))))))

(ert-deftest romacs-mail-core-retirement-hands-over-and-next-one-serves ()
  (should (equal (romacs-mail-core-tests--run
                  '((absent) (greeted t) (taken retires) (dropped) (greeted t) (taken served)))
                 '(((retry 0.05)) ((introduce)) ((retire)) ((leave hand-over))
                   ((introduce)) ((ready) (configure) (send-queued))))))

(defun romacs-mail-core-tests--histories (stage length)
  "Every list of LENGTH events a daemon at STAGE can cause."
  (if (zerop length) '(nil)
    (cl-loop for (event . after) in
             (pcase stage
               ('opening '(((refused "upgrading") . refused) ((refused "unavailable") . refused)
                           ((greeted t) . greeted) ((greeted nil) . asked) ((dropped) . opening)))
               ('refused '(((greeted t) . greeted) ((greeted nil) . asked) ((dropped) . opening)))
               ('greeted '(((taken retires) . asked) ((taken failed) . asked)
                           ((taken served) . asked) ((dropped) . opening)))
               ('asked '(((dropped) . opening))))
             nconc (mapcar (lambda (rest) (cons event rest))
                           (romacs-mail-core-tests--histories after (1- length))))))

(defun romacs-mail-core-tests--expected (event before)
  "The effects of EVENT after the events BEFORE it, the last one first."
  (let ((refused (assq 'refused (cl-subseq before 0 (cl-position '(dropped) before :test #'equal))))
        (known (or (cl-search '((dropped) (greeted t)) before :test #'equal)
                   (cl-some (lambda (past) (or (eq (car past) 'refused)
                                               (member past '((greeted nil) (taken failed) (taken served)))))
                            before))))
    (pcase event
      ('(dropped) (list (list 'leave (pcase (car before)
                                       ('(taken retires) 'hand-over)
                                       ('(refused "upgrading") 'interrupted)
                                       ('(refused "unavailable") nil)
                                       (_ 'reconnect)))))
      ('(taken served) `(,@(and refused '((say-upgraded))) (ready) (configure) (send-queued)
                         ,@(and known '((announce)))))
      ('(taken retires) '((retire)))
      ((or '(greeted nil) '(taken failed)) '((refuse-outdated)))
      ('(greeted t) '((introduce))))))

(ert-deftest romacs-mail-core-every-short-history-follows-from-what-was-said ()
  "All histories of six events, from a first connection over several drops."
  (let ((histories (romacs-mail-core-tests--histories 'opening 6)))
    (should (> (length histories) 500))
    (dolist (events histories)
      (ert-info ((format "%S" events))
        (should (equal (romacs-mail-core-tests--run events)
                       (cl-loop for (event . before) on (reverse events)
                                collect (romacs-mail-core-tests--expected event before) into effects
                                finally return (nreverse effects))))))))

(provide 'romacs-mail-core-tests)
;;; romacs-mail-core-tests.el ends here
