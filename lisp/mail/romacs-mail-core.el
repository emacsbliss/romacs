;;; romacs-mail-core.el --- What becomes of the mail daemon's connection -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>
;; Purity: core

;;; Commentary:
;; The connection's life as a function of values: what is known of it and
;; what happened give what to do.  `romacs-mail' gathers the one and does
;; the other.

;;; Code:

(require 'cl-lib)

(defun romacs-mail-core--phase (facts)
  "How far the connection of FACTS got.
Its hello counts before what it refused: one that upgraded its index
says hello after that, and is refused still until it answers `client'."
  (cond ((plist-get facts :retiring) 'retiring)
        ((plist-get facts :hello) 'greeted)
        ((null (plist-get facts :refused)) 'opening)
        ((equal (plist-get facts :refused) "upgrading") 'upgrading)
        (t 'unusable)))

(defun romacs-mail-core--on-absent (facts)
  "What to do when no daemon answered the attempt that FACTS count last.
Ask quickly for ten seconds.  The daemon before can take minutes to send
its last message and leave, so allow one that was started five more at 1 Hz."
  (let* ((attempts (plist-get facts :attempts))
         (delay (cond ((<= attempts 200) 0.05)
                      ((and (plist-get facts :spawned) (<= attempts 500)) 1))))
    (when delay
      (cons (list 'retry delay)
            (and (= attempts 201) (list '(say-waiting)))))))

(defun romacs-mail-core--on-served (facts)
  "What to do when the daemon of FACTS takes requests.
An upgrade is said to be over before anything is asked."
  (append (and (plist-get facts :refused) (list '(say-upgraded)))
          (list '(ready) '(configure) '(send-queued))
          (and (plist-get facts :known) (list '(announce)))))

(defun romacs-mail-core--on-dropped (facts)
  "What to do when the connection of FACTS ended by itself.
What waited for a daemon that retires is asked of the next one.  One that
ended before it was ready would end so again: the next request starts it."
  (list (list 'leave (pcase (romacs-mail-core--phase facts)
                       ('retiring 'hand-over)
                       ((or 'greeted 'opening) 'reconnect)
                       ('upgrading 'interrupted)))))

(defun romacs-mail-core-transition (facts event)
  "What to do, in order, when EVENT happens to the connection of FACTS.
FACTS is a plist: `:hello' and `:retiring', whether the daemon said that;
`:refused', the kind of error requests get now, or nil; `:attempts', how
often its socket was tried; `:spawned', whether this session started the
daemon; `:known', whether one was reached before.
EVENT is one of
  (absent)           no daemon answered at the socket
  (greeted CLIENT)   it said hello, and takes `client' when CLIENT
  (taken VERDICT)    it answered `client': it `retires', `failed' to take
                     it, or `served', so requests can go out
  (dropped)          the connection ended
The value is a list of (EFFECT . ARGS), as `romacs-mail--run-effect' does
them.  Nil after `absent' is to give up."
  (pcase event
    ('(absent) (romacs-mail-core--on-absent facts))
    (`(greeted ,client) (list (if client '(introduce) '(refuse-outdated))))
    ('(taken retires) (list '(retire)))
    ('(taken failed) (list '(refuse-outdated)))
    ('(taken served) (romacs-mail-core--on-served facts))
    ('(dropped) (romacs-mail-core--on-dropped facts))))

(provide 'romacs-mail-core)
;;; romacs-mail-core.el ends here
