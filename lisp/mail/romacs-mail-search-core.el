;;; romacs-mail-search-core.el --- Mail search decisions -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Purity: core

;;; Commentary:
;; A search list asks the daemon while its query is typed, narrowed or refreshed,
;; and answers come late, fail, or are of a query nobody wants any more.  One
;; value says which query is wanted, which is asked, and which one the rows and
;; their count answer.  The list applies these decisions to buffers, daemon
;; requests and windows.  The core also translates saved places and tracks
;; which replacements a window has seen.
;;
;; A list asks for nothing but what is wanted, so an answer is that query's or
;; nobody's, and rows of another query are never taken for the wanted one's:
;; nothing acts on them (`romacs-mail-search-state-refuses').  The daemon keeps
;; the rows of a list in one place, which each query asked takes over at some
;; time before its answer, and another daemon has other places: rows are read
;; from there only while they are sure to be those the list was drawn for
;; (`romacs-mail-search-state-readable-p').

;;; Code:

(require 'cl-lib)

(cl-defstruct (romacs-mail-search-state (:constructor romacs-mail-search-state-new) (:copier nil))
  "What a search list is asked and shows.
An ask is (QUERY FILTER LIVE): the whole query, the filter that is part of it
or nil, and whether it is only typed so far, of which the newest threads do."
  (base nil :documentation "The query the list is of, without a filter; nil while that is typed.")
  (wanted nil :documentation "The ask typed or given last, or nil.")
  (asked nil :documentation "WANTED while the daemon has not answered it, or nil.")
  (shown nil :documentation "The ask that the rows and TOTAL answer, or nil.")
  (total nil :documentation "How many threads SHOWN finds; nil for some, their number not known.")
  (partial nil :documentation "Whether the rows are only the newest of these.")
  (error nil :documentation "Why there is no answer to WANTED, a text, or nil.")
  (stale nil :documentation "Whether WANTED is to be asked again once nothing is.")
  (kept nil :documentation "The rows the daemon is sure to have: (QUERY . PLACE), or nil.
PLACE is (CONNECTION . NUMBER), or nil for rows that any daemon finds anew.")
  (drawn nil :documentation "The rows the list was drawn for last, as KEPT, or nil."))

(defun romacs-mail-search-state--with (state &rest changes)
  "Return STATE with CHANGES, a plist of slot keywords and values."
  (cl-flet ((field (key old)
              (if (plist-member changes key) (plist-get changes key) old)))
    (romacs-mail-search-state-new
     :base (field :base (romacs-mail-search-state-base state))
     :wanted (field :wanted (romacs-mail-search-state-wanted state))
     :asked (field :asked (romacs-mail-search-state-asked state))
     :shown (field :shown (romacs-mail-search-state-shown state))
     :total (field :total (romacs-mail-search-state-total state))
     :partial (field :partial (romacs-mail-search-state-partial state))
     :error (field :error (romacs-mail-search-state-error state))
     :stale (field :stale (romacs-mail-search-state-stale state))
     :kept (field :kept (romacs-mail-search-state-kept state))
     :drawn (field :drawn (romacs-mail-search-state-drawn state)))))

;;; What it says

(defun romacs-mail-search-state--same-p (one other)
  "Whether the asks ONE and OTHER are of the same query and filter."
  (and one other (equal (take 2 one) (take 2 other))))

(defun romacs-mail-search-state-own-p (state)
  "Whether the rows STATE shows are of the query wanted."
  (romacs-mail-search-state--same-p (romacs-mail-search-state-shown state) (romacs-mail-search-state-wanted state)))

(defun romacs-mail-search-state--same-rows-p (one other)
  "Whether ONE and OTHER, each (QUERY . PLACE) or nil, are the same rows."
  (pcase-let ((`(,query . (,connection . ,number)) one))
    (and one other (equal query (car other)) (eq connection (cadr other)) (eql number (cddr other)))))

(defun romacs-mail-search-state-kept-p (state)
  "Whether the rows STATE shows can be read again where they were."
  (romacs-mail-search-state--same-rows-p (romacs-mail-search-state-kept state) (romacs-mail-search-state-drawn state)))

(defun romacs-mail-search-state-readable-p (state rows connection)
  "Whether STATE's list may read ROWS, (QUERY . PLACE), from the daemon at
CONNECTION: that has them, and the list was drawn for them or is just drawn as
they answer what was asked."
  (and (or (null (cdr rows)) (eq connection (cadr rows)))
       (romacs-mail-search-state--same-rows-p rows (romacs-mail-search-state-kept state))
       (or (romacs-mail-search-state-kept-p state) (equal (car rows) (car (romacs-mail-search-state-asked state))))))

(defun romacs-mail-search-state-refuses (state)
  "Why no thread STATE shows may be acted on, a text, or nil.  That its own
query is asked again, as after changed mail, is no reason."
  (unless (romacs-mail-search-state-own-p state)
    (if (romacs-mail-search-state-filter state) "The filter has no answer: wait, filter again or clear it"
      "This search has no answer yet: wait, or search again")))

(defun romacs-mail-search-state-settled-p (state)
  "Whether the rows STATE shows are of the query wanted, and neither what was
asked since nor mail that changed makes them others."
  (and (romacs-mail-search-state-own-p state)
       (not (or (romacs-mail-search-state-asked state) (romacs-mail-search-state-error state)
                (romacs-mail-search-state-stale state)))
       (romacs-mail-search-state-kept-p state)))

(defun romacs-mail-search-state-refused-p (state)
  "Whether STATE's list has no rows to show, only why."
  (and (romacs-mail-search-state-error state) (not (nth 2 (romacs-mail-search-state-wanted state)))))

(defun romacs-mail-search-state-filter (state)
  "The filter STATE's list is narrowed by, or will be once that is answered."
  (nth 1 (if (and (romacs-mail-search-state-error state) (romacs-mail-search-state-shown state))
             (romacs-mail-search-state-shown state)
           (romacs-mail-search-state-wanted state))))

(defun romacs-mail-search-state-query (state)
  "The whole query STATE's list is asked for, whatever became of that, or nil."
  (or (car (romacs-mail-search-state-wanted state)) (romacs-mail-search-state-base state)))

(defun romacs-mail-search-core-replay (state pending recipe)
  "What to replay for STATE on reconnect, given a PENDING view ticket and RECIPE.
Keep a live ask limited.  Refresh other lists, including desktop views."
  (unless pending
    (let ((wanted (romacs-mail-search-state-wanted state)))
      (cond ((nth 2 wanted) wanted)
            ((or wanted recipe) 'refresh)))))

(defun romacs-mail-search-core-reuse-p (state)
  "Whether STATE already shows a settled answer for the whole query."
  (and (romacs-mail-search-state-settled-p state)
       (not (romacs-mail-search-state-partial state))))

(defun romacs-mail-search-state-next (state)
  "The ask to make now that STATE's has its answer, or nil."
  (and (romacs-mail-search-state-stale state)
       ;; What was refused would be again.
       (not (or (romacs-mail-search-state-asked state) (romacs-mail-search-state-error state)))
       (romacs-mail-search-state-wanted state)))

;;; What happens to it

(defun romacs-mail-search-state--whole (ask)
  "ASK for all threads, or nil without one."
  (and ask (list (car ask) (nth 1 ask) nil)))

(defun romacs-mail-search-state-asking (state ask connection)
  "STATE once ASK is wanted and sent to the daemon at CONNECTION, whatever was
before.  Its rows take the place of those that one keeps for this list."
  (pcase-let ((`(,query . ,place) (romacs-mail-search-state-kept state)))
    (romacs-mail-search-state--with
     state :wanted ask :asked ask :stale nil
     :kept (and (or (null place) (and (eq connection (car place)) (equal query (car ask))))
                (romacs-mail-search-state-kept state))
     :error (and (romacs-mail-search-state--same-p ask (romacs-mail-search-state-wanted state))
                 (romacs-mail-search-state-error state)))))

(defun romacs-mail-search-state-of (state base)
  "STATE as that of a list of the query BASE."
  (romacs-mail-search-state--with state :base base))

(defun romacs-mail-search-state-wanting (state ask)
  "STATE once ASK is wanted, which is not sent yet."
  (romacs-mail-search-state--with state :wanted ask :error nil))

(defun romacs-mail-search-state-dropped (state)
  "STATE once no query is wanted any more: none is typed."
  (romacs-mail-search-state--with state :wanted nil :asked nil :error nil))

(defun romacs-mail-search-state-changed (state)
  "STATE once mail changed: it is asked again, after what is asked now."
  (romacs-mail-search-state--with state :stale t))

(defun romacs-mail-search-state-landed (state connection number)
  "STATE once the daemon at CONNECTION answered what was asked.  The rows are to
be drawn; it keeps them in its place NUMBER, or does not if that is nil."
  (romacs-mail-search-state--with
   state :kept (cons (car (romacs-mail-search-state-asked state)) (and number (cons connection number)))))

(defun romacs-mail-search-state-interrupted (state)
  "STATE once the rows that answer what was asked could not be drawn: they are
asked for again with the next change, or by the user.  Some may be: unless they
are of the same query, those that show are nobody's."
  (romacs-mail-search-state--with
   state :asked nil
   :shown (and (equal (car (romacs-mail-search-state-asked state)) (car (romacs-mail-search-state-shown state)))
               (romacs-mail-search-state-shown state))))

(defun romacs-mail-search-state-answered (state total partial)
  "STATE once the rows that landed are drawn: TOTAL threads, PARTIAL if not all
are shown."
  (romacs-mail-search-state--with
   state :shown (romacs-mail-search-state-asked state) :drawn (romacs-mail-search-state-kept state)
   :asked nil :error nil :total total :partial partial))

(defun romacs-mail-search-state-failed (state why &optional firm)
  "STATE once the daemon said WHY it does not answer what was asked.
What is only typed stays wanted.  Else the list goes back to what it shows, all
of that, or to the query it is of: with neither, or if FIRM, it is refused."
  (pcase-let* ((`(,query ,_ ,live) (romacs-mail-search-state-asked state))
               (shown (romacs-mail-search-state-shown state)) (base (romacs-mail-search-state-base state))
               (state (romacs-mail-search-state--with state :asked nil)))
    (cond ((or live firm) (romacs-mail-search-state--with state :error why))
          ;; Its own rows, as after changed mail, stay as they are.
          ((and shown (equal query (car shown))) (romacs-mail-search-state--with state :error nil))
          (shown (romacs-mail-search-state--with state :wanted (romacs-mail-search-state--whole shown) :error nil
                                                  :stale (or (romacs-mail-search-state-stale state)
                                                             (romacs-mail-search-state-partial state)
                                                             (not (romacs-mail-search-state-kept-p state)))))
          ((equal query base) (romacs-mail-search-state--with state :error why))
          (t (romacs-mail-search-state--with state :wanted (list base nil nil) :stale t)))))

(defun romacs-mail-search-state-disconnected (state why)
  "STATE once the daemon left, by WHY, without an answer.  The query stays
wanted, as it was asked, for when there is a daemon again."
  (romacs-mail-search-state--with
   state :asked nil
   :error (and (or (nth 2 (romacs-mail-search-state-wanted state)) (null (romacs-mail-search-state-shown state))) why)))

(defun romacs-mail-search-state-taken (state)
  "STATE once what was typed is taken as it is."
  (romacs-mail-search-state--with state :wanted (romacs-mail-search-state--whole (romacs-mail-search-state-wanted state))
                                  :shown (romacs-mail-search-state--whole (romacs-mail-search-state-shown state))))

(defun romacs-mail-search-state-adopted (state query base filter)
  "STATE, of what was typed, as that of the list of BASE narrowed to FILTER,
which is QUERY in all, or nil if it does not show that one's rows, settled."
  (let ((state (romacs-mail-search-state-of (romacs-mail-search-state-wanting state (list query filter nil)) base)))
    (and (romacs-mail-search-state-settled-p state) (romacs-mail-search-state-taken state))))

;; A list that is given what another shows draws that first, too.
(defun romacs-mail-search-state-taking (state)
  "STATE, another list's, while its rows are drawn in this one: they can be read,
and those that show are nobody's."
  (romacs-mail-search-state--with state :asked (romacs-mail-search-state-wanted state) :shown nil :drawn nil))

;;; Preview and match replies

(defun romacs-mail-search-core-partial-p (slot total live limit)
  "Whether SLOT holds only a preview of TOTAL threads for a LIVE ask at LIMIT.
TOTAL is the integer count from the reply, or nil if unknown."
  (and slot total live (> total limit)))

(defun romacs-mail-search-core-accept (adopted destination)
  "Return (ACTION . ASK-WHOLE) for ADOPTED preview state and DESTINATION.
Transfer to an existing list or rename the preview.  Without usable rows,
fall back to the existing list's policy or reset the preview for a new one."
  (cond (adopted (cons (if destination 'transfer 'rename)
                       (romacs-mail-search-state-partial adopted)))
        (destination '(fallback))
        (t '(reset . t))))

(defun romacs-mail-search-core-hit (entry token hit failure)
  "Decide how to update ENTRY for TOKEN's reply.
First visit each returned HIT, then each requested ID without a hit.
A replaced token ignores both passes, including a late FAILURE."
  (cond ((not (eq entry token)) 'ignore)
        (failure 'retry)
        (hit 'record)
        (t 'none)))

(defun romacs-mail-search--told-hits (hits)
  "HITS, a list's, for another one: without those asked, which the first is told."
  (let ((told (make-hash-table :test #'eql)))
    (maphash (lambda (id hit) (unless (consp hit) (puthash id hit told))) hits)
    told))

(defun romacs-mail-desktop-spot (spot now)
  "SPOT (`romacs-list-rows-spot') of a thread that has the number NOW, or that
is gone if nil: point goes where its date puts it."
  (pcase spot
    (`(,_ (,(and date (pred identity)) ,was) . ,rest) `(,(or now -1) (,date ,(or now was)) . ,rest))))

(defun romacs-mail-point--after (seen name event request same)
  "New record for SEEN after EVENT, or nil to leave it alone.
NAME is at point, SAME if still on the same row.  A draw can precede
its REQUEST's callback.  A cut that left another mail revokes that leave."
  (pcase-let ((`(,was ,awaited ,new ,left) seen))
    (cond ((and request (eq awaited request)) (list (or name was)))
          ((null name) nil)
          ((null was) (unless (eq event 'cut) (list name awaited)))
          (same (when left (list was awaited new)))
          ((eq event 'cut) (list was nil nil name))
          ((and (memq event '(background prompt)) (not (equal left name))) (list was awaited new name)))))

(provide 'romacs-mail-search-core)
;;; romacs-mail-search-core.el ends here
