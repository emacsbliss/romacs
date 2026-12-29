;;; romacs-list-rows.el --- A list's rows from a source  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A list holds a stretch of its source as text.  The first page comes
;; at once, more at either end while idle (romacs-list-rows-held.el).
;; Derive from `romacs-list-rows-mode' or, for a table with a header,
;; `romacs-list-rows-table-mode' (romacs-list-rows-columns.el).  Set
;; `romacs-list-rows-columns' and call `romacs-list-rows-show'.
;;
;; The stretch is of one state of the source: its pages :stamp'ed anew, or its
;; rows said to be changed (`romacs-rows-changed'), it is drawn again, every
;; window on its row, or only the lines of the rows named when each is where it
;; was.  What it shows stays until the rows that replace it are printed.

;;; Code:

(require 'cl-lib)
(require 'romacs-list)
(require 'romacs-rows)
(require 'romacs-list-rows-print)
(require 'romacs-list-rows-spot)
(require 'romacs-list-rows-held)
(require 'romacs-list-rows-wait)
(require 'romacs-list-rows-pages)

(defcustom romacs-list-rows-search-limit 2000
  "The most rows a list has where searching it searches its text."
  :type 'natnum
  :group 'romacs-list)

(defconst romacs-list-rows--budget 0.002 "The seconds a turn of growth takes.")
(defconst romacs-list-rows--rest 1 "The seconds growth rests after its source changed or failed.")
(defconst romacs-list-rows--unsaid 0.1 "The seconds a command reads every row before it says so.")
(defconst romacs-list-rows--often 0.1 "The seconds from a draw because rows changed to the next.")
(defvar romacs-list-rows--looks 200000 "The most lines looked at for rows that changed, before all are drawn.")

(defvar-local romacs-list-rows-slice 500
  "The rows one slice of growth asks for.  A list whose rows take Lisp to
make or print asks for fewer, so that no slice outlasts a key.")

(defvar-local romacs-list-rows--ticket nil "What a page still to come goes by.")
(defvar-local romacs-list-rows--timer nil "The timer the stretch grows by.")
(defvar-local romacs-list-rows--rests nil
  "When the list may go on by itself, once its source changed or failed; t
once a command that draws it failed or was quit: when it is told to.")
(defvar-local romacs-list-rows--due nil
  "What draws the list, until it is drawn: the stretch, if any, is not what
it is to show, and does not grow.  (DRAW . AGAIN), functions: DRAW goes on
from where it got to, AGAIN starts over, as when the rows change.")
(defvar-local romacs-list-rows--named nil "The ids `romacs-list-rows--renew', when due, writes anew.")
(defvar romacs-list-rows--heard nil
  "While a list's rows are read or drawn, (BUFFER . CHANGES), what its source
said of them meanwhile: each the ids it named, or nil.")
(defvar-local romacs-list-rows--jump nil
  "A jump waiting for rows: (JUMP . END), JUMP called when some come at END,
until it returns non-nil, or `end' while the page at an end is looked for.")

;;; The stretch

(defun romacs-list-rows--start (page place)
  "Make PAGE the stretch, and PLACE put point, on its row :at, every window and
the mark, at once: what that needs has been asked for, and no quit comes."
  (pcase-let* ((width (romacs-list-columns (current-buffer)))
               (`(,columns ,printed ,header) (romacs-list-rows--layout width))
               (old (romacs-list-rows--to))
               (moved (romacs-list-rows--moves))
               (inhibit-quit t))
    (save-excursion
      (romacs-list-rows--drawing
        (goto-char old)
        (let ((romacs-list-rows--printed printed)) (romacs-list-rows--insert page))
        (delete-region (romacs-list-rows--from) old)))
    (when header (setq header-line-format header))
    (romacs-list-rows--arrive)
    (when (eq romacs-list-rows--jump 'end) (setq romacs-list-rows--jump nil))
    (setq romacs-list-drawn-width width
          romacs-list-rows-columns columns
          romacs-list-rows--printed printed
          romacs-list-rows--due nil
          romacs-list-rows--moved moved
          romacs-list-rows--asked nil
          romacs-list-rows--ends
          (list :first (romacs-list-rows--end page nil) :last (romacs-list-rows--end page t)
                :less (plist-get page :less) :more (plist-get page :more)
                :rows (romacs-list-rows--size page) :stamp (plist-get page :stamp) :since (plist-get page :stamp)
                :read (float-time)))
    ;; What could be undone is gone.
    (unless (eq buffer-undo-list t) (setq buffer-undo-list nil))
    (goto-char (romacs-list-rows--from))
    (forward-line (or (plist-get page :at) 0))
    (run-hook-with-args 'romacs-list-rows-after-install-functions (plist-get page :stamp))
    (funcall place))
  (romacs-list-rows--say)
  (romacs-list-highlight))

(defun romacs-list-rows--add (page before)
  "Add PAGE to the stretch's end, or BEFORE its start, at once: no quit comes."
  (let ((ends (copy-sequence romacs-list-rows--ends)) (size (romacs-list-rows--size page))
        (fill (romacs-list-rows--filling))
        (waiting (length romacs-list-rows--spots)) (inhibit-quit t))
    (when (plist-get page (if before :first :last))
      (setq ends (plist-put ends (if before :first :last) (romacs-list-rows--end page (not before)))))
    (setq ends (plist-put ends (if before :less :more) (plist-get page (if before :less :more)))
          ends (plist-put ends :rows (+ size (plist-get ends :rows))))
    (romacs-list-rows--unsay)
    (if (= size 0) (progn (setq romacs-list-rows--ends ends) (romacs-list-rows--settle (point-min) (point-min) t))
      (let* ((at (if before (romacs-list-rows--from) (romacs-list-rows--to)))
             (starts (and before (seq-filter (lambda (w) (<= (window-start w) at)) (romacs-list-windows (current-buffer)))))
             (to (save-excursion
                   (goto-char at)
                   (romacs-list-rows--drawing (romacs-list-rows--insert page before))
                   (setq romacs-list-rows--ends ends)
                   (point))))
        ;; What a window starts with stays.
        (dolist (window starts) (set-window-start window to t))
        (romacs-list-rows--settle at to t)))
    (when (plist-get ends :fill) (romacs-list-rows--fill-windows fill))
    (romacs-list-rows--say)
    ;; No command follows a window put on its row, or the last row's coming.
    (when (or (length< romacs-list-rows--spots waiting) (cdr (romacs-list-rows-held))) (romacs-list-highlight))))

(defun romacs-list-rows--hearing (read)
  "Return what READ does, which reads rows and draws them.  What their source
said changed meanwhile, as rows it had passed may, is due once it is done."
  (let ((heard (list (current-buffer))))
    (prog1 (let ((romacs-list-rows--heard heard)) (funcall read))
      (dolist (ids (cdr heard)) (romacs-list-rows--changed (current-buffer) ids)))))

(defun romacs-list-rows--ask (anchor n then &optional cut)
  "Ask at ANCHOR for N rows (nil for a page) and call THEN now or later.
Call CUT if the request or delivery is cut short.  Non-nil for rows here now."
  (let ((run (if (not cut) #'funcall
               (lambda (fn arg)
                 (let (done)
                   (unwind-protect (prog1 (funcall fn arg) (setq done t))
                     (unless done (funcall cut))))))))
    (funcall run #'romacs-list-rows--hearing (lambda () (romacs-list-rows--ask-now anchor n then run)))))

(defun romacs-list-rows--ask-now (anchor n then run)
  "Ask for N rows at ANCHOR for THEN, using RUN again for a later delivery."
  (let* ((buffer (current-buffer)) (asked (list nil))
         (take (lambda (page)
                 ;; With none yet, what shows stays: the source lands another page,
                 ;; or says its rows changed.
                 (let ((none (romacs-list-rows--none-yet-p page anchor)))
                   (setq romacs-list-rows--ticket (and none asked))
                   (unless none (funcall then page) t))))
         (page (romacs-rows-ask romacs-list-rows--source romacs-list-rows--view anchor (or n (romacs-list-rows--page-size))
                                (lambda (page)
                                  (when (buffer-live-p buffer)
                                    (with-current-buffer buffer
                                      ;; One asked for since replaces it.
                                      (when (eq romacs-list-rows--ticket asked)
                                        ;; A narrowed list takes none: it is asked for again.
                                        (if (buffer-narrowed-p) (setq romacs-list-rows--ticket nil)
                                          (funcall run take page)
                                          (romacs-list-rows--go-on))
                                        (romacs-list-rows--schedule))))))))
    (if (romacs-rows-page-p page) (funcall take page)
      (setcar asked page)
      (setq romacs-list-rows--ticket asked)
      nil)))

(defun romacs-list-rows-cancel ()
  "Stop waiting for a page and growing."
  (when romacs-list-rows--ticket
    (let ((ticket (car romacs-list-rows--ticket)))
      (setq romacs-list-rows--ticket nil)
      (when ticket (romacs-rows-cancel romacs-list-rows--source ticket))))
  (when romacs-list-rows--timer (cancel-timer romacs-list-rows--timer) (setq romacs-list-rows--timer nil)))

;;; Growth

(defun romacs-list-rows--grow-once (end &optional n changed)
  "Add a slice at END, of N rows at most.  Non-nil when its rows came now;
`changed' when the source has changed since the stretch was read: nothing
is added, and CHANGED called, by default to draw the list again."
  (let* ((ends romacs-list-rows--ends) (before (eq end 'less)) (stale nil)
         (n (min (or n romacs-list-rows-slice) (- romacs-list-rows-limit (plist-get ends :rows))))
         (now (romacs-list-rows--ask (if before `(before . ,(plist-get ends :first)) `(after . ,(plist-get ends :last))) n
                                     (lambda (page)
                                       (cond ((not (eq buffer-undo-list t))) ; Asked for again, once it may be.
                                             ((equal (plist-get page :stamp) (plist-get ends :stamp))
                                              (romacs-list-rows--add page before))
                                             (t (setq stale t romacs-list-rows--jump nil)
                                                (funcall (or changed #'romacs-list-rows-redraw))))))))
    (if stale 'changed now)))

(defun romacs-list-rows--growable-p ()
  "Whether the list is to grow now, and may.
It is not narrowed then, and its text no one's to undo."
  (and (not romacs-list-rows--ticket) (not romacs-list-rows--due) (romacs-list-rows--idle-end) (not (buffer-narrowed-p))
       (eq buffer-undo-list t) (romacs-list-windows (current-buffer))))

(defun romacs-list-rows--drawable-p ()
  "Whether the list is to be drawn, and may be now."
  (and romacs-list-rows--due (not romacs-list-rows--ticket) (not (buffer-narrowed-p))
       (romacs-list-windows (current-buffer))))

(defun romacs-list-rows--turn (buffer)
  "Draw BUFFER's list or grow it for a turn, and arrange the next."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq romacs-list-rows--timer nil)
      (let ((until (+ (float-time) romacs-list-rows--budget)) (rest t))
        (unwind-protect
            (condition-case err
                (if (romacs-list-rows--drawable-p)
                    (progn
                      (when (eq (cdr romacs-list-rows--due) #'romacs-list-rows-redraw)
                        (setq romacs-list-rows--rests (+ (float-time) romacs-list-rows--often)))
                      (funcall (car romacs-list-rows--due))
                      (unless romacs-list-rows--due (romacs-list-rows--go-on))
                      (setq rest nil))
                  (while (and (romacs-list-rows--growable-p)
                              (eq (setq rest (romacs-list-rows--grow-once (romacs-list-rows--idle-end))) t)
                              (not (input-pending-p))
                              (< (float-time) until)))
                  (setq rest (and (eq rest 'changed) 'changed)))
              (error (message "Rows: %s" (error-message-string err))))
          (when rest (setq romacs-list-rows--rests (+ (float-time) romacs-list-rows--rest)))
          ;; After an error or a quit, the next command in the list goes on.
          (unless (eq rest t) (romacs-list-rows--schedule)))))))

(defun romacs-list-rows--schedule ()
  "Arrange the next turn, once Romacs is idle."
  (when (and (not romacs-list-rows--timer) (not (eq romacs-list-rows--rests t))
             (or (romacs-list-rows--drawable-p) (romacs-list-rows--growable-p)))
    (let ((rests (- (or romacs-list-rows--rests 0) (float-time))) (idle (current-idle-time)))
      (setq romacs-list-rows--timer
            (if (> rests 0)
                (run-at-time rests nil #'romacs-list-rows--turn (current-buffer))
              (run-with-idle-timer (if idle (time-add idle 0.001) 0.01) nil #'romacs-list-rows--turn (current-buffer)))))))

(defun romacs-list-rows--scrolled (window _start)
  "Go on with WINDOW's list, which may have come near an end of its text."
  (with-current-buffer (window-buffer window) (romacs-list-rows--schedule)))

(defun romacs-list-rows--draw-on ()
  "Go on for a turn drawing the list, if it is to be drawn: whether it was."
  (when (and romacs-list-rows--due (not romacs-list-rows--ticket) (not (buffer-narrowed-p)))
    (funcall (car romacs-list-rows--due))
    t))

(defun romacs-list-rows-freshen (&optional whole)
  "Go on drawing the list, if it is to be drawn: for a turn, or until it is
when WHOLE."
  (while (and (romacs-list-rows--draw-on) whole)))

(defalias 'romacs-list-rows--freshen #'romacs-list-rows-freshen)

(defun romacs-list-rows--grow-until (there end)
  "Grow at END, or both when nil, until THERE returns non-nil, which it
returns: while rows come now, and the source changes less than three times."
  (romacs-list-rows-freshen)
  (let ((changes 0) (got t) (is nil))
    (while (and (not romacs-list-rows--due) (not (setq is (funcall there))) got (romacs-list-rows--wants end) (< changes 3)
                (not romacs-list-rows--ticket) (not (buffer-narrowed-p)) (eq buffer-undo-list t))
      (setq got (romacs-list-rows--grow-once (romacs-list-rows--wants end)))
      (when (eq got 'changed) (setq changes (1+ changes))))
    is))

(defun romacs-list-rows-grow (&optional end)
  "Grow the list to its END, `less' or `more', or to both: C-g leaves it
where it got to.  Non-nil when it is there."
  (romacs-list-rows-freshen t)
  (romacs-list-rows--grow-until #'ignore end)
  (not (or romacs-list-rows--due (romacs-list-rows--wants end))))

(defun romacs-list-rows--bring (what)
  "Have every row be text for WHAT, as said while that takes long.  Non-nil
when they are.  A quit leaves point and the windows where they were."
  (let ((next (+ (float-time) romacs-list-rows--unsaid)) (said nil))
    (cl-flet ((say () (when (> (float-time) next)
                        (setq said t next (+ (float-time) romacs-list-rows--patience))
                        (romacs-list-rows--say-reading what (or (plist-get romacs-list-rows--ends :rows) 0)))
                nil))
      ;; Rows may change meanwhile, or their source land them later.
      (cl-loop with changes = 0 and had = nil
               do (while (and (romacs-list-rows--draw-on) (not (say))))
               (romacs-list-rows--grow-until #'say nil)
               while (cond (romacs-list-rows--ticket (say) (accept-process-output nil 0.02) t)
                           (romacs-list-rows--due (< (cl-incf changes) 3))
                           ;; One may have landed as it was said.
                           ((romacs-list-rows--wants) (not (eq had (setq had romacs-list-rows--ends)))))))
    (when said (message nil))
    (not (or romacs-list-rows--due (plist-get romacs-list-rows--ends :more) (plist-get romacs-list-rows--ends :less)))))

(defun romacs-list-rows--bring-or-say (&optional what done)
  "Have every row be text for WHAT, by default a search; return what to say of
a command that has DONE it to only some, or nil.  What is narrowed to is all."
  (unless (or (buffer-narrowed-p) (romacs-list-rows--bring (or what "to search them")))
    (romacs-list-rows--partly (or done "Searched"))))

(defun romacs-list-rows--reach (step)
  "The list's `romacs-list-reach-function', called with STEP."
  (let ((rows (or (plist-get romacs-list-rows--ends :rows) 0)))
    (if (/= step 0)
        (romacs-list-rows--grow-until (lambda () (> (plist-get romacs-list-rows--ends :rows) rows)) (if (> step 0) 'more 'less))
      (or (romacs-list-rows--grow-until (lambda () (not (romacs-list-pending-p))) nil)
          ;; Too far for the rows between: the others wait then.
          (when-let* ((window (selected-window)) (spot (assq window romacs-list-rows--spots)))
            (romacs-list-rows--go-back window (take 4 (cdr spot)))
            (not (romacs-list-pending-p)))))))

(defun romacs-list-rows--until (jump end)
  "Grow at END until JUMP returns non-nil, now or as rows come."
  (setq romacs-list-rows--jump nil)
  (when (and (not (romacs-list-rows--grow-until jump end)) (or romacs-list-rows--ticket romacs-list-rows--due))
    (setq romacs-list-rows--jump (cons jump end))))

(defun romacs-list-rows--go-on ()
  "Go on with a jump that waits for rows."
  (pcase romacs-list-rows--jump
    (`(,jump . ,end) (romacs-list-rows--until jump end)
                     (dolist (window (romacs-list-windows (current-buffer)))
                       (when (eq window (selected-window)) (set-window-point window (point)))))))

(defun romacs-list-rows--drop-jump ()
  "Go on with no jump: it was cut short, or another command runs."
  (when (eq romacs-list-rows--jump 'end)
    (romacs-list-rows-cancel)
    (setq romacs-list-rows--due nil))
  (setq romacs-list-rows--jump nil))

;;; Showing a source

(defvar romacs-list-rows-cut-hook nil
  "Run in a list as a draw of it ends in an error or a quit.")

(cl-defun romacs-list-rows--show (anchor place &key id gone first around again (seen (symbolp anchor)))
  "Show the page at ANCHOR, and what `romacs-list-rows--around' says of AROUND,
PLACE called with it.  With ID, the page must start with the row it names, else
only GONE is called or, nil, the first page shown, and FIRST called.  Past the
last row, the last page is, and FIRST called with its last row's place.
While no row that matches the view's filter is found, what shows stays,
and the next turn looks on; AGAIN shows from the start.  With SEEN no row
on ANCHOR's other side matches."
  (romacs-list-rows-cancel)
  (widen)
  (let ((draw (lambda () (romacs-list-rows--show anchor place :id id :gone gone :first first :around around :again again :seen seen)))
        (retry (and id (cdr romacs-list-rows--due))))
    (setq romacs-list-rows--due (cons draw (or again (setq again draw))) romacs-list-rows--named nil)
    (when (eq romacs-list-rows--rests t) (setq romacs-list-rows--rests nil))
    (romacs-list-rows--ask
     anchor nil
     (lambda (page)
       (let ((none (= (romacs-list-rows--size page) 0)))
         (cond ((and id (not (equal id (car (romacs-list-rows--end page nil)))))
                (if gone (funcall gone) (romacs-list-rows--show 'first first)))
               ((and none (romacs-list-rows--further page anchor))
                (setcar romacs-list-rows--due
                        (lambda ()
                          (romacs-list-rows--show (romacs-list-rows--further page anchor) place
                                                  :first first :around around :again again :seen seen))))
               ((and none (not seen) (not (plist-get page :more)) (memq (car-safe anchor) '(at after)))
                (romacs-list-rows--show 'last (lambda ()
                                                (goto-char (romacs-list-rows--to))
                                                (unless (bobp) (forward-line -1))
                                                (funcall (or first #'romacs-list-rows--place) (point)))
                                        :again again))
               (t (let ((page (if (and seen (consp anchor))
                                  `(,(if (romacs-list-rows--backward-p anchor) :more :less) nil ,@page)
                                page)))
                    (romacs-list-rows--start (romacs-list-rows--around page around) place))))))
     (lambda ()
       (run-hooks 'romacs-list-rows-cut-hook)
       (when romacs-list-rows--due ; Once the page is drawn, what follows it goes on.
         (if (eq romacs-list-rows--jump 'end) (romacs-list-rows--drop-jump)
           (when retry (setq romacs-list-rows--due (cons retry retry)))
           (setq romacs-list-rows--rests t))))))
  (romacs-list-rows--schedule))

(defun romacs-list-rows-show (source &optional view keep)
  "Show SOURCE's rows in the current list, VIEW of them, from the first;
with KEEP, each window on the row it is on now, found by its id among
SOURCE's, as `romacs-list-rows-redraw' keeps them.  KEEP a spot
(`romacs-list-rows-spot'): on that row, or where it would be; or each
window's (`romacs-list-rows-spots')."
  (let ((spots (cond ((eq (car-safe keep) :windows)
                      (seq-remove (lambda (spot) (and (windowp (car spot)) (not (romacs-list-rows--here-p (car spot))))) (cdr keep)))
                     ((consp keep) (mapcar (lambda (w) (cons w keep)) (or (romacs-list-windows (current-buffer)) '(nil))))
                     (keep (romacs-list-rows--window-spots)))))
    (romacs-list-rows--use source view)
    (if spots (romacs-list-rows--show-spots spots)
      (romacs-list-rows--show 'first #'romacs-list-rows--top))))

(defun romacs-list-rows--use (source view)
  "Switch to VIEW of SOURCE, or detach the current source if SOURCE is nil."
  (romacs-list-rows-cancel)
  (romacs-list-rows--subscribe source #'romacs-list-rows--changed)
  (setq mode-line-process (and source (funcall romacs-list-filter-lighter-function (plist-get view :filter))))
  (romacs-list-rows--request-view view)
  (setq romacs-list-rows--ends nil
        romacs-list-rows--spots nil romacs-list-rows--jump nil romacs-list-rows--rests nil romacs-list-rows--due nil
        romacs-list-rows--named nil)
  (if source (romacs-list-rows--pend) (romacs-list-rows--arrive)))

(defun romacs-list-rows-replace-source (source keep)
  "Refresh the current view from synchronous SOURCE, retaining rows if KEEP.
Subscribe only after the new page succeeds."
  (let ((spots (and keep (romacs-list-rows--window-spots)))
        (romacs-list-rows--source source))
    (romacs-list-rows--set-view (romacs-list-rows-view) spots 'sort))
  (romacs-list-rows--subscribe source #'romacs-list-rows--changed))

(defun romacs-list-rows-retire ()
  "Detach the source and end pending work without changing the buffer text."
  (romacs-list-rows--use nil nil))

(defun romacs-list-rows--changed (buffer ids)
  "Draw BUFFER's list again soon, when it shows: its source's rows changed,
those named IDS alone when non-nil."
  (with-current-buffer buffer
    (when (eq buffer (car romacs-list-rows--heard)) (push ids (cdr romacs-list-rows--heard)))
    (romacs-list-rows-cancel)
    ;; What is due now is more than the jump.
    (when (eq romacs-list-rows--jump 'end) (setq romacs-list-rows--jump nil))
    (let ((renews (eq (car romacs-list-rows--due) #'romacs-list-rows--renew)))
      (setq renews (and ids (if romacs-list-rows--due (and renews romacs-list-rows--named) t))
            romacs-list-rows--named (and renews (append ids romacs-list-rows--named))
            romacs-list-rows--due
            (cond (renews (cons #'romacs-list-rows--renew #'romacs-list-rows-redraw))
                  (romacs-list-rows--due (cons (cdr romacs-list-rows--due) (cdr romacs-list-rows--due)))
                  (t (cons #'romacs-list-rows-redraw #'romacs-list-rows-redraw)))))
    (when (eq romacs-list-rows--rests t) (setq romacs-list-rows--rests nil))
    (romacs-list-rows--schedule)))

;;; Windows and the mark, back on their rows

(defun romacs-list-rows--show-spots (spots &optional strict gone)
  "Show the rows at SPOTS, each (WHERE . SPOT): the first window's at once,
the others' and the mark's as they come.  With no spot, or, STRICT, its row
not shown, from the first row, or only call GONE.  When STRICT is
`sort', also fill the windows above the last row."
  (romacs-list-rows--ask-for spots)
  (let* ((one (seq-find (lambda (spot) (and (or (null (car spot)) (windowp (car spot))) (caddr spot))) spots))
         (others (remq one spots))
         (fill (and (eq strict 'sort) (seq-filter #'windowp (mapcar #'car spots))))
         (offsets (when (and (windowp (car one)) (romacs-list-rows--here-p (car one)))
                    (let ((base (romacs-list-rows--bol (car one))))
                      (cl-loop for (w . _) in others
                               when (and (windowp w) (romacs-list-rows--here-p w) (>= (romacs-list-rows--bol w) base))
                               collect (cons w (count-lines base (romacs-list-rows--bol w)))))))
         (first (lambda (&optional position)
                  (if position (romacs-list-rows--place position) (romacs-list-rows--top))
                  (romacs-list-rows--await others)
                  (when fill (romacs-list-rows--fill-windows fill)))))
    (pcase one
      (`(,window . (,id ,key ,line . ,_))
       (romacs-list-rows--show
        `(at ,id . ,key)
        (lambda ()
          (setq romacs-list-rows--spots nil)
          (goto-char (romacs-list-rows--put window (cdr one) (or (romacs-list-rows--find id (point-min) (point-max)) (point))))
          (let ((base (pos-bol))) (romacs-list-rows--await others) (romacs-list-rows--settle-windows base offsets))
          (when fill (romacs-list-rows--fill-windows fill))
          (when (eq (window-buffer (selected-window)) (current-buffer)) (goto-char (window-point (selected-window)))))
        :id (and strict id) :gone gone :first first
        ;; Of the others' rows, those near enough come with it.
        :around (cons (if fill (apply #'max line (mapcar #'romacs-list-window-capacity fill)) line)
                      (min (+ (romacs-list-rows--page-size) 200) (+ 2 (apply #'max 0 (mapcar #'cdr offsets)))))))
      (_ (romacs-list-rows--show 'first first)))))

(defun romacs-list-rows-redraw (&optional asked)
  "Draw the list again, its rows read anew: each window keeps its row.  A
narrowed list only when ASKED: it is widened."
  (when romacs-list-rows--source
    (if (or asked (not (buffer-narrowed-p)))
        (if (and romacs-list-rows--due (not (eq (cdr romacs-list-rows--due) #'romacs-list-rows-redraw)))
            ;; Not drawn yet: from the start.
            (funcall (cdr romacs-list-rows--due))
          (romacs-list-rows--show-spots (romacs-list-rows--window-spots)))
      (when (memq (car romacs-list-rows--due) '(nil romacs-list-rows--renew))
        (setq romacs-list-rows--due (cons #'romacs-list-rows-redraw #'romacs-list-rows-redraw)
              romacs-list-rows--named nil)))))

(defun romacs-list-rows-keep-place (window &optional now)
  "A function that has WINDOW, if it shows this list, show what it does now
again: the same row as far from its top, however the list changed meanwhile,
or where that would be.  Rows are found by their ids: where another source
can have given these to other rows by then, NOW, called with the spot
\(`romacs-list-rows-spot'), returns that with the id its row has then."
  (let ((list (current-buffer)) (spot (cdr (assq window (romacs-list-rows--window-spots)))) (scrolled (window-vscroll window t))
        (start (copy-marker (window-start window))) (at (copy-marker (window-point window))))
    (lambda ()
      (when (and (buffer-live-p list) (window-live-p window) (eq (window-buffer window) list))
        (with-current-buffer list
          (if-let* ((spot (and spot (if now (funcall now spot) spot))))
              (romacs-list-rows--go-back window spot)
            (set-window-start window start t)
            (set-window-point window at))
          (set-window-vscroll window scrolled t))))))

(defun romacs-list-rows--go-back (window spot)
  "Have WINDOW at SPOT, the list drawn there if its source's row is no text."
  (if-let* ((romacs-list-rows--ends) (row (romacs-list-rows--find (car spot) (point-min) (point-max)))) (romacs-list-rows--put window spot row)
    (romacs-list-rows--show-spots (cons (cons window spot) (assq-delete-all window (romacs-list-rows--window-spots))))))

;;; Rows as they were, or changed in place

(defun romacs-list-rows-drawn-p ()
  "Whether the list shows its rows as its source last said they changed."
  (null romacs-list-rows--due))

(defun romacs-list-rows-current-p ()
  "Whether the list, but for rows its source named, shows what a draw would."
  (and (memq (car romacs-list-rows--due) '(nil romacs-list-rows--renew)) (romacs-list-rows--laid-out-p)
       (romacs-rows-current-p romacs-list-rows--source (plist-get romacs-list-rows--ends :since)
                              (plist-get romacs-list-rows--ends :read))))

(defun romacs-list-rows--shown ()
  "Bring the list, shown again, up to its source: its `romacs-list-shown-function'."
  (if (romacs-list-rows-current-p) (romacs-list-rows-freshen) (funcall romacs-list-redraw-function))
  ;; Drawn while no window showed it, a window's place is one of the draw before.
  (romacs-list-rows--windows-to-stops)
  (romacs-list-rows--schedule))

(defun romacs-list-rows--renew ()
  "Write the rows of `romacs-list-rows--named' anew, each in its place; draw
the list again when one came, went or moved, or they are too many to look for."
  (romacs-list-rows--hearing
   (lambda ()
     (let* ((ids (delete-dups (prog1 romacs-list-rows--named (setq romacs-list-rows--named nil))))
            (renewals (and ids (length< ids (romacs-list-rows--page-size)) (romacs-list-rows--laid-out-p)
                           (< (* (length ids) (plist-get romacs-list-rows--ends :rows)) romacs-list-rows--looks)
                           (not (plist-get romacs-list-rows--view :filter))
                           (mapcar #'romacs-list-rows--renewal ids)))
            (stamps (delete-dups (mapcar (lambda (renewal) (plist-get (cdr-safe renewal) :stamp)) renewals))))
       (if (or (null renewals) (memq 'moved renewals) (cdr stamps)) (romacs-list-rows-redraw)
         (let ((inhibit-quit t))
           ;; Last first: a line written anew moves no line before it.
           (pcase-dolist (`(,at . ,page) (sort (seq-filter #'car renewals) (lambda (a b) (> (car a) (car b)))))
             (romacs-list-rows--rewrite at page))
           (setq romacs-list-rows--ends (plist-put (copy-sequence romacs-list-rows--ends) :stamp (car stamps))
                 romacs-list-rows--due nil))
         (romacs-list-highlight))))))

;;; The filter

(defun romacs-list-rows--filter (text spots)
  "Show the rows matching TEXT, keeping the rows of SPOTS if they match."
  (let ((view (plist-put (copy-sequence romacs-list-rows--view) :filter (and (not (string-empty-p text)) text))))
    (romacs-list-rows--set-view (plist-put view :cells (mapcar #'cadr romacs-list-rows-columns)) spots)))

(defun romacs-list-rows--set-view (next spots &optional sort)
  "Show NEXT at SPOTS or the first row, filling windows after a SORT.
Restore the old view on failure."
  (let ((view romacs-list-rows--view) (process mode-line-process)
        (due romacs-list-rows--due) (rests romacs-list-rows--rests) (asked romacs-list-rows--asked)
        (pending romacs-list-pending) (done nil))
    (setq mode-line-process (funcall romacs-list-filter-lighter-function (plist-get next :filter)))
    (romacs-list-rows--request-view next)
    (deactivate-mark)
    (romacs-list-rows--pend)
    (unwind-protect (progn (romacs-list-rows--show-spots spots (or sort t)) (setq done t))
      ;; Unless the rows are drawn, and only what follows that was cut short.
      (unless (or done (not (eq romacs-list-pending t)))
        (unless (eq pending t) (romacs-list-rows--arrive) (setq romacs-list-pending pending))
        ;; A page asked for then was given back: it is asked for again.
        (romacs-list-rows--request-view view asked)
        (setq mode-line-process process romacs-list-rows--due due romacs-list-rows--rests rests)
        (romacs-list-rows--schedule)))))

(defvar-local romacs-list-rows-filter-command nil
  "When non-nil, command that owns filtering for this list buffer.
`romacs-list-rows-filter' delegates to it instead of applying a local row view.")

(defun romacs-list-rows-filter-text ()
  "Return the active row filter text for the current list, or nil."
  (plist-get romacs-list-rows--view :filter))

(defun romacs-list-rows-filter ()
  "Read words and show only the rows that match them, as they are typed
\(`romacs-match-rows').  Quitting shows what was shown."
  (interactive nil romacs-list-rows-mode)
  (if romacs-list-rows-filter-command
      (call-interactively romacs-list-rows-filter-command)
    (let* ((list (current-buffer))
           (before (or (plist-get romacs-list-rows--view :filter) ""))
           (spots (romacs-list-rows--window-spots t))
           (shown before))
      (romacs-list-read-filter
       before
       (lambda (text)
         (when (buffer-live-p list)
           (with-current-buffer list
             (unless (equal text shown)
               (romacs-list-rows--filter text spots)
               (setq shown text))
             ;; What failed goes on.
             (romacs-list-rows--schedule))))))))

(defun romacs-list-rows-search ()
  "Filter a list of more than `romacs-list-rows-search-limit' rows; search
a shorter one's text."
  (interactive nil romacs-list-rows-mode)
  (let ((until (+ (float-time) (* 4 romacs-list-rows--budget))))
    (romacs-list-rows--grow-until
     (lambda () (or (> (or (plist-get romacs-list-rows--ends :rows) 0) romacs-list-rows-search-limit) (> (float-time) until)))
     nil))
  (call-interactively
   (if (or romacs-list-rows--due (romacs-list-rows--wants)
           (> (or (plist-get romacs-list-rows--ends :rows) 0) romacs-list-rows-search-limit))
       #'romacs-list-rows-filter
     #'isearch-forward)))

;;; Commands

(defun romacs-list-rows--show-end (end)
  "Show the source's page at its END, `first' or `last', without the rows
between: those come as they are scrolled to.  Point is there; the mark and
the other windows go to the rows they are on now, once those come."
  (let ((others (romacs-list-rows--others)))
    (romacs-list-rows--forget-asked)
    (setq romacs-list-rows--jump (and romacs-list-rows--ends (not romacs-list-rows--due) 'end))
    (romacs-list-rows--show
     end (lambda ()
           (if (eq end 'first) (romacs-list-rows--top)
             (romacs-list-rows--to-last)
             (romacs-list-rows--place (point)))
           (romacs-list-rows--await others)))
    (unless (or romacs-list-rows--due romacs-list-rows--ticket)
      (romacs-list-rows--settle-near (if (eq end 'first) 'more 'less)))))

(defun romacs-list-rows--settle-near (end)
  "Grow at END for a few turns' time until each window is on its row."
  (let ((until (+ (float-time) (* 4 romacs-list-rows--budget))))
    (romacs-list-rows--grow-until
     (lambda () (or (not (seq-some (lambda (spot) (windowp (car spot))) romacs-list-rows--spots)) (> (float-time) until)))
     end)))

(defun romacs-list-rows--to-end (end past)
  "Move to the list's END, `first' or `last', where no row is PAST it.
An active region keeps its start, and gets every row between."
  (unless (region-active-p) (romacs-list-rows--push-mark))
  (if (and (romacs-list-rows--far-p) (plist-get romacs-list-rows--ends past)
           (not (or romacs-list-rows--due (buffer-narrowed-p))))
      (romacs-list-rows--show-end end)
    (cl-flet ((move () (if (eq end 'last) (romacs-list-rows--to-last)
                         (goto-char (romacs-list-rows--from))
                         (romacs-list--to-stop))))
      (romacs-list-rows--until
       (lambda ()
         (cond ((or (buffer-narrowed-p) (not (plist-get romacs-list-rows--ends past))) (move) t)
               ((romacs-list-rows--far-p) (romacs-list-rows--show-end end) t)))
       (if (eq end 'last) 'more 'less))
      ;; Not there yet: as far as it got.
      (when (plist-get romacs-list-rows--ends past) (move)))))

(defun romacs-list-rows-last ()
  "Move to the list's last row."
  (interactive nil romacs-list-rows-mode)
  (romacs-list-rows--to-end 'last :more))

(defun romacs-list-rows-first ()
  "Move to the list's first row."
  (interactive nil romacs-list-rows-mode)
  (romacs-list-rows--to-end 'first :less))

(defun romacs-list-rows-show-last ()
  "Move to the list's last row, by its source's last page alone when the
list does not reach there yet (`romacs-list-rows--show-end')."
  (if (and romacs-list-rows--ends (not romacs-list-rows--due) (not (plist-get romacs-list-rows--ends :more)))
      (romacs-list-rows-last)
    (romacs-list-rows--push-mark)
    (romacs-list-rows--show-end 'last)))

(defun romacs-list-rows-show-first ()
  "Show the list from its start, point on the first row, for a while: the mark
stays.  When the list does not reach there yet its source's first page alone
is read, and the other windows are back on their rows once those come.  In a
window too short for the head and a row, the row shows."
  (if (and (plist-get romacs-list-rows--ends :less) (not romacs-list-rows--due)) (romacs-list-rows--show-end 'first)
    (goto-char (romacs-list-rows--from))
    (romacs-list--to-stop))
  (set-window-start nil (point-min) t))

(defun romacs-list-rows-show-head ()
  "Have the selected window, which shows this list, start with its head.  If it
did not, or rows are missing after it, point goes to the first row
\(`romacs-list-rows-show-first'), but the head shows even where that has no room."
  (unless (and (romacs-list-rows-headed-p (selected-window)) (not (plist-get romacs-list-rows--ends :less)))
    (set-window-vscroll nil 0 t)
    (romacs-list-rows-show-first)
    (set-window-start nil (point-min))))

(defun romacs-list-rows--pop-mark ()
  "Before the mark is popped while its row has not come, show that row
and put the mark on it, so the pop goes there."
  (when-let* (((and (eq this-command 'set-mark-command) (consp prefix-arg)))
              (spot (cdr (seq-find (lambda (spot) (and (markerp (car spot)) (romacs-list-rows--here-p (car spot))))
                                   romacs-list-rows--spots))))
    (save-excursion
      (romacs-list-rows--show-spots (cons (cons (selected-window) spot) (romacs-list-rows--others)) t)
      (when (equal (get-text-property (pos-bol) 'romacs-list-id) (car spot))
        (set-marker (mark-marker) (point))))))

(defun romacs-list-rows-find (id key &optional gone)
  "Move to the row named ID, of the source's KEY; return its start, or nil.
No text yet, its page is shown; with more windows, it is grown to if it can.
When the source has it no more, call GONE and stay, or show the first page."
  (let ((there (lambda () (romacs-list-goto id))) (windows (romacs-list-windows (current-buffer))))
    (cond ((or (funcall there) (and (cdr windows) (romacs-list-rows--grow-until there nil))))
          ((not (or (buffer-narrowed-p) (and (cdr windows) (< (plist-get romacs-list-rows--ends :rows) romacs-list-rows-limit))))
           (setq romacs-list-rows--jump (and (not romacs-list-rows--due) 'end))
           (romacs-list-rows--show-spots
            `((,(car windows) ,id ,key ,(if windows (/ (window-body-height (car windows)) 2) 0) 0)
              ,@(assq-delete-all (car windows) (romacs-list-rows--window-spots)))
            t (and gone (lambda ()
                          (romacs-list-rows--drop-jump)
                          (when romacs-list-rows--due ; One was before.
                            (setq romacs-list-rows--due (cons #'romacs-list-rows-redraw #'romacs-list-rows-redraw)))
                          (funcall gone))))
           (funcall there)))))

(defun romacs-list-rows--count-to (n)
  "End the count at N.  Find its page now or later, or report a miss."
  (let* ((row (romacs-list-rows--nth n)) (id (car row)) (key (cdr row)) (gone nil))
    (unless (and id (if (not key) (romacs-list-goto id)
                      (or (romacs-list-rows-find id key (lambda () (setq gone t) (message "Row %d is gone" n)))
                          gone romacs-list-rows--ticket)))
      (message "Could not locate row %d" n))
    t))

(defun romacs-list-rows--to-nth (n)
  "Move to row N from the first, clamping only at a known or narrowed end."
  (let ((at (save-excursion
              (goto-char (romacs-list-rows--from))
              (and (zerop (forward-line (1- n))) (not (eobp)) (get-text-property (point) 'romacs-list-row) (point)))))
    (cond (at (goto-char at))
          ((or (buffer-narrowed-p) (not (plist-get romacs-list-rows--ends :more))) (romacs-list-rows--to-last) t)
          ((romacs-list-rows--full-p) (romacs-list-rows--count-to n)))))

(defun romacs-list-rows-goto (n)
  "Move to row N, counted from 1 within the restriction."
  (interactive "NRow: " romacs-list-rows-mode)
  (romacs-list-rows--push-mark)
  (let ((n (max 1 n)))
    (if (buffer-narrowed-p) (romacs-list-rows--to-nth n)
      (romacs-list-rows--until
       (lambda ()
         (if (plist-get romacs-list-rows--ends :less)
             (and (romacs-list-rows--full-p) (romacs-list-rows--count-to n))
           (romacs-list-rows--until (lambda () (romacs-list-rows--to-nth n)) 'more) t))
       'less))))

(defun romacs-list-rows-mark-whole ()
  "Mark the whole list, every row of it text first, or say that it is not whole."
  (interactive nil romacs-list-rows-mode)
  (let ((partly (romacs-list-rows--bring-or-say "to mark them" "Marked")))
    (call-interactively #'mark-whole-buffer)
    (when partly (message "%s" partly))))

(defun romacs-list-rows-last-or (n)
  "Move to row N, or without one to the last."
  (interactive "P" romacs-list-rows-mode)
  (if n (romacs-list-rows-goto (prefix-numeric-value n)) (romacs-list-rows-last)))

(defun romacs-list-rows-first-or (n)
  "Move to row N, or without one to the first."
  (interactive "P" romacs-list-rows-mode)
  (if n (romacs-list-rows-goto (prefix-numeric-value n)) (romacs-list-rows-first)))

(defvar-keymap romacs-list-rows-mode-map
  :doc "Keys of a list of a source's rows."
  :parent romacs-list-mode-map
  "<remap> <end-of-buffer>" #'romacs-list-rows-last
  "<remap> <beginning-of-buffer>" #'romacs-list-rows-first
  "<remap> <evil-goto-line>" #'romacs-list-rows-last-or
  "<remap> <evil-goto-first-line>" #'romacs-list-rows-first-or
  "<remap> <isearch-forward>" #'romacs-list-rows-search
  "<remap> <mark-whole-buffer>" #'romacs-list-rows-mark-whole
  "/" #'romacs-list-rows-filter
  "<remap> <goto-line>" #'romacs-list-rows-goto)

(define-derived-mode romacs-list-rows-mode romacs-list-mode "Rows"
  "A list of a source's rows, however many (romacs-list-rows.el)."
  :interactive nil
  (setq-local buffer-undo-list t
              romacs-list-redraw-function #'romacs-list-rows-redraw
              romacs-list-reach-function #'romacs-list-rows--reach
              romacs-list-shown-function #'romacs-list-rows--shown)
  (add-hook 'romacs-text-search-functions #'romacs-list-rows--bring-or-say nil t)
  (add-hook 'pre-command-hook #'romacs-list-rows--drop-jump nil t)
  (add-hook 'pre-command-hook #'romacs-list-rows--pop-mark nil t)
  (add-hook 'post-command-hook #'romacs-list-rows--stay -20 t)
  (add-hook 'post-command-hook #'romacs-list-rows--off-sides -10 t)
  ;; Widened, shown again or past an error, it goes on.
  (add-hook 'post-command-hook #'romacs-list-rows--schedule nil t)
  ;; A window scrolled from another one gets near an end too.
  (add-hook 'window-scroll-functions #'romacs-list-rows--scrolled nil t)
  (add-hook 'kill-buffer-hook #'romacs-list-rows-retire nil t)
  (add-hook 'change-major-mode-hook #'romacs-list-rows-retire nil t))

(provide 'romacs-list-rows)
;;; romacs-list-rows.el ends here
