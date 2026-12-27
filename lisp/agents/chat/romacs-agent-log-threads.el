;;; romacs-agent-log-threads.el --- The threads of a chat's round  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Which threads a chat shows under its transcript, and in what order.  A
;; round (romacs-agent-round.el) is the threads that have not ended, and
;; those that ended since the user last wrote.  Rows are first those that
;; need the user, then those that failed, then those that have not ended,
;; each as they started, so that work alone moves no row.  Those that are
;; done are counted.
;;
;; `romacs-agent-log-threads-of' reads worker rows once.  From then on
;; `romacs-agent-log-threads-change' takes one row at a time: what a thread
;; does replaces its row in place, however many there are.  Their lines make
;; a section, and the view (romacs-agent-log-activity.el) writes only those
;; that changed.

;;; Code:

(require 'cl-lib)
(require 'romacs-agent-core)
(require 'romacs-agent-status)
(require 'romacs-agent-selection)
(require 'romacs-agent-glyphs)
(require 'romacs-agent-ui-marks)
(require 'romacs-truncate)
(require 'romacs-ui-card)
(require 'romacs-working)

(defconst romacs-agent-log-threads-cap 8
  "How many threads have a row.  Those that need the user all have one.")

(defconst romacs-agent-log-threads-states
  '((working chip-working "Working") (approval chip-you "Needs approval") (question chip-you "Asks you")
    (watching watching "Job") (waiting waiting "Workers") (queued queued "Queued") (limited limited "Limit")
    (idle task-idle "Idle") (completed completed nil) (failed failure "Failed"))
  "The glyph roles and labels for delegated threads.")

;;; One thread's row

(defun romacs-agent-log-threads-id (row)
  "The id of the delegated session worker ROW is, or nil for a harness's
own subagent: a row as the session's record has it, or as its summary does."
  (or (plist-get row :id) (and-let* ((child (plist-get row :session))) (romacs-agent-id child))))

(defun romacs-agent-log-threads-key (row)
  "The state thread ROW shows: what goes on in it, settled or not, else how
it was left, whatever closed it."
  (let ((key (plist-get row :key)) (left (plist-get row :inactive)))
    (cond ((plist-get row :going))
          ((or (memq key romacs-agent-ui--live-keys) (eq key 'limited)) key)
          ;; Seen, one that failed is idle.
          ((eq left 'failed) left)
          ((eq key 'idle) key)
          (t left))))

(defun romacs-agent-log-threads-asks-p (row)
  "Whether thread ROW needs the user."
  (memq (romacs-agent-log-threads-key row) '(approval question)))

(defun romacs-agent-log-threads-open-p (row)
  "Whether thread ROW has not ended: something goes on in it, or it waits
for its usage limit to reset."
  (and (romacs-agent-log-threads-id row)
       (let ((key (romacs-agent-log-threads-key row))) (or (memq key romacs-agent-ui--live-keys) (eq key 'limited)))))

(defun romacs-agent-log-threads-ended-p (row since)
  "Whether thread ROW ended in the round that began SINCE, nil for none known."
  (and since (romacs-agent-log-threads-id row) (not (romacs-agent-log-threads-open-p row))
       (>= (or (plist-get row :ended) 0) since)))

(defun romacs-agent-log-threads-failed-p (row)
  "Whether thread ROW, ended, failed."
  (eq (romacs-agent-log-threads-key row) 'failed))

(defun romacs-agent-log-threads--kind (row since)
  "What thread ROW counts as in the round that began SINCE: it `asks' the
user, `failed', is `working', is `waiting' for something else, or is
`done'.  Nil when it is not in it.  ROW can be nil."
  (cond ((null row) nil)
        ((romacs-agent-log-threads-open-p row)
         (cond ((romacs-agent-log-threads-asks-p row) 'asks)
               ((eq (romacs-agent-log-threads-key row) 'working) 'working)
               (t 'waiting)))
        ((romacs-agent-log-threads-ended-p row since) (if (romacs-agent-log-threads-failed-p row) 'failed 'done))))

(defun romacs-agent-log-threads--place (kind)
  "Where threads of KIND stand among those with a row, or nil for none."
  (pcase kind ('asks 0) ('failed 1) ((or 'working 'waiting) 2)))

(defun romacs-agent-log-threads-listed-p (row since)
  "Whether thread ROW has a row in the round that began SINCE."
  (and (romacs-agent-log-threads--place (romacs-agent-log-threads--kind row since)) t))

(defun romacs-agent-log-threads--before-p (a b since)
  "Whether thread A's row comes before B's in the round that began SINCE.
One with no time of its start comes last."
  (let ((x (romacs-agent-log-threads--place (romacs-agent-log-threads--kind a since)))
        (y (romacs-agent-log-threads--place (romacs-agent-log-threads--kind b since))))
    (if (/= x y) (< x y)
      (let ((x (or (plist-get a :started) most-positive-fixnum)) (y (or (plist-get b :started) most-positive-fixnum)))
        (or (< x y) (and (= x y) (string< (romacs-agent-log-threads-id a) (romacs-agent-log-threads-id b))))))))

(defun romacs-agent-log-threads--limit (resets now)
  "The label of a thread at its usage limit until RESETS, if known.
Within a day of NOW that is the hour, else the day."
  (if (not (and (numberp resets) (> resets now))) "Limit"
    (format-time-string (if (< (- resets now) 86400) "Limit until %H:%M" "Limit until %b %-d") resets)))

(defun romacs-agent-log-threads-label (row &optional mark)
  "Return the short activity label for delegated thread ROW.
At work, that is what its MARK, when given, shows: nothing heard lately, or
something."
  (let ((unit (plist-get row :unit)) (key (romacs-agent-log-threads-key row)))
    (cond ((and mark (romacs-working-mark-silent-p mark)) "Quiet")
          (unit (romacs-agent-watch-label unit))
          ((eq key 'limited) (romacs-agent-log-threads--limit (plist-get row :resets) (float-time)))
          (t (nth 2 (assq key romacs-agent-log-threads-states))))))

(defun romacs-agent-log-threads-model (row)
  "What delegated thread ROW runs on, without its harness's name, or nil."
  (when-let* ((harness (plist-get row :harness))
              (model (plist-get row :model))
              ((stringp model))
              ((not (string-empty-p model))))
    (romacs-agent-ui--instance nil harness model nil)))

;;; The section's lines

(defconst romacs-agent-log-threads--title-column 3
  "Where titles start, a heading's too: after a mark and a space.")

(defun romacs-agent-log-threads-clip (text width)
  "A single line of TEXT that fits WIDTH."
  (let ((line (if (string-match-p "  \\|[^ -~]" text)
                  (replace-regexp-in-string "[[:space:]]+" " " text)
                text)))
    ;; The caller can add a face to the result, even when it fits.
    (if (<= (string-width line) width) (copy-sequence line)
      (let* ((dots (truncate-string-ellipsis))
             (room (- width (string-width dots))))
        (if (< room 0) (romacs-truncate-head line width)
          (concat (string-trim-right (romacs-truncate-head line room)) dots))))))

(defun romacs-agent-log-threads--title (row)
  "Thread ROW's title."
  (or (plist-get row :title) "Delegated thread"))

(defun romacs-agent-log-threads--line-room (width)
  "Room for title and state in WIDTH, leaving three columns between them
where both can keep their minimum width."
  (max 2 (- width romacs-agent-log-threads--title-column (if (> width 20) 3 2))))

(defun romacs-agent-log-threads-cell-width ()
  "Pixel width of a cell in this chat, using the frame's unless remapped."
  (if (assq 'default face-remapping-alist) (default-font-width) (frame-char-width)))

(defun romacs-agent-log-threads--distance (columns &optional cell)
  "COLUMNS of buffer text at CELL pixels for `:align-to', which counts frame columns."
  (let ((cell (or cell (romacs-agent-log-threads-cell-width))))
    (if (= cell (frame-char-width)) columns (list (* columns cell)))))

(defun romacs-agent-log-threads--stand-in ()
  "The room before a line's words that has no mark."
  (propertize " " 'display `(space :align-to ,(romacs-agent-log-threads--distance romacs-agent-log-threads--title-column))))

(defun romacs-agent-log-threads--menu-label (text width &optional inline)
  "Show that TEXT opens the round menu if the cue fits in WIDTH.
An INLINE count needs no space between its last digit and the cue."
  (let ((cue (if inline "▾" " ▾")))
    (if (and width (<= (+ (string-width text) (string-width cue)) width))
        (concat text (propertize cue 'face 'romacs-ui-rule-label))
      text)))

(defun romacs-agent-log-threads--label (group count &optional inline)
  "Name GROUP with its COUNT, INLINE or in a tag clear of the focus outline."
  (let ((number (number-to-string count)))
    (concat (propertize (symbol-name group) 'face (if (eq group 'Commands) 'romacs-ui-muted 'romacs-ui-section-heading))
            " " (cond (inline (propertize number 'face 'romacs-ui-muted))
                      ((eq group 'Threads)
                       (romacs-ui-tag number :look 'muted :bleed (cons 0 (- (min 4 (romacs-ui-zoomed 4))))))
                      (t (romacs-ui-tag number :look 'muted))))))

(defun romacs-agent-log-threads-heading (group count)
  "Label the harness's COUNT rows in GROUP, keeping Commands separate."
  (let ((commands (eq group 'Commands)))
    (concat (and commands (romacs-agent-log-threads--stand-in))
            (romacs-agent-log-threads--label group count)
            (and commands (concat " " (romacs-ui-rule :align-to 'right))) "\n")))

(defun romacs-agent-log-threads-row (mark title state kept width)
  "A worker's line WIDTH columns wide: MARK, two columns, TITLE, and STATE
at the right edge.  TITLE leaves KEPT columns for STATE, which has all that
TITLE does not take."
  (let* ((room (if (string-empty-p state) (- width romacs-agent-log-threads--title-column) (romacs-agent-log-threads--line-room width)))
         ;; A title keeps eight columns unless lending one or two shows
         ;; a short state in full, such as "Asks you".
         (left (- room kept))
         (budget (if (and (<= kept 8) (>= left 6)) left (max 8 left)))
         (title (romacs-agent-log-threads-clip title (max 1 (min room budget))))
         (state (romacs-agent-log-threads-clip state (- room (string-width title)))))
    (concat mark (romacs-agent-log-threads--stand-in) (propertize title 'romacs-agent-log-thread-title t)
            (unless (string-empty-p state)
              (concat (propertize " " 'display `(space :align-to (- right ,(romacs-agent-log-threads--distance (string-width state)))))
                      state))
            "\n")))

(defun romacs-agent-log-threads--face (row)
  "The face of thread ROW's mark and state: a colour when it needs the user
or failed."
  (cond ((romacs-agent-log-threads-asks-p row) 'romacs-agent-approval)
        ((romacs-agent-log-threads-failed-p row) 'romacs-agent-error)
        (t 'romacs-ui-muted)))

(defun romacs-agent-log-threads--state (row mark columns)
  "What thread ROW, marked with MARK, does; nothing when it works, which its
mark says.  At its limit it says until when if that fits COLUMNS."
  (let* ((key (romacs-agent-log-threads-key row)) (quiet (and mark (romacs-working-mark-silent-p mark)))
         (label (if (eq key 'watching) "Waits for a job" (romacs-agent-log-threads-label row mark)))
         (label (if (and (eq key 'limited) (> (length label) columns)) "Limit" label)))
    (if (and (eq key 'working) (not quiet)) ""
      (propertize label 'face (romacs-agent-log-threads--face row)))))

(defun romacs-agent-log-threads--mark (row)
  "The mark of thread ROW, not at work."
  (let ((face (romacs-agent-log-threads--face row)))
    (propertize (romacs-agent-glyph (pcase face ('romacs-agent-approval 'chip-you) ('romacs-agent-error 'failure) (_ 'chip-rests)))
                'face face)))

(defun romacs-agent-log-threads-line (row mark width)
  "Thread ROW's line WIDTH columns wide, after MARK if it is at work."
  (let* ((title (romacs-agent-log-threads--title row))
         (state (romacs-agent-log-threads--state row mark (- (romacs-agent-log-threads--line-room width) (string-width title)))))
    (romacs-agent-log-threads-row (or mark (romacs-agent-log-threads--mark row)) title state (string-width state) width)))

(defun romacs-agent-log-threads--note (text face)
  "TEXT in FACE over the note's, after the dot that parts it from what it follows."
  (let ((note (copy-sequence text)))
    (add-face-text-property 0 (length note) face t note)
    (concat (propertize " · " 'face 'romacs-agent-log-note) note)))

(defun romacs-agent-log-threads-menu-line (title activity prefix width face &optional activity-face model)
  "Draw TITLE in FACE and ACTIVITY after PREFIX, within WIDTH, wrapping
under TITLE in a narrower window.
With ACTIVITY-FACE, make room for the inactive state word before the title.
MODEL comes last, and only where all of it fits in what these leave."
  (let* ((room (max 1 (- width (string-width (or prefix "")) 1)))
         (title-width (if (> room 14) (min 40 (/ room 2)) room))
         (name (romacs-agent-log-threads-clip
                title (if (and activity-face activity)
                          (max 1 (min title-width (- room 3 (string-width activity)))) title-width)))
         (action (- room (string-width name) 3))
         (note-face (or activity-face 'romacs-agent-log-note))
         (doing (and activity (> action 2) (romacs-agent-log-threads-clip activity action)))
         (left (- action (if doing (+ (string-width doing) 3) 0))))
    (concat (propertize (concat prefix (propertize name 'face face)
                                (and doing (romacs-agent-log-threads--note doing note-face))
                                (and model (<= (string-width model) left)
                                     (romacs-agent-log-threads--note model note-face)))
                        'help-echo (string-join (delq nil (list title activity model)) " · ")
                        'wrap-prefix (make-string (string-width (or prefix "")) ?\s)))))

;;; The round

(cl-defstruct (romacs-agent-log-threads (:constructor romacs-agent-log-threads--make) (:copier nil))
  "The threads of a round: when it began (SINCE), the rows of those LISTED,
in order, the cell of that list each has by its id (CELLS), and how many
there are of each kind, `romacs-agent-log-threads--kind' (COUNTS)."
  since listed (cells (make-hash-table :test #'equal)) (counts (make-hash-table :test #'eq)))

(defun romacs-agent-log-threads--tally (threads kind by)
  "Count BY more of KIND, if it is one, among THREADS."
  (when kind (cl-incf (gethash kind (romacs-agent-log-threads-counts threads) 0) by)))

(defun romacs-agent-log-threads-count (threads &rest kinds)
  "How many THREADS are of KINDS."
  (cl-loop for kind in kinds sum (gethash kind (romacs-agent-log-threads-counts threads) 0)))

(defun romacs-agent-log-threads-of (rows since)
  "The round that began SINCE, of worker ROWS."
  (let ((threads (romacs-agent-log-threads--make :since since)) (listed nil))
    (dolist (row rows)
      (let ((kind (romacs-agent-log-threads--kind row since)))
        (romacs-agent-log-threads--tally threads kind 1)
        (when (romacs-agent-log-threads--place kind) (push row listed))))
    (setq listed (sort listed (lambda (a b) (romacs-agent-log-threads--before-p a b since))))
    (cl-loop for cell on listed
             do (puthash (romacs-agent-log-threads-id (car cell)) cell (romacs-agent-log-threads-cells threads)))
    (setf (romacs-agent-log-threads-listed threads) listed)
    threads))

(defun romacs-agent-log-threads--insert (threads row)
  "List ROW in its place among THREADS, whose other cells stay."
  (let ((cell (list row)) (at (romacs-agent-log-threads-listed threads)) (since (romacs-agent-log-threads-since threads)))
    (if (or (null at) (romacs-agent-log-threads--before-p row (car at) since))
        (setf (cdr cell) at (romacs-agent-log-threads-listed threads) cell)
      (while (and (cdr at) (romacs-agent-log-threads--before-p (cadr at) row since)) (setq at (cdr at)))
      (setf (cdr cell) (cdr at) (cdr at) cell))
    (puthash (romacs-agent-log-threads-id row) cell (romacs-agent-log-threads-cells threads))))

(defun romacs-agent-log-threads--remove (threads row)
  "Take ROW off the list of THREADS, whose other cells stay."
  (let* ((id (romacs-agent-log-threads-id row)) (cells (romacs-agent-log-threads-cells threads)))
    (setf (romacs-agent-log-threads-listed threads) (delq (car (gethash id cells)) (romacs-agent-log-threads-listed threads)))
    (remhash id cells)))

(defun romacs-agent-log-threads-change (threads old row)
  "Have THREADS say ROW, nil for a thread gone, where they said OLD, nil for
a new one.  `moved' when that changes which rows there are or their order,
`counted' when only what is said of those without one, else nil."
  (let* ((since (romacs-agent-log-threads-since threads))
         (from (romacs-agent-log-threads--kind old since)) (to (romacs-agent-log-threads--kind row since))
         (was (romacs-agent-log-threads--place from)) (is (romacs-agent-log-threads--place to)))
    (unless (eq from to)
      (romacs-agent-log-threads--tally threads from -1)
      (romacs-agent-log-threads--tally threads to 1))
    (cond ((not (and (eq was is) (or (null is) (equal (plist-get old :started) (plist-get row :started)))))
           (when was (romacs-agent-log-threads--remove threads old))
           (when is (romacs-agent-log-threads--insert threads row))
           'moved)
          (t (when is (setcar (gethash (romacs-agent-log-threads-id row) (romacs-agent-log-threads-cells threads)) row))
             ;; One new to the round, or out of it, changes how many it has.
             (and (not (eq from to))
                  (or (null from) (null to)
                      (> (romacs-agent-log-threads-total threads) (romacs-agent-log-threads--room threads)))
                  'counted)))))

(defun romacs-agent-log-threads-total (threads)
  "How many threads THREADS' round has."
  (romacs-agent-log-threads-count threads 'asks 'failed 'working 'waiting 'done))

(defun romacs-agent-log-threads-over-p (threads)
  "Whether all THREADS ended."
  (zerop (romacs-agent-log-threads-count threads 'asks 'working 'waiting)))

(defun romacs-agent-log-threads--room (threads)
  "How many rows THREADS can show: all that need the user."
  (max romacs-agent-log-threads-cap (romacs-agent-log-threads-count threads 'asks)))

(defun romacs-agent-log-threads-shown (threads)
  "The rows THREADS show."
  (take (romacs-agent-log-threads--room threads) (romacs-agent-log-threads-listed threads)))

;;; What is said of all of them

(defun romacs-agent-log-threads--summary (label total done width pad)
  "Fit LABEL and DONE of TOTAL within WIDTH columns, after PAD pixels.
Leave a cell after the result.  Use an inline count before shortening it."
  (let* ((all (= done total))
         (meta (cond (all "all done") ((> done 0) (format "%d done" done))))
         (cell (romacs-agent-log-threads-cell-width))
         (unit (romacs-agent-log-threads--distance 1 cell))
         (edge (if meta `(- right ,unit) 'right))
         (rule (concat " " (romacs-ui-rule :align-to edge :meta meta :unit unit)))
         (available (- width (ceiling pad cell)))
         (room (- available (string-width rule) (if meta 1 0)))
         (inline (< room (+ (string-width label) 2)))
         (title (if inline (romacs-agent-log-threads--label 'Threads total t) label))
         (marked (+ (string-width title) (if inline 1 2))))
    (when (and meta (< room marked))
      ;; Replace the rule by a single stretch, keeping a gap and a trailing cell.
      (when (> (string-width meta) (- available marked 2))
        (setq meta (if all "done" (concat (number-to-string done) (romacs-agent-glyph 'ok)))))
      (let* ((tail (1+ (string-width meta)))
             (target (romacs-agent-log-threads--distance tail cell))
             (space (- width tail 1)))
        (setq pad (min pad (* cell (max 0 (- space marked))))
              room (- space (ceiling pad cell))
              rule (concat (propertize " " 'display `(space :align-to (- right ,target)))
                           (propertize meta 'face 'romacs-ui-rule-label)))))
    (concat (and (> pad 0) (propertize " " 'display `(space :width (,pad))))
            (romacs-agent-log-threads--menu-label title room inline) rule)))

(defun romacs-agent-log-threads-head (threads width &optional pad)
  "Count THREADS within WIDTH columns.  After the round, stand in PAD pixels."
  (let* ((total (romacs-agent-log-threads-total threads))
         (label (romacs-agent-log-threads--label 'Threads total)))
    (concat (if (romacs-agent-log-threads-over-p threads)
                (romacs-agent-log-threads--summary label total (romacs-agent-log-threads-count threads 'done) width (or pad 0))
              (romacs-agent-log-threads--menu-label label width))
            "\n")))

(defun romacs-agent-log-threads--hidden (threads)
  "How many of THREADS without a row there are of each kind, as (KIND . N).
Once all ended the first line counts those that are done."
  (let ((shown (mapcar (lambda (row) (romacs-agent-log-threads--kind row (romacs-agent-log-threads-since threads)))
                       (romacs-agent-log-threads-shown threads))))
    (cl-loop for kind in (if (romacs-agent-log-threads-over-p threads) '(failed) '(failed working waiting done))
             for n = (- (romacs-agent-log-threads-count threads kind) (cl-count kind shown))
             when (> n 0) collect (cons kind n))))

(defun romacs-agent-log-threads-more (threads width)
  "The last line of THREADS, WIDTH columns wide, for those without a row:
how many of each kind, nil for none.  Those that wait for something else
are held up.  Those who need the user always have a row."
  (when-let* ((hidden (romacs-agent-log-threads--hidden threads)))
    (let* ((mixed (cdr hidden))
           (counts (mapconcat (pcase-lambda (`(,kind . ,n))
                                (let ((words (format (if mixed "%d %s" "%d more %s") n (if (eq kind 'waiting) "held up" kind))))
                                  (if (eq kind 'failed) (propertize words 'face 'romacs-agent-error) words)))
                              hidden ", "))
           (room (max 1 (- width romacs-agent-log-threads--title-column)))
           (line (romacs-agent-log-threads-clip
                  (concat (and mixed (format "%d more: " (apply #'+ (mapcar #'cdr hidden)))) counts) room)))
      (add-face-text-property 0 (length line) 'romacs-ui-muted t line)
      (concat (romacs-agent-log-threads--stand-in) (romacs-agent-log-threads--menu-label line room) "\n"))))

(provide 'romacs-agent-log-threads)
;;; romacs-agent-log-threads.el ends here
