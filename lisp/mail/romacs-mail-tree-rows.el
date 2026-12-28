;;; romacs-mail-tree-rows.el --- Visible thread rows and lazy paging -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Decide which messages a filter or fold leaves visible, keep the
;; selection and fetch the next page as the view grows.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'romacs-mail-find)
(require 'romacs-mail-message)
(require 'romacs-mail-tree-format)
(require 'romacs-rows)
(require 'romacs-list-rows)

(defvar-local romacs-mail-tree--rows nil
  "Vector of the daemon's row hash tables, in tree order, their ids and
parents names of mails (`romacs-mail-name-rows').")
(defvar-local romacs-mail-tree--by-id nil "Hash table from message id to its row.")
(defvar-local romacs-mail-tree--visible nil "Vector of the rows shown, in order.")
(defvar-local romacs-mail-tree--context nil "Hash table of the ids shown only as context.")
(defvar-local romacs-mail-tree--narrowed nil
  "Non-nil when a filter or a sender chose the rows shown.
What is asked for since does not count until it is drawn.")
(defvar-local romacs-mail-tree--truncated nil "Non-nil when the thread was truncated to its first rows.")
(defvar-local romacs-mail-tree--cut nil "`romacs-mail-tree--truncated' as it was when the rows were drawn.")
(defvar-local romacs-mail-tree--places nil "Each shown row's `romacs-mail-tree-place', as `romacs-mail-tree--visible'.")
(defvar-local romacs-mail-tree--index nil "Hash table from a shown message id to its index in `romacs-mail-tree--visible'.")
(defvar-local romacs-mail-tree--descendant-counts nil "Hash table from message id to its reply range in `romacs-mail-tree--rows'.")
(defvar-local romacs-mail-tree--source nil "The tree's source once the list has registered it, even while pending.")
(defvar-local romacs-mail-tree--format nil "Function making shown row I a list row.")
(defvar-local romacs-mail-tree--summary-cache nil "`romacs-mail-tree--summary' of rows until changed.")
(defvar-local romacs-mail-tree--collapsed nil "Hash table of message ids whose replies are hidden.")
(defvar-local romacs-mail-tree--narrowing nil
  "What `romacs-mail-tree--narrow' was last told: (FILTER ONLY ANSWER), or nil.")
(defvar-local romacs-mail-tree--query-matches nil "Hash table of message ids the search matches, or nil.")
(defvar-local romacs-mail-tree--query-terms nil "The search's text terms.")

;;; Filtering and folding

(defun romacs-mail-tree--take-matches (result)
  "Keep the search's matches and terms a `tree' RESULT gives."
  (let ((matches (gethash "matches" result))
        (terms (gethash "terms" result)))
    (setq romacs-mail-tree--query-terms (and (vectorp terms) (append terms nil))
          romacs-mail-tree--query-matches
          (and (vectorp matches) (> (length matches) 0)
               (let ((table (make-hash-table :test #'equal)))
                 (seq-doseq (id matches) (puthash id t table))
                 table)))))

(defun romacs-mail-tree--narrow (filter only &optional answer)
  "Have the messages match the text FILTER and be from the sender ONLY, nil any.
ANSWER is the daemon's match table (id -> match), `failed' to show all
on error, or nil to match from what is known of the rows here."
  (setq romacs-mail-tree--narrowing (and (or filter only) (list filter only answer))))

(defun romacs-mail-tree--filter () "The filter's text, or nil." (car romacs-mail-tree--narrowing))
(defun romacs-mail-tree--only () "The sender shown alone, or nil." (cadr romacs-mail-tree--narrowing))
(defun romacs-mail-tree--answer () "The filter's answer." (caddr romacs-mail-tree--narrowing))
(defun romacs-mail-tree--found ()
  "The daemon's table of what matches the filter, or nil."
  (when (hash-table-p (romacs-mail-tree--answer)) (romacs-mail-tree--answer)))

(defun romacs-mail-tree--terms (filter)
  "Return FILTER's words without case or accents; `tag:T' words match a tag."
  (and filter (split-string (romacs-search-fold filter) nil t)))

(defun romacs-mail-tree--text-terms (filter)
  "Return FILTER's words that match text, not tags."
  (seq-remove (lambda (term) (string-prefix-p "tag:" term)) (romacs-mail-tree--terms filter)))

(defun romacs-mail-tree--matcher (filter only &optional found)
  "Return a predicate over rows for FILTER and sender ONLY, or nil when neither.
A row matches when it is from ONLY, has every `tag:T' of FILTER as a tag,
and FILTER's words: as FOUND (a hash table of message ids) says, else
each in its author, subject or snippet, whatever its case or accents."
  (let ((terms (romacs-mail-tree--terms filter)))
    (when (or terms only)
      (lambda (row)
        (and (or (null only) (equal (gethash "from" row) only))
             (cl-every
              (lambda (term)
                (cond
                 ((string-prefix-p "tag:" term)
                  (member (substring term 4) (mapcar #'romacs-search-fold (romacs-mail-message-tags row))))
                 (found (gethash (gethash "id" row) found))
                 (t (cl-some (lambda (key)
                               (let ((text (gethash key row)))
                                 (and (stringp text) (romacs-search-folded term text))))
                             '("name" "from" "subject" "snippet")))))
              terms))))))

(defun romacs-mail-tree--marked-terms ()
  "The words rows and opened messages mark: the filter's, else the search's."
  (mapcar (lambda (term) (string-trim-right term "\\*"))
          (or (romacs-mail-tree--text-terms (romacs-mail-tree--filter))
              romacs-mail-tree--query-terms)))

(defun romacs-mail-tree--searching-p ()
  "Whether rows show as matches of a search or a filter, others as context."
  (and (or romacs-mail-tree--narrowing romacs-mail-tree--query-matches) t))

(defun romacs-mail-tree--shown (rows by-id collapsed match)
  "Return (SHOWN . CONTEXT) for ROWS, hiding replies under COLLAPSED ids.
A MATCH predicate keeps matches and their ancestors (found via BY-ID).
A MATCH table of search hits keeps every row.  CONTEXT maps the ids of
nonmatching rows that still show.  With nil MATCH all rows match."
  (let ((keep (and (functionp match) (make-hash-table :test #'equal)))
        (marked (and (hash-table-p match) match))
        (context (make-hash-table :test #'equal))
        (out nil) (skip nil))
    (when keep
      (seq-doseq (row rows)
        (when (funcall match row)
          (puthash (gethash "id" row) 'match keep)
          (let ((parent (gethash "parent" row)))
            (while (and parent (not (eq parent :null)) (not (gethash parent keep)))
              (puthash parent 'context keep)
              (setq parent (let ((up (gethash parent by-id))) (and up (gethash "parent" up)))))))))
    (seq-doseq (row rows)
      (let ((depth (romacs-mail-tree--depth row))
            (id (gethash "id" row)))
        (when (and skip (<= depth skip)) (setq skip nil))
        (unless skip
          (let ((kind (if keep (gethash id keep) 'match)))
            ;; A fold hides replies only under a row that shows with its count.
            (when kind
              (push row out)
              (when (or (eq kind 'context) (and marked (not (gethash id marked))))
                (puthash id t context))
              (when (and collapsed (gethash id collapsed)) (setq skip depth)))))))
    (cons (vconcat (nreverse out)) context)))

(defun romacs-mail-tree--descendants (rows index)
  "Return how many rows of ROWS after INDEX reply under it."
  (let ((depth (romacs-mail-tree--depth (aref rows index)))
        (n 0) (i (1+ index)))
    (while (and (< i (length rows)) (> (romacs-mail-tree--depth (aref rows i)) depth))
      (setq n (1+ n) i (1+ i)))
    n))

(defun romacs-mail-tree--descendant-counts (rows)
  "Map each id in ROWS to the half-open range of its replies, (START . END)."
  (let ((n (length rows)) (counts (make-hash-table :test #'equal :size (length rows))) (stack nil))
    (dotimes (i n)
      (let* ((row (aref rows i)) (d (romacs-mail-tree--depth row)))
        (while (and stack (>= (cddr (car stack)) d))
          (let ((top (pop stack))) (puthash (car top) (cons (1+ (cadr top)) i) counts)))
        (push (cons (gethash "id" row) (cons i d)) stack)))
    (while stack (let ((top (pop stack))) (puthash (car top) (cons (1+ (cadr top)) n) counts)))
    counts))

(defun romacs-mail-tree--fold-count (rows id)
  "Return how many of ROWS reply under message ID."
  (if (and (eq rows romacs-mail-tree--rows) romacs-mail-tree--descendant-counts)
      (let ((range (gethash id romacs-mail-tree--descendant-counts))) (if range (- (cdr range) (car range)) 0))
    (let ((index (cl-position id rows :test #'equal :key (lambda (r) (gethash "id" r)))))
      (if index (romacs-mail-tree--descendants rows index) 0))))

(defun romacs-mail-tree--summary (rows)
  "Return a plist summarising ROWS: :count, :unread, :first, :last dates,
:authors (the three names with most messages), :others (how many more)
:common, the tags every row has, and :before, unread totals before each index."
  (let ((counts (make-hash-table :test #'equal))
        (common (and (> (length rows) 0) (romacs-mail-message-tags (aref rows 0))))
        (before (make-vector (1+ (length rows)) 0)) (i 0)
        (unread 0) (first nil) (last nil))
    (seq-doseq (row rows)
      (let ((date (gethash "date" row)) (tags (romacs-mail-message-tags row)))
        (when common (setq common (seq-intersection common tags)))
        (when (member "unread" tags) (cl-incf unread))
        (aset before (cl-incf i) unread)
        (when (integerp date)
          (setq first (if first (min first date) date)
                last (if last (max last date) date)))
        (cl-incf (gethash (romacs-mail-tree--name row) counts 0))))
    (let ((names nil))
      (maphash (lambda (name n) (push (cons name n) names)) counts)
      (setq names (sort names (lambda (a b) (or (> (cdr a) (cdr b))
                                                (and (= (cdr a) (cdr b)) (string< (car a) (car b)))))))
      (list :count (length rows) :unread unread :before before :first first :last last
            :authors (mapcar #'car (take 3 names))
            :others (max 0 (- (length names) 3))
            :common common))))

(defun romacs-mail-tree--thread-summary ()
  "`romacs-mail-tree--summary' of this tree's rows, kept until they change."
  (or romacs-mail-tree--summary-cache
      (setq romacs-mail-tree--summary-cache (romacs-mail-tree--summary romacs-mail-tree--rows))))

;;; Selection

(defun romacs-mail-tree--find (rows from step pred)
  "Return the index of the first row of ROWS past FROM going STEP that PRED keeps."
  (cl-loop for i = (+ from step) then (+ i step)
           while (and (>= i 0) (< i (length rows)))
           when (funcall pred (aref rows i)) return i))

(defun romacs-mail-tree--find-unread (rows from step)
  "Return the index of the first unread row of ROWS past FROM going STEP, or nil."
  (romacs-mail-tree--find rows from step #'romacs-mail-tree--unread-p))

(defun romacs-mail-tree--sibling (rows index step)
  "Return the index of the sibling of row INDEX in ROWS going STEP, or nil."
  (let* ((depth (romacs-mail-tree--depth (aref rows index)))
         (i (romacs-mail-tree--find rows index step (lambda (row) (<= (romacs-mail-tree--depth row) depth)))))
    (and i (= depth (romacs-mail-tree--depth (aref rows i))) i)))

(defun romacs-mail-tree--parent-index (rows index)
  "Return the index of the nearest row above INDEX in ROWS that it replies under."
  (let ((depth (romacs-mail-tree--depth (aref rows index))))
    (romacs-mail-tree--find rows index -1 (lambda (row) (< (romacs-mail-tree--depth row) depth)))))

(defun romacs-mail-tree--goto (id &optional quiet)
  "Move to the row of message ID, its page shown; return its start.
Unless QUIET, report when the row is not shown, as under a filter."
  (let* ((index (and romacs-mail-tree--index (gethash id romacs-mail-tree--index)))
         (pos (and index (romacs-list-rows-find id index))))
    (if pos
        (progn
          (when (eq (window-buffer (selected-window)) (current-buffer))
            (set-window-point (selected-window) pos))
          (romacs-mail-find-mark-row)
          (romacs-mail-tree--mark-ancestors)
          pos)
      (unless quiet (message "That message is not shown here"))
      nil)))

(defun romacs-mail-tree--id-at-point ()
  "Return the message id of the row shown at point, or nil.
A command acts on `romacs-list-row', which is none while rows are to come."
  (get-text-property (pos-bol) 'romacs-list-id))

(defun romacs-mail-tree--row-at-point ()
  "Return the row hash at point, or signal `user-error'."
  (or (and romacs-mail-tree--by-id
           (gethash (plist-get (romacs-list-row) :id) romacs-mail-tree--by-id))
      (user-error "No message on this line")))

(defun romacs-mail-tree--visible-index (&optional id)
  "Return the visible index of ID, or nil if hidden.  Without ID use point."
  (if id
      (and romacs-mail-tree--index (gethash id romacs-mail-tree--index))
    (or (gethash (gethash "id" (romacs-mail-tree--row-at-point)) romacs-mail-tree--index)
        (user-error "No message on this line"))))

(defun romacs-mail-tree--matching-p (row)
  "Return non-nil when ROW shows as a match, not only as context."
  (not (gethash (gethash "id" row) romacs-mail-tree--context)))

(defun romacs-mail-tree--match-from-hidden (rows row step index context)
  "From hidden ROW in ROWS, go STEP to the next visible match.
Return its position in INDEX, skipping messages shown only as CONTEXT."
  (when-let* ((from (seq-position rows row #'eq))
              (match (lambda (candidate)
                       (let ((id (gethash "id" candidate)))
                         (and (gethash id index) (not (gethash id context))))))
              (next (romacs-mail-tree--find rows from step match)))
    (gethash (gethash "id" (aref rows next)) index)))

(defun romacs-mail-tree--matching-index (step &optional id)
  "Find the next match going STEP from ID, even if hidden.
Use point only when ID is omitted."
  (if-let* ((from (romacs-mail-tree--visible-index id)))
      (romacs-mail-tree--find romacs-mail-tree--visible from step #'romacs-mail-tree--matching-p)
    (when-let* ((row (and romacs-mail-tree--by-id (gethash id romacs-mail-tree--by-id))))
      (romacs-mail-tree--match-from-hidden romacs-mail-tree--rows row step
                                           romacs-mail-tree--index romacs-mail-tree--context))))

(defun romacs-mail-tree--first-row (visible)
  "Index in VISIBLE of the newest search match, keeping reply order on ties.
Without a match, open on the first unread row or the first row."
  (let (best newest)
    (when romacs-mail-tree--query-matches
      (dotimes (i (length visible))
        (let* ((row (aref visible i)) (date (gethash "date" row)))
          (when (and (romacs-mail-tree--matching-p row) (or (null best) (> date newest)))
            (setq best i newest date)))))
    (or best (romacs-mail-tree--find-unread visible -1 1) 0)))

(defun romacs-mail-tree--drawn-p ()
  "Whether the tree's current selection of rows is on display."
  (and romacs-mail-tree--source (not (romacs-list-pending-p))))

(defun romacs-mail-tree--viewer-match (step id)
  "Find the match STEP from ID, refusing an undrawn tree even for a known ID."
  (unless (romacs-mail-tree--drawn-p) (user-error "Refresh the thread before moving between messages"))
  (romacs-mail-tree--matching-index step id))

(defun romacs-mail-tree--move-to-index (index)
  "Move to the shown row at INDEX, or say there is none."
  (if index
      (romacs-mail-tree--goto (gethash "id" (aref romacs-mail-tree--visible index)))
    (message "No more messages")))

(defvar-local romacs-mail-tree--ancestor-overlays nil
  "Overlays lighting the graph of the selected row's path up its thread.")

(defun romacs-mail-tree--light (bol eol lit)
  "Light the graph on the line from BOL to EOL as LIT, (RAILS . BRANCH)."
  (when-let* ((start (text-property-any bol eol 'romacs-mail-graph t))
              (end (next-single-property-change start 'romacs-mail-graph nil eol))
              (ov (make-overlay start end)))
    (overlay-put ov 'face 'romacs-mail-tree-active)
    (overlay-put ov 'priority 5)
    (when-let* ((spec (get-text-property start 'display)))
      (overlay-put ov 'display `(tree :active-rails ,(car lit) :active ,(cdr lit) ,@(cdr spec))))
    (push ov romacs-mail-tree--ancestor-overlays)))

(defun romacs-mail-tree--mark-ancestors (&rest _)
  "Light the graph of the selected row's path up its thread."
  (mapc #'delete-overlay romacs-mail-tree--ancestor-overlays)
  (setq romacs-mail-tree--ancestor-overlays nil)
  (when-let* ((id (romacs-mail-tree--id-at-point))
              (index (and romacs-mail-tree--index (gethash id romacs-mail-tree--index)))
              (places romacs-mail-tree--places)
              (win (get-buffer-window (current-buffer)))
              (from (gethash (get-text-property (window-start win) 'romacs-list-id) romacs-mail-tree--index 0))
              (path (romacs-mail-tree--path places index from))
              (end (min (point-max) (window-end win t))))
    (save-excursion
      (goto-char (window-start win))
      (while (< (point) end)
        (when-let* ((rid (get-text-property (point) 'romacs-list-id))
                    (i (gethash rid romacs-mail-tree--index))
                    (lit (romacs-mail-tree--lit places path i))
                    ((or (/= (car lit) 0) (cdr lit))))
          (romacs-mail-tree--light (point) (pos-eol) lit))
        (forward-line 1)))))

;;; Lazy paging and redisplay

(defun romacs-mail-tree--fold-totals (range before)
  "Return (TOTAL . UNREAD) for a nonempty reply RANGE using prefix counts BEFORE."
  (when (and range (< (car range) (cdr range)))
    (cons (- (cdr range) (car range)) (- (aref before (cdr range)) (aref before (car range))))))

(defun romacs-mail-tree--visible-parent (row)
  "Return ROW's id or its visible ancestor when a fold hides the changed mail."
  (let ((id (gethash "id" row)) (depth (romacs-mail-tree--depth row)))
    (while (and row (> depth 0) romacs-mail-tree--collapsed (not (gethash id romacs-mail-tree--index)))
      (setq id (gethash "parent" row) row (gethash id romacs-mail-tree--by-id) depth (1- depth)))
    id))

(defun romacs-mail-tree--formatter (visible width places)
  "Return a function making shown row I of VISIBLE a list row, WIDTH wide,
its graph drawn at its one of PLACES."
  (let* ((narrow (romacs-mail-tree--narrow-p width))
         (room (max 0 (- width (romacs-mail-tree--graph-col narrow))))
         (char-px (and (display-graphic-p) (default-font-width)))
         (buffer (current-buffer)) (rows romacs-mail-tree--rows)
         (collapsed romacs-mail-tree--collapsed) (context romacs-mail-tree--context)
         (base (list :narrow narrow :room room :char-px char-px
                     :step (romacs-mail-tree--step places (* room (or char-px 8)))
                     :searching (romacs-mail-tree--searching-p) :terms (romacs-mail-tree--marked-terms)
                     :found (romacs-mail-tree--found)
                     :root (and (> (length rows) 0) (gethash "id" (aref rows 0)))))
         (batch nil))
    (lambda (i)
      (with-current-buffer buffer
        (let* ((row (aref visible i)) (id (gethash "id" row))
               (summary (romacs-mail-tree--thread-summary))
               (fold (and collapsed (gethash id collapsed)
                          (romacs-mail-tree--fold-totals (gethash id romacs-mail-tree--descendant-counts)
                                                         (plist-get summary :before)))))
          ;; An in-place refetch keeps this formatter but replaces the summary.
          (unless (eq summary (car batch))
            (setq batch (cons summary `(:now ,(float-time) :common ,(plist-get summary :common) ,@base))))
          (romacs-mail-tree--format-row row (cdr batch) (aref places i) fold (gethash id context)))))))

(defun romacs-mail-tree--update-snippets (by-id snippets)
  "Apply SNIPPETS to rows in BY-ID and return the names of changed mails."
  (let (changed)
    (maphash (lambda (name text)
               (when-let* ((row (gethash name by-id))
                           ((not (equal text (gethash "snippet" row)))))
                 (puthash "snippet" text row)
                 (push name changed)))
             snippets)
    changed))

(defvar-local romacs-mail-tree--fitted nil
  "The `romacs-mail-find-buffer-metrics' the tree was last laid out for.")

(defun romacs-mail-tree--redisplay (&optional keep)
  "Rebuild visible rows, from the first; with KEEP, each window on its own."
  (pcase-let* ((match (if romacs-mail-tree--narrowing
                          (romacs-mail-tree--matcher (and (not (eq (romacs-mail-tree--answer) 'failed))
                                                          (romacs-mail-tree--filter))
                                                     (romacs-mail-tree--only)
                                                     (romacs-mail-tree--found))
                        romacs-mail-tree--query-matches))
               (`(,visible . ,context) (romacs-mail-tree--shown
                                       romacs-mail-tree--rows romacs-mail-tree--by-id
                                       romacs-mail-tree--collapsed match))
               (index (make-hash-table :test #'equal))
               (metrics (romacs-mail-find-buffer-metrics (current-buffer)))
               (width (car metrics)))
    (seq-do-indexed (lambda (row i) (puthash (gethash "id" row) i index)) visible)
    (setq romacs-mail-tree--source nil
          romacs-mail-tree--visible visible
          romacs-mail-tree--narrowed (functionp match)
          romacs-mail-tree--cut romacs-mail-tree--truncated
          romacs-mail-tree--context context
          romacs-mail-tree--index index
          romacs-mail-tree--places (romacs-mail-tree--topology visible)
          romacs-mail-tree--fitted metrics
          romacs-mail-tree--format (romacs-mail-tree--formatter visible width romacs-mail-tree--places))
    ;; A row is made as a page asks for it; `romacs-mail-tree--refresh-in-place' says what changes.
    (let* ((format romacs-mail-tree--format)
           (source (romacs-rows-sequence (vconcat (mapcar (lambda (row) (gethash "id" row)) visible))
                                         :make (lambda (ids) (mapcar (lambda (id) (funcall format (gethash id index))) ids)))))
      ;; The list can resume a registered source after a quit on its first page.
      (unwind-protect (romacs-list-rows-show source nil keep)
        (when (assq (current-buffer) (romacs-rows-source-listeners source))
          (setq romacs-mail-tree--source source)))))
  (romacs-mail-find-mark-row)
  (romacs-mail-tree--mark-ancestors))

(defun romacs-mail-tree--fit ()
  "Lay the tree out again unless it was for what its windows have now."
  (when (and romacs-mail-tree--source
             (not (equal (romacs-mail-find-buffer-metrics (current-buffer)) romacs-mail-tree--fitted)))
    (romacs-mail-tree--redisplay t)))

(defun romacs-mail-tree--same-shape-p (rows)
  "Whether ROWS have the same ids in order and truncation as the drawn tree."
  (and (romacs-mail-tree--drawn-p) (eq romacs-mail-tree--cut romacs-mail-tree--truncated)
       (= (length romacs-mail-tree--rows) (length rows))
       (cl-every (lambda (a b) (equal (gethash "id" a) (gethash "id" b)))
                 romacs-mail-tree--rows rows)))

(defun romacs-mail-tree--refresh-in-place (&optional ids)
  "Draw the shown rows again from their rows' current state, each in its place.
With IDS, only the rows of those message ids changed.  Each is formatted
again when a page asks for it."
  (let* ((visible romacs-mail-tree--visible)
         (one (lambda (i id) (aset visible i (gethash id romacs-mail-tree--by-id (aref visible i))))))
    (if ids
        (dolist (id ids) (when-let* ((i (gethash id romacs-mail-tree--index))) (funcall one i id)))
      (dotimes (i (length visible)) (funcall one i (gethash "id" (aref visible i))))))
  (romacs-rows-changed romacs-mail-tree--source ids))

(provide 'romacs-mail-tree-rows)
;;; romacs-mail-tree-rows.el ends here
