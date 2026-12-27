;;; romacs-agent-log-activity.el --- Active workers above the composer -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; The live part of the chat is one EWOC, just above its divider.
;; Worker state belongs to the session.  This view only holds its rendered
;; lines and their bounds, so they never become part of a replayed transcript.
;; The delegated threads come first: romacs-agent-log-threads.el says which
;; have a row, in what order, and how many are only counted.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'ewoc)
(require 'romacs-agent-log-core)
(require 'romacs-agent-log-fit)
(require 'romacs-agent-log-foot)
(require 'romacs-agent-selection)
(require 'romacs-agent-status)
(require 'romacs-agent-workers)
(require 'romacs-agent-log-threads)
(require 'romacs-agent-glyphs)
(require 'romacs-icons-roles)
(require 'romacs-working)
(require 'romacs-list-select)
(require 'romacs-ui-card)
(declare-function romacs-agent-composer-pill-p "romacs-agent-composer" (chat))

(defface romacs-agent-log-delegated-title
  '((t :inherit default :weight bold))
  "The title that opens a thread delegated by Romacs.")

(defface romacs-agent-log-activity-surface
  '((((background light)) :inherit (romacs-ui-rule romacs-input-surface))
    (t :inherit romacs-ui-surface))
  "The workers' card, with a hairline over the prompt fill on a light theme."
  :group 'romacs-agent)

(defface romacs-agent-log-activity-idle '((t :inherit shadow))
  "The secondary words of a delegated thread's state."
  :group 'romacs-agent)

(defvar-local romacs-agent-log-activity--view nil
  "The live chat's (EWOC START . END), or nil.")

(defvar-local romacs-agent-log-activity--nodes nil
  "Heading, `more', `gap', tool id or (session . ID) to EWOC node.
Node data holds (KEY TEXT ORDER-ROW ROW NEWS).  ROW is what TEXT says.
ORDER-ROW supplies the sort key only and can outlive a change of ROW.  NEWS
is when its mark last showed that something was heard.")
(defvar-local romacs-agent-log-activity--version nil
  "The version of the workers last drawn here (`romacs-agent-crew-version').")
(defvar-local romacs-agent-log-activity--threads nil
  "The round's threads, a `romacs-agent-log-threads'.")
(defvar-local romacs-agent-log-activity--groups nil
  "The harness's own workers at their last change of order, by heading.")
(defvar-local romacs-agent-log-activity--on nil
  "The worker or round action at point when the command began, or nil.")
(defvar-local romacs-agent-log-activity--cursor nil
  "The `cursor-type' to have again off a worker's row, in a list, or nil.")
(defvar-local romacs-agent-log-activity--width nil
  "How many columns wide its lines are.")
(defvar-local romacs-agent-log-activity--format nil
  "The lines' width, cell size, truncation style, key bindings used in job hover
text, and when the round began.")

(defvar romacs-agent-log-activity--buffers (make-hash-table :test #'eq)
  "Live buffers currently displaying an activity view.")

(defun romacs-agent-log-activity--running-p (row)
  "Whether session worker ROW belongs in the live subagent view."
  (and (plist-get row :subagent) (equal (plist-get row :state) "running")))

(defun romacs-agent-log-activity--command-p (row)
  "Whether session worker ROW is a command its harness runs in the
background: no subagent, no thread, shown (not :hidden), running."
  (and (plist-get row :tool) (not (plist-get row :subagent)) (not (plist-get row :hidden))
       (equal (plist-get row :state) "running")))

(defun romacs-agent-log-activity--before-p (a b)
  "Whether A started before B, using their tool ids to break a tie."
  (let ((x (or (plist-get a :started) 0))
        (y (or (plist-get b :started) 0)))
    (if (= x y) (string< (plist-get a :tool) (plist-get b :tool)) (< x y))))

(defun romacs-agent-log-activity--position (rows row)
  "Where harness worker ROW goes among ROWS, in their order, nil for a tie."
  (if (or (null rows) (romacs-agent-log-activity--before-p row (car rows))) 0
    ;; Repeated nth on the list would walk a long prefix at every comparison.
    (let ((lo 0) (hi (length rows)) (items (vconcat rows)))
      (catch 'tie
        (while (< lo hi)
          (let* ((mid (/ (+ lo hi) 2)) (other (aref items mid)))
            (cond ((romacs-agent-log-activity--before-p row other) (setq hi mid))
                  ((romacs-agent-log-activity--before-p other row) (setq lo (1+ mid)))
                  (t (throw 'tie nil)))))
        lo))))

(defun romacs-agent-log-activity--heard (row)
  "When worker ROW last told of itself, or nil: most of a harness never do.
A summary's row names a thread by :id, and its :time is only as late as the
row, so the thread's own summary says it."
  (if-let* ((session (plist-get row :session))) (romacs-agent-last-time session)
    (if-let* ((id (plist-get row :id)))
        (if-let* ((summary (romacs-agent-summary id romacs-agent-log--source))) (romacs-agent-summary-last-time summary)
          (plist-get row :time))
      (plist-get row :heard))))

(defun romacs-agent-log-activity--silent-p (row)
  "Whether worker ROW, at work, told of itself before and has not lately."
  (romacs-agent-ui-silent-p (romacs-agent-log-activity--heard row)))

(defun romacs-agent-log-activity--mark (row cols)
  "The mark of COLS columns for ROW at work, which says if it is silent."
  (propertize (romacs-working-mark cols nil (romacs-agent-log-activity--silent-p row))
              'romacs-agent-worker (romacs-agent-log-activity--id row)))

(defun romacs-agent-log-activity--mark-columns (text)
  "How wide the mark is that TEXT starts with."
  (next-single-property-change 0 'romacs-film text))

(defun romacs-agent-log-activity--marked-p (text)
  "Whether TEXT, a worker's, starts with the mark of one at work."
  (get-text-property 0 'romacs-agent-worker text))

(defconst romacs-agent-log-activity--doing-columns 15
  "The columns a harness worker's title leaves for what it does, which
changes all the time.")

(defun romacs-agent-log-activity--card (group)
  "The card shared by the heading and rows of GROUP, if live."
  (when (or (eq group 'Subagents)
            (and (eq group 'Threads) (not (romacs-agent-log-threads-over-p romacs-agent-log-activity--threads))))
    'romacs-agent-workers))

(defun romacs-agent-log-activity--pad ()
  "Keep a smaller inset when the chat has barely twenty columns for text."
  (if (< romacs-agent-log-activity--width 24)
      (/ romacs-agent-log-message-pad 2)
    romacs-agent-log-message-pad))

(defun romacs-agent-log-activity--columns (group)
  "Columns left in GROUP after the card's horizontal padding."
  (let ((width romacs-agent-log-activity--width) (cell (romacs-agent-log-threads-cell-width)))
    (if (romacs-agent-log-activity--card group)
        ;; A character-only frame models the full inset as two columns.
        (max 1 (- width (ceiling (* 2 (romacs-agent-log-activity--pad))
                                 (if (> cell 1) cell (/ romacs-agent-log-message-pad 2)))))
      width)))

(defun romacs-agent-log-activity--worker-line (row)
  "Draw harness worker ROW: its mark, its title, and what it does at the
right edge, if it says."
  (let* ((group (romacs-agent-log-activity--group row)) (mark (romacs-agent-log-activity--mark row 2))
         (quiet (romacs-working-mark-silent-p mark)) (state (if quiet "Quiet" "Working"))
         (title (or (plist-get row :title) (cadr (assq group romacs-agent-log-activity--kinds))))
         (doing (or (plist-get row :activity-row) (plist-get row :activity) (if quiet state "")))
         (kept (if (plist-get row :activity) romacs-agent-log-activity--doing-columns (string-width doing))))
    (propertize (romacs-agent-log-threads-row mark title (propertize doing 'face 'romacs-ui-muted) kept
                                              (romacs-agent-log-activity--columns group))
                'help-echo (concat title " · " (or (plist-get row :activity) state)))))

(defun romacs-agent-log-activity--slot (row)
  "Draw the state of thread ROW, with a fixed gap before the icon."
  (concat (if-let* ((key (romacs-agent-log-threads-key row)) ((eq key 'working)))
              (romacs-agent-log-activity--mark row 2)
            (let ((glyph (romacs-agent-glyph (nth 1 (assq key romacs-agent-log-threads-states))))
                  (face (pcase key
                          ('failed 'romacs-agent-error)
                          ((or 'approval 'question) 'romacs-working-waiting)
                          ((or 'watching 'completed) 'default)
                          (_ 'shadow))))
              (propertize glyph 'face face)))
          (propertize " " 'display '(space :align-to 2) 'romacs-grid-align 2)
          " "))

(defun romacs-agent-log-activity--thread-help (row &optional mark)
  "What hovering thread ROW, marked with MARK, says: all its line may have cut."
  (let ((name (or (plist-get row :title) "Delegated thread")) (unit (plist-get row :unit)))
    (if unit
        (format "%s · %s (%s)" name unit
                (substitute-command-keys
                 "\\<romacs-agent-log-transcript-map>\\[romacs-agent-log-copy-job-unit] copies unit"))
      (string-join (delq nil (list name (romacs-agent-log-threads-label row mark) (romacs-agent-log-threads-model row))) " · "))))

(defun romacs-agent-log-activity-delegated-line (row width)
  "Draw a delegated thread ROW in WIDTH columns for a menu, without a newline."
  (let* ((id (romacs-agent-log-threads-id row))
         (key (romacs-agent-log-threads-key row))
         (unit (plist-get row :unit))
         (name (or (plist-get row :title) "Delegated thread"))
         (icon (propertize (or (romacs-icon 'romacs) (romacs-agent-glyph 'romacs)) 'face 'romacs-agent-log-note))
         (slot (romacs-agent-log-activity--slot row))
         (prefix (concat slot icon " "))
         (face (if (romacs-agent-log-threads-open-p row) 'romacs-agent-log-delegated-title 'default))
         (state-face (if (eq key 'failed) 'romacs-agent-error 'romacs-agent-log-activity-idle))
         (line (romacs-agent-log-threads-menu-line name (romacs-agent-log-threads-label row slot)
                                                  prefix width face state-face
                                                  (romacs-agent-log-threads-model row))))
    (when unit
      (add-text-properties 0 (length line) (list 'romacs-agent-log-job-unit unit
                                                 'help-echo (romacs-agent-log-activity--thread-help row))
                           line))
    (propertize line 'romacs-agent-log-delegated-thread id)))

(defconst romacs-agent-log-activity--kinds
  '((Subagents "Subagent") (Commands "Command"))
  "The harness's own workers, each in a section of its own: (GROUP TITLE),
the TITLE of one without any.")

(defvar-keymap romacs-agent-log-worker-map
  :doc "Keys on a worker that opens a delegated thread or a subagent call."
  :parent romacs-agent-log-transcript-map)

(defvar-keymap romacs-agent-log-round-map
  :doc "Keys on a line that counts threads: the menu's, which offers them."
  :parent romacs-agent-log-transcript-map)

(defun romacs-agent-log-activity--thread-line (row)
  "The line of thread ROW."
  (let* ((mark (and (eq (romacs-agent-log-threads-key row) 'working)
                    (romacs-agent-log-activity--mark row 2)))
         (line (romacs-agent-log-threads-line row mark (romacs-agent-log-activity--columns 'Threads)))
         (unit (plist-get row :unit)))
    (when unit
      (add-text-properties 0 (length line) (list 'romacs-agent-log-job-unit unit) line))
    (propertize line 'help-echo (romacs-agent-log-activity--thread-help row mark)
                'romacs-agent-log-delegated-thread (romacs-agent-log-threads-id row))))

(defun romacs-agent-log-activity-bounds ()
  "The active view's (START . END) markers, or nil."
  (cdr romacs-agent-log-activity--view))

(defun romacs-agent-log-activity-subagents ()
  "The running subagents in display order, with their current titles."
  (cl-loop for row in (alist-get 'Subagents romacs-agent-log-activity--groups)
           for node = (gethash (romacs-agent-log-activity--id row) romacs-agent-log-activity--nodes)
           when node collect (nth 3 (ewoc-data node))))

;;; The worker at point

(defun romacs-agent-log-activity--at-point (&optional actions)
  "Key of the worker at point.  With ACTIONS include round menu rows."
  (when-let* ((bounds (romacs-agent-log-activity-bounds))
              ((<= (car bounds) (point) (cdr bounds))))
    (or (get-text-property (pos-bol) 'romacs-agent-log-worker)
        (and actions (get-text-property (pos-bol) 'romacs-agent-log-round-action)))))

(defun romacs-agent-log-activity--title-at (start)
  "Where the worker title on the line beginning at START begins, or nil."
  (and (get-text-property start 'romacs-agent-log-worker)
       (next-single-property-change start 'romacs-agent-log-thread-title)))

(defun romacs-agent-log-activity--before ()
  "Note the worker or round action at point, for `romacs-agent-log-activity--rest'."
  (setq romacs-agent-log-activity--on (romacs-agent-log-activity--at-point t)))

(defun romacs-agent-log-activity--marking-p ()
  "Whether point is the end of a selection or what a search found."
  (or (and (region-active-p) (not deactivate-mark)) (bound-and-true-p isearch-mode)))

(defun romacs-agent-log-activity--on-pill-p ()
  "Whether point is past the page's end, where the pill of a hidden draft
stands for the draft and its cursor."
  (and romacs-agent-log--input (>= (point) romacs-agent-log--input)
       (fboundp 'romacs-agent-composer-pill-p) (romacs-agent-composer-pill-p (current-buffer))))

(defun romacs-agent-log-activity--cross-heading ()
  "Step past the inner heading only between adjacent actionable rows."
  (when-let* ((romacs-agent-log-activity--on)
              ((memq this-command '(next-line previous-line)))
              ((not (or current-prefix-arg (romacs-agent-log-activity--marking-p))))
              (romacs-agent-log-activity--nodes)
              (heading (gethash 'Subagents romacs-agent-log-activity--nodes))
              ((= (pos-bol) (ewoc-location heading)))
              ((romacs-agent-log-activity--card 'Threads))
              (row (save-excursion
                     (forward-line (if (eq this-command 'next-line) 1 -1))
                     (and (romacs-agent-log-activity--at-point t) (point)))))
    (goto-char row)))

(defun romacs-agent-log-activity--rest ()
  "Rest point on the title of a worker that a key brought it to, clear of
its mark.  A click leaves it where it was made, a search on what it found,
and a selection where it ends."
  (romacs-agent-log-activity--cross-heading)
  (let* ((id (romacs-agent-log-activity--at-point t))
         (bare (or (null id) (romacs-agent-log-activity--marking-p)))
         (shown (and bare (not (romacs-agent-log-activity--on-pill-p)))))
    (unless (or bare (equal id romacs-agent-log-activity--on) (mouse-event-p last-command-event))
      (when-let* ((title (romacs-agent-log-activity--title-at (pos-bol))))
        (goto-char title)))
    (setq romacs-agent-log-activity--on nil)
    (romacs-agent-log-activity--set-cursor shown)))

(defun romacs-agent-log-activity--set-cursor (shown)
  "Have this chat's cursor SHOWN, or none.  Another window's, drawn only
over a mode line of its own, goes with the selected one's."
  (if shown
      (when romacs-agent-log-activity--cursor
        (setq cursor-type (pop romacs-agent-log-activity--cursor)))
    (unless romacs-agent-log-activity--cursor
      (setq romacs-agent-log-activity--cursor (list cursor-type)
            cursor-type nil))))

(defun romacs-agent-log-activity--show-cursor (&rest _)
  "Update cursor visibility when point changes outside a command."
  (when (eq (window-buffer) (current-buffer))
    (romacs-agent-log-activity--set-cursor
     (or (romacs-agent-log-activity--marking-p)
         (not (or (romacs-agent-log-activity--at-point t) (romacs-agent-log-activity--on-pill-p)))))))

(defun romacs-agent-log-activity-cursor-setup ()
  "Keep this chat's cursor hidden where something else says where point is:
a worker's row, a round action or a hidden draft's pill."
  ;; Settle on the title before the list highlights the row, even when
  ;; the composer installed this hook before the activity opened.
  (add-hook 'post-command-hook #'romacs-agent-log-activity--rest -10 t)
  (add-hook 'window-selection-change-functions #'romacs-agent-log-activity--show-cursor nil t))

(defun romacs-agent-log-activity--row-at-point (focused &optional _window)
  "The worker or round action for `romacs-list-select-setup', calmer unless FOCUSED."
  (when-let* ((id (romacs-agent-log-activity--at-point t)))
    (let* ((end (pos-eol))
           ;; The newline carries the card alone, clear of the count's inline tag.
           (card (and focused (cdr (get-text-property end 'romacs-block))))
           (box (cond ((not focused) (romacs-ui-band id 'romacs-ui-surface-selected-unfocused))
                      ((eq id 'Threads) (romacs-ui-row-box id 'romacs-layer-selection))
                      (t (romacs-ui-row-box id (romacs-ui-selected-face) :edge t)))))
      (when (eq (plist-get card :id) 'romacs-agent-workers)
        (let ((inset (min (romacs-ui-space 'xs) (/ (car (plist-get card :pad)) 2))))
          (setf (plist-get (cdr box) :bleed)
                (cons (- inset) (cdr (plist-get (cdr box) :bleed))))))
      (list (pos-bol) (1+ end) box))))

(defun romacs-agent-log-activity--untrack ()
  "Remove the current buffer from tracked active-activity buffers."
  (remhash (current-buffer) romacs-agent-log-activity--buffers)
  (remove-hook 'kill-buffer-hook #'romacs-agent-log-activity--teardown t)
  (remove-hook 'change-major-mode-hook #'romacs-agent-log-activity--teardown t))

(defun romacs-agent-log-activity--release ()
  "Let go of the view's nodes and markers, and of this buffer."
  (setq romacs-agent-log-activity--nodes nil)
  (pcase romacs-agent-log-activity--view
    (`(,_ewoc ,start . ,end)
     (set-marker start nil)
     (set-marker end nil)))
  (setq romacs-agent-log-activity--view nil)
  (romacs-agent-log-activity--show-cursor)
  (romacs-agent-log-activity--untrack))

(defun romacs-agent-log-activity--teardown ()
  "Release the live activity view and forget what it showed."
  (setq romacs-agent-log-activity--version nil romacs-agent-log-activity--format nil
        romacs-agent-log-activity--threads nil romacs-agent-log-activity--groups nil)
  (romacs-agent-log-activity--release))

(defun romacs-agent-log-activity--track ()
  "Register the current buffer as displaying live activity."
  (let ((buffer (current-buffer)))
    (unless (gethash buffer romacs-agent-log-activity--buffers)
      (puthash buffer t romacs-agent-log-activity--buffers)
      (add-hook 'kill-buffer-hook #'romacs-agent-log-activity--teardown nil t)
      (add-hook 'change-major-mode-hook #'romacs-agent-log-activity--teardown nil t))))

(defun romacs-agent-log-activity-buffers ()
  "Return live buffers currently registered with an activity view.
Dead or stale entries are pruned."
  (when (> (hash-table-count romacs-agent-log-activity--buffers) 0)
    (let (live stale)
      (maphash (lambda (buffer _)
                 (if (and (buffer-live-p buffer)
                          (buffer-local-value 'romacs-agent-log-activity--view buffer))
                     (push buffer live)
                   (push buffer stale)))
               romacs-agent-log-activity--buffers)
      (dolist (buffer stale)
        (remhash buffer romacs-agent-log-activity--buffers))
      live)))

(defun romacs-agent-log--separator-field (text)
  "TEXT as read-only chrome, including its boundary with the composer."
  (when romacs-agent-log--chrome-face
    (setq text (copy-sequence text))
    (add-face-text-property 0 (length text) romacs-agent-log--chrome-face t text))
  (propertize (romacs-agent-log--sealed text) 'field 'romacs-agent-log-separator))

(defun romacs-agent-log-activity--close ()
  "Remove the live view, including its leading gap, inside a chat write."
  (when-let* ((bounds (romacs-agent-log-activity-bounds)))
    (delete-region (1- (car bounds)) (cdr bounds))
    (romacs-agent-log-activity--release)))

(defun romacs-agent-log-activity-clear ()
  "Remove the live view inside a chat write, to be drawn anew."
  (romacs-agent-log-activity--close)
  (romacs-agent-log-activity--teardown))

(defun romacs-agent-log-activity--id (row)
  "The key for ROW, distinguishing a delegated session from a tool."
  (or (plist-get row :tool) (cons 'session (romacs-agent-log-threads-id row))))

(defun romacs-agent-log-activity--field (group text)
  "Seal TEXT on the card of GROUP, leaving commands and final counts plain."
  (romacs-agent-log--separator-field
   (if-let* ((id (romacs-agent-log-activity--card group)))
       (let ((box (romacs-ui-card-look nil :id id)))
         (setf (plist-get (cdr box) :face) 'romacs-agent-log-activity-surface
               (plist-get (cdr box) :pad) (cons (romacs-agent-log-activity--pad) 0))
         (romacs-ui-on-block text box))
     text)))

(defun romacs-agent-log-activity--line-text (row)
  "The sealed line of ROW, for insertion or replacement."
  (let* ((tool (plist-get row :tool))
         (group (if tool (romacs-agent-log-activity--group row) 'Threads))
         (line (if tool (romacs-agent-log-activity--worker-line row)
                 (romacs-agent-log-activity--thread-line row))))
    (unless (eq group 'Commands)
      (put-text-property 0 (length line) 'romacs-agent-log-worker (romacs-agent-log-activity--id row) line)
      (when (or (not tool) (romacs-agent-log--call-start tool))
        (add-text-properties 0 (length line)
                             (list 'keymap romacs-agent-log-worker-map 'mouse-face 'highlight 'pointer 'hand) line)))
    (romacs-agent-log-activity--field group line)))

(defun romacs-agent-log-activity--replace (ewoc node text row)
  "Have NODE in EWOC say ROW, and redraw it if its sealed TEXT differs."
  (let* ((data (ewoc-data node)) (old (nth 1 data)))
    (setf (nth 3 data) row)
    (unless (equal-including-properties old text)
      (setf (nth 1 data) text)
      (ewoc-invalidate ewoc node)
      (when (and (romacs-agent-log-activity--marked-p old) (romacs-agent-log-activity--marked-p text)
                 (not (eq (romacs-working-mark-silent-p old) (romacs-working-mark-silent-p text))))
        (romacs-working-turn (ewoc-location node) (romacs-agent-log-activity--mark-columns text))))))

(defun romacs-agent-log-activity--remove (ewoc node)
  "Remove NODE from EWOC."
  (remhash (car (ewoc-data node)) romacs-agent-log-activity--nodes)
  (ewoc-delete ewoc node))

(defun romacs-agent-log-activity--put (ewoc before key text &optional row)
  "Keep or insert KEY with TEXT before BEFORE in EWOC, with ROW's sort key."
  (let ((old (gethash key romacs-agent-log-activity--nodes)))
    (if (and old (eq old before))
        (progn
          (setf (nth 2 (ewoc-data old)) row)
          (romacs-agent-log-activity--replace ewoc old text row)
          (ewoc-next ewoc old))
      (when old (ewoc-delete ewoc old))
      (let ((data (list key text row row nil)))
        (puthash key (if before (ewoc-enter-before ewoc before data) (ewoc-enter-last ewoc data))
                 romacs-agent-log-activity--nodes))
      before)))

(defun romacs-agent-log-activity--groups (rows)
  "The harness's own visible workers of ROWS in chat order, by heading."
  (let (native commands)
    (dolist (row rows)
      (pcase (romacs-agent-log-activity--group row)
        ('Subagents (push row native))
        ('Commands (push row commands))))
    (list (cons 'Subagents (sort native #'romacs-agent-log-activity--before-p))
          (cons 'Commands (sort commands #'romacs-agent-log-activity--before-p)))))

(defun romacs-agent-log-activity--open (at)
  "Create the view at AT, after a gap separating it from transcript markers."
  (goto-char at)
  (let ((gap (romacs-agent-log--separator-field "\n")))
    (insert gap)
    (let* ((bounds (cons (point-marker) (copy-marker (point) t)))
           (ewoc (ewoc-create (lambda (item) (insert (cadr item))) nil gap t)))
      (setq romacs-agent-log-activity--view (cons ewoc bounds)
            romacs-agent-log-activity--nodes (make-hash-table :test #'equal))
      (romacs-agent-log-activity--track)
      (romacs-list-select-setup #'romacs-agent-log-activity--row-at-point)
      (add-hook 'pre-command-hook #'romacs-agent-log-activity--before nil t)
      (romacs-agent-log-activity-cursor-setup)
      ewoc)))

(defun romacs-agent-log-activity--group (row)
  "The heading harness worker ROW is under, if visible."
  (cond ((romacs-agent-log-activity--running-p row) 'Subagents)
        ((romacs-agent-log-activity--command-p row) 'Commands)))

(defun romacs-agent-log-activity--same-position (old row)
  "Whether harness workers OLD and ROW share a heading and sort key."
  (and (eq (romacs-agent-log-activity--group old) (romacs-agent-log-activity--group row))
       (equal (plist-get old :started) (plist-get row :started))))

(defun romacs-agent-log-activity--title (title rows)
  "Sealed heading of TITLE, for ROWS."
  (let ((line (romacs-agent-log-threads-heading (symbol-name title) (length rows) (eq title 'Commands))))
    (romacs-agent-log-activity--field
     title (if (and (eq title 'Subagents) (romacs-agent-log-activity--card 'Threads))
               (romacs-ui-block line :pad (list 0 (romacs-ui-space 'm) 0 0))
             line))))

;;; What it says, as entries: (KEY TEXT ROW) each

(defun romacs-agent-log-activity--row-entry (row)
  "The entry of ROW."
  (list (romacs-agent-log-activity--id row)
        (romacs-agent-log-activity--line-text row) row))

(defun romacs-agent-log-activity--thread-entries (threads)
  "What THREADS say, if there are any."
  (when (> (romacs-agent-log-threads-total threads) 0)
    (let* ((romacs-agent-log-activity--threads threads)
           (width (romacs-agent-log-activity--columns 'Threads))
           (more (romacs-agent-log-threads-more threads width)))
      (cl-flet ((counted (key text)
                  (list key (romacs-agent-log-activity--field
                             'Threads (propertize text 'keymap romacs-agent-log-round-map 'romacs-agent-log-round-action key)))))
        (append (list (counted 'Threads (romacs-agent-log-threads-head threads width)))
                (mapcar #'romacs-agent-log-activity--row-entry (romacs-agent-log-threads-shown threads))
                (when more (list (counted 'more more))))))))

(defun romacs-agent-log-activity--group-entries (groups)
  "What GROUPS say."
  (cl-loop for (title . rows) in groups
           when rows
           collect (list title (romacs-agent-log-activity--title title rows))
           and append (mapcar #'romacs-agent-log-activity--row-entry rows)))

(defun romacs-agent-log-activity--of-threads-p (key)
  "Whether the node of KEY is one the threads fill."
  (or (memq key '(Threads more)) (eq (car-safe key) 'session)))

(defun romacs-agent-log-activity--reconcile (entries mine at)
  "Have the first nodes, those whose key MINE holds for, say ENTRIES.
The view opens at AT for its first entry."
  (when (and entries (not romacs-agent-log-activity--view)) (romacs-agent-log-activity--open at))
  (when-let* ((ewoc (car romacs-agent-log-activity--view)))
    (let ((keep (make-hash-table :test #'equal)) (node (ewoc-nth ewoc 0)))
      ;; Drop only departures: the others keep their places.
      (dolist (entry entries) (puthash (car entry) t keep))
      (while (and node (funcall mine (car (ewoc-data node))))
        (let ((next (ewoc-next ewoc node)))
          (unless (gethash (car (ewoc-data node)) keep) (romacs-agent-log-activity--remove ewoc node))
          (setq node next)))
      (setq node (ewoc-nth ewoc 0))
      (pcase-dolist (`(,key ,text ,row) entries)
        (setq node (romacs-agent-log-activity--put ewoc node key text row))))))

(defun romacs-agent-log-activity--part ()
  "Keep the live card together, separate other sections and close an empty view."
  (when-let* ((ewoc (car romacs-agent-log-activity--view)))
    (let ((above nil))
      (dolist (title '(Threads Subagents Commands))
        (let* ((key (cons 'gap title)) (gap (gethash key romacs-agent-log-activity--nodes))
               (node (gethash title romacs-agent-log-activity--nodes)))
          (if (and node above (not (and (eq title 'Subagents) (romacs-agent-log-activity--card 'Threads))))
              (unless gap (romacs-agent-log-activity--put ewoc node key (romacs-agent-log--separator-field "\n")))
            (when gap (romacs-agent-log-activity--remove ewoc gap)))
          (when node (setq above t)))))
    (when (zerop (hash-table-count romacs-agent-log-activity--nodes)) (romacs-agent-log-activity--close))))

(defun romacs-agent-log-activity--sync (rows since at)
  "Read ROWS afresh, the round begun SINCE, and say them from AT."
  (let ((threads (romacs-agent-log-threads-of rows since)) (groups (romacs-agent-log-activity--groups rows)))
    (setq romacs-agent-log-activity--threads threads romacs-agent-log-activity--groups groups)
    (romacs-agent-log-activity--reconcile
     (append (romacs-agent-log-activity--thread-entries threads)
             (romacs-agent-log-activity--group-entries groups))
     #'always at)))

(defun romacs-agent-log-activity--after (title)
  "The first node after TITLE's group: the next one's, or the blank line over it."
  (let ((tail (memq (assq title romacs-agent-log-activity--groups) romacs-agent-log-activity--groups)))
    (seq-some (lambda (group)
                (or (gethash (cons 'gap (car group)) romacs-agent-log-activity--nodes)
                    (gethash (car group) romacs-agent-log-activity--nodes)))
              (cdr tail))))

(defun romacs-agent-log-activity--count (ewoc group)
  "Update just the heading of GROUP in EWOC."
  (let* ((title (car group)) (rows (cdr group))
         (node (gethash title romacs-agent-log-activity--nodes)))
    (if rows
        (romacs-agent-log-activity--put ewoc (or node (romacs-agent-log-activity--after title))
                                        title (romacs-agent-log-activity--title title rows))
      (when node (romacs-agent-log-activity--remove ewoc node)))))

(defun romacs-agent-log-activity--place (ewoc node from to rest at row)
  "Put harness worker ROW, whose NODE was in group FROM, in EWOC.
It is the ATth of group TO, before what is there among REST, the others."
  (let* ((next (nth at rest)) (title (car to))
         (before (if next (gethash (romacs-agent-log-activity--id next) romacs-agent-log-activity--nodes)
                   (romacs-agent-log-activity--after title))))
    (setcdr to (append (take at rest) (list row) (nthcdr at rest)))
    (unless (eq from to) (romacs-agent-log-activity--count ewoc to))
    (pcase-let ((`(,key ,text ,row) (romacs-agent-log-activity--row-entry row)))
      (romacs-agent-log-activity--put
       ewoc (if (and node (eq from to) (eq before (ewoc-next ewoc node))) node before) key text row))))

(defun romacs-agent-log-activity--move (node row at)
  "Place harness worker ROW, keeping NODE if its neighbours fit.
The view opens at AT.  Nil when only a full read tells its place."
  (let* ((old (and node (nth 2 (ewoc-data node))))
         (from (assq (romacs-agent-log-activity--group old) romacs-agent-log-activity--groups))
         (to (assq (romacs-agent-log-activity--group row) romacs-agent-log-activity--groups))
         (rest (if (eq from to) (remq old (cdr to)) (cdr to)))
         (place (if to (romacs-agent-log-activity--position rest row) 0)))
    (when place
      (when (and to (not romacs-agent-log-activity--view)) (romacs-agent-log-activity--open at))
      (when-let* ((ewoc (car romacs-agent-log-activity--view)))
        (when node
          (unless to (romacs-agent-log-activity--remove ewoc node))
          (unless (eq from to)
            (setcdr from (remq old (cdr from)))
            (romacs-agent-log-activity--count ewoc from)))
        (when to (romacs-agent-log-activity--place ewoc node from to rest place row)))
      t)))

(defun romacs-agent-log-activity--redraw (node row)
  "Have NODE say ROW."
  (romacs-agent-log-activity--replace
   (car romacs-agent-log-activity--view) node
   (romacs-agent-log-activity--line-text row) row))

(defun romacs-agent-log-activity--node (change)
  "The node of the worker of CHANGE, or nil."
  (and romacs-agent-log-activity--nodes
       (gethash (romacs-agent-log-activity--id (or (cdr change) (car change))) romacs-agent-log-activity--nodes)))

(defun romacs-agent-log-activity--update-threads (changes at)
  "Have the threads say CHANGES to them, all at once.
What a thread does draws its own line alone.  The view opens at AT."
  (let ((threads romacs-agent-log-activity--threads) (ewoc (car romacs-agent-log-activity--view)) (moved nil) (drawn nil))
    (pcase-dolist ((and change `(,old . ,row)) changes)
      (let ((node (romacs-agent-log-activity--node change)))
        (pcase (romacs-agent-log-threads-change threads old row)
          ;; Gone from its old place, it leaves the others in theirs.
          ('moved (setq moved t) (when node (romacs-agent-log-activity--remove ewoc node)))
          ('counted (setq moved t))
          (_ (when node (push (cons node row) drawn))))))
    (if moved
        (romacs-agent-log-activity--reconcile
         (romacs-agent-log-activity--thread-entries threads) #'romacs-agent-log-activity--of-threads-p at)
      (pcase-dolist (`(,node . ,row) drawn) (romacs-agent-log-activity--redraw node row)))))

(defun romacs-agent-log-activity--update-worker (change at)
  "Apply CHANGE to a worker of the harness, looking up only its own node on
progress.  The view opens at AT.  Nil when only a full read will do."
  (let ((node (romacs-agent-log-activity--node change)))
    (pcase-let ((`(,old . ,row) change))
      (if (not (romacs-agent-log-activity--same-position old row))
          (romacs-agent-log-activity--move node row at)
        (when node (romacs-agent-log-activity--redraw node row))
        t))))

(defun romacs-agent-log-activity--update (changes at)
  "Apply CHANGES.  The view opens at AT.
Nil when only a full read will do."
  (let ((threads nil))
    (when (cl-loop for change in changes
                   always (if (romacs-agent-log-threads-id (or (cdr change) (car change))) (push change threads)
                            (romacs-agent-log-activity--update-worker change at)))
      (when threads
        (let ((above (romacs-agent-log-activity--card 'Threads)))
          (romacs-agent-log-activity--update-threads (nreverse threads) at)
          (when-let* (((not (eq above (romacs-agent-log-activity--card 'Threads))))
                      (group (assq 'Subagents romacs-agent-log-activity--groups))
                      ((cdr group)))
            (romacs-agent-log-activity--count (car romacs-agent-log-activity--view) group))))
      t)))

(defun romacs-agent-log-activity--anchor (pos)
  "Save POS in the activity by worker and offset into its line, or into the
title of a worker, whose mark may come to be longer.
When a line has no worker property, keep a marker one character
inside it.  A marker at its start would stick to the previous row
when EWOC deletes and reinserts that row."
  (when (and romacs-agent-log-activity--view
             (<= (cadr romacs-agent-log-activity--view) pos)
             (< pos (cddr romacs-agent-log-activity--view)))
    (save-excursion
      (goto-char pos)
      (let* ((start (line-beginning-position))
             (title (romacs-agent-log-activity--title-at start))
             (title (and title (<= title pos) title))
             (id (or (romacs-agent-log-activity--at-point t) (get-text-property start 'romacs-agent-worker))))
        (list (or id (and (= start (1- (cddr romacs-agent-log-activity--view))) 'footer)
                  (copy-marker (1+ start)))
              (- pos (or title start)) title)))))

(defun romacs-agent-log-activity--resolve (anchor)
  "Find ANCHOR after a change, leaving a departed row to normal marker motion."
  (when anchor
    (let* ((id (car anchor))
           (node (and romacs-agent-log-activity--nodes (gethash id romacs-agent-log-activity--nodes))))
      (cond ((eq id 'footer)
             (and romacs-agent-log-activity--view (1- (cddr romacs-agent-log-activity--view))))
            ((or node (markerp id))
             (save-excursion
               (goto-char (if node (ewoc-location node) id))
               (unless (bolp) (backward-char))
               (min (+ (or (and (nth 2 anchor) (romacs-agent-log-activity--title-at (point))) (point)) (nth 1 anchor))
                    (line-end-position))))))))

(defun romacs-agent-log-activity--anchors ()
  "Keep the active mark and each window's start and point inside the view."
  (let (selection saved)
    (when-let* ((bounds (romacs-agent-log-activity-bounds)))
      (when (region-active-p)
        (setq selection (romacs-agent-log-activity--anchor (mark))))
      (dolist (win (get-buffer-window-list nil nil t))
        (let ((start (window-start win)) (pos (window-point win)))
          (when (or (<= (car bounds) start (cdr bounds)) (<= (car bounds) pos (cdr bounds)))
            (push (list win (romacs-agent-log-activity--anchor start)
                        (romacs-agent-log-activity--anchor pos)) saved)))))
    (when (or selection saved) (cons selection saved))))

(defun romacs-agent-log-activity--restore (saved)
  "Restore SAVED positions touched by EWOC, and show the workers at them."
  (when-let* ((pos (romacs-agent-log-activity--resolve (car saved))))
    (set-marker (mark-marker) pos))
  (dolist (entry (cdr saved))
    (let ((win (car entry))
          (start (romacs-agent-log-activity--resolve (nth 1 entry)))
          (pos (romacs-agent-log-activity--resolve (nth 2 entry))))
      (when (and start (/= start (window-start win))) (romacs-agent-log-foot-start win start t))
      (when (and pos (/= pos (window-point win))) (set-window-point win pos))))
  (romacs-list-highlight))

(defun romacs-agent-log-activity--refresh-nodes (nodes)
  "Redraw NODES without disturbing the windows on the activity."
  (let ((saved (romacs-agent-log-activity--anchors)))
    (save-excursion
      (dolist (node nodes)
        (romacs-agent-log-activity--redraw node (nth 3 (ewoc-data node)))))
    (when saved (romacs-agent-log-activity--restore saved))))

(defun romacs-agent-log-activity-call-changed (id)
  "Refresh a live subagent's link when its call ID appears or closes."
  (when-let* ((romacs-agent-log-activity--nodes)
              (node (gethash id romacs-agent-log-activity--nodes))
              ((plist-get (nth 3 (ewoc-data node)) :subagent)))
    (romacs-agent-log--writing
      (romacs-agent-log-activity--refresh-nodes (list node)))))

(defun romacs-agent-log-activity-set (session at)
  "Show SESSION's active workers at AT, inside a chat write."
  (let* ((crew (romacs-agent-crew session)) (version (if crew (romacs-agent-crew-version crew) 0))
         (since (romacs-agent-round-at session))
         (width (romacs-agent-log-fit-known-width))
         (style (list width (romacs-agent-log-threads-cell-width) truncate-string-ellipsis (romacs--keymap-generation) since))
         (same (equal style romacs-agent-log-activity--format))
         (changes (and same (romacs-agent-ui-worker-change session romacs-agent-log-activity--version))))
    (unless (and same (eql version romacs-agent-log-activity--version))
      (let ((saved (romacs-agent-log-activity--anchors)))
        (setq romacs-agent-log-activity--width width)
        (save-excursion
          (unless (and changes (romacs-agent-log-activity--update changes at))
            (romacs-agent-log-activity--sync (romacs-agent-crew-all crew) since at))
          (romacs-agent-log-activity--part))
        (when saved (romacs-agent-log-activity--restore saved)))
      (romacs-agent-log-activity--show-cursor)
      (setq romacs-agent-log-activity--version version romacs-agent-log-activity--format style)
      (funcall romacs-agent-log-places-changed-function))))

(defun romacs-agent-log-activity--stale-p (data)
  "Whether the mark in node DATA moves while its worker is silent, or stands."
  (not (eq (romacs-working-mark-silent-p (nth 1 data)) (romacs-agent-log-activity--silent-p (nth 3 data)))))

(defun romacs-agent-log-activity--show-news (node now)
  "Have the mark in NODE show that its worker told of itself just before NOW.
One that tells all the time shows it every few seconds."
  (let* ((data (ewoc-data node)) (heard (romacs-agent-log-activity--heard (nth 3 data))))
    (when (and heard (> heard (- now 2)) (>= now (+ 3 (or (nth 4 data) 0)))
               (romacs-working-heard (ewoc-location node) (romacs-agent-log-activity--mark-columns (nth 1 data))))
      (setf (nth 4 data) now))))

(defun romacs-agent-log-activity-tick ()
  "Redraw the workers shown that fell silent or were heard again, and have
the others show what was just heard of them.
Whether any is at work, so that this is to be asked again."
  (let ((working nil) (stale nil) (now (float-time)))
    (when romacs-agent-log-activity--view
      (maphash (lambda (_key node)
                 (let ((data (ewoc-data node)))
                   (when (romacs-agent-log-activity--marked-p (nth 1 data))
                     (setq working t)
                     (if (romacs-agent-log-activity--stale-p data) (push node stale)
                       (romacs-agent-log-activity--show-news node now)))))
               romacs-agent-log-activity--nodes))
    (when stale
      (romacs-agent-log-activity--refresh-nodes stale)
      (romacs-agent-log-foot-keep-down))
    working))

(provide 'romacs-agent-log-activity)
;;; romacs-agent-log-activity.el ends here
