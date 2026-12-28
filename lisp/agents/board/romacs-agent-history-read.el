;;; romacs-agent-history-read.el --- Read harness transcripts for tasks and chat  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Drivers describe their own transcripts. Listing uses directory metadata
;; and a bounded head cached by size and time. A page reads the end first
;; and keeps a handle for older turns. Whole-file readers take at most
;; `romacs-agent-history-view-bytes' from the end.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'romacs-agent-transcript)
(require 'romacs-agent-providers)
(require 'romacs-agent-relay)
(require 'romacs-agent-index)
(require 'romacs-quantity)

(defcustom romacs-agent-history-limit 50
  "How many of a directory's newest transcripts the home page lists."
  :type 'integer :group 'romacs-agent)

(defcustom romacs-agent-history-view-bytes (* 2 1024 1024)
  "How much of a transcript's end its view renders, in bytes, where its
harness reads it whole: the most of it a handoff reads."
  :type 'integer :group 'romacs-agent)

(defcustom romacs-agent-history-page '(40 262144 4194304)
  "How much of a transcript a view draws at a time, where its harness reads
it a page at a time: about LINES of its lines and BYTES of their text, no
more than SCAN bytes of it read (`romacs--harness-log-fill')."
  :type '(list (natnum :tag "Lines") (natnum :tag "Bytes") (natnum :tag "Bytes read"))
  :group 'romacs-agent)

(defconst romacs-agent-history--child-opening-bytes (* 4 1024 1024)
  "Search one default scan budget for human input in a delegated task.
Most tasks have none, however long the log grows.")

(declare-function romacs--harness-log-open "crates/romacs-vm/src/prims/agent_log.rs" (logs &optional harness))
(declare-function romacs--harness-log-fill "crates/romacs-vm/src/prims/agent_log.rs" (handle direction lines bytes scan))
(declare-function romacs--harness-log-close "crates/romacs-vm/src/prims/agent_log.rs" (handle))
(declare-function romacs--agent-transcript-describe "crates/romacs-vm/src/prims/agent_log.rs" (path size harness &optional start))
(declare-function romacs--agent-transcripts-scan "crates/romacs-vm/src/prims/agent_log.rs" (source limit cache))
(declare-function romacs--agent-romacs-lookup "crates/romacs-vm/src/prims/agent_log.rs" (path uuids limit))

(defconst romacs-agent-history--heads '(131072 524288 1048576)
  "The heads read, in turn, until one names its transcript: Codex writes
its instructions before the first prompt.")

(defvar romacs-agent-history--descriptions (make-hash-table :test #'equal)
  "Map each path to (SIZE MTIME . DESCRIPTION) for the next scan.")

(defvar romacs-agent-history--listing nil
  "The transcripts the last listing described, newest first per directory.")

;;; Listing

(defun romacs-agent-history--find-from (harness dir id cwd)
  "HARNESS's transcript of conversation ID under DIR, or nil, for a
session run in CWD: its `:find-from', or its `:find' without one."
  (let ((near (romacs-agent-history--get harness :find-from))
        (find (romacs-agent-history--get harness :find)))
    (cond (near (funcall near dir id cwd))
          (find (funcall find dir id)))))

(defun romacs-agent-history--places ()
  "The directories holding history, once per harness: (DIR HARNESS PROVIDER
CONFIG-DIR), every instance's own and its harness's default (under the
first instance of that harness, run with the default directory)."
  (let ((places nil))
    (dolist (provider (romacs-agent-instances))
      (let* ((harness (plist-get provider :harness))
             (default (romacs-agent--home harness nil))
             (config-dir (romacs-agent--config-dir provider)))
        (when (and (plist-get provider :enabled)
                   (or (memq harness '(claude codex))
                       (romacs-agent-history--get harness :files)))
          (push (list (or config-dir default) harness (plist-get provider :name) config-dir) places)
          (push (list default harness (plist-get provider :name) nil) places))))
    (let ((seen (make-hash-table :test #'equal)))
      (cl-loop for place in (nreverse places)
               for key = (list (car place) (cadr place))
               unless (gethash key seen)
               collect (progn (puthash key t seen) place)))))

(defun romacs-agent-history--request (events)
  "First request in EVENTS suitable for a title."
  (cl-find-if #'romacs-agent-transcript-request-p events))

(defun romacs-agent-history--native-desc (harness path size mtime head)
  "Decode HEAD and ask for another candidate only while the title needs it."
  (let ((reason (plist-get head :reason)) (id (plist-get head :id)) (cwd (plist-get head :cwd))
        (following (plist-get head :following))
        (decode (romacs-agent-history--get harness :events)) title command arrival)
    (while (and (not title) (plist-get head :record))
      (let* ((romacs-agent--reading-head t)
             (object (romacs-agent-transcript-parse (plist-get head :record)))
             (events (and object (funcall decode (list object))))
             (end (plist-get head :end)))
        (setq title (romacs-agent-transcript-title (romacs-agent-history--request events)))
        (unless title
          (setq command (or command (cl-find-if (lambda (ev) (plist-get ev :command)) events))
                arrival (or arrival (cl-find 'arrival events :key (lambda (ev) (plist-get ev :type))))
                head (cond (following
                            (romacs-yield)
                            (list :record (pop following)))
                           ((and end (< end size))
                            (romacs-yield)
                            (romacs--agent-transcript-describe path size harness end)))
                cwd (or cwd (plist-get head :cwd)))
          (when (memq (plist-get head :reason) '(truncated unreadable))
            (setq reason (or reason (plist-get head :reason)))))))
    (if (eq reason 'unreadable)
        (error "Unreadable transcript")
      (let ((desc (unless (eq reason 'empty)
                    (list :title (unless (eq reason 'child)
                                   (or title (romacs-agent-transcript-title command)
                                       (romacs-agent-transcript-title arrival) "Untitled conversation"))
                          :id (and cwd id) :cwd cwd :harness harness :reason reason
                          :path path :size size :mtime mtime))))
        (puthash path (cons size (cons mtime desc)) romacs-agent-history--descriptions)
        desc))))

(defun romacs-agent-history--describe (path size mtime harness &optional head)
  "Describe PATH once per SIZE and MTIME, using a native scan's HEAD if supplied.
A file the harness cannot decode is listed without resume and retried next scan."
  (let ((cached (gethash path romacs-agent-history--descriptions)))
    (if (and cached (eql (car cached) size) (equal (cadr cached) mtime)) (cddr cached)
      (condition-case nil
          (if (memq harness '(claude codex))
              (romacs-agent-history--native-desc harness path size mtime
                                                 (or head (romacs--agent-transcript-describe path size harness)))
            (let ((description nil) (heads romacs-agent-history--heads))
              (while heads
                (setq description (funcall (romacs-agent-history--get harness :describe)
                                           (romacs-agent-transcript-read path 0 (min size (car heads))
                                                                         (romacs-agent-history--get harness :keep))
                                           path))
                (setq heads (and (not (plist-get description :title)) (> size (car heads)) (cdr heads))))
              (setq description (append (list :path path :size size :mtime mtime) description))
              (puthash path (cons size (cons mtime description)) romacs-agent-history--descriptions)
              description))
        (error
         (romacs-agent--unread harness "unreadable")
         (list :title "Unreadable transcript" :reason 'unreadable :harness harness
               :path path :size size :mtime mtime))))))

(declare-function romacs-agent-t3-thread-titles "romacs-agent-t3" (store))
(declare-function romacs-agent-t3-title-key "romacs-agent-t3" (instance native))

(defun romacs-agent-history--t3-stores ()
  "Return a table mapping T3-configured provider names to (T3-ID . STORE)."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (i (romacs-agent-instances) table)
      (when (plist-get i :t3-store)
        (puthash (plist-get i :name) (cons (plist-get i :t3-id) (plist-get i :t3-store)) table)))))

(defun romacs-agent-history--t3-title (from-t3 stores provider id)
  "Return T3's truncated title for PROVIDER's native ID, or nil."
  (when-let* (id (t3 (gethash provider from-t3))
              (titles (let ((kept (gethash (cdr t3) stores 'unread)))
                        (if (not (eq kept 'unread)) kept
                          (require 'romacs-agent-t3)
                          (puthash (cdr t3) (romacs-agent-t3-thread-titles (cdr t3)) stores))))
              (title (gethash (romacs-agent-t3-title-key (car t3) id) titles))
              (trimmed (string-trim title))
              ((not (string-empty-p trimmed))))
    (truncate-string-to-width trimmed 60 nil nil t)))

(defun romacs-agent-history--build-item (from-t3 stores provider config-dir description)
  "Build one listing plist from DESCRIPTION, applying any T3 title override."
  (when (plist-get description :title)
    (let ((title (romacs-agent-history--t3-title from-t3 stores provider (plist-get description :id)))
          (item `(:provider ,provider :config-dir ,config-dir . ,description)))
      (if title (cons :title (cons title item)) item))))

(defun romacs-agent-history--cache-entries ()
  "Return cached `(PATH SIZE MTIME)' tuples from the description cache."
  (let ((entries nil))
    (maphash (lambda (path value) (push (list path (car value) (cadr value)) entries))
             romacs-agent-history--descriptions)
    entries))

(defun romacs-agent-history--native-items (entries from-t3 stores)
  "Describe native ENTRIES, keeping unchanged heads and titles."
  (cl-loop with left = 0
           for entry in entries
           for path = (plist-get entry :path)
           for description = (if (plist-get entry :cached)
                                 (cddr (gethash path romacs-agent-history--descriptions))
                               (when (zerop left)
                                 (romacs-yield)
                                 (setq left 16))
                               (cl-decf left)
                               (romacs-agent-history--describe path (plist-get entry :size) (plist-get entry :mtime)
                                                               (plist-get entry :harness) entry))
           for item = (romacs-agent-history--build-item
                       from-t3 stores (plist-get entry :provider) (plist-get entry :config-dir) description)
           when item collect item))

(defvar romacs-agent-history--listing-reader nil
  "The latest reader (BUFFER), shared across waits. Only that reader may publish.")

(defun romacs-agent-history--current-p (reader)
  "Whether READER is still wanted, or nil for an independent scan."
  (or (null reader)
      (and (eq reader romacs-agent-history--listing-reader) (buffer-live-p (car reader)))))

(defun romacs-agent-history--walk (place cache consume &optional reader)
  "Rank PLACE once. Pass batches of heads absent from CACHE or cache
references to CONSUME until it returns nil or READER is superseded.
The optional fifth field of PLACE includes compressed rollouts."
  (let ((next place) (more t) batch)
    (unwind-protect
        (while (and next more (romacs-agent-history--current-p reader))
          (setq batch (romacs--agent-transcripts-scan next 64 cache)
                next (car batch) cache nil)
          (setq more (and (romacs-agent-history--current-p reader)
                          (funcall consume (cdr batch)))))
      (when (integerp next) (romacs--harness-log-close next)))))

(defun romacs-agent-history--scan-native (places from-t3 stores &optional reader)
  "Keep each PLACE's newest external conversations up to its quota."
  (when (> romacs-agent-history-limit 0)
    (let ((cache (romacs-agent-history--cache-entries)))
      (cl-loop for place in places
               for left = romacs-agent-history-limit
               for found = nil
               do (romacs-agent-history--walk
                   (append place '(t)) cache
                   (lambda (entries)
                     (let ((items (romacs-agent-history--native-items entries from-t3 stores)))
                       (dolist (item (seq-take (romacs-agent-history--external items) left))
                         (push item found)
                         (cl-decf left))
                       (> left 0)))
                   reader)
               append (nreverse found)))))

(defun romacs-agent-history--scan-custom (places from-t3 stores)
  "Scan non-native harness PLACES via their Lisp `:files' and `:describe' hooks."
  (cl-loop for (dir harness provider config-dir) in places
           append
           (let ((files (sort (funcall (romacs-agent-history--get harness :files) dir romacs-agent-history-limit)
                              (lambda (a b) (> (nth 2 a) (nth 2 b))))))
             (cl-loop for (path size mtime) in (seq-take files romacs-agent-history-limit)
                      for desc = (romacs-agent-history--describe path size mtime harness)
                      for item = (romacs-agent-history--build-item
                                  from-t3 stores provider config-dir desc)
                      when item collect item))))

(defun romacs-agent-history--scan (&optional reader)
  "The harnesses' transcripts: the newest of each directory, described
\(from their heads, once per size and time).  A transcript of an
instance T3 Code configures takes the title T3 gave its thread, when T3
ran it: its first prompt is then T3's preamble."
  (let ((from-t3 (romacs-agent-history--t3-stores))
        (stores (make-hash-table :test #'equal))
        (native nil)
        (custom nil))
    (dolist (place (romacs-agent-history--places))
      (if (memq (cadr place) '(claude codex)) (push place native) (push place custom)))
    (nconc (romacs-agent-history--scan-native (nreverse native) from-t3 stores reader)
           (romacs-agent-history--scan-custom (nreverse custom) from-t3 stores))))

(defun romacs-agent-history-stop-listing ()
  "Cancel the listing requested by the current buffer, if still running."
  (when (eq (car romacs-agent-history--listing-reader) (current-buffer))
    (setq romacs-agent-history--listing-reader nil)))

(defun romacs-agent-history-list ()
  "Return the transcripts listed, or `superseded' if the request was cancelled."
  (let ((reader (list (current-buffer))))
    (setq romacs-agent-history--listing-reader reader)
    (unwind-protect
        ;; A waiting turn's current buffer cannot be killed by another turn.
        (let ((items (with-temp-buffer (romacs-agent-history--scan reader))))
          (if (romacs-agent-history--current-p reader)
              (setq romacs-agent-history--listing items)
            'superseded))
      (when (eq reader romacs-agent-history--listing-reader)
        (setq romacs-agent-history--listing-reader nil)))))

(defun romacs-agent-history-find (harness config-dir id)
  "HARNESS's conversation ID kept in CONFIG-DIR (nil: its default), as
an item of the listing (`romacs-agent-history-list'), or nil if no
resumable transcript matches."
  (let ((path (and (funcall (or (plist-get (romacs-agent--driver-of harness) :native-id-p) #'stringp) id)
                   (funcall (romacs-agent-history--get harness :find) (romacs-agent--home harness config-dir) id))))
    (when path
      (let* ((file (romacs-agent-history-path harness path t))
             (attributes (romacs-agent-history-attributes path file))
             (size (file-attribute-size attributes))
             (mtime (float-time (file-attribute-modification-time attributes)))
             (romacs-agent-history--descriptions
              (if (equal path file) romacs-agent-history--descriptions (make-hash-table :test #'equal)))
             (desc (romacs-agent-history--describe file size mtime harness)))
        (unless (equal path file)
          (when (or (null desc) (eq (plist-get desc :reason) 'unreadable))
            (user-error "Compressed history unavailable, try opening it again"))
          (setq desc (plist-put (copy-sequence desc) :path path)))
        (when (or (not (memq harness '(claude codex))) (equal (plist-get desc :id) id))
          (append (list :harness harness :id id :config-dir config-dir) desc))))))

(defun romacs-agent-history--loaded ()
  "A table of the conversations and transcripts the loaded sessions continue."
  (let ((known (make-hash-table :test #'equal)))
    ;; A conversation by its identity: two configuration directories can
    ;; hold the same id.
    (maphash (lambda (_id session)
               (when-let* ((id (romacs-agent--native-id session)))
                 (puthash (romacs-agent--native-key (romacs-agent-harness session) (romacs-agent-config-dir session) id)
                          t known))
               (when-let* ((imported (romacs-agent-imported session))) (puthash (plist-get imported :path) t known)))
             romacs-agent--sessions)
    known))

(defun romacs-agent-history--recorded-p (item keys)
  "Whether a recorded session continues ITEM by any of its KEYS."
  (or (cl-some (lambda (path) (romacs-agent-index-named 'import path)) (cdr keys))
      (and (stringp (plist-get item :id))
           (cl-some (lambda (id)
                      (when-let* ((session (romacs-agent-index-session id)))
                        (equal (car keys) (romacs-agent--native-key (romacs-agent-harness session)
                                                                    (romacs-agent-config-dir session)
                                                                    (romacs-agent-harness-session session)))))
                    (romacs-agent-index-named 'conversation (plist-get item :id))))))

(defun romacs-agent-history--external (items)
  "The transcripts of ITEMS no Romacs session continues, loaded or recorded,
in their order."
  (when items
    (let* ((left (cl-loop for item in items
                          for keys = (romacs-agent-history-keys item)
                          unless (romacs-agent-history--recorded-p item keys) collect (cons item keys)))
           ;; Read after the recorded, which may wait.
           (loaded (romacs-agent-history--loaded)))
      (cl-loop for (item . keys) in left
               unless (cl-some (lambda (key) (gethash key loaded)) keys) collect item))))

(defun romacs-agent-history-items ()
  "The listed transcripts no Romacs session continues, newest first."
  ;; Sessions may have started since the last scan.
  (sort (romacs-agent-history--external romacs-agent-history--listing)
        (lambda (a b) (> (plist-get a :mtime) (plist-get b :mtime)))))

;;; Reading transcripts

(defun romacs-agent-history--count-page (harness page)
  "Count the pager's structural findings for HARNESS and return PAGE."
  (pcase-dolist (`(,name . ,count) (plist-get page :unread))
    (romacs-agent--unread harness name count))
  (dolist (key '(:unpaired :torn))
    (let ((count (plist-get page key)))
      (when (> count 0)
        (romacs-agent--unread harness (substring (symbol-name key) 1) count))))
  (when (and (plist-get page :writing) (not (plist-get page :hole)))
    (romacs-agent--unread harness "writing"))
  page)

(defun romacs-agent-history--fill (harness handle direction budget)
  (romacs-agent-history--count-page harness (apply #'romacs--harness-log-fill handle direction budget)))

(defun romacs-agent-history--audit-journal-page (harness items)
  "Audit journal ITEMS starting in HARNESS. Return the last run's harness."
  (romacs-agent--each-record harness (row (romacs-agent--page-records items))
    (if (romacs-agent--note-p row "run")
        (when-let* ((next (romacs-agent--unread-harness (gethash "note" row) "harness")))
          (setq harness next))
      (when-let* ((out (gethash "out" row))
                  ((hash-table-p out))
                  ((or (gethash "method" out) (gethash "type" out)))
                  (decode (plist-get (romacs-agent--driver-of harness) :decode)))
        (dolist (event (funcall decode 'out out nil))
          (romacs-agent--unknown harness event)))))
  harness)

(defun romacs-agent-history--audit-file (harness path &optional journal)
  "Audit PATH page by page. HARNESS is the initial one for a JOURNAL."
  (condition-case nil
      (when-let* ((handle (romacs--harness-log-open (list path) (if journal 'journal harness))))
        (unwind-protect
            (cl-loop for above = nil then t
                     for page = (apply #'romacs--harness-log-fill handle 'down romacs-agent-history-page)
                     for items = (plist-get page :items)
                     for more = (plist-get page :hole)
                     do (if journal
                            (setq harness (romacs-agent-history--audit-journal-page harness items))
                          (romacs-agent--each-record harness
                              (event (romacs-agent-history-decode-page harness items :above above :below more))
                            (when (eq (plist-get event :type) 'delta)
                              (romacs-agent-reply-text harness (plist-get event :text)))))
                        ;; The unfinished tail belongs to the last run on the page.
                        (romacs-agent-history--count-page harness page)
                     while more)
          (romacs--harness-log-close handle)))
    (error (romacs-agent--unread harness "unreadable"))))

;; Misses unknown records and queued prompts >4 MiB, system subtypes, Claude progress, unknown stream events and blocks
;; beside user text or in tool results, Codex content parts and roles, Agy chunk types and non-object updates.
(defun romacs-agent-history-audit ()
  "Return (HARNESS REASON COUNT) rows for native histories,
Agy journals and journals of sessions that switched harnesses.
Read configured instances in batch. Count compressed rollouts unopened."
  (let ((romacs-agent--audit-counts (make-hash-table :test #'equal))
        (places (cl-remove-if-not (lambda (p) (memq (cadr p) '(claude codex))) (romacs-agent-history--places)))
        romacs-agent-unread-function rows)
    (dolist (place places)
      (romacs-agent-history--walk
       place nil
       (lambda (entries)
         (dolist (entry entries)
           (let ((harness (plist-get entry :harness)) (reason (plist-get entry :reason)))
             (when reason (romacs-agent--unread harness (symbol-name reason)))
             (unless (memq reason '(child unreadable))
               (romacs-agent-history--audit-file harness (plist-get entry :path)))))
         t)))
    (pcase-dolist (`(,dir ,harness . ,_) places)
      (when-let* ((count (romacs-agent-history--get harness :archives))
                  (total (funcall count dir))
                  ((> total 0)))
        (romacs-agent--unread harness "compressed" total)))
    (dolist (file (file-expand-wildcards (expand-file-name "*/journal.jsonl" (romacs-agent--state-root))))
      (when-let* ((manifest (romacs-agent--read-json (expand-file-name "manifest.json" (file-name-directory file))))
                  ((hash-table-p manifest)))
        (let ((start (romacs-agent--unread-harness manifest "startHarness"))
              (current (romacs-agent--unread-harness manifest "harness")))
          (when (or start (eq current 'agy))
            (romacs-agent-history--audit-file (or start current) file t)))))
    (maphash (lambda (key count) (push (append key (list count)) rows)) romacs-agent--audit-counts)
    rows))

(defun romacs-agent-history-log-open (harness logs)
  "Open LOGS for the pager, reporting loss of an unpacked copy explicitly."
  (let ((files (mapcar (lambda (entry)
                         (if (consp entry)
                             (cons (romacs-agent-history-path harness (car entry) t) (cdr entry))
                           (romacs-agent-history-path harness entry t)))
                       logs)))
    (condition-case err
        (romacs--harness-log-open files harness)
      (error
       (if (equal files logs) (signal (car err) (cdr err))
         (user-error "Compressed history unavailable, try opening it again"))))))

(defun romacs-agent-history--logs (harness imported &optional limit)
  "Native logs of HARNESS for IMPORTED, optionally restricted to its first LIMIT bytes."
  (when-let* ((source (plist-get imported :path))
              (path (romacs-agent-history-path harness source))
              ((file-readable-p path)))
    (let ((size (plist-get imported :size)))
      (list (cons path (if limit (min limit (or size limit)) size))))))

(defun romacs-agent-history-opening (harness imported)
  "Read HARNESS's handoff, parent order and first user request in IMPORTED.
A default continuation can carry the handoff pages before the first
request.  An edited continuation supplies both in one event.
For a child, look for a human request only in the opening prefix."
  (if (romacs-agent-history-paged-p harness)
      (let* ((session (plist-get imported :session))
             (limit (and session (plist-get (romacs-agent-options session) :parent)
                         romacs-agent-history--child-opening-bytes)))
        (when-let* ((handle (romacs-agent-history-log-open harness (romacs-agent-history--logs harness imported limit))))
          (unwind-protect
              (cl-loop with context and first
                       for above = nil then t
                       for page = (romacs-agent-history--fill harness handle 'down romacs-agent-history-page)
                       for more = (plist-get page :hole)
                       for events = (romacs-agent-history-decode-page
                                     harness (plist-get page :items) :above above :below more
                                     :session session)
                       unless first do (setq first (cl-find 'input events :key (lambda (ev) (plist-get ev :type))))
                       do (setq context (romacs-agent-transcript-opening-page events context first))
                       while (and more (not (cl-find-if #'romacs-agent-transcript-human-p context)))
                       finally return context)
            (romacs-agent-history-close handle))))
    (when-let* ((path (plist-get imported :path)) ((file-readable-p path))
                (end (min (or (plist-get imported :size) (file-attribute-size (file-attributes path)) 0) (* 512 1024)))
                (raw (romacs-agent-transcript-read path 0 end (romacs-agent-history--get harness :keep)))
                (first (romacs-agent-history--request (funcall (romacs-agent-history--get harness :events) raw))))
      (list first))))

(defun romacs-agent-history--called (events)
  "EVENTS but a result whose call is not among them: it shows nothing."
  (let ((started (make-hash-table :test #'equal)))
    (seq-filter (lambda (event)
                  (or (not (eq (plist-get event :type) 'tool))
                      (if (eq (plist-get event :state) 'started) (puthash (plist-get event :id) t started)
                        (gethash (plist-get event :id) started))))
                events)))

(defun romacs-agent-history-paged-p (harness)
  "Whether HARNESS's history reads its transcripts a page at a time."
  (and (romacs-agent-history--get harness :page-records) t))

(declare-function romacs-agent--record-answer "romacs-agent-record" (note))

(defun romacs-agent-history--resolve-segment (session seg)
  "Resolve SESSION's manifest segment SEG into a `paged' or `missing' entry."
  (let* ((harness (plist-get seg :harness))
         (id (plist-get seg :id))
         (config-dir (plist-get seg :config-dir)))
    (or (when (romacs-agent-history-paged-p harness)
          (let* ((dir (romacs-agent--home harness config-dir))
                 (path (and dir id (romacs-agent-history--find-from harness dir id (romacs-agent-cwd session))))
                 (size (and path (file-readable-p path) (file-attribute-size (file-attributes path)))))
            (when size (list :kind 'paged :harness harness :path path :size size))))
        (list :kind 'missing :harness harness :id id))))

(defun romacs-agent-history--coalesce-plan (items)
  "Coalesce adjacent paged ITEMS of the same harness into multi-path runs."
  (let ((runs nil))
    (dolist (item items)
      (if (and (eq (plist-get item :kind) 'paged)
               (eq (plist-get (car runs) :kind) 'paged)
               (eq (plist-get (car runs) :harness) (plist-get item :harness)))
          (setcar runs (plist-put (car runs) :paths
                                  (append (plist-get (car runs) :paths) (list (plist-get item :path)))))
        (push (if (eq (plist-get item :kind) 'paged)
                  (list :kind 'paged :harness (plist-get item :harness)
                        :paths (list (plist-get item :path)))
                item)
              runs)))
    (nreverse runs)))

(defun romacs-agent-history-segment-plan (session &optional include-empty)
  "Ordered segment rendering plan for SESSION, oldest first, or nil.
Each entry is `(:kind paged :harness H :paths PATHS)' or
`(:kind missing :harness H :id ID)'.
Returns non-nil when at least one paged log file has bytes (or, with
INCLUDE-EMPTY, when any segment exists).  Persists derived legacy
`segments' on first resolution when none are missing."
  (let ((explicit (romacs-agent-segments session)))
    (when-let* ((segments (or explicit (romacs-agent--derive-legacy-segments session))))
      (let ((items nil) (missing nil) (bytes 0))
        (dolist (seg segments)
          (let ((resolved (romacs-agent-history--resolve-segment session seg)))
            (pcase (plist-get resolved :kind)
              ('paged (setq bytes (+ bytes (plist-get resolved :size))))
              ('missing (setq missing t)))
            (push resolved items)))
        (when (or (> bytes 0) (and include-empty items))
          (unless (or explicit missing)
            (romacs-agent--set-segments session segments)
            (when (and (romacs-agent-dir session)
                       (file-exists-p (expand-file-name "manifest.json" (romacs-agent-dir session))))
              (ignore-errors
                (romacs-agent--manifest-put session "segments" (romacs-agent--segments-object segments)))))
          (romacs-agent-history--coalesce-plan (nreverse items)))))))

(defun romacs-agent-history--bound-paths (paths log-path log-end)
  "Bound only the entry matching LOG-PATH in PATHS to byte offset LOG-END."
  (let ((out nil))
    (dolist (p paths)
      (if (romacs-agent--same-path-p p log-path)
          (when (> log-end 0) (push (cons p log-end) out))
        (push p out)))
    (nreverse out)))

(defun romacs-agent-history-bound-plan (plan log-path log-end)
  "Limit LOG-PATH in segment PLAN to LOG-END bytes without changing PLAN.
Keep all other paths and missing segments.  At zero omit the matching
path and any run left empty.  Without both bounds return PLAN as is."
  (if (not (and (stringp log-path) (integerp log-end)))
      plan
    (let ((out nil))
      (dolist (seg plan)
        (if (eq (plist-get seg :kind) 'paged)
            (when-let* ((paths (romacs-agent-history--bound-paths (plist-get seg :paths) log-path log-end)))
              (push (plist-put (copy-sequence seg) :paths paths) out))
          (push seg out)))
      (nreverse out))))

(defun romacs-agent-history-unavailable-note (session)
  "Note to show when SESSION's harness history is unavailable, or nil.
Dispatches through the harness's `:history' `:unavailable-note' entry
when SESSION has recorded segments but no readable transcript."
  (when-let* ((note (romacs-agent-history--get (romacs-agent-harness session) :unavailable-note))
              ((romacs-agent-history-segment-plan session t)))
    (if (functionp note) (funcall note session) note)))

(defun romacs-agent-history-conversation-log-p (session)
  "Whether SESSION's active harness segment has a non-empty log file on disk."
  (let* ((harness (romacs-agent-harness session))
         (segments (romacs-agent-segments session))
         (last-seg (car (last segments)))
         (seg (cond ((and last-seg (eq (plist-get last-seg :harness) harness)) last-seg)
                    ((romacs-agent-harness-session session)
                     (list :harness harness :config-dir (romacs-agent-config-dir session)
                           :id (romacs-agent-harness-session session))))))
    (when-let* ((seg seg)
                (dir (romacs-agent--home harness (plist-get seg :config-dir)))
                (path (romacs-agent-history--find-from harness dir (plist-get seg :id) (romacs-agent-cwd session)))
                ((file-readable-p path))
                (size (file-attribute-size (file-attributes path))))
      (> size 0))))

(defconst romacs-agent-history-page-answers-limit 20
  "Maximum approval answer notes from `romacs.jsonl' shown on one page.")

(defun romacs-agent-history--ids (event)
  "All the send ids of EVENT in wire order."
  (when (memq (plist-get event :type) '(input arrival))
    (append (plist-get event :merged) (list (plist-get event :uuid)))))

(defun romacs-agent-history--message-p (message)
  "Whether MESSAGE has the sender and text fields the readers use."
  (let ((wake (plist-get message :wake)))
    (and (stringp (plist-get message :text))
         (stringp (plist-get message :kind))
         (stringp (plist-get (plist-get message :from) :name))
         (or (not wake) (stringp (plist-get wake :state))))))

(defun romacs-agent-history--decode-request (value)
  "Decode one lookup VALUE.  A malformed record supplies no attribution."
  (if (or (integerp value) (stringp value)) value
    (when-let* (((consp value))
                (data (romacs-agent-transcript-parse (cdr value)))
                ((integerp (gethash "romacsRequest" data)))
                ((natnump (gethash "length" data)))
                ((stringp (gethash "text" data "")))
                ((vectorp (gethash "romacsMessages" data [])))
                ((stringp (gethash "romacsOwn" data "")))
                ((or (eq (gethash "romacsNotice" data :null) :null)
                     (hash-table-p (gethash "romacsNotice" data))))
                (context (ignore-errors
                           (romacs-agent--record-input-context data nil (romacs-agent--driver-sender-fields)))))
      (let ((notice (car (plist-get context :arrivals))))
        (when (and (or (not notice)
                       (and (stringp (plist-get notice :from))
                            (stringp (plist-get notice :state))
                            (stringp (plist-get notice :text))))
                   (cl-every #'romacs-agent-history--message-p (plist-get context :messages)))
          (let ((images (gethash "images" data)))
            (append (list :length (gethash "length" data)
                          :slash (eq (gethash "slash" data) t)
                          :original (gethash "text" data)
                          :image-count (if (vectorp images) (length images) 0))
                    context)))))))

(defun romacs-agent-history--sender (send)
  "The single non-user author of SEND, if known."
  (when (romacs-agent-transcript-attributed-p send)
    (or (romacs-agent-transcript-delegator send)
        (and (plist-get send :arrivals) 'romacs)
        (let ((senders (delete-dups (mapcar (lambda (m) (plist-get m :from)) (plist-get send :messages)))))
          (unless (cdr senders) (car senders))))))

(defun romacs-agent-history--whole (sends text)
  "Keep TEXT whole when SENDS disagree on its length or lack a record."
  (let ((authors (delete-dups (mapcar #'romacs-agent-history--sender sends))))
    (when (and (car authors) (not (cdr authors)))
      (list :arrivals (list (list :from (if (eq (car authors) 'romacs) "Romacs" (plist-get (car authors) :name))
                                  :text text))))))

(defun romacs-agent-history--send-text (send body start end merged)
  "Label images on SEND's own text or its slice of a MERGED BODY.
A single native input already includes its image label."
  (let ((original (plist-get send :original)))
    (if (or original merged)
        (romacs-agent-transcript-with-images (or original (substring body start end)) (plist-get send :image-count))
      body)))

(defun romacs-agent-history--inputs (event requests)
  "Recover the inputs in EVENT by id from REQUESTS, never by wording."
  (let* ((ids (romacs-agent-history--ids event))
         (sends (mapcar (lambda (id) (and requests (stringp id) (gethash id requests))) ids))
         (send (car sends))
         (body (if (plist-member event :body) (plist-get event :body) (plist-get event :text)))
         (where (list :time (plist-get event :time) :at (plist-get event :at)
                      :command (plist-get event :command) :steer (plist-get event :steer))))
    (cond
     ((and (not (cdr ids)) (not (romacs-agent-transcript-attributed-p send)))
      (list (if send (append event (list :request send)) event)))
     ((not body) nil)
     (t
      (or (cl-loop for id in ids for (s . rest) on sends
                   for start = 0 then (1+ end)
                   for end = (and (romacs-agent-transcript-attributed-p s)
                                  (if (cdr ids) (+ start (plist-get s :length)) (length body)))
                   unless (and end (if rest (and (< end (length body)) (eq (aref body end) ?\n))
                                     (= end (length body))))
                   return nil
                   collect (romacs-agent--record-notice
                            (append (list :type 'input :uuid id
                                          :text (romacs-agent-history--send-text s body start end (cdr ids)))
                                    where s)))
          (list (append event (romacs-agent-history--whole sends (plist-get event :text)))))))))

(defun romacs-agent-history-romacs-index (session &optional uuids)
  "Read SESSION's `romacs.jsonl' into `(REQUESTS . ANSWERS)', or nil.
When UUIDS is non-nil, look up only those turn UUIDs via the incremental
native index (`romacs--agent-romacs-lookup').
REQUESTS maps each send id to its context or legacy request id.
ANSWERS maps each turn uuid to `(TOTAL . LIST)' of decoded `attributed'
events, up to `romacs-agent-history-page-answers-limit'."
  (when-let* ((dir (romacs-agent-dir session))
              (file (expand-file-name "romacs.jsonl" dir))
              (found (romacs--agent-romacs-lookup file uuids romacs-agent-history-page-answers-limit)))
    (let ((requests (make-hash-table :test #'equal))
          (answers (make-hash-table :test #'equal)))
      (pcase-dolist (`(,uuid . ,val) (plist-get found :requests))
        (when-let* ((decoded (romacs-agent-history--decode-request val)))
          (puthash uuid decoded requests)))
      (pcase-dolist (`(,uuid ,total . ,lines) (plist-get found :answers))
        (puthash uuid (cons total (cl-loop for line in lines
                                          for note = (romacs-agent-transcript-parse line)
                                          when note collect (romacs-agent--record-answer note))) answers))
      (cons requests answers))))

(defun romacs-agent-history--lookup (session ids)
  "Read attribution and approval notes for SESSION's page of IDS."
  (when-let* (session (uuids (delete-dups (seq-filter #'stringp ids))))
    (condition-case err (romacs-agent-history-romacs-index session uuids)
      (error (message "Shown without its approval notes: %s" (error-message-string err))
             nil))))

(cl-defun romacs-agent-history-decode-page (harness items &key above below session selections)
  "Read HARNESS's ITEMS with one lookup of SESSION's sends and approvals.
ABOVE and BELOW mark partial turns.  Consume SELECTIONS by send id."
  (pcase-let* ((`(,ids . ,records) (funcall (romacs-agent-history--get harness :page-records) items))
               (index (romacs-agent-history--lookup session ids))
               (decode (romacs-agent-history--get harness :events))
               (events (funcall decode records above below (car index))))
    (romacs-agent-history-enrich-page events index selections)))

(defun romacs-agent-history--flush-answers (pending omitted result)
  "Push PENDING answer events and an optional OMITTED notice onto RESULT."
  (dolist (ans pending) (push ans result))
  (when (> omitted 0)
    (push (list :type 'status :journal t
                :text (concat (romacs-counted omitted "approval note") " omitted (more in the journal view)"))
          result))
  result)

(defun romacs-agent-history-enrich-page (events index &optional selections)
  "Enrich harness-log page EVENTS using exact `romacs.jsonl' INDEX.
Attaches `:request' only on exact turn `:uuid' matches and injects at most
`romacs-agent-history-page-answers-limit' approval answer notes per page,
noting overflow for the journal view.  Consume SELECTIONS by UUID before
the first matching input or arrival, even when one prompt has many arrivals."
  (if (not (or index selections))
      events
    (let ((requests (car index)) (answers (cdr index))
          (remaining romacs-agent-history-page-answers-limit)
          (result nil) (pending nil) (omitted 0))
      (dolist (event (mapcan (lambda (e) (romacs-agent-history--inputs e requests)) events))
        (cond
         ((memq (plist-get event :type) '(input arrival))
          (setq result (romacs-agent-history--flush-answers pending omitted result)
                pending nil omitted 0)
          (let* ((uuid (plist-get event :uuid))
                 (cell (and answers (stringp uuid) (gethash uuid answers))))
            (when-let* ((notes (and selections (gethash uuid selections))))
              (dolist (note notes) (push note result))
              (remhash uuid selections))
            (push event result)
            (when cell
              (let ((take (min remaining (length (cdr cell)))))
                (setq pending (seq-take (cdr cell) take)
                      omitted (- (car cell) take)
                      remaining (- remaining take))))))
         ((eq (plist-get event :type) 'done)
          (setq result (romacs-agent-history--flush-answers pending omitted result)
                pending nil omitted 0)
          (push event result))
         (t (push event result))))
      (nreverse (romacs-agent-history--flush-answers pending omitted result)))))

(defun romacs-agent-history-close (handle)
  "Close a paged history HANDLE."
  (when (integerp handle) (romacs--harness-log-close handle)))

(cl-defun romacs-agent-history-page (harness handle &key budget below session selections)
  "The page above what is drawn of HANDLE's transcript, read by HARNESS's
history within BUDGET (`romacs-agent-history-page' by default), BELOW
when the transcript's lines below it are drawn: (EVENTS . MORE), MORE
the byte offset of the page start in its segment if anything remains."
  (let* ((page (romacs-agent-history--fill harness handle 'up (or budget romacs-agent-history-page)))
         (more (plist-get page :hole)))
    (cons (romacs-agent-history-decode-page harness (plist-get page :items) :above more :below below
                                             :session session :selections selections)
          (and more (nth 2 (plist-get page :before))))))

(cl-defun romacs-agent-history-open-logs (harness logs &key budget session selections)
  "The last page of HARNESS's LOGS (each PATH or (PATH . END), oldest
first), read within BUDGET: (EVENTS . HANDLE), HANDLE naming the unread
rest for `romacs-agent-history-page' and `romacs-agent-history-close', nil
when read whole."
  (if-let* ((handle (romacs-agent-history-log-open harness logs)))
      (let ((keep nil))
        (unwind-protect
            (let ((page (romacs-agent-history-page harness handle :budget budget :session session :selections selections)))
              (setq keep (and (cdr page) handle))
              (cons (car page) keep))
          (unless keep (romacs-agent-history-close handle))))
    (list nil)))

(cl-defun romacs-agent-history-open-run (run &key budget session selections)
  "Open a `paged' segment RUN and return `(EVENTS . HANDLE)'."
  (when (eq (plist-get run :kind) 'paged)
    (condition-case err
        (romacs-agent-history-open-logs (plist-get run :harness) (plist-get run :paths)
                                       :budget budget :session session :selections selections)
      (user-error (signal (car err) (cdr err)))
      (error nil))))

(defun romacs-agent-history-open-page (harness imported &optional budget)
  "The last page of the transcript IMPORTED names (:path, and :size, how
much of it was the harness's before Romacs went on with it), read by
HARNESS's history within BUDGET: (EVENTS . HANDLE), HANDLE naming the
rest of it, for `romacs-agent-history-page' and then
`romacs--harness-log-close', nil when it was read whole; nil when the file
is gone."
  (when-let* ((logs (romacs-agent-history--logs harness imported)))
    (romacs-agent-history-open-logs harness logs :budget budget :session (plist-get imported :session))))

(defun romacs-agent-history--window (harness imported)
  "The transcript IMPORTED names read whole by HARNESS's history: its last
`romacs-agent-history-view-bytes', from a prompt on.  Return (EVENTS .
CUT), CUT whether earlier turns were left out; nil when the file is gone."
  (let* ((path (plist-get imported :path))
         (end (or (plist-get imported :size) (file-attribute-size (file-attributes path)) 0))
         (beg (max 0 (- end romacs-agent-history-view-bytes))))
    (when (file-readable-p path)
      (let ((events (funcall (romacs-agent-history--get harness :events)
                             (romacs-agent-transcript-read path beg end (romacs-agent-history--get harness :keep)))))
        ;; Cut: from the first prompt on.
        (when (> beg 0)
          (while (and events (not (memq (plist-get (car events) :type) '(input arrival)))) (pop events)))
        (cons (romacs-agent-history--called events) (> beg 0))))))

(defun romacs-agent-history-events (harness imported)
  "The events of the transcript IMPORTED names (:path, and :size, how much
of it was the harness's before Romacs went on with it), read by HARNESS's
history: its last `romacs-agent-history-view-bytes', from a prompt on
where HARNESS reads it whole, its page of that many bytes otherwise.
Return (EVENTS . CUT), CUT the start offset of a partial page, t for a
cut window, nil for a whole file.  Return nil when the file is gone."
  (if (romacs-agent-history-paged-p harness)
      (when-let* ((handle (romacs-agent-history-log-open harness (romacs-agent-history--logs harness imported))))
        (unwind-protect
            (romacs-agent-history-page harness handle
                                       :budget (list most-positive-fixnum romacs-agent-history-view-bytes
                                                     romacs-agent-history-view-bytes)
                                       :session (plist-get imported :session))
          (romacs--harness-log-close handle)))
    (romacs-agent-history--window harness imported)))

(provide 'romacs-agent-history-read)
;;; romacs-agent-history-read.el ends here
