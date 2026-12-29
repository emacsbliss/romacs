;;; romacs-agent-history-scan.el --- Find and list harness transcripts  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Drivers describe their own transcripts. Listing uses directory metadata
;; and a bounded head cached by size and time.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'romacs-agent-transcript)
(require 'romacs-agent-providers)
(require 'romacs-agent-relay)
(require 'romacs-agent-index)

(defcustom romacs-agent-history-limit 50
  "How many of a directory's newest transcripts the home page lists."
  :type 'integer :group 'romacs-agent)

(declare-function romacs--harness-log-close "crates/romacs-vm/src/prims/agent_log.rs" (handle))
(declare-function romacs--agent-transcript-describe "crates/romacs-vm/src/prims/agent_log.rs" (path size harness &optional start))
(declare-function romacs--agent-transcripts-scan "crates/romacs-vm/src/prims/agent_log.rs" (source limit cache))

(defconst romacs-agent-history--heads '(131072 524288 1048576)
  "The heads read, in turn, until one names its transcript: Codex writes
its instructions before the first prompt.")

(defvar romacs-agent-history--descriptions (make-hash-table :test #'equal)
  "Map each path to (SIZE MTIME HOME . DESCRIPTION) for the next scan.")

(defvar romacs-agent-history--listing nil
  "The transcripts the last listing described, newest first per directory.")

;;; Resolving a transcript

(defun romacs-agent-history--source-logs (harness logs)
  "Pair each current source of HARNESS's LOGS with its exact end, if any."
  (mapcar (lambda (entry)
            (let ((path (if (consp entry) (car entry) entry)))
              (cons (romacs-agent-history-path harness path) (and (consp entry) (cdr entry)))))
          logs))

(defun romacs-agent-history--access (read sources use)
  "Prepare SOURCES using READ, then call USE on the decoded files."
  (let (files file source attrs)
    (condition-case err
        (progn
          (pcase-dolist (`(,path . ,end) sources)
            (setq source path
                  file (if read (funcall read path) path)
                  attrs (file-attributes file))
            (unless (and attrs (file-readable-p file))
              (signal 'romacs-agent-history-unreadable '("Transcript is unavailable")))
            (when (and read end (> end (file-attribute-size attrs)))
              (signal 'romacs-agent-history-unreadable '("History is shorter than its recorded end")))
            (push (cons file end) files))
          (funcall use (nreverse files) source attrs))
      (error
       ;; Only a single-file run can use a temporary copy.
       (cond ((and read file (not (equal file source)) (not (file-exists-p file)))
              (signal 'romacs-agent-history-evicted (list (error-message-string err))))
             ((and read (not (eq (car err) 'romacs-agent-history-unreadable)))
              (signal 'romacs-agent-history-unreadable (list (error-message-string err))))
             (t (signal (car err) (cdr err))))))))

(defun romacs-agent-history-access (harness logs use)
  "Resolve HARNESS's LOGS at use, preferring the writable file to its archive.
Ends count decoded bytes, zero means no prefix. Retry once on a change
of form or eviction. A vanished log returns nil unless a decoded prefix
was promised. Call USE with files, newest source and decoded attributes."
  (when logs
    (let ((read (romacs-agent-history--get harness :read-path))
          (sources (romacs-agent-history--source-logs harness logs)))
      (condition-case err
          (romacs-agent-history--access read sources use)
        (error
         (let ((now (romacs-agent-history--source-logs harness logs)))
           (cond ((cl-loop for (path . end) in now
                           thereis (and (not (file-exists-p path)) (not (and read end (> end 0))))) nil)
                 ((or (not (equal sources now)) (eq (car err) 'romacs-agent-history-evicted))
                  (romacs-agent-history--access read now use))
                 (t (signal (car err) (cdr err))))))))))

(defun romacs-agent-history-inspect (harness path)
  "Return (FILE . ATTRIBUTES) for HARNESS's PATH, or nil when gone."
  (romacs-agent-history-access harness (list path) (lambda (files _ attrs) (cons (caar files) attrs))))

(defun romacs-agent-history-required-file (harness path)
  "Inspect HARNESS's PATH before importing it, counting and signalling failure."
  (romacs-agent-history-require
   (romacs-agent-history-read-segment
    harness (lambda ()
              (or (romacs-agent-history-inspect harness path)
                  (signal 'romacs-agent-history-unreadable '("Transcript not found")))))))

;;; Listing

(defun romacs-agent-history--find-from (harness dir id cwd)
  "HARNESS's transcript of conversation ID under DIR, or nil, for a
session run in CWD: its `:find-from', or its `:find' without one."
  (let ((near (romacs-agent-history--get harness :find-from))
        (find (romacs-agent-history--get harness :find)))
    (cond (near (funcall near dir id cwd))
          (find (funcall find dir id)))))

(defun romacs-agent-history--native-scan-p (harness)
  "Whether the VM scans and identifies HARNESS's transcripts."
  (eq (romacs-agent-history--get harness :files) 'native))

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
                   (romacs-agent-history--get harness :files))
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
      (unless (eq reason 'empty)
        (list :title (unless (eq reason 'child)
                       (or title (romacs-agent-transcript-title command)
                           (romacs-agent-transcript-title arrival) "Untitled conversation"))
              :id (and cwd id) :cwd cwd :harness harness :reason reason
              :path path :size size :mtime mtime)))))

(defun romacs-agent-history--describe (path size mtime harness &optional head config-dir)
  "Describe PATH once per SIZE and MTIME, using a native scan's HEAD if supplied.
A file the harness cannot decode is listed without resume and retried next scan."
  (let ((cached (gethash path romacs-agent-history--descriptions)))
    (if (and cached (eql (car cached) size) (equal (cadr cached) mtime)) (cdddr cached)
      (condition-case nil
          (if (romacs-agent-history--native-scan-p harness)
              (let* ((home (cons harness (or config-dir (plist-get head :config-dir))))
                     (description (romacs-agent-history--native-desc
                                   harness path size mtime
                                   (or head (romacs--agent-transcript-describe path size harness)))))
                (puthash path (cl-list* size mtime home description) romacs-agent-history--descriptions)
                description)
            (let ((description nil) (heads romacs-agent-history--heads))
              (while heads
                (setq description (funcall (romacs-agent-history--get harness :describe)
                                           (romacs-agent-transcript-read path 0 (min size (car heads))
                                                                         (romacs-agent-history--get harness :keep))
                                           path))
                (setq heads (and (not (plist-get description :title)) (> size (car heads)) (cdr heads))))
              (setq description (append (list :path path :size size :mtime mtime) description))
              (puthash path (cl-list* size mtime nil description) romacs-agent-history--descriptions)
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
  "Group cached file generations by home so each crosses into Rust once."
  (let ((homes (make-hash-table :test #'equal)))
    (maphash (lambda (path value)
               (when-let* ((home (nth 2 value)))
                 (push (list path (car value) (cadr value)) (gethash home homes))))
             romacs-agent-history--descriptions)
    homes))

(defun romacs-agent-history--native-items (entries from-t3 stores)
  "Describe native ENTRIES, keeping unchanged heads and titles."
  (cl-loop with left = 0
           for entry in entries
           for path = (plist-get entry :path)
           for description = (if (plist-get entry :cached)
                                 (cdddr (gethash path romacs-agent-history--descriptions))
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

(defun romacs-agent-history--walk (place cache consume &optional reader audit)
  "Rank PLACE once. Pass batches of heads absent from CACHE or cache
references to CONSUME until it returns nil or READER is superseded.
Include compressed rollouts without a plain sibling.
AUDIT includes archived sessions."
  (let ((next (append place (list (if audit 'audit t)))) (more t) batch)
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
                   place (gethash (cons (cadr place) (nth 3 place)) cache)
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
      (if (romacs-agent-history--native-scan-p (cadr place)) (push place native) (push place custom)))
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
      (let* ((info (romacs-agent-history-required-file harness path))
             (file (car info))
             (attributes (cdr info))
             (size (file-attribute-size attributes))
             (mtime (float-time (file-attribute-modification-time attributes)))
             (romacs-agent-history--descriptions
              (if (equal path file) romacs-agent-history--descriptions (make-hash-table :test #'equal)))
             (desc (romacs-agent-history--describe file size mtime harness nil config-dir)))
        (unless (equal path file)
          (when (or (null desc) (eq (plist-get desc :reason) 'unreadable))
            (user-error "Compressed history unavailable, try opening it again"))
          (setq desc (plist-put (copy-sequence desc) :path path)))
        (when (or (not (romacs-agent-history--native-scan-p harness)) (equal (plist-get desc :id) id))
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

(provide 'romacs-agent-history-scan)
;;; romacs-agent-history-scan.el ends here
