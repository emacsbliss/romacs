;;; romacs-agent-transcript.el --- Read a harness transcript -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Read bounded JSONL records and normalize shared transcript fields.

;;; Code:

(require 'cl-lib)
(require 'romacs-agent-record)
(require 'subr-x)
(declare-function romacs-agent--task-line "romacs-agent-core" (text))

(defun romacs-agent-transcript-parse (text)
  "TEXT, a transcript line's JSON, as a hash table, JSON's null and false
as `:null' and `:false'; nil when TEXT is no JSON object."
  (let ((object (ignore-errors
                  (json-parse-string text :object-type 'hash-table :null-object :null :false-object :false))))
    (and (hash-table-p object) object)))

(defun romacs-agent-transcript-page (items)
  "Parse paged ITEMS, retaining each record's coordinate."
  (delq nil (mapcar (lambda (item)
                       (pcase item
                         (`(line ,seg ,off ,text)
                          (when-let* ((table (romacs-agent-transcript-parse text)))
                            (cons (cons seg off) table)))
                         (`(seam ,seg ,off earlier) (list :type 'seam :at (cons seg off)))
                         (`(large ,seg ,off ,bytes) (list :type 'large :bytes bytes :at (cons seg off)))))
                     items)))

(defun romacs-agent-transcript-attributed-p (send)
  "Whether decoded SEND supplies an author, including the user.
Older sidecars give only a request number or id for approval lookup."
  (consp send))

(defun romacs-agent-transcript-unknown (id text time)
  "An input at TIME with no reliable author for ID.  Preserve all of TEXT."
  (list :type 'input :uuid id :time time :text text
        :arrivals (list (list :from "Sender unknown" :text text :full text))))

(defun romacs-agent-transcript-arrivals (incoming text uuid time)
  "Keep TEXT once for a later join by UUID across INCOMING rows at TIME."
  (mapcar (lambda (note)
            (prog1 (append (list :type 'arrival :time time :uuid uuid :body text) note)
              (setq text nil)))
          incoming))

(defun romacs-agent-transcript-read (file beg end keep)
  "The JSON objects of FILE's complete lines between bytes BEG and END, in
order, that KEEP (a function of a parsed object) accepts.  Each line is
parsed whole, however its writer spaced or ordered it.  A line BEG or
END cuts is left out; the file's last line counts whole without its
newline when END is the file's end."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    ;; From the byte before BEG: a line starting at BEG is whole.
    (insert-file-contents-literally file nil (max 0 (1- beg)) end)
    (goto-char (point-min))
    ;; Cut at the start: a line's tail, or the newline before BEG.
    (when (> beg 0) (forward-line 1))
    (let ((objects nil)
          (whole-end (>= end (or (file-attribute-size (file-attributes file)) end))))
      (while (< (point) (point-max))
        (let* ((line-start (point))
               (newline (search-forward "\n" nil t))
               (line-end (if newline (1- newline) (point-max))))
          (when (or newline whole-end)
            (let ((object (romacs-agent-transcript-parse
                           (decode-coding-string (buffer-substring-no-properties line-start line-end) 'utf-8))))
              (when (and object (funcall keep object)) (push object objects))))
          (goto-char (if newline newline (point-max)))))
      (nreverse objects))))

(defun romacs-agent-transcript-delegator (event)
  "The recorded parent who assigned EVENT as the opening task."
  (let ((arrival (car (plist-get event :arrivals))))
    (when-let* ((id (plist-get arrival :delegator)) ((stringp id)))
      (list :session id :name (plist-get arrival :from)))))

(defun romacs-agent-transcript-parent-message (messages)
  "The first of MESSAGES sent by a parent, if any."
  (cl-find "parent" messages :key (lambda (m) (plist-get m :kind)) :test #'equal))

(defun romacs-agent-transcript-parent-p (event)
  "Whether input EVENT carries an order from the task's parent."
  (and (eq (plist-get event :type) 'input)
       (or (romacs-agent-transcript-delegator event)
           (romacs-agent-transcript-parent-message (plist-get event :messages)))))

(defun romacs-agent-transcript-human-p (event)
  "Whether EVENT is a user's request."
  (and (eq (plist-get event :type) 'input)
       (or (not (plist-get event :own)) (plist-member event :arrivals))
       (not (or (plist-get event :command) (plist-get event :messages) (plist-get event :arrivals)))))

(defun romacs-agent-transcript-opening-page (events opening first)
  "Extend OPENING up to the first human request in EVENTS.
Only FIRST, the log's first input, can be the parent's opening order."
  (catch 'found
    (dolist (event events opening)
      (let ((handoff (plist-get event :handoff)))
        (cond ((romacs-agent-transcript-human-p event)
               (throw 'found (if handoff (list event) (append opening (list event)))))
              ((or handoff (and (eq event first) (romacs-agent-transcript-parent-p event)))
               (setq opening (list event))))))))

(defun romacs-agent-transcript-request-p (event)
  "Whether EVENT supplies a request suitable for a title."
  (or (romacs-agent-transcript-human-p event) (romacs-agent-transcript-delegator event)))

(defun romacs-agent-transcript-with-images (text count)
  "Name COUNT images beside TEXT without modifying a draft or its wire text."
  (if (zerop count) text
    (concat (unless (string-empty-p text) (concat text "  "))
            (format "[%d image%s]" count (if (= count 1) "" "s")))))

(defun romacs-agent-transcript-input-text (event)
  "The text of input EVENT including attachments in a journal or live echo."
  (when-let* ((text (plist-get event :text)))
    (romacs-agent-transcript-with-images text (length (plist-get event :images)))))

(defun romacs-agent-transcript-body (content)
  "Read native CONTENT blocks, naming images whose files are not retained."
  (when (or (stringp content) (vectorp content))
    (romacs-agent-transcript-with-images
     (romacs-agent--text-of content)
     (if (vectorp content)
         (cl-count-if (lambda (block)
                        (and (hash-table-p block)
                             (member (gethash "type" block) '("image" "localImage" "local_image" "input_image"))))
                      content)
       0))))

(defun romacs-agent-transcript-title (event)
  "Format the title of EVENT without changing its text."
  (let ((text (or (plist-get event :title) (romacs-agent-transcript-input-text event))))
    (when (and (stringp text) (not (string-blank-p text)))
      (truncate-string-to-width (romacs-agent--task-line text) 60 nil nil t))))

(defun romacs-agent-transcript-time (stamp)
  "Timestamp STAMP of a transcript in seconds, to the second, or nil."
  (and (stringp stamp) (ignore-errors (float-time (date-to-time stamp)))))

(defun romacs-agent-transcript-duration (start end)
  "Seconds from timestamp START to END, or nil when either is unknown."
  (let ((start (romacs-agent-transcript-time start))
        (end (romacs-agent-transcript-time end)))
    (and start end (max 0 (- end start)))))

(provide 'romacs-agent-transcript)
;;; romacs-agent-transcript.el ends here
