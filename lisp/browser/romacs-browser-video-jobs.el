;;; romacs-browser-video-jobs.el --- Browser media transfers  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The source travels on stdin, outside process arguments and history.
;; Only a plain, bounded title may contribute to a suggested name.
;; Remux into one known container in a private directory on the destination
;; filesystem so publishing the finished file can be a single exclusive link.

;;; Code:

(require 'cl-lib)
(require 'romacs-browser-downloads)

(defconst romacs-browser-video-jobs--command
  '("yt-dlp" "--ignore-config" "--no-plugin-dirs" "--no-cache-dir"
    "--use-extractors" "generic" "--no-playlist" "--playlist-items" "1"
    "--quiet" "--no-warnings" "--batch-file" "-"))

(defun romacs-browser-video-jobs--source-p (url)
  "Whether URL is a single HTTP(S) input without user information."
  (and (stringp url) (<= (length url) 16384)
       (not (string-match-p "[[:cntrl:][:space:]\\\\]" url))
       (string-match-p
        "\\`https?://\\(?:[a-zA-Z0-9._-]+\\|\\[[a-fA-F0-9:.]+\\]\\)\\(?::[0-9]+\\)?\\(?:[/?#]\\|\\'\\)"
        url)))

(defun romacs-browser-video-jobs--name (title)
  "Suggest a bounded file name from public TITLE, rejecting URL-like text."
  (let ((stem (and (stringp title) (<= (length title) 512)
                   (string-match-p "\\`[[:alnum:]]" title)
                   (not (string-match-p "[[:cntrl:].:/\\\\@%?=&#]\\|[[:alnum:]_-]\\{32\\}" title))
                   (replace-regexp-in-string "[^[:alnum:]_-]+" " "
                                             (substring-no-properties title 0 (min 56 (length title)))))))
    (concat (if stem (string-trim-right stem) "Video") ".mkv")))

(defun romacs-browser-video-jobs--id-p (id)
  "Whether ID is a literal format ID safe inside a selector."
  (and (stringp id) (<= (length id) 128)
       (string-match-p "\\`[a-zA-Z0-9._-]+\\'" id)))

(defun romacs-browser-video-jobs--run (url options filter done)
  "Feed URL to yt-dlp with OPTIONS and return its cancellation function.
Call FILTER on each bounded output line and DONE on exit with t or nil."
  (let* ((process-environment (list (concat "PATH=" (getenv "PATH"))))
         (proc (make-process
                :name "browser-video" :noquery t :connection-type 'pipe
                :command (append romacs-browser-video-jobs--command options)
                :coding 'utf-8-unix
                :filter (lambda (_ frames)
                          (dolist (line frames)
                            (when (stringp line) (funcall filter line))))
                :sentinel (lambda (process _event)
                            (when (memq (process-status process) '(exit signal))
                              (funcall done (and (eq (process-status process) 'exit)
                                                 (zerop (process-exit-status process))))))))
         ready)
    (unwind-protect
        (progn
          (set-process-framing proc 'lines 131072)
          (process-send-string proc (concat url "\n"))
          (process-send-eof proc)
          (setq ready t)
          (lambda () (delete-process proc)))
      (unless ready
        (set-process-sentinel proc #'ignore)
        (delete-process proc)))))

(put 'romacs-browser-video-jobs--run 'romacs-lint-cost '(process . "starts yt-dlp asynchronously"))

(defun romacs-browser-video-jobs--choices (formats)
  "Return selectable video FORMATS, best first, with distinct public labels."
  (cl-loop for row in (reverse formats)
           for id = (plist-get row :format_id)
           for height = (plist-get row :height)
           for rate = (plist-get row :tbr)
           when (and (romacs-browser-video-jobs--id-p id)
                     (not (equal (plist-get row :vcodec) "none")))
           count t into n and collect
           (list :id id :label (concat (format "%d. " n)
                                       (if (natnump height) (format "%dp" height) "Video")
                                       (when (numberp rate) (format " · %.0f kbps" rate))))))

(defun romacs-browser-video-jobs--report (callback choices)
  "Report CHOICES or a sanitized failure to CALLBACK."
  (unless choices (message "No video formats found. Check yt-dlp and media availability."))
  (funcall callback choices))

(defun romacs-browser-video-formats (url callback)
  "Probe public media URL asynchronously.
Call CALLBACK with (:id STRING :label STRING) rows or nil on failure."
  (let ((default-directory temporary-file-directory) choices)
    (condition-case nil
        (progn
          (when (or romacs-browser-private-p (not (romacs-browser-video-jobs--source-p url)))
            (user-error "Invalid video source"))
          (romacs-browser-video-jobs--run
           url '("--print" "F%(formats.:.{format_id,height,tbr,vcodec})j")
           (lambda (line)
             (when (string-prefix-p "F[" line)
               (setq choices
                     (ignore-errors
                       (romacs-browser-video-jobs--choices
                        (json-parse-string (substring line 1) :array-type 'list :object-type 'plist))))))
           (lambda (ok) (romacs-browser-video-jobs--report callback (and ok choices)))))
      (error (run-at-time 0 nil #'romacs-browser-video-jobs--report callback nil)))))

(defun romacs-browser-video-jobs--options (id)
  "Download the best video or format ID, adding audio where necessary."
  (list "--no-overwrites" "--abort-on-unavailable-fragments"
        "--progress" "--newline" "--progress-delta" "0.25"
        "--progress-template" "P%(progress.downloaded_bytes)d %(progress.total_bytes,progress.total_bytes_estimate)d"
        "--output" "video.%(ext)s" "--merge-output-format" "mkv" "--remux-video" "mkv"
        "--format" (if id (format "bv*[format_id=%s]+ba/bv*[format_id=%s]" id id)
                     "bv*+ba/b")))

(defun romacs-browser-video-jobs--progress (line)
  "Return (RECEIVED TOTAL) for a progress LINE, ignoring diagnostics."
  (when (string-match "\\`P\\([0-9]+\\) \\([0-9]+\\|NA\\)\\'" line)
    (list (string-to-number (match-string 1 line))
          (if (equal (match-string 2 line) "NA") -1
            (string-to-number (match-string 2 line))))))

(defun romacs-browser-video-jobs--publish (stage file)
  "Link the finished video from STAGE to unused FILE and return its size."
  (let* ((output (expand-file-name "video.mkv" stage))
         (attrs (file-attributes output)))
    (when (and attrs (not (file-attribute-type attrs))
               (file-regular-p output) (> (file-attribute-size attrs) 0))
      (add-name-to-file output file)
      (file-attribute-size attrs))))

(defun romacs-browser-video-jobs--download (page id file url options)
  "Start ID on PAGE in a staging directory beside FILE for URL and OPTIONS."
  (let* ((dir (file-name-directory file))
         (stage (make-temp-file (expand-file-name ".romacs-video-" dir) t))
         (default-directory (file-name-as-directory stage))
         (received 0) (total -1) canceled cancel)
    (cl-labels
        ((update (status)
           (romacs-browser-downloads-update
            page (list :download id :path file :url "" :status status
                       :received received :total total :speed 0)))
         (progress (line)
           (when-let* ((bytes (romacs-browser-video-jobs--progress line)))
             (setq received (car bytes) total (cadr bytes))
             (update 'progress)))
         (finish (ok)
           (let ((size (and ok (not canceled)
                            (ignore-errors (romacs-browser-video-jobs--publish stage file)))))
             (when size (setq received size total size))
             (update (cond (canceled 'canceled) (size 'complete) (t 'interrupted)))
             (ignore-errors (delete-directory stage t)))))
      (unwind-protect
          (setq cancel (romacs-browser-video-jobs--run url options #'progress #'finish))
        (unless cancel (ignore-errors (delete-directory stage t))))
      (romacs-browser-downloads--note
       id :cancel (lambda () (setq canceled t) (funcall cancel)))
      (update 'progress))))

(defun romacs-browser-video-start (page url title &optional format-id)
  "Download public media URL from PAGE and return its Downloads ID.
Use FORMAT-ID with audio when supplied, otherwise the best quality.
Use a safe name suggested by TITLE or a neutral fallback.
Signal a user error if the job cannot start."
  (when (romacs-browser--private-page-p page)
    (user-error "Video downloads are unavailable on private pages"))
  (unless (and (romacs-browser-video-jobs--source-p url)
               (or (null format-id) (romacs-browser-video-jobs--id-p format-id)))
    (user-error "Invalid video source or format"))
  (unless (and (executable-find "yt-dlp") (executable-find "ffmpeg"))
    (user-error "Video downloads require yt-dlp and ffmpeg"))
  (let ((id (cl-decf romacs-browser-downloads--external-id)) started)
    (unwind-protect
        (condition-case err
            (let ((file (romacs-browser-downloads-destination
                         (list :download id :name (romacs-browser-video-jobs--name title) :exclusive t))))
              (when (or (file-remote-p file) (not (equal (file-name-extension file) "mkv")))
                (user-error "Choose a local .mkv file"))
              (when (or (romacs-browser--private-page-p page)
                        (romacs-browser--released-page-p page))
                (user-error "Video page is no longer available"))
              (romacs-browser-video-jobs--download
               page id file url (romacs-browser-video-jobs--options format-id))
              (setq started id))
          (user-error (signal (car err) (cdr err)))
          (error (user-error "Could not start video download. Check tools and destination.")))
      (unless started (romacs-browser-downloads-release id)))))

(provide 'romacs-browser-video-jobs)
;;; romacs-browser-video-jobs.el ends here
