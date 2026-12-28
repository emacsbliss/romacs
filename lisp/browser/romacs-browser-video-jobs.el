;;; romacs-browser-video-jobs.el --- Browser media transfers  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The source travels on stdin, outside process arguments and history.
;; Only a plain, bounded title may contribute to a suggested name.
;; Remux into one known container in a private directory on the destination
;; filesystem so publishing the finished file can be a single exclusive rename.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'romacs-browser-downloads)

(defconst romacs-browser-video-jobs--command
  '("yt-dlp" "--ignore-config" "--no-plugin-dirs" "--no-cache-dir"
    "--no-playlist" "--playlist-items" "1" "--quiet" "--no-warnings" "--batch-file" "-"))

(defun romacs-browser-video-jobs--route (route)
  "Select fixed yt-dlp arguments for a captured request, page or site ROUTE."
  (append (pcase route
            ('nil '("--use-extractors" "generic"))
            ('page nil)
            ('site '("--use-extractors" "default,-generic"))
            (_ (user-error "Invalid video extraction route")))
          (list "--match-filters" (if (eq route 'site) "!is_live & !playlist_index" "!is_live"))
          (when (and route (executable-find "node"))
            '("--js-runtimes" "node" "--no-remote-components"))))

(defun romacs-browser-video-jobs--source-p (url)
  "Whether URL is a single HTTP(S) input without user information."
  (and (stringp url) (<= (length url) 16384)
       (not (string-match-p "[[:cntrl:][:space:]\\\\]" url))
       (string-match-p
        "\\`https?://\\(?:[a-zA-Z0-9._-]+\\|\\[[a-fA-F0-9:.]+\\]\\)\\(?::[0-9]+\\)?\\(?:[/?#]\\|\\'\\)"
        url)))

(defun romacs-browser-video-jobs--name (title)
  "Suggest a bounded file name from public TITLE, rejecting URL-like text."
  (let ((stem
         (when (and (stringp title) (<= (length title) 512)
                    ;; Check the whole title before removing punctuation or truncating.
                    (not (string-match-p
                          "[[:cntrl:]/\\\\@=]\\|[.:?%#][^[:space:]]\\|[[:alnum:]_-]\\{32\\}"
                          title)))
           (string-trim (replace-regexp-in-string "[^[:alnum:]_$&'’()!,-]+" " "
                                                  (substring-no-properties title))))))
    (if (and stem (string-match-p "\\`[[:alnum:]($]" stem)
             (string-match-p "[[:alnum:]]" stem))
        ;; Leave room for the extension and a collision suffix.
        (concat (string-trim-right (decode-coding-string (string-limit stem 224 nil 'utf-8) 'utf-8))
                ".mkv")
      "Video.mkv")))

(defun romacs-browser-video-jobs--id-p (id)
  "Whether ID is a literal format ID safe inside a selector."
  (and (stringp id) (<= (length id) 128)
       (string-match-p "\\`[a-zA-Z0-9._-]+\\'" id)))

(defun romacs-browser-video-jobs--run (url options filter done)
  "Feed URL to yt-dlp with OPTIONS and return its cancellation function.
Call FILTER on each bounded output line and DONE on exit with t or nil."
  (let* ((process-environment
          (cl-loop for name in '("PATH" "SSL_CERT_FILE" "SSL_CERT_DIR" "NIX_SSL_CERT_FILE" "TMPDIR")
                   for value = (getenv name) when value collect (concat name "=" value)))
         ready
         (proc (make-process
                :name "browser-video" :noquery t :connection-type 'pipe
                :command (append romacs-browser-video-jobs--command options)
                :coding 'utf-8-unix
                :filter (lambda (_ frames)
                          (when ready
                            (dolist (line frames)
                              (when (stringp line) (funcall filter line)))))
                :sentinel (lambda (process _event)
                            (when (and ready (memq (process-status process) '(exit signal)))
                              (funcall done (and (eq (process-status process) 'exit)
                                                 (zerop (process-exit-status process)))))))))
    (unwind-protect
        (progn
          (set-process-framing proc 'lines 131072)
          (process-send-string proc (concat url "\n"))
          (process-send-eof proc)
          (setq ready t)
          (lambda () (delete-process proc)))
      (unless ready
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

(defun romacs-browser-video-jobs--report (callback ok &optional choices)
  "Give CALLBACK the CHOICES if OK and explain a failed or skipped probe."
  (funcall callback (and ok choices))
  (cond ((not ok) (message "No video formats found. Check yt-dlp and media availability."))
        ((not choices) (message "No downloadable video formats. Live streams and automatic playlist downloads are unsupported."))))

(defun romacs-browser-video-formats (url callback &optional route)
  "Probe public media URL asynchronously.
ROUTE has the same meaning as in `romacs-browser-video-start'.
Call CALLBACK with (:id STRING :label STRING) rows or nil on failure."
  (let ((default-directory temporary-file-directory) choices)
    (condition-case nil
        (progn
          (when (or romacs-browser-private-p (not (romacs-browser-video-jobs--source-p url)))
            (user-error "Invalid video source"))
          (romacs-browser-video-jobs--run
           url (append (romacs-browser-video-jobs--route route)
                       '("--print" "F%(formats.:.{format_id,height,tbr,vcodec})j"))
           (lambda (line)
             (when (string-prefix-p "F[" line)
               (setq choices
                     (ignore-errors
                       (romacs-browser-video-jobs--choices
                        (json-parse-string (substring line 1) :array-type 'list :object-type 'plist))))))
           (lambda (ok) (romacs-browser-video-jobs--report callback ok choices))))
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

(defun romacs-browser-video-jobs--publish (output file)
  "Move OUTPUT exclusively to FILE, returning its size or nil if absent.
Return `occupied' or `retained' on failure so the finished file survives."
  (condition-case nil
      (let ((attrs (file-attributes output)))
        (when (and attrs (not (file-attribute-type attrs))
                   (file-regular-p output) (> (file-attribute-size attrs) 0))
          (rename-file output file)
          (file-attribute-size attrs)))
    (file-already-exists 'occupied)
    (error 'retained)))

(defun romacs-browser-video-jobs--cleanup (stage)
  "Remove STAGE, reporting a failure without disclosing paths."
  (condition-case nil
      (delete-directory stage t)
    (error (message "Could not remove temporary video files"))))

(defun romacs-browser-video-jobs--finish (stage file status update)
  "Publish a finished transfer from STAGE to FILE and report STATUS via UPDATE."
  (let* ((output (expand-file-name "video.mkv" stage))
         (result (and (eq status 'complete) (romacs-browser-video-jobs--publish output file)))
         (kept (memq result '(occupied retained))))
    (unwind-protect
        (cond ((integerp result) (funcall update 'complete file result))
              (kept
               (funcall update 'interrupted output)
               (message (substitute-command-keys
                         "%s. Video kept in %s/video.mkv. Use \\[romacs-browser-download-dired].")
                        (if (eq result 'occupied) "Destination already exists" "Could not move video")
                        (file-name-nondirectory stage)))
              ((eq status 'complete)
               (funcall update 'interrupted)
               (message "No video saved. Live streams and automatic playlist downloads are unsupported."))
              (t (funcall update status)))
      (unless kept (romacs-browser-video-jobs--cleanup stage)))))

(defun romacs-browser-video-jobs--download (page id file url options)
  "Start ID on PAGE in a staging directory beside FILE for URL and OPTIONS."
  (let* ((dir (file-name-directory file))
         (stage (make-temp-file (expand-file-name ".romacs-video-" dir) t))
         (default-directory (file-name-as-directory stage))
         (received 0) (total -1) canceled cancel)
    (cl-labels
        ((update (status &optional path size)
           (romacs-browser-downloads-update
            page (list :download id :path (or path file) :url "" :status status
                       :received (or size received) :total (or size total) :speed 0)))
         (progress (line)
           (when-let* ((bytes (romacs-browser-video-jobs--progress line)))
             (setq received (car bytes) total (cadr bytes))
             (update 'progress)))
         (finish (ok)
           (romacs-browser-video-jobs--finish
            stage file (cond (canceled 'canceled) (ok 'complete) (t 'interrupted)) #'update)))
      (unwind-protect
          (setq cancel (romacs-browser-video-jobs--run url options #'progress #'finish))
        (unless cancel (romacs-browser-video-jobs--cleanup stage)))
      (romacs-browser-downloads--note
       id :cancel (lambda () (setq canceled t) (funcall cancel)))
      (update 'progress))))

(defun romacs-browser-video-jobs--page-url (page owner)
  "Return PAGE's address while it is live, public and still shown by OWNER."
  (unless (and owner (eq (romacs-browser-page-buffer page) owner)
               (eq (buffer-local-value 'romacs-browser-page owner) page))
    (user-error "Video page is no longer available"))
  (when (buffer-local-value 'romacs-browser-private-p owner)
    (user-error "Video downloads are unavailable on private pages"))
  (let ((state (ignore-errors (romacs-browser-page-state page))))
    (when (or (not (stringp (plist-get state :url))) (plist-get state :dead))
      (user-error "Video page is no longer available"))
    (plist-get state :url)))

(defun romacs-browser-video-jobs--snapshot (page owner url)
  "Return the current source snapshot for PAGE at URL in OWNER."
  (let ((snap (ignore-errors (romacs-browser-call page "Romacs.video.sources" nil 2))))
    (unless (and (integerp (plist-get snap :document))
                 (equal url (plist-get snap :url))
                 (equal url (romacs-browser-video-jobs--page-url page owner)))
      (user-error "Could not confirm the original video page"))
    snap))

(put 'romacs-browser-video-jobs--snapshot 'romacs-lint-cost '(wait . "checks the document around a save prompt"))

(defun romacs-browser-video-jobs--destination (page owner address id title validate)
  "Reserve ID's file for TITLE while OWNER still shows PAGE at ADDRESS.
After a prompt, require VALIDATE to accept the current snapshot when supplied."
  (let* ((document (when romacs-browser-download-prompt
                     (plist-get (romacs-browser-video-jobs--snapshot page owner address) :document)))
         (file (romacs-browser-downloads-destination
                (list :download id :name (romacs-browser-video-jobs--name title) :exclusive t)))
         (dir (file-name-directory file)))
    (when (or (file-remote-p file) (not (equal (file-name-extension file) "mkv")))
      (user-error "Choose a local .mkv file"))
    (unless (equal address (romacs-browser-video-jobs--page-url page owner))
      (user-error "Video page changed while choosing a destination"))
    (when document
      (let ((snap (romacs-browser-video-jobs--snapshot page owner address)))
        (unless (and (eql document (plist-get snap :document))
                     (or (not validate) (funcall validate snap)))
          (user-error "Video changed while choosing a destination")))
      (when (equal dir (file-name-as-directory (expand-file-name romacs-browser-download-directory)))
        (make-directory dir t)))
    file))

(defun romacs-browser-video-start (page url title &optional format-id route validate)
  "Download public media URL from PAGE and return its Downloads ID.
Use FORMAT-ID with audio when supplied, otherwise the best quality.
Use a safe name suggested by TITLE or a neutral fallback.
ROUTE is nil for a captured media request, `page' for yt-dlp's default
extractors, or `site' for dedicated extractors without playlist entries.
After a destination prompt, call VALIDATE if supplied with the fresh
source snapshot.  Reject the job if it returns nil.
Signal a user error if the job cannot start."
  (let* ((owner (romacs-browser-page-buffer page))
         (address (romacs-browser-video-jobs--page-url page owner))
         (extractors (romacs-browser-video-jobs--route route)))
    (unless (and (romacs-browser-video-jobs--source-p url)
                 (or (null format-id) (romacs-browser-video-jobs--id-p format-id)))
      (user-error "Invalid video source or format"))
    (unless (and (executable-find "yt-dlp") (executable-find "ffmpeg"))
      (user-error "Video downloads require yt-dlp and ffmpeg"))
    (let ((id (romacs-browser-downloads--next-external-id)) started)
      (unwind-protect
          (condition-case err
              (let ((file (romacs-browser-video-jobs--destination page owner address id title validate)))
                (romacs-browser-video-jobs--download
                 page id file url (append extractors (romacs-browser-video-jobs--options format-id)))
                (setq started id))
            (user-error (signal (car err) (cdr err)))
            (error (user-error "Could not start video download. Check tools and destination.")))
        (unless started (romacs-browser-downloads-release id))))))

(provide 'romacs-browser-video-jobs)
;;; romacs-browser-video-jobs.el ends here
