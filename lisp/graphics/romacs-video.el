;;; romacs-video.el --- Edit and review FilmCraft projects  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; FilmCraft owns the timeline.  Read a job's :status until it changes
;; from running to done (:result) or failed (:error).  Each cut gets
;; a new project file so a reviewer can return to an earlier version.

;;; Code:

(require 'romacs-media)
(declare-function dired-get-marked-files "dired")

(defcustom romacs-video-program "filmcraft-cli"
  "Name or absolute path of the FilmCraft command-line tool."
  :type 'string
  :group 'romacs-media)

(defun romacs-video--program ()
  (or (executable-find romacs-video-program)
      (user-error "Install filmcraft-cli from https://github.com/storytold/filmcraft/releases or set romacs-video-program")))

(defun romacs-video--source (file)
  (setq file (expand-file-name file))
  (unless (and (not (file-remote-p file)) (file-regular-p file) (file-readable-p file))
    (user-error "Choose a readable local file: %s" file))
  file)

(defun romacs-video--output (file suffix)
  (setq file (expand-file-name file))
  (unless (and (not (file-remote-p file)) (string-suffix-p suffix file t)
               (not (file-exists-p file)) (not (file-symlink-p file)))
    (user-error "Choose a new local %s file: %s" suffix file))
  file)

(defun romacs-video--finish (job result &optional failure)
  (unless (eq (plist-get job :status) 'cancelled)
    (setf (plist-get job :result) result
          (plist-get job :error) failure
          (plist-get job :status) (if failure 'failed 'done))
    (cond (failure (message "FilmCraft failed: %s" failure))
          ((stringp result) (message "Saved %s" result))))
  (dolist (file (plist-get job :temporary))
    (when (file-exists-p file) (delete-file file)))
  (setf (plist-get job :temporary) nil))

(defun romacs-video--completed (job proc event out err success)
  (unwind-protect
      (condition-case failure
          (let ((data (with-current-buffer out (buffer-string))))
            (if (and (eq (process-status proc) 'exit) (zerop (process-exit-status proc)))
                (funcall success data)
              (romacs-video--finish job nil (concat event (with-current-buffer err (buffer-string)) data))))
        (error (romacs-video--finish job (plist-get job :result) (error-message-string failure))))
    (kill-buffer out)
    (kill-buffer err)))

(defun romacs-video--run (job args success &optional input)
  "Run FilmCraft with ARGS and INPUT, then call SUCCESS with its output.
A JOB cancelled between two steps ends here."
  (if (eq (plist-get job :status) 'cancelled)
      (romacs-video--finish job nil)
    (romacs-video--start job args success input))
  job)

(defun romacs-video--start (job args success input)
  (let ((out (generate-new-buffer " *FilmCraft output*" t))
        (err (generate-new-buffer " *FilmCraft errors*" t))
        proc)
    (condition-case failure
        (progn
          (setq proc
                (make-process
                 :name "FilmCraft" :buffer out :stderr err :connection-type 'pipe
                 :command (cons (plist-get job :program) args) :coding 'utf-8-unix
                 :sentinel
                 (lambda (process event)
                   (when (memq (process-status process) '(exit signal))
                     (romacs-video--completed job process event out err success)))))
          (setf (plist-get job :process) proc)
          (when input
            (process-send-string proc input)
            (process-send-eof proc)))
      (error
       (when proc (set-process-sentinel proc #'ignore) (delete-process proc))
       (kill-buffer out)
       (kill-buffer err)
       (romacs-video--finish job nil (error-message-string failure))))))

(put 'romacs-video--run 'romacs-lint-cost '(process . "starts FilmCraft asynchronously"))

(defun romacs-video-cancel (job)
  "Stop JOB if it still runs, leaving its :status cancelled."
  (when (eq (plist-get job :status) 'running)
    (setf (plist-get job :status) 'cancelled)
    ;; The sentinel removes the buffers and temporary files.
    (delete-process (plist-get job :process))))

(defun romacs-video--temporary (job &optional suffix)
  ;; FilmCraft resolves media relative to the project directory.
  (let* ((output (plist-get job :output))
         (prefix (expand-file-name ".romacs-video-" (file-name-directory output)))
         (file (make-temp-file prefix nil (or suffix (file-name-extension output t)))))
    (push file (plist-get job :temporary))
    file))

(defun romacs-video--job (&optional output)
  (list :program (romacs-video--program) :status 'running :process nil
        :result nil :error nil :output output :temporary nil))

(defun romacs-video--publish (job file)
  (let ((output (plist-get job :output)))
    (unless (> (or (file-attribute-size (file-attributes file)) 0) 0)
      (error "FilmCraft did not write %s" output))
    (rename-file file output nil)
    (romacs-video--finish job output)))

(defun romacs-video--script (steps)
  (with-temp-buffer
    (dolist (step steps)
      (json-insert step :false-object :false)
      (insert "\n"))
    (buffer-string)))

(defun romacs-video--check-steps (data)
  (dolist (line (split-string data "\n" t))
    (let* ((row (json-parse-string line :object-type 'plist))
           (result (plist-get row :result))
           (errors (and (listp result) (plist-get result :errors))))
      (unless (and (eq (plist-get row :ok) t) (zerop (length errors)))
        (error "FilmCraft step %s (%s): %s" (plist-get row :line) (plist-get row :id)
               (or (plist-get row :error) (mapconcat #'identity errors ", ")))))))

(defun romacs-video--edit (job project script)
  (let ((file (romacs-video--temporary job)))
    (romacs-video--run job (list "--project" project "--save-as" file "run" "-")
                       (lambda (data)
                         (romacs-video--check-steps data)
                         (romacs-video--publish job file))
                       script)))

(defun romacs-video--narrated-cut (items count)
  (list '(:id "file.newSequence" :params (:name "Narrated cut"))
        (list :id "timeline.place"
              :params (list :items (substring items 0 count) :track "V1" :seconds 0
                            :audio :false :matchSequence t))
        (list :id "timeline.place"
              :params (list :item (aref items count) :track "A1" :seconds 0 :video :false))))

(defun romacs-video--imported (reply count)
  "The COUNT media IDs in REPLY, or an error if FilmCraft left one out."
  (let ((items (plist-get reply :items))
        (errors (plist-get reply :errors)))
    (unless (and (zerop (length errors)) (= (length items) count))
      (error "Incomplete FilmCraft import: %s" (mapconcat #'identity errors ", ")))
    items))

(defun romacs-video--assembly (reply count narrated)
  (let ((items (romacs-video--imported reply (+ count (if narrated 1 0)))))
    (if narrated (romacs-video--narrated-cut items count)
      (list (list :id "file.newSequenceFromClip" :params (list :items items))))))

;;;###autoload
(defun romacs-video-create (project clips &optional narration)
  "Assemble ordered local CLIPS in a new FilmCraft PROJECT, returning a job.
In Dired use marked files in listing order.  Otherwise choose a single clip.
With a prefix argument choose NARRATION, replacing clip audio from time zero.
The job's :status becomes done with :result the saved file, or failed
with :error."
  (interactive
   (progn
     (romacs-video--program)
     (list (read-file-name "New FilmCraft project: " nil nil nil "cut.fcproj")
           (if (derived-mode-p 'dired-mode) (dired-get-marked-files)
             (list (read-file-name "Video clip: " nil nil t)))
           (when current-prefix-arg (read-file-name "Narration: " nil nil t)))))
  (when (length= clips 0) (user-error "Choose at least one clip"))
  ;; The caller can reuse its list while FilmCraft is importing.
  (let* ((count (length clips))
         (files (mapcar #'romacs-video--source (append clips (when narration (list narration)))))
         (job (romacs-video--job (romacs-video--output project ".fcproj")))
         (source (romacs-video--temporary job)))
    (romacs-video--run
     job (append (list "--save-as" source "import") files)
     (lambda (data)
       (let* ((reply (json-parse-string data :object-type 'plist))
              (steps (romacs-video--assembly reply count narration)))
         (romacs-video--edit job source (romacs-video--script steps)))))))

;;;###autoload
(defun romacs-video-inspect (project)
  "Return a job whose :result holds PROJECT's FilmCraft timeline as a plist."
  (let ((job (romacs-video--job)))
    (romacs-video--run job (list "--project" (romacs-video--source project) "inspect" "sequence")
                       (lambda (data)
                         (romacs-video--finish job (json-parse-string data :object-type 'plist))))))

;;;###autoload
(defun romacs-video-edit (project output steps)
  "Apply trusted FilmCraft STEPS to PROJECT and save a new OUTPUT project.
Each step is a plist with :id and :params, e.g.
  ((:id \"timeline.razor\" :params (:seconds 2.5 :track \"V1\"))).
Use `filmcraft-cli commands trim' to find commands and their parameters.
Read clip IDs from the :clip fields in `romacs-video-inspect' results.
Use :false for JSON false.  Commands execute with your file permissions.
Return a job as in `romacs-video-create'."
  (let ((source (romacs-video--source project))
        (script (romacs-video--script steps)))
    (romacs-video--edit (romacs-video--job (romacs-video--output output ".fcproj"))
                        source script)))

;;;###autoload
(defun romacs-video-review (project output &optional full-size)
  "Export PROJECT to a new MP4 OUTPUT and play it in a Romacs media buffer.
Use half resolution for review, or full resolution with prefix FULL-SIZE.
A done job confirms export.  The media buffer reports playback errors.
Return a job as in `romacs-video-create'."
  (interactive
   (progn
     (romacs-video--program)
     (list (read-file-name "FilmCraft project: " nil nil t)
           (read-file-name "New MP4: " nil nil nil "preview.mp4") current-prefix-arg)))
  (let* ((source (romacs-video--source project))
         (job (romacs-video--job (romacs-video--output output ".mp4")))
         (file (romacs-video--temporary job)))
    (romacs-video--run
     job (list "--project" source "export" file
               "--range" "entire" "--scale" (if full-size "1" "0.5"))
     (lambda (_)
       (romacs-video--publish job file)
       (romacs-media-play (plist-get job :output))))))

(provide 'romacs-video)
;;; romacs-video.el ends here
