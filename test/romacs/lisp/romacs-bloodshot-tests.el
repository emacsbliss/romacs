;;; romacs-bloodshot-tests.el --- Video job lifetimes  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'ert-x)
(require 'romacs-bloodshot)

(defun romacs-bloodshot-tests--wait (job)
  (with-timeout (10 (error "Video job timed out"))
    (while (eq (plist-get job :status) 'running)
      (accept-process-output nil 0.05))))

(ert-deftest romacs-bloodshot-publishes-once-despite-callback-error ()
  (ert-with-temp-directory dir
    (let* ((output (expand-file-name "movie.mp4" dir))
           (calls nil)
           (job (romacs-bloodshot--job output (executable-find "sh")
                                        (lambda (j) (push j calls) (error "Review closed"))))
           (file (romacs-bloodshot--stage job))
           (stage (file-name-directory file)))
      (should (equal (file-name-as-directory dir)
                     (file-name-directory (directory-file-name stage))))
      (should-not (file-exists-p file))
      (should (equal (file-name-extension file) "mp4"))
      (should (eq job (romacs-video--run
                       job (list "-c" "echo movie > \"$1\"; : > \"$2/.motion-work\"" "sh" file stage)
                       (lambda (_) (romacs-video--publish job file)))))
      (romacs-bloodshot-tests--wait job)
      (should (eq (plist-get job :status) 'done))
      (should (equal (plist-get job :result) output))
      (should (file-regular-p output))
      (should-not (file-exists-p stage))
      (should (and (length= calls 1) (eq (car calls) job))))))

(ert-deftest romacs-bloodshot-project-preserves-late-destination ()
  (ert-with-temp-directory dir
    (let* ((output (romacs-video--output (expand-file-name "cut.json" dir) ".json"))
           (job (romacs-bloodshot--job output (executable-find "sh") nil))
           (file (romacs-bloodshot--stage job)))
      (should (equal (file-name-directory file) (file-name-directory output)))
      (should-not (file-exists-p file))
      (romacs-video--run
       job (list "-c" "echo ours > \"$1\"; echo theirs > \"$2\"" "sh" file output)
       (lambda (_) (romacs-video--publish job file)))
      (romacs-bloodshot-tests--wait job)
      (should (eq (plist-get job :status) 'failed))
      (should-not (file-exists-p file))
      (should (equal (with-temp-buffer (insert-file-contents output) (buffer-string))
                     "theirs\n")))))

(ert-deftest romacs-bloodshot-cancel-discards-late-render ()
  (ert-with-temp-directory dir
    (let* ((output (expand-file-name "frame.png" dir))
           (called nil)
           (job (romacs-bloodshot--job output (executable-find "cat")
                                        (lambda (_) (setq called t))))
           (file (romacs-bloodshot--stage job)))
      (romacs-video--run job nil (lambda (_) (romacs-video--publish job file)))
      (let ((proc (plist-get job :process)))
        (should (process-live-p proc))
        (romacs-video-cancel job)
        (should-not (process-live-p proc)))
      (romacs-video--publish job (make-temp-file (expand-file-name "late" dir) nil nil "png"))
      (should (eq (plist-get job :status) 'cancelled))
      (should-not called)
      (should-not (file-exists-p (file-name-directory file)))
      (should-not (file-exists-p output)))))

(ert-deftest romacs-bloodshot-failed-start-cleans-render ()
  (ert-with-temp-directory dir
    (let* ((calls nil)
           (job (romacs-bloodshot--job (expand-file-name "frame.png" dir)
                                        (expand-file-name "missing" dir)
                                        (lambda (j) (push (plist-get j :status) calls))))
           (file (romacs-bloodshot--stage job)))
      (romacs-video--run job nil #'ignore)
      (should-not (file-exists-p (file-name-directory file)))
      (should (plist-get job :error))
      (should (equal calls '(failed))))))

(ert-deftest romacs-bloodshot-stdout-failure-with-either-exit-status ()
  (dolist (code '(0 1))
    (let* ((calls nil)
           (job (romacs-bloodshot--job nil (executable-find "sh")
                                        (lambda (j) (push (plist-get j :status) calls)))))
      (romacs-video--run
       job (list "-c" (format "echo '{\"ok\":false,\"message\":\"bad clip\"}'; exit %d" code))
       (lambda (data) (romacs-video--finish job (romacs-bloodshot--json data))))
      (romacs-bloodshot-tests--wait job)
      (should (string-match-p "bad clip" (plist-get job :error)))
      (should (equal calls '(failed))))))

(provide 'romacs-bloodshot-tests)
;;; romacs-bloodshot-tests.el ends here
