;;; romacs-browser-video-jobs-tests.el --- Browser video downloads  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'romacs-browser-downloads)
(require 'romacs-browser-video-jobs)

(ert-deftest romacs-browser-video-jobs-mixed-downloads ()
  "The newest job owns the badge, and only its owner handles cancellation."
  (let ((romacs-browser-downloads nil)
        (romacs-browser-downloads--by-id (make-hash-table))
        (romacs-browser-downloads--live (make-hash-table))
        native external)
    (cl-letf (((symbol-function 'romacs-browser-download-action)
               (lambda (id action) (setq native (list id action)))))
      (romacs-browser-downloads-update 1 '(:download 42 :status progress :received 1 :total 4))
      (romacs-browser-downloads--note -1 :cancel (lambda () (setq external t)))
      (romacs-browser-downloads-update 1 '(:download -1 :status progress :received 2 :total 4))
      (romacs-browser-downloads-update 1 '(:download 42 :status progress :received 3 :total 4))
      (should (equal (romacs-browser-downloads-badge) " ↓2 50%"))
      (romacs-browser-download-cancel (car romacs-browser-downloads))
      (should external)
      (should-not native)
      (romacs-browser-downloads-update 1 '(:download -1 :status canceled))
      (should (equal (romacs-browser-downloads-badge) " ↓1 75%"))
      (romacs-browser-download-cancel (cadr romacs-browser-downloads))
      (should (equal native '(42 cancel))))))

(ert-deftest romacs-browser-video-jobs-quality ()
  "Exclude audio and selector expressions, but keep direct and video-only streams."
  (let ((rows (romacs-browser-video-jobs--choices
               '((:format_id "sound" :vcodec "none")
                 (:format_id "1/2" :height 720)
                 (:format_id "mp4")
                 (:format_id "v-1" :height 1080 :acodec "none")))))
    (should (equal (mapcar (lambda (row) (plist-get row :id)) rows) '("v-1" "mp4")))
    (should (string-search "1080" (plist-get (car rows) :label)))))

(ert-deftest romacs-browser-video-jobs-no-clobber ()
  "A file arriving during the merge wins, and the failed job releases its name."
  (let ((romacs-browser-downloads nil)
        (romacs-browser-downloads--by-id (make-hash-table))
        (romacs-browser-downloads--live (make-hash-table))
        (romacs-browser-download-directory (make-temp-file "browser-video" t))
        (romacs-browser-download-prompt nil)
        (romacs-browser--buffers (make-hash-table))
        finish stage)
    (puthash 1 (current-buffer) romacs-browser--buffers)
    (unwind-protect
        (cl-letf (((symbol-function 'executable-find) #'identity)
                  ((symbol-function 'romacs-browser-video-jobs--run)
                   (lambda (_url _options _filter done)
                     (setq stage default-directory finish done)
                     #'ignore)))
          (let* ((id (romacs-browser-video-start 1 "https://example.test/x" "../bad"))
                 (record (gethash id romacs-browser-downloads--by-id))
                 (path (plist-get record :path)))
            (should (string-empty-p (plist-get record :url)))
            (should (file-in-directory-p path romacs-browser-download-directory))
            (write-region "first" nil path nil 'silent)
            (write-region "second" nil (expand-file-name "video.mkv" stage) nil 'silent)
            (funcall finish t)
            (should (eq (plist-get record :status) 'interrupted))
            (should (equal (with-temp-buffer (insert-file-contents path) (buffer-string)) "first"))
            (should-not (gethash id romacs-browser-downloads--live))
            (should-not (file-exists-p stage))))
      (delete-directory romacs-browser-download-directory t))))

(ert-deftest romacs-browser-video-jobs-public-title ()
  "Keep recognizable episodes without copying private or path-like metadata."
  (should (equal (romacs-browser-video-jobs--name "Episode 4 | Part 2") "Episode 4 Part 2.mkv"))
  (dolist (title '("../escape" "url.test/movie" "token=value" "a\nb" "https://example.test/"
                   "-bad" "user@example.test" "https%3A%2F%2Fexample.test"))
    (should (equal (romacs-browser-video-jobs--name title) "Video.mkv")))
  (should (< (string-bytes (romacs-browser-video-jobs--name (make-string 300 ?λ))) 240)))

(provide 'romacs-browser-video-jobs-tests)
;;; romacs-browser-video-jobs-tests.el ends here
