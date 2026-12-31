;;; gnosis-test-review-media.el --- Local video in review -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'gnosis-review-test-support)
(require 'romacs-media-inline)

(ert-deftest gnosis-review-media-authoring ()
  (let ((file (make-temp-file "clip [a]" nil ".mp4")))
    (unwind-protect
        (dolist (mode '(org-mode gnosis-edit-mode))
          (with-temp-buffer
            (funcall mode)
            (dolist (bad (list "https://example.org/a.mp4" "/ssh:host:/a.mp4"
                               "clip.mkv" (concat file "\n.mp4")))
              (should-error (romacs-media-insert-link bad) :type 'user-error))
            (should (zerop (buffer-size)))
            (romacs-media-insert-link file "Watch")
            (goto-char (point-min))
            (should (equal (romacs-media-inline--link) (list 1 (point-max) file)))))
      (delete-file file))))

(ert-deftest gnosis-review-media-only-visible-local-links ()
  (with-temp-buffer
    (gnosis-mode)
    (insert (gnosis-org-format-string
             "[[media:https://example.org/a.mp4][Online]] [[media:/ssh:host:/b.mp4]] "))
    (let ((start (point)))
      (insert (gnosis-org-format-string "[[media:/tmp/hidden.mp4][Secret]]"))
      (put-text-property start (point) 'invisible t))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'file-regular-p)
               (lambda (path) (ert-fail (list "Unexpected media probe" path)))))
      (should-error (gnosis-review-play-media) :type 'user-error))))

(defun gnosis-test-review-media--run (front back)
  (let ((keys '(?p ?\s ?p ?y))
        (gnosis-review-basic-input 'self-grade)
        (gnosis-review-feedback-menu-style 'on-demand)
        (gnosis-review-buffer-name (generate-new-buffer-name "*Recall movie*"))
        (gnosis-review-summary-function #'ignore)
        (register-alist nil)
        played)
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'romacs-media-client-open)
               (lambda (source &rest _) (push source played)))
              ((symbol-function 'read-char-choice)
               (lambda (_ choices &rest _)
                 (should (memq (car keys) choices))
                 (when (= (length keys) 4)
                   (should-not played)
                   (should-not (string-search "Secret" (buffer-string))))
                 (pop keys)))
              ((symbol-function 'recursive-edit)
               (lambda ()
                 (should (equal played (list back front)))
                 (call-interactively (key-binding (kbd "p")))
                 (should (equal played (list back back front)))
                 (should-not (gnosis-select '* 'practice-events))
                 (let ((depth (1+ (recursion-depth))))
                   (cl-letf (((symbol-function 'recursion-depth) (lambda () depth)))
                     (call-interactively (key-binding (kbd "n")))))))
              ((symbol-function 'exit-recursive-edit) #'ignore))
      (unwind-protect
          (let ((state (gnosis-review-loop '(222) 'practice)))
            (should-not (gnosis-review-state-remaining state))
            (should (equal '(3) (gnosis-select 'rating 'practice-events nil t)))
            (with-current-buffer gnosis-review-buffer-name
              (should-not romacs-media-inline--overlay)))
        (when (get-buffer gnosis-review-buffer-name)
          (kill-buffer gnosis-review-buffer-name))))))

(ert-deftest gnosis-review-media-recall-reveal-and-advance ()
  (gnosis-test-with-db
    (let ((front (expand-file-name "front.mp4" gnosis-dir))
          (back (expand-file-name "back [a].mp4" gnosis-dir)))
      (dolist (file (list front back)) (write-region "" nil file nil 'silent))
      (gnosis-test--add-basic-thema
       (org-link-make-string (concat "media:" front) "Question") "Secret" nil
       (org-link-make-string (concat "media:" back)) 222)
      (gnosis-test-review-media--run front back))))

(provide 'gnosis-test-review-media)
;;; gnosis-test-review-media.el ends here
