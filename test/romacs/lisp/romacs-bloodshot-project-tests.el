;;; romacs-bloodshot-project-tests.el --- Bloodshot project contracts  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'romacs-bloodshot-project)

(ert-deftest romacs-bloodshot-project-source-canvas ()
  ;; A phone video can have landscape coded dimensions and portrait display.
  (let ((probe '(:sources [(:video t :width 1920 :height 1080 :rotation 90
                            :display_size [1080 1920] :rate "30000/1001")])))
    (should (equal (romacs-bloodshot-project--init probe '("a.mp4" "b.mp4"))
                   '("init" "a.mp4" "b.mp4" "--size" "1080x1920" "--rate" "30000/1001"))))
  (should-error (romacs-bloodshot-project--init '(:sources [(:video :false)]) '("a.wav"))
                :type 'user-error))

(ert-deftest romacs-bloodshot-project-ops-array ()
  ;; An object wrapper fails on 0.1.1.  Preserve order and explicit false.
  (let* ((ops '((:op "trim" :id "π" :start 12 :end 36 :ripple :false)
                (:op "remove" :id "clip2")))
         (input (romacs-bloodshot-project--ops ops)))
    (should (equal (json-parse-string input :object-type 'plist :false-object :false)
                   (vconcat ops)))))

(ert-deftest romacs-bloodshot-project-exact-interval ()
  (romacs-bloodshot-project--check-range '(:range [2 6] :frames 4) 2 6)
  (should-error (romacs-bloodshot-project--check-range '(:range [2 5] :frames 3) 2 6))
  (should-error (romacs-bloodshot-project--check-range '(:range [1 2] :frames 1) 2 3))
  (should-error (romacs-bloodshot-project--check-range '(:range [2 6] :frames 3) 2 6)))

(provide 'romacs-bloodshot-project-tests)
;;; romacs-bloodshot-project-tests.el ends here
