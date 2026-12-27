;;; romacs-video-tests.el --- FilmCraft narration assembly  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'romacs-video)

(ert-deftest romacs-video-narrated-cut ()
  ;; FilmCraft exits zero even when an import fails.  Never let a
  ;; missing picture move the narration into the picture list.
  (should-error (romacs-video--assembly '(:items [8 11] :errors ["missing"]) 2 t))
  ;; A subtitle imports as a document, while ingest can fail after
  ;; returning every media ID.  Each check must stand on its own.
  (should-error (romacs-video--assembly '(:items [8] :errors []) 2 nil))
  (should-error (romacs-video--assembly '(:items [8 11 15] :errors ["ingest failed"]) 2 t))
  (let* ((reply '(:items [8 11 15] :errors []))
         (script (romacs-video--script (romacs-video--assembly reply 2 t)))
         (steps (mapcar (lambda (line) (json-parse-string line :object-type 'plist))
                        (split-string script "\n" t)))
         (picture (plist-get (nth 1 steps) :params))
         (sound (plist-get (nth 2 steps) :params)))
    (should (equal (plist-get picture :items) [8 11]))
    (should (eq (plist-get picture :matchSequence) t))
    (should (eq (plist-get picture :audio) :false))
    (should (equal (plist-get sound :track) "A1"))
    (should (= (plist-get sound :item) 15))
    (should (= (plist-get sound :seconds) 0))))

(ert-deftest romacs-video-partial-import-in-edit ()
  (let ((data (concat "{\"id\":\"timeline.razor\",\"line\":1,\"ok\":true,\"result\":{}}\n"
                      "{\"id\":\"file.import\",\"line\":2,\"ok\":true,"
                      "\"result\":{\"items\":[15],\"errors\":[\"missing.mp4\"]}}\n")))
    (romacs-video--check-steps (car (split-string data "\n")))
    (should-error (romacs-video--check-steps data))))

(provide 'romacs-video-tests)
;;; romacs-video-tests.el ends here
