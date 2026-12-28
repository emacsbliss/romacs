;;; romacs-video-tests.el --- FilmCraft narration assembly  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'romacs-video)
(require 'romacs-video-cut)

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

;; A cut that drifts from its times shows a black frame between shots or
;; puts a sound against the wrong picture.
(ert-deftest romacs-video-cut-steps ()
  (let* ((shots (romacs-video-cut--shots
                 '((:file "a" :from 3 :for 2 :speed 1.5) (:file "b" :for 1))))
         (steps (romacs-video-cut--steps
                 (list :shots shots :sounds '((:file "c" :at 0.5 :gain -6) (:file "c") (:file "c") (:file "c")))
                 '(("a" . 7) ("b" . 8) ("c" . 9))))
         (placed (cl-loop for step in steps when (equal (plist-get step :id) "timeline.place")
                          collect (plist-get step :params)))
         (first (nth 0 placed)) (last (nth 1 placed)))
    (should (= (plist-get last :seconds) 2))
    ;; The first runs under the second.  Its length counts source seconds.
    (should (> (plist-get (plist-get first :duration) :seconds) 3))
    (should (> (plist-get (plist-get last :duration) :seconds) 1))
    ;; Sounds on one track would cut each other off.
    (should (equal (mapcar (lambda (p) (or (plist-get p :track) (plist-get p :audioTrack)))
                           (nthcdr 2 placed))
                   '("A1" "A2" "A3" "new")))
    ;; FilmCraft reads "new" under :track as a picture track.
    (should-not (plist-get (nth 5 placed) :track))
    ;; Speed and gain apply to the selection, the clip placed just before.
    (should (equal (mapcar (lambda (step) (plist-get step :id)) steps)
                   '("file.newSequence" "timeline.place" "clip.fitToFrame" "clip.speedDuration"
                     "timeline.place" "clip.fitToFrame" "timeline.place" "clip.audioGain"
                     "timeline.place" "timeline.place" "timeline.place")))))

(ert-deftest romacs-video-cut-from-point ()
  (with-temp-buffer
    (insert ";; (:shots ((x)))\n(:shots\n ((:file \"a\" :for 2) ; one (\n  (:file \"b\" :for 1)\n"
            "  (:file \"c\" :for 1))\n :sounds\n ((:file \"d\")\n  (:file \"e\" :at 2.5)))\n")
    (romacs-video-cut-mode)
    (let ((cut (romacs-video-cut--read)))
      (cl-flet ((start (text)
                  (goto-char (point-min))
                  (search-forward text)
                  (list (romacs-video-cut--start cut (romacs-video-cut--entry-at-point))
                        (progn (end-of-line)
                               (romacs-video-cut--start cut (romacs-video-cut--entry-at-point)))
                        (progn (beginning-of-line)
                               (romacs-video-cut--start cut (romacs-video-cut--entry-at-point))))))
        (should (equal (start "\"a") '(0 0 0)))
        (should (equal (start "\"c") '(3 3 3)))
        (should (equal (start "\"e") '(2.5 2.5 2.5)))
        (should (equal (start ":sounds") '(0 0 0)))))))

(provide 'romacs-video-tests)
;;; romacs-video-tests.el ends here
