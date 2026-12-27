;;; org-clock-sum-tests.el --- Clock summation across filter edits -*- lexical-binding: t; -*-

(require 'ert)
(require 'org-clock)

(ert-deftest org-clock-sum-filter-edits-an-earlier-interval ()
  "A same-length edit leaves positions valid but invalidates a batched end time."
  (with-temp-buffer
    (insert "* μέρα\n** First\n:LOGBOOK:\n"
            "CLOCK: [2026-01-05 Mon 09:00]--[2026-01-05 Mon 10:00] =>  1:00\n:END:\n"
            "** Last\nCLOCK: [2026-01-05 Mon 11:00]--[2026-01-05 Mon 11:30] =>  0:30\n")
    (org-mode)
    (let ((last (copy-marker (line-beginning-position -1))) seen)
      (org-clock-sum
       "[2026-01-05 09:15]" "[2026-01-05 11:15]"
       (lambda ()
         (push (point) seen)
         (when (= (point) last)
           (save-excursion
             (search-backward "10:00")
             (replace-match "10:30")))
         (not (bobp)))
       :minutes)
      (should (equal seen (list 1 8 (marker-position last))))
      (should (equal (mapcar (lambda (pos) (get-text-property pos :minutes)) seen)
                     '(90 75 15)))
      (should (get-text-property 1 :org-clock-force-headline-inclusion))
      (should (= org-clock-file-total-minutes 90)))))

(ert-deftest org-clock-sum-partial-last-heading-keeps-earlier-batch ()
  "A trailing star hidden from the regexp must not strand earlier clocks."
  (with-temp-buffer
    (dotimes (_ 8)
      (insert "* Task\nCLOCK: [2026-01-05 Mon 09:00]--[2026-01-05 Mon 09:30] =>  0:30\n"))
    (insert "* Last\n")
    (org-mode)
    (narrow-to-region 1 (1+ (line-beginning-position 0)))
    (let ((read-element (symbol-function 'org-element-at-point)) (fallbacks 0))
      (cl-letf (((symbol-function 'org-element-at-point)
                 (lambda (&rest args)
                   (cl-incf fallbacks)
                   (apply read-element args))))
        (org-clock-sum))
      (should (= org-clock-file-total-minutes 240))
      (should (zerop fallbacks)))))

(provide 'org-clock-sum-tests)
;;; org-clock-sum-tests.el ends here
