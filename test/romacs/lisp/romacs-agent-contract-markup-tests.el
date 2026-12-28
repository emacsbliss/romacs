;;; romacs-agent-contract-markup-tests.el --- Finished replies -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(let ((load-path (cons (file-name-directory load-file-name) load-path)))
  (require 'romacs-agent-test-state)
  (require 'romacs-agent-log-test-page)
  (require 'romacs-agent-codex-steer-tests)
  (require 'romacs-agent-log-work-tests))
(require 'romacs-markdown-links)

(defconst romacs-agent-markup-tests--raw ":codex-file-citation{path=\"/a/b.pdf\" page_number=\"4\"}")
(defconst romacs-agent-markup-tests--link "[b.pdf, p. 4](/a/b.pdf#page=4)")

(defun romacs-agent-markup-tests--check-link ()
  (let ((page (romacs-agent-log-test-page)))
    (should (string-search romacs-agent-markup-tests--link page))
    (should-not (string-search ":codex-file-citation" page)))
  (goto-char (point-min))
  (search-forward "[b.pdf")
  (should (equal (nth 3 (romacs-markdown-link-at (point))) "/a/b.pdf#page=4")))

(ert-deftest romacs-agent-markup-stream-keeps-every-delta ()
  (romacs-agent-codex-steer-tests--chat
    (ignore #'steer)
    (let* ((raw (concat romacs-agent-markup-tests--raw " after"))
           (chunks nil)
           (romacs-agent-event-functions
            (cons (lambda (_ event)
                    (when (eq 'delta (plist-get event :type)) (push (plist-get event :text) chunks)))
                  romacs-agent-event-functions)))
      (mapc (lambda (c) (notify "item/agentMessage/delta" "itemId" "m" "delta" (string c))) raw)
      (should (equal raw (apply #'concat (nreverse chunks))))
      (romacs-agent-log-faces--before-redisplay nil)
      (goto-char (point-min))
      (search-forward raw)
      (backward-char 3)
      (notify "item/completed" "item" (romacs-mcp--object "type" "agentMessage" "id" "m" "text" raw))
      (should (looking-at "ter"))
      (romacs-agent-markup-tests--check-link))))

(ert-deftest romacs-agent-markup-history-keeps-coordinates ()
  (romacs-agent-log-tests--with
    (setf (romacs-agent-harness session) 'codex)
    (draw :type 'input :text "Look")
    (romacs-agent-log-work-tests--codex 300 "final_answer" romacs-agent-markup-tests--raw)
    (draw :type 'done)
    (romacs-agent-markup-tests--check-link)
    (beginning-of-line)
    (should (eq (get-text-property (point) 'romacs-agent-log-entry) 'text))
    (should-not (get-text-property (1+ (point)) 'romacs-agent-log-entry))
    (should (equal (get-text-property (1+ (point)) 'romacs-agent-log-at) '(0 . 300)))
    (should (get-text-property (point) 'read-only))))

(ert-deftest romacs-agent-markup-only-in-codex-prose ()
  (let* ((mark "::browser-complete{title=\"Read the manual\"}")
         (examples (concat "`" mark "` and `` a ` " mark " ``\n\n    " mark
                           "\n\n~~~text\n" mark "\n~~~\n\n```\n" mark "\n```\n\n"
                           "::other{title=\"abc\"}\n::browser-complete{title=\"abc\" junk}\n"
                           ":codex-file-citation{path=\"/a.pdf\"\n"))
         (comment "::code-comment{title=\"Check }\" body=\"Use \\\"}\\\" here.\" file=\"/a/x (1).el\" start=7}")
         (raw (concat examples mark "\n" comment)))
    (pcase-dolist (`(,harness ,expected)
                   `((codex ,(concat examples
                                     "Read the manual\n**Check }** [x (1).el:7](</a/x (1).el#L7>)\n\nUse \"}\" here."))
                     (claude ,raw) (agy ,raw)))
      (romacs-agent-log-tests--with
        (setf (romacs-agent-harness session) harness)
        (draw :type 'input :text "Check")
        (draw :type 'delta :text raw)
        (draw :type 'message-end)
        (should (string-search expected (romacs-agent-log-test-page)))
        (should (equal expected (romacs-agent-reply-text harness raw)))
        (should (equal expected (romacs-agent-reply-text harness expected)))))))

(ert-deftest romacs-agent-markup-folds-around-joined-reply ()
  (romacs-agent-log-work-tests--with
    (setf (romacs-agent-harness session) 'codex)
    (setq romacs-agent-log--from 'transcript)
    (draw :type 'delta :message "m" :at '(0 . 200) :text "::browser-complete{title=\"Read it\"}")
    (draw :type 'message-end :message "m")
    (draw :type 'done :duration 9)
    (romacs-agent-log--draw-above
     session nil
     (lambda ()
       (dolist (event `((:type input :text "Look")
                        (:type delta :message "l" :text "Checking.") (:type message-end :message "l")
                        (:type tool :state started :id "1" :name "Bash" :input ,(romacs-agent-log-tests--input "command" "ls"))
                        (:type delta :message "m" :at (0 . 100) :text ,romacs-agent-markup-tests--raw)))
         (romacs-agent-log-draw session event))))
    (romacs-agent-markup-tests--check-link)
    (should (equal (get-text-property (point) 'romacs-agent-log-at) '(0 . 100)))
    (search-forward "Read it")
    (should (equal (get-text-property (1- (point)) 'romacs-agent-log-at) '(0 . 200)))
    (should (romacs-agent-log-work-tests--says "Look\n\n▸ Work .*1.*9s\n\n.*b.pdf.*\nRead it"))
    (romacs-agent-log-test-unfold)
    (should (search-forward "Checking."))
    (should (search-forward romacs-agent-markup-tests--link))))

(ert-deftest romacs-agent-markup-point-in-a-title ()
  (romacs-agent-log-tests--with
    (setf (romacs-agent-harness session) 'codex)
    (draw :type 'input :text "Look")
    (draw :type 'delta :text "::browser-complete{title=\"Checked the manual\"} and finished.")
    (goto-char (point-min))
    (search-forward "Checked the ")
    (let ((here (point-marker)))
      (draw :type 'message-end)
      (should (string-search "Checked the manual and finished." (romacs-agent-log-test-page)))
      (should (= (point) here))
      (should (looking-at "manual")))))

(ert-deftest romacs-agent-markup-refaces-an-early-table ()
  (romacs-agent-log-tests--with
    (setf (romacs-agent-harness session) 'codex)
    (draw :type 'input :text "Look")
    (draw :type 'delta :text (concat "| Source |\n|---|\n| " romacs-agent-markup-tests--raw " |\n\nAfter"))
    (romacs-agent-log-faces--before-redisplay nil)
    (goto-char (point-min))
    (search-forward "Source")
    (should (get-text-property (point) 'romacs-agent-log-table))
    (draw :type 'message-end)
    (goto-char (point-min))
    (search-forward "b.pdf")
    (should (equal (cdr (get-text-property (1- (point)) 'romacs-markdown-link-target)) "/a/b.pdf#page=4"))
    (should (search-forward "After"))))

(provide 'romacs-agent-contract-markup-tests)
;;; romacs-agent-contract-markup-tests.el ends here
