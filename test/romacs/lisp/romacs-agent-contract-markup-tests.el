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

(defun romacs-agent-markup-tests--visible (text)
  "Show TEXT from a saved Codex response and return what the reader sees."
  (romacs-agent-log-tests--with
    (setf (romacs-agent-harness session) 'codex)
    (draw :type 'input :text "Look")
    (romacs-agent-log-work-tests--codex 300 "final_answer" text)
    (draw :type 'done)
    (romacs-agent-log-work-tests--page)))

(ert-deftest romacs-agent-markup-optional-page ()
  (let ((text (concat ":codex-file-citation{path=\"/a.pdf\" purpose=\"output\"} and "
                      ":codex-file-citation{path=\"/a/b/\"}.")))
    (should (string-search "a.pdf and b." (romacs-agent-markup-tests--visible text)))))

(ert-deftest romacs-agent-markup-workbook-locators ()
  (let ((text (concat ":codex-file-citation{path=\"/a.xlsx\" artifact_kind=\"workbook\" sheet=\"Revenue Model\" range=\"C27\"}"
                      " and :codex-file-citation{path=\"/b.xlsx\" sheet=\"Costs\" object_id=\"Chart 2\"}.")))
    (should (string-search "a.xlsx, Revenue Model C27 and b.xlsx, Costs, Chart 2."
                           (romacs-agent-markup-tests--visible text)))))

(ert-deftest romacs-agent-markup-unshown-locator-stays ()
  (dolist (text '(":codex-file-citation{path=\"/a.xlsx\" range=\"A2\" range=\"B1\"}"
                  ":codex-file-citation{path=\"/a.docx\" paragraph=\"12\"}"))
    (should (string-search text (romacs-agent-markup-tests--visible text)))))

(ert-deftest romacs-agent-markup-bracketed-file ()
  (romacs-agent-log-tests--with
    (setf (romacs-agent-harness session) 'codex)
    (draw :type 'input :text "Look")
    (romacs-agent-log-work-tests--codex
     300 "final_answer" "::code-comment{title=\"Check\" body=\"Why.\" file=\"/a/[slug]/[page].tsx\" start=10}")
    (should (string-search "Check [page].tsx:10\n\nWhy." (romacs-agent-log-work-tests--page)))
    (goto-char (point-min))
    (search-forward "page")
    (should (equal (nth 3 (romacs-markdown-link-at (point))) "/a/[slug]/[page].tsx#L10"))))

(ert-deftest romacs-agent-markup-unlinkable-comment ()
  (let ((text "::code-comment{title=\"Check\" body=\"Why.\" file=\"/a/#one.py\" start=10}"))
    (should (string-search "Check /a/#one.py:10\n\nWhy." (romacs-agent-markup-tests--visible text)))))

(ert-deftest romacs-agent-markup-literal-file-name ()
  (let ((text "::code-comment{title=\"Check\" body=\"Why.\" file=\"/a/__init__.py\" start=10}"))
    (should (string-search "Check __init__.py:10" (romacs-agent-markup-tests--visible text)))))

(ert-deftest romacs-agent-markup-list-comment ()
  (let ((text "1. ::code-comment{title=\"Check\" body=\"Why.\nMore.\" file=\"/a.py\" start=2}\n2. Next"))
    (should (string-search "\n\n   Why.\n   More.\n2. Next" (romacs-agent-markup-tests--visible text)))))

(defun romacs-agent-markup-tests--write-log (file harness)
  "Write two replies from HARNESS to FILE, one per page."
  (with-temp-file file
    (dolist (id '("old" "new"))
      (let* ((codex (eq harness 'codex))
             (block (romacs-mcp--object "type" (if codex "output_text" "text")
                                       "text" (concat id " " romacs-agent-markup-tests--raw)))
             (message (romacs-mcp--object "role" "assistant" "id" id "content" (vector block))))
        (when codex (puthash "type" "message" message))
        (insert (json-serialize
                 (if codex (romacs-mcp--object "type" "response_item" "payload" message)
                   (romacs-mcp--object "type" "assistant" "uuid" id "message" message))) "\n")))))

(defun romacs-agent-markup-tests--switched (from now expected)
  "Draw pages FROM a different harness than NOW and check EXPECTED."
  (let ((file (make-temp-file "markup" nil ".jsonl"))
        (romacs-agent-history-page '(1 500 1)))
    (unwind-protect
        (progn
          (romacs-agent-markup-tests--write-log file from)
          (dolist (entry '(segment imported opened))
            (romacs-agent-log-tests--with
              (setf (romacs-agent-harness session) now)
              (let ((run (list :kind 'paged :harness from :paths (list file))))
                (pcase entry
                  ('segment
                   (setq romacs-agent-log--from 'transcript romacs-agent-log--earlier-segments (list run))
                   (romacs-agent-log--pop-earlier-segment session))
                  ('imported
                   (romacs-agent-log-draw-imported
                    session (list :harness from :path file :size (file-attribute-size (file-attributes file)))))
                  ('opened (romacs-agent-log--draw-opened-logs session from (romacs-agent-history-open-run run)))))
              (should (string-search (concat "new " expected) (romacs-agent-log-test-page)))
              (should romacs-agent-log--transcript)
              (romacs-agent-log--transcript-earlier session)
              (should (string-search (concat "old " expected) (romacs-agent-log-test-page)))
              (should (eq (romacs-agent-harness session) now))
              (draw :type 'input :text "Continue")
              (draw :type 'delta :text (concat "live " romacs-agent-markup-tests--raw))
              (draw :type 'message-end)
              (should (string-search (concat "live " (romacs-agent-reply-text now romacs-agent-markup-tests--raw))
                                     (romacs-agent-log-test-page))))))
      (delete-file file))))

(ert-deftest romacs-agent-markup-old-codex-in-claude ()
  (romacs-agent-markup-tests--switched 'codex 'claude romacs-agent-markup-tests--link))

(ert-deftest romacs-agent-markup-old-claude-in-codex ()
  (romacs-agent-markup-tests--switched 'claude 'codex romacs-agent-markup-tests--raw))

(provide 'romacs-agent-contract-markup-tests)
;;; romacs-agent-contract-markup-tests.el ends here
