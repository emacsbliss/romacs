;;; romacs-agent-contract-markup-tests.el --- Finished replies -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(let ((load-path (cons (file-name-directory load-file-name) load-path)))
  (require 'romacs-agent-test-state)
  (require 'romacs-agent-log-test-page)
  (require 'romacs-agent-codex-steer-tests)
  (require 'romacs-agent-log-work-tests))
(require 'romacs-markdown-links)
(require 'romacs-agent-handoff)
(require 'romacs-agent-task-read)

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
         (examples (concat "`:codex-file-citation{path=/a line=3}`\n:codex-file-citation{path=/a broken}\n"
                           "`" mark "` and `` a ` " mark " ``\n\n    " mark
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

(ert-deftest romacs-agent-markup-empty-citation ()
  (dolist (text '(":codex-file-citation{}" ":codex-file-citation{  }"))
    (should (equal (romacs-agent-reply-text 'codex text) text))))

(ert-deftest romacs-agent-markup-empty-citation-in-chat ()
  (let ((text ":codex-file-citation{} and :codex-file-citation{path=/a.pdf}"))
    (should (string-search ":codex-file-citation{} and a.pdf" (romacs-agent-markup-tests--visible text)))))

(ert-deftest romacs-agent-markup-optional-page ()
  (let ((text (concat ":codex-file-citation{path=\"/a.pdf\" purpose=\"output\"} and "
                      ":codex-file-citation{path=\"/a/b/\"}.")))
    (should (string-search "a.pdf and b." (romacs-agent-markup-tests--visible text)))))

(ert-deftest romacs-agent-markup-workbook-locators ()
  (let ((text (concat ":codex-file-citation{path=\"/a.xlsx\" artifact_kind=\"workbook\" sheet=\"Revenue Model\" range=\"C27\"}"
                      " and :codex-file-citation{path=\"/b.xlsx\" sheet=\"Costs\" object_id=\"Chart 2\"}.")))
    (should (string-search "a.xlsx, Revenue Model C27 and b.xlsx, Costs, Chart 2."
                           (romacs-agent-markup-tests--visible text)))))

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

(defun romacs-agent-markup-tests--write-log (file harness &optional reply)
  "Write two copies of REPLY from HARNESS to FILE, one per page."
  (with-temp-file file
    (dolist (id '("old" "new"))
      (let* ((codex (eq harness 'codex))
             (block (romacs-mcp--object "type" (if codex "output_text" "text")
                                       "text" (concat id " " (or reply romacs-agent-markup-tests--raw))))
             (message (romacs-mcp--object "role" "assistant" "id" id "content" (vector block))))
        (when codex (puthash "type" "message" message))
        (insert (json-serialize
                 (if codex (romacs-mcp--object "type" "response_item" "payload" message)
                   (romacs-mcp--object "type" "assistant" "uuid" id "message" message))) "\n")))))

(defconst romacs-agent-markup-tests--citations
  (concat ":codex-file-citation{path=https://nbn-resolving.org/urn:nbn:de:101:1-201} beside "
          ":codex-file-citation{line=3 path=/a.el line=6} and "
          ":codex-file-citation{path=\"https://example.org/deck?q=2#here\" mode=live page_id=abc}"))

(defun romacs-agent-markup-tests--check-citations ()
  (should (string-search (concat "urn:nbn:de:101:1-201 (nbn-resolving.org) beside "
                                 "a.el line=3 line=6 and deck (example.org) page_id=abc")
                         (romacs-agent-log-work-tests--page)))
  (goto-char (point-min))
  (search-forward "deck")
  (let (opened)
    (cl-letf (((symbol-function 'browse-url) (lambda (url &rest _) (setq opened url))))
      (should (romacs-agent-log-links-open-at (1- (point)))))
    (should (equal opened "https://example.org/deck?q=2#here"))))

(ert-deftest romacs-agent-markup-live-citations ()
  (romacs-agent-codex-steer-tests--chat
    (ignore #'steer)
    (notify "item/agentMessage/delta" "itemId" "m" "delta" romacs-agent-markup-tests--citations)
    (notify "item/completed" "item" (romacs-mcp--object "type" "agentMessage" "id" "m" "text" romacs-agent-markup-tests--citations))
    (notify "turn/completed" "turn" (romacs-mcp--object "id" "t" "status" "completed"))
    (romacs-agent-markup-tests--check-citations)))

(defun romacs-agent-markup-tests--read-citations (handoff)
  (let ((file (make-temp-file "citations" nil ".jsonl")))
    (unwind-protect
        (romacs-agent-log-tests--chat
          (setf (romacs-agent-harness session) 'codex)
          (romacs-agent-markup-tests--write-log file 'codex romacs-agent-markup-tests--citations)
          (setf (romacs-agent-imported session) (list :harness 'codex :path file :size (file-attribute-size (file-attributes file))))
          (if handoff
              (let ((text (plist-get (car (romacs-agent-handoff-items (romacs-agent-handoff-thread session nil))) :text)))
                (should (string-search (concat "[urn:nbn:de:101:1-201 (nbn-resolving.org)]"
                                               "(https://nbn-resolving.org/urn:nbn:de:101:1-201)")
                                       text))
                (should (string-search "[a.el](/a.el) line=3 line=6" text))
                (should (string-search "[deck (example.org)](https://example.org/deck?q=2#here)" text))
                (should-not (string-search "mode=live" text))
                (should (string-search "page_id=abc" text)))
            (romacs-agent-log-draw-imported session (romacs-agent-imported session))
            (romacs-agent-markup-tests--check-citations)))
      (delete-file file))))

(ert-deftest romacs-agent-markup-reopened-citations ()
  (romacs-agent-markup-tests--read-citations nil))

(ert-deftest romacs-agent-markup-handoff-citations ()
  (romacs-agent-markup-tests--read-citations t))

(ert-deftest romacs-agent-markup-citation-keeps-unused-fields ()
  (pcase-dolist (`(,attrs ,shown)
                 '(("path=/a.xlsx range=A2 range=B1 page_number=0 path=/other" "a.xlsx, A2 range=B1 page_number=0 path=/other")
                   ("path=/a.docx paragraph=12" "a.docx paragraph=12")
                   ("sheet=Q2 page_number=1" "sheet=Q2 page_number=1")
                   ("path=http://example.org/a sheet=Q2" "path=http://example.org/a sheet=Q2")
                   ("path=ssh:box:notes.txt line=3" "path=ssh:box:notes.txt line=3")
                   ("path=/ssh:box#2222:/deck line=3" "path=/ssh:box#2222:/deck line=3")
                   ("path=https:// page_number=4" "path=https:// page_number=4")
                   ("path=\"\" line=3" "path= line=3")))
    (let ((page (romacs-agent-markup-tests--visible (concat ":codex-file-citation{" attrs "}"))))
      (should-not (string-search ":codex-file-citation" page))
      (should (string-search shown page)))))

(ert-deftest romacs-agent-markup-citation-fields-are-literal ()
  (let* ((value "`[go](https://other.example/)` **bold**")
         (raw (format ":codex-file-citation{path=/a.pdf label=\"%s\" note=\"%s\"}" value value))
         (text (romacs-agent-reply-text 'codex raw)))
    (should (string-search (concat "a.pdf, " value " note=" value) (romacs-agent-markup-tests--visible raw)))
    (should (equal (mapcar (lambda (link) (nth 3 link)) (romacs-markdown-links-in-string text)) '("/a.pdf")))))

(ert-deftest romacs-agent-markup-exact-target ()
  (dolist (path '("https://example.org?q=@team" "https://example.org/a?x=5&amp;y=6" "HTTPS://example.org/deck" "/a&copy;.pdf"))
    (let ((text (romacs-agent-reply-text 'codex (concat ":codex-file-citation{path=" path "}"))))
      (should (equal (mapcar (lambda (link) (nth 3 link)) (romacs-markdown-links-in-string text)) (list path))))))

(ert-deftest romacs-agent-markup-citation-path-is-text ()
  (pcase-dolist (`(,path ,label)
                 '(("/urn:nbn:de" "urn:nbn:de")
                   ("/foo:h:/x/" "x")
                   ("https://e.org/ssh:h:" "ssh:h: (e.org)")
                   ("https://e.org/File:Report:v2.pdf" "File:Report:v2.pdf (e.org)")
                   ("https://e.org/sudo::/x" "x (e.org)")))
    (should (equal (romacs-agent-reply-text 'codex (format ":codex-file-citation{path=%s}" path))
                   (format "[%s](%s)" label path)))))

(ert-deftest romacs-agent-markup-citation-shows-host ()
  (let ((raw (concat ":codex-file-citation{path=HTTPS://evil.example:8443/accounts.google.com page_number=2}"
                     " and :codex-file-citation{path=https://example.org/?q=deck}"
                     " or :codex-file-citation{path=https://example.net:443}.")))
    (should (string-search "accounts.google.com (evil.example:8443), p. 2 and example.org or example.net:443."
                           (romacs-agent-markup-tests--visible raw)))))

(ert-deftest romacs-agent-markup-citation-remote-host ()
  "Show the destination host and keep the full route in the link."
  (pcase-dolist (`(,path ,label)
                 '(("/ssh:host.example:/docs/deck" "deck (host.example)")
                   ("/ssh:alice@box:/docs/deck" "deck (box)")
                   ("/alice@box:/docs/deck" "deck (box)")
                   ("/ssh:jump|ssh:alice@target:/docs/deck" "deck (target)")
                   ("/ssh:outer:/ssh:inner:" "ssh:inner: (outer)")
                   ("/ssh:box:notes.txt" "notes.txt (box)")
                   ("/ssh:box:/" "box")
                   ("/ssh:box:" "box")
                   ("./ssh:box:notes.txt" "ssh:box:notes.txt")
                   ("/ssh:box:/urn:nbn:de" "urn:nbn:de (box)")))
    (let* ((raw (format ":codex-file-citation{path=%s line=3}" path))
           (text (romacs-agent-reply-text 'codex raw)))
      (should (string-search (concat label " line=3") (romacs-agent-markup-tests--visible raw)))
      (should (equal (nth 3 (car (romacs-markdown-links-in-string text))) path)))))

(defun romacs-agent-markup-tests--opened-name (target)
  "Return the name Markdown would open for TARGET, without file access."
  (let ((process-environment (cons "HOME=/home/test" process-environment))
        (file-name-handler-alist nil)
        opened)
    (cl-letf (((symbol-function 'file-exists-p) (lambda (_) t))
              ((symbol-function 'romacs-markdown--open-file)
               (lambda (path &rest _) (setq opened path))))
      (romacs-markdown-open-link target "/home/test/src/"))
    opened))

(ert-deftest romacs-agent-markup-citation-expanded-host ()
  (pcase-dolist (`(,path ,expanded ,label)
                 '(("/tmp/ssh:evil:/d/x" "/tmp/ssh:evil:/d/x" "x")
                   ("./ssh:box:notes.txt" "/home/test/src/ssh:box:notes.txt" "ssh:box:notes.txt")
                   ("/a/../ssh:evil:/d/x" "/ssh:evil:/d/x" nil)
                   ("///ssh:evil:/d/x" "/ssh:evil:/d/x" nil)
                   ("/./ssh:evil:/d/x" "/ssh:evil:/d/x" nil)
                   ("../../../ssh:evil:/d/x" "/ssh:evil:/d/x" nil)
                   ("~/../../ssh:evil:/d/x" "/ssh:evil:/d/x" nil)
                   ("/a/../evil:/d/x" "/evil:/d/x" nil)))
    (let* ((raw (format ":codex-file-citation{path=%s line=3}" path))
           (text (romacs-agent-reply-text 'codex raw))
           (target (nth 3 (car (romacs-markdown-links-in-string text)))))
      (should (equal (romacs-agent-markup-tests--opened-name path) expanded))
      (should (equal (and target (romacs-agent-markup-tests--opened-name target))
                     (and label expanded)))
      (should (string-search (concat (or label (concat "path=" path)) " line=3")
                             (romacs-agent-markup-tests--visible raw))))))

(ert-deftest romacs-agent-markup-citation-host-without-local-name ()
  (let ((file-name-handler-alist
         (list (cons "\\`/virtual:" (lambda (op _file part &rest _)
                                     (and (eq op 'file-remote-p) (eq part 'host) "box"))))))
    (should (equal (romacs-agent-reply-text 'codex ":codex-file-citation{path=/virtual:box:}")
                   "[box](/virtual:box:)"))))

(ert-deftest romacs-agent-markup-citation-authority ()
  (dolist (authority '("example.org@evil.example" "user:secret@example.org" "@example.org"))
    (let* ((fields (concat "path=https://" authority "/deck mode=live purpose=source artifact_kind=presentation"))
           (raw (concat ":codex-file-citation{" fields "}")))
      (should-not (romacs-markdown-links-in-string (romacs-agent-reply-text 'codex raw)))
      (should (string-search fields (romacs-agent-markup-tests--visible raw))))))

(ert-deftest romacs-agent-markup-citation-existing-fragment ()
  (let* ((path "https://example.org/@team/deck#slide")
         (raw (concat ":codex-file-citation{path=" path " page_number=3}")))
    (should (string-search "deck (example.org), p. 3" (romacs-agent-markup-tests--visible raw)))
    (should (equal (nth 3 (car (romacs-markdown-links-in-string (romacs-agent-reply-text 'codex raw)))) path))))

(defconst romacs-agent-markup-tests--multiline
  ":codex-file-citation{path=/a.pdf label=\"Πρώτη\nσελίδα 📄\" note=\"Καλή\nμέρα 🌞\"}")

(ert-deftest romacs-agent-markup-multiline-citation ()
  (let ((shown (romacs-agent-markup-tests--visible romacs-agent-markup-tests--multiline)))
    (should (string-search "Πρώτη\\nσελίδα 📄" shown))
    (should (string-search "note=Καλή\\nμέρα 🌞" shown))))

(ert-deftest romacs-agent-markup-multiline-citation-json ()
  (let ((events (list (list :type 'done :harness 'codex :text romacs-agent-markup-tests--multiline))))
    (dolist (items (list (romacs-agent-handoff-items events) (romacs-agent-task-read-items events "messages")))
      (let ((text (plist-get (car items) :text)))
        (should (equal (json-parse-string (json-serialize text)) text))
        (should (string-search "note=Καλή\\nμέρα 🌞" text))))))

(ert-deftest romacs-agent-markup-quoted-citation-values ()
  (let* ((raw ":codex-file-citation{path=/a.pdf note=\"::browser-complete{title=note}\" other=\"one\n\n[go](https://other.example/)\"}")
         (text (romacs-agent-reply-text 'codex raw)))
    (should (equal (mapcar (lambda (link) (nth 3 link)) (romacs-markdown-links-in-string text)) '("/a.pdf")))
    (should (string-search "other=one\\n\\n[go]" (romacs-agent-markup-tests--visible raw)))
    (should (equal (romacs-agent-reply-text 'codex text) text))))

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
