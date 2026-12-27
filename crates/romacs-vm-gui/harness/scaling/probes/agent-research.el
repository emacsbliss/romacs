;;; agent-research.el --- A literal miss across a project journal  -*- lexical-binding: t; -*-

;; Every record must be inspected.  In particular, looking for corrections
;; must not rescan all N records once for each result.
(scaling-probe agent-research :n 128 :k 4 :budget 1.15
  :setup (progn
           (require 'romacs-agent-research-search)
           (let ((dir (make-temp-file "research-probe-" t)))
             (dotimes (i n)
               (romacs-agent-research-run
                dir dir "probe" "codex"
                (list :op "record" :kind "finding" :text (format "Build %d" i) :evidence "first idle")))
             dir))
  :body (let ((page (romacs-agent-research-run it it "probe" "agy" '(:op "search" :query "unknown"))))
          (unless (equal (plist-get page :items) []) (error "Unexpected match")))
  :cleanup (delete-directory it t))
