;;; agent-index-view.el --- scaling probe  -*- lexical-binding: t -*-

;; The board's Settled view and a filter over N unloaded sessions on disk:
;; the index answers both with one window of rows.  A filter looks at the
;; words of each session in its group natively.  Both views must fill the
;; same window as the number of matches grows.
(scaling-probe agent-index-view :n 400 :slope 5000
  :setup (progn (scaling--agent)
                (require 'romacs-agent-index)
                (let ((root (file-name-as-directory (make-temp-file "romacs-scale-idx-" t))))
                  (clrhash romacs-agent--sessions)
                  (clrhash romacs-agent--children)
                  (clrhash romacs-agent--summaries)
                  (dotimes (i n)
                    (let* ((id (format "%08x-0000-4000-8000-%012x" i i))
                           (dir (expand-file-name id root))
                           (mtime (+ 1700000000.0 (* i 60.0)))
                           (settled (when (< i (/ n 2)) -1))
                           (title (format (if (zerop (mod i 2)) "Review %d" "Session %d") i))
                           (m (romacs-mcp--object "id" id "harness" "claude" "provider" "claude"
                                                  "cwd" (format "/work/p%d" (mod i 15))
                                                  "title" title "seenSeq" 2)))
                      (make-directory dir t)
                      (when settled (puthash "settledSeq" settled m))
                      (let ((mp (expand-file-name "manifest.json" dir))
                            (sp (expand-file-name "status.json" dir))
                            (hp (expand-file-name "host.json" dir)))
                        (romacs-agent--write-json mp m)
                        (romacs-agent--write-json
                         sp (romacs-mcp--object "harness" "claude" "hostRun" "r1"
                                                "state" "idle" "seq" 2 "doneSeq" 2 "updated" mtime))
                        (romacs-agent--write-json hp (romacs-mcp--object "ring" t "hostRun" "r1"))
                        (set-file-times mp (seconds-to-time mtime))
                        (set-file-times sp (seconds-to-time mtime)))))
                  (list root (scaling--agent-board))))
  :body (pcase-let ((`(,root ,buf) it))
          (let ((romacs-agent-board-window-limit 64)
                (romacs-agent-history--listing nil))
            (cl-letf (((symbol-function 'romacs-agent--state-root) (lambda () root)))
              (with-current-buffer buf
                ;; Half are settled.  The filter matches half of the rest.
                (dolist (view '((t . nil) (nil . ("review"))))
                  (setq romacs-agent-board--settled (car view)
                        romacs-agent-board--words (cdr view)
                        romacs-agent-board--history-stale nil
                        romacs-agent-board--listing nil)
                  (romacs-agent-board--render buf 120)
                  (let ((rows (length romacs-agent-board--rows))
                        (matches (/ n (if (car view) 2 4))))
                    (unless (and (= rows romacs-agent-board-window-limit)
                                 (= matches (+ rows romacs-agent-board--more-sessions)))
                      (error "Expected a full window from %d matches, got %d rows and %d more"
                             matches rows romacs-agent-board--more-sessions)))))))))
