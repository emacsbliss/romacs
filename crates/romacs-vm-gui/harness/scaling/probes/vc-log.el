;;; vc-log.el --- First page, page down and jump to end of a log  -*- lexical-binding: t -*-

(require 'scaling-probes (expand-file-name "../probes.el" (file-name-directory load-file-name)))

;; Sixteen interleaved histories, the median number of lanes in Romacs.
;; Route each batch once on arrival. The counted work starts from cold
;; pages and must not replay even the unvisited middle on a jump.
(defun scaling--vc-log-feed (n)
  (require 'vc-log-graph)
  (require 'vc-git-log)
  (let ((feed (vc-log-graph--feed-make :parse #'vc-git-log-graph-parse :width (lambda () 85)))
        (fields "abc123456\0\0A Developer\0001796492849\0fix: Follow the selected commit")
        entries)
    (dotimes (i n)
      (push (cons (number-to-string i)
                  (cons (when (< (+ i 16) n) (list (number-to-string (+ i 16)))) fields))
            entries)
      (when (= (% i 64) 63)
        (vc-log-graph--feed-add feed (nreverse entries))
        (setq entries nil)))
    (vc-log-graph--feed-add feed (nreverse entries))
    (vc-log-graph--feed-end feed nil)
    feed))

(scaling-probe vc-log :n 25000 :k 4 :budget 0.25
  :setup (let ((feed (scaling--vc-log-feed n)))
           (switch-to-buffer (generate-new-buffer " *scaling-log*"))
           (vc-log-graph-mode)
           (setq vc-log-graph--feed feed)
           (current-buffer))
  :body (with-current-buffer it
          (romacs-list-rows-show (vc-log-graph-source vc-log-graph--feed))
          (romacs-list-rows--grow-once 'more)
          (vc-log-graph-last)
          (unless (equal (vc-log-graph--commit-at-point) (number-to-string (1- n)))
            (error "Log did not reach its last row"))))
