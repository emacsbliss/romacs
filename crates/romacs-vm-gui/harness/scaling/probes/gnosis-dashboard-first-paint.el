;;; gnosis-dashboard-first-paint.el --- scaling probe  -*- lexical-binding: t -*-

;; Opening the full collection reads only the first page, without collecting
;; the IDs of all N themata.  As in `gnosis-drift', the setup database keeps
;; its journal in memory and never syncs.
(scaling-probe gnosis-dashboard-first-paint :n 500 :k 10 :slope 5000
  :setup (progn
           (require 'gnosis-dashboard)
           (setq gnosis-dir (file-name-as-directory (make-temp-file "scaling-gnosis-" t))
                 gnosis-db nil)
           (let ((db (gnosis--ensure-db)))
             (sqlite-execute db "PRAGMA journal_mode = MEMORY")
             (sqlite-execute db "PRAGMA synchronous = OFF")
             (dotimes (i n)
               (let ((id (1+ i)))
                 (gnosis-sqlite-execute
                  db "INSERT INTO themata (id, type, keimenon, hypothesis, answer, source_guid)
                      VALUES (?, 'basic', ?, ?, ?, NULL)"
                  (list id (format "Question %d about [[id:n%d][a node]]" id id) '("") '("An answer")))
                 (gnosis-sqlite-execute db "INSERT INTO thema_tag VALUES (?, 'probe')" (list id))
                 (gnosis-sqlite-execute db "INSERT INTO scheduler_baseline VALUES (?, 20260801, 0, 0)"
                                        (list id))
                 (gnosis-sqlite-execute
                  db "INSERT INTO scheduler_state VALUES (?, 1, NULL, NULL, NULL, NULL, 20260801, 0, 0, 0)"
                  (list id)))))
           ;; Warm the view's code so the body counts only its work.
           (gnosis-dashboard-view-all-themata)
           gnosis-dir)
  :body (gnosis-dashboard-view-all-themata)
  :cleanup (progn (when-let* ((buffer (get-buffer gnosis-dashboard-buffer-name)))
                    (kill-buffer buffer))
                  (gnosis-sqlite-close gnosis-db)
                  (setq gnosis-db nil)
                  (delete-directory it t)))
