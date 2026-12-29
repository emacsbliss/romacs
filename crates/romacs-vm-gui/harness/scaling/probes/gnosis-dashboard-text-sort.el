;;; gnosis-dashboard-text-sort.el --- Initial Themata sort  -*- lexical-binding: t -*-

(require 'scaling-probes
         (expand-file-name "../probes.el" (file-name-directory load-file-name)))
;; Probe filenames like vc-git-visit.el shadow the libraries Gnosis loads
;; when this file's directory is on the load path.
(let ((load-path (remove (file-name-directory load-file-name) load-path)))
  (require 'gnosis-dashboard))

;; Fixed-width linked questions in a permutation of 1..N.  The first
;; click must order the labels, including the rows outside the first page.
(scaling-probe gnosis-dashboard-text-sort :n 5000 :k 10
  :setup (progn
           (setq gnosis-dir (file-name-as-directory (make-temp-file "scaling-sort-" t))
                 gnosis-db nil)
           (let ((db (gnosis--ensure-db)))
             (sqlite-execute
              db "WITH RECURSIVE seq(i) AS (VALUES(1) UNION ALL SELECT i+1 FROM seq WHERE i < ?)
                  INSERT INTO themata (id, type, keimenon, hypothesis, answer, source_guid)
                  SELECT i, 'basic', printf('\"Question about [[id:n%05d][Node %05d]]\"',
                                            i, (i * 7919) % ?), '()', '(\"Answer\")', NULL FROM seq"
              (list n n))
             (sqlite-execute db "INSERT INTO scheduler_baseline SELECT id, 20260801, 0, 0 FROM themata")
             (sqlite-execute db "INSERT INTO scheduler_state
                                 SELECT id, 1, NULL, NULL, NULL, NULL, 20260801, 0, 0, 0 FROM themata"))
           (gnosis-dashboard-view-all-themata)
           gnosis-dir)
  :body (romacs-list-rows-sort 0)
  :cleanup (unwind-protect
               (unless (= n (car (funcall (romacs-rows-source-nth romacs-list-rows--source)
                                          (romacs-list-rows-view) 1)))
                 (error "First row should have label Node 00000"))
             (kill-buffer (current-buffer))
             (gnosis-sqlite-close gnosis-db)
             (setq gnosis-db nil)
             (delete-directory it t)))
