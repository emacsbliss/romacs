;;; gnosis-dashboard-text-sort.el --- Initial Themata sort  -*- lexical-binding: t -*-

(require 'scaling-probes
         (expand-file-name "../probes.el" (file-name-directory load-file-name)))
(require 'romacs-list-rows-columns)

(defvar gnosis-db)

;; Use first paint's setup to load Gnosis and open an empty collection.
;; Populate it in bulk with a permutation of 1..N.  The first click must
;; order the labels, including the rows outside the first page.
(let ((paint (scaling--probe 'gnosis-dashboard-first-paint)))
  (scaling-probe gnosis-dashboard-text-sort :n 5000 :k 10
    :setup (let ((dir (funcall (plist-get paint :setup) 0)))
             (sqlite-execute
              gnosis-db "WITH RECURSIVE seq(i) AS (VALUES(1) UNION ALL SELECT i+1 FROM seq WHERE i < ?)
                         INSERT INTO themata (id, type, keimenon, hypothesis, answer, source_guid)
                         SELECT i, 'basic', printf('\"Question about [[id:n%05d][Node %05d]]\"',
                                                   i, (i * 7919) % ?), '()', '(\"Answer\")', NULL FROM seq"
              (list n n))
             (sqlite-execute gnosis-db "INSERT INTO scheduler_baseline SELECT id, 20260801, 0, 0 FROM themata")
             (sqlite-execute gnosis-db "INSERT INTO scheduler_state
                                        SELECT id, 1, NULL, NULL, NULL, NULL, 20260801, 0, 0, 0 FROM themata")
             (funcall (plist-get paint :body) n dir)
             dir)
    :body (romacs-list-rows-sort 0)
    :cleanup (unwind-protect
                 (unless (= n (car (funcall (romacs-rows-source-nth (romacs-list-rows-source))
                                            (romacs-list-rows-view) 1)))
                   (error "First row should have label Node 00000"))
               (funcall (plist-get paint :cleanup) n it))))
