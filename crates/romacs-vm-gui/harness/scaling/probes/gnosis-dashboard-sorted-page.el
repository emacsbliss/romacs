;;; gnosis-dashboard-sorted-page.el --- Next page of sorted Themata  -*- lexical-binding: t -*-

(require 'scaling-probes
         (expand-file-name "../probes.el" (file-name-directory load-file-name)))
(require 'romacs-list-rows-columns)

;; At 5K and 50K the residual was 1.7 instructions per ID.  Allow
;; 20 for variation in the heap layout and the fixed page cost.
;; Ask for a fixed page halfway down the cached order.  A full JSON
;; parameter, walking from the start or sorting again would grow with N.
(let ((sort-probe (scaling--probe 'gnosis-dashboard-text-sort)))
  (scaling-probe gnosis-dashboard-sorted-page :n 5000 :k 10 :slope 20
    :setup (let ((dir (funcall (plist-get sort-probe :setup) n)))
             (funcall (plist-get sort-probe :body) n dir)
             (list dir (cons 'after (funcall (romacs-rows-source-nth (romacs-list-rows-source))
                                             (romacs-list-rows-view) (/ n 2)))))
    :body (let* ((page (romacs-rows-ask (romacs-list-rows-source) (romacs-list-rows-view)
                                        (cadr it) 60 #'ignore))
                 (rows (plist-get page :rows)))
            (unless (and (= 60 (length rows))
                         (equal (aref (car rows) 1) (format "Question about Node %05d" (/ n 2))))
              (error "Wrong sorted page")))
    :cleanup (funcall (plist-get sort-probe :cleanup) n (car it))))
