;;; romacs-mail-tree-tests.el --- Thread rows as snippets arrive -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-mail-tests))

(ert-deftest romacs-mail-tree-late-snippets-refilter-only-local-matches ()
  "An earlier row starts matching locally.  The daemon then finds only the second."
  (with-temp-buffer
    (let ((reader (current-buffer)) (romacs-mail--conn nil)
          (rows (vector (romacs-mail-tests--tree-row 1 nil 0 "Ann <a@x>" nil "" "Topic" t)
                        (romacs-mail-tests--tree-row 2 nil 0 "Bo <b@x>" nil "" "Topic" t))))
      (with-temp-buffer
        (romacs-mail-tree-mode)
        (save-window-excursion
          (set-window-buffer nil (current-buffer))
          (romacs-mail-tree--take-reply (romacs-agent-rpc-object "thread" 7 "rows" rows) t nil)
          (cl-flet ((shown () (mapcar #'romacs-mail-name romacs-mail-tree--visible))
                    (snippets (first second)
                      (romacs-mail-tree--on-snippets
                       (romacs-agent-rpc-object "thread" 7 "snippets"
                                                (romacs-agent-rpc-object "m1@example.org" first "m2@example.org" second)))
                      (romacs-list-rows--freshen t)))
            (snippets "other" "needle")
            (setq romacs-mail-tree--reader reader)
            (romacs-mail-tree-filter "needle")
            (should (equal (shown) '("m2@example.org")))
            (should (equal (romacs-mail-tree--id-at-point) "m2@example.org"))
            (snippets "needle here" "needle")
            (with-current-buffer reader
              (should (equal (string-trim (overlay-get romacs-mail-find--status 'before-string)) "2 matches")))
            (should (equal (shown) '("m1@example.org" "m2@example.org")))
            (should (equal (romacs-mail-tree--id-at-point) "m2@example.org"))
            (let ((hit (romacs-agent-rpc-object "snippet" "indexed needle" "spans" [[8 14]])))
              (romacs-mail-tree--narrow "needle" nil (romacs-agent-rpc-object "m2@example.org" hit)))
            (romacs-mail-tree--refilter)
            (let ((source romacs-mail-tree--source))
              (snippets "another needle" "other text")
              (should (eq source romacs-mail-tree--source)))
            (should (equal (shown) '("m2@example.org")))
            (should (string-search "indexed needle" (buffer-string)))
            (should (equal (romacs-mail-tree--id-at-point) "m2@example.org"))))))))

(ert-deftest romacs-mail-tree-snippets-keep-point-until-the-filter-answers ()
  "The selected message matches in its body, invisible to local filtering."
  (with-temp-buffer
    (romacs-mail-tree-mode)
    (save-window-excursion
      (set-window-buffer nil (current-buffer))
      (romacs-mail-tree--take-reply (romacs-agent-rpc-object "thread" 7 "rows" (romacs-mail-tests--tree-rows)) t nil)
      (should (equal (romacs-mail-tree--id-at-point) "m4@example.org"))
      (let (reply)
        (cl-letf (((symbol-function 'romacs-mail-connected-p) (lambda () t))
                  ((symbol-function 'romacs-mail-request) (lambda (_method _params then) (setq reply then) 1)))
          (romacs-mail-tree-filter "needle"))
        (romacs-mail-tree--on-snippets
         (romacs-agent-rpc-object "thread" 7 "snippets" (romacs-agent-rpc-object "m1@example.org" "needle")))
        (romacs-list-rows--freshen t)
        (should (equal (romacs-mail-tree--id-at-point) "m4@example.org"))
        (funcall reply (romacs-agent-rpc-object
                        "matches" (vector (romacs-agent-rpc-object "mail" "m1@example.org" "snippet" "needle")
                                          (romacs-agent-rpc-object "mail" "m4@example.org" "snippet" "body needle"))) nil)
        (should (string-search "body needle" (buffer-string)))
        (should (equal (romacs-mail-tree--id-at-point) "m4@example.org"))))))

(ert-deftest romacs-mail-tree-refetch-updates-relative-dates-in-place ()
  (with-temp-buffer
    (romacs-mail-tree-mode)
    (save-window-excursion
      (set-window-buffer nil (current-buffer))
      (cl-letf* ((clock (symbol-function 'float-time))
                 (now (+ 30.0 (gethash "date" (aref (romacs-mail-tests--tree-rows) 0))))
                 ((symbol-function 'float-time) (lambda (&optional time) (if time (funcall clock time) now))))
        (cl-flet ((date (first)
                    (romacs-mail-tree--take-reply
                     (romacs-agent-rpc-object "thread" 7 "rows" (romacs-mail-tests--tree-rows)) first nil)
                    (romacs-list-rows--freshen t)
                    (aref (plist-get (romacs-list-row) :cells) 2)))
          (should (equal (date t) "now"))
          (let ((source romacs-mail-tree--source))
            (cl-incf now 7200)
            (should (equal (date nil) "2h"))
            (should (eq source romacs-mail-tree--source))))))))

(ert-deftest romacs-mail-tree-cut-refresh-resumes-a-buried-tree ()
  "A full reply must let the viewer step again even with no visible tree."
  (with-temp-buffer
    (romacs-mail-tree-mode)
    (cl-flet ((fetch ()
                (romacs-mail-tree--take-reply
                 (romacs-agent-rpc-object "thread" 7 "rows" (romacs-mail-tests--tree-rows)) nil nil)))
      (fetch)
      (cl-letf (((symbol-function 'romacs-rows-ask) (lambda (&rest _) (signal 'quit nil))))
        (should (condition-case nil (progn (romacs-mail-tree--redisplay t) nil) (quit t))))
      (should (romacs-list-pending-p))
      (should-error (romacs-mail-tree--viewer-match 1 "m1@example.org") :type 'user-error)
      (fetch)
      (should (= 1 (romacs-mail-tree--viewer-match 1 "m1@example.org"))))))

(ert-deftest romacs-mail-tree-cut-snippets-wait-for-resume ()
  "A late snippet can fill a row but must leave the interrupted page at rest."
  (with-temp-buffer
    (romacs-mail-tree-mode)
    (save-window-excursion
      (set-window-buffer nil (current-buffer))
      (cl-letf (((symbol-function 'romacs-rows-ask) (lambda (&rest _) (signal 'quit nil))))
        (should (condition-case nil
                    (romacs-mail-tree--take-reply
                     (romacs-agent-rpc-object "thread" 7 "rows" (romacs-mail-tests--tree-rows)) t nil)
                  (quit t))))
      (should (romacs-list-pending-p))
      (romacs-mail-tree--on-snippets
       (romacs-agent-rpc-object "thread" 7 "snippets" (romacs-agent-rpc-object "m1@example.org" "late words")))
      (should (eq romacs-list-rows--rests t))
      (romacs-list-rows-first)
      (should (string-search "late words" (buffer-string))))))

(ert-deftest romacs-mail-tree-cut-local-filter-includes-late-matches-on-resume ()
  "A snippet can change which messages match while a local filter is paused."
  (with-temp-buffer
    (romacs-mail-tree-mode)
    (save-window-excursion
      (set-window-buffer nil (current-buffer))
      (let ((romacs-mail--conn nil)
            (rows (vector (romacs-mail-tests--tree-row 1 nil 0 "Ann <a@x>" nil "" "Topic" t)
                          (romacs-mail-tests--tree-row 2 nil 0 "Bo <b@x>" nil "needle" "Topic" t))))
        (romacs-mail-tree--take-reply (romacs-agent-rpc-object "thread" 7 "rows" rows) t nil)
        (romacs-mail-tree-filter "needle")
        (should (equal (mapcar #'romacs-mail-name romacs-mail-tree--visible) '("m2@example.org")))
        (cl-letf (((symbol-function 'romacs-rows-ask) (lambda (&rest _) (signal 'quit nil))))
          (should (condition-case nil (progn (romacs-mail-tree--redisplay t) nil) (quit t))))
        (romacs-mail-tree--on-snippets
         (romacs-agent-rpc-object "thread" 7 "snippets" (romacs-agent-rpc-object "m1@example.org" "new needle")))
        (should (romacs-list-pending-p))
        (should (eq romacs-list-rows--rests t))
        (romacs-list-rows-first)
        (should (equal (romacs-mail-tree--id-at-point) "m1@example.org"))
        (should (equal (length romacs-mail-tree--visible) 2))))))

(provide 'romacs-mail-tree-tests)
;;; romacs-mail-tree-tests.el ends here
