;;; romacs-mail-tree-tests.el --- Thread rows as snippets arrive -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (file-name-directory (or load-file-name buffer-file-name)) load-path)))
  (require 'romacs-mail-tests))

(ert-deftest romacs-mail-tree-unread-below-a-fold ()
  "A hidden read and rollback update the outer visible fold, excluding its own mail."
  (with-temp-buffer
    (romacs-mail-tree-mode)
    (let ((romacs-mail--conn nil)
          (rows (romacs-mail-tests--tree-rows)))
      (save-window-excursion
        (set-window-buffer nil (current-buffer))
        (romacs-mail-tree--take-reply (romacs-agent-rpc-object "thread" 7 "rows" rows) t nil)
        (romacs-mail-tree--goto "m2@example.org")
        (romacs-mail-point-seen)
        (romacs-mail-tree-toggle-subtree)
        (romacs-mail-tree--goto "m1@example.org")
        (romacs-mail-point-seen)
        (romacs-mail-tree-toggle-subtree)
        (should (string-search "2 unread" (buffer-string)))
        (let ((restore (romacs-mail-tree-message-read (current-buffer) "m4@example.org")))
          (romacs-list-rows--freshen t)
          (should (string-search "1 unread" (buffer-string)))
          (funcall restore)
          (romacs-list-rows--freshen t)
          (should (string-search "2 unread" (buffer-string))))
        (puthash "tags" ["inbox" "unread"] (aref rows 0))
        (romacs-mail-tree--apply rows nil)
        (romacs-list-rows--freshen t)
        (should (string-search "2 unread" (buffer-string)))
        (should (string-search "3 unread" (romacs-mail-tree--header-line)))))))

(ert-deftest romacs-mail-tree-unread-in-searched-thread ()
  "The unread count and dot follow the open message, including a failed change."
  (with-temp-buffer
    (romacs-mail-tree-mode)
    (setq romacs-mail-tree--query "deeper")
    (let ((rows (romacs-mail-tests--tree-rows)) (romacs-mail--conn nil))
      (puthash "subject" (make-string 90 ?x) (aref rows 0))
      (romacs-mail-tree--take-reply
       (romacs-agent-rpc-object "thread" 7 "rows" rows "matches" [4] "terms" ["deeper"]) t "deeper")
      (save-window-excursion
        (set-window-buffer nil (current-buffer))
        (cl-flet ((header (width)
                    (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) width)))
                      (let ((text (romacs-mail-tree--header-line)))
                        (should (<= (string-width text) width))
                        text)))
                  (dot ()
                    (romacs-list-rows--freshen t)
                    (string-search (romacs-mail-glyph 'unread) (buffer-substring (line-beginning-position)
                                                                                 (line-end-position)))))
          (should (string-search "}" (header 112)))
          (should (< (string-search "2 unread" (header 64)) (string-search "xxx" (header 64))))
          (should (string-search "dee" (header 64)))
          (should (string-search "L unmark" (header 64)))
          (let ((romacs-mail-tree--narrowing '("long text filter" nil nil)))
            (should (string-search "2 unread" (header 34)))
            (should (string-search "L clear filter" (header 34))))
          (let* ((id (romacs-mail-tree--id-at-point))
                 (restore (romacs-mail-tree-message-read (current-buffer) id)))
            (should (string-search "1 unread" (header 64)))
            (should-not (dot))
            (should (equal id (romacs-mail-tree--id-at-point)))
            (funcall restore)
            (should (string-search "2 unread" (header 64)))
            (should (dot)))
          (dolist (row (append rows nil))
            (romacs-mail-tree-message-read (current-buffer) (gethash "id" row)))
          (should-not (string-search "unread" (header 112)))
          (setq romacs-mail-tree--query nil romacs-mail-tree--query-matches nil romacs-mail-tree--truncated t)
          (should (string-search "first 5 shown" (header 54)))
          (should (string-search "first 5 shown" (header 96))))))))

(ert-deftest romacs-mail-tree-unread-survives-search-and-read ()
  "A search hit stays marked when reading it clears the unread dot."
  (let* ((rows (romacs-mail-tests--tree-rows))
         (row (aref rows 2))
         (place (aref (romacs-mail-tree--topology rows) 2))
         (dot (romacs-mail-glyph 'unread)))
    (puthash "tags" ["inbox" "unread" "replied"] row)
    (dolist (layout '((:step 12) (:narrow t :step 6) (:narrow t) ()))
      (let* ((ctx (append layout '(:now 1764990000 :room 40 :common ("inbox") :searching t :terms ("deep"))))
             (cells (romacs-mail-tree--format-row row ctx place))
             (text (aref cells 4))
             (read (copy-hash-table row)))
        (should (equal (string-search dot (aref cells 1)) 1))
        (should (string-search (romacs-mail-glyph 'replied) (aref cells 1)))
        (should (string-search (romacs-mail-glyph 'hit) (aref cells 1)))
        (when (plist-get layout :step)
          (should (eq (plist-get (cdr (get-text-property 0 'display text)) :node) 'filled)))
        (let ((context (romacs-mail-tree--format-row row ctx place nil t)))
          (should (equal (string-search dot (aref context 1)) 1))
          (should (memq 'bold (ensure-list (get-text-property 0 'face (aref context 3)))))
          (should (memq 'bold (ensure-list (get-text-property (string-search "er." text) 'face (aref context 4))))))
        (should (memq 'romacs-mail-match (ensure-list (get-text-property (string-search "Deep" text) 'face text))))
        (should (memq 'bold (ensure-list (get-text-property (string-search "er." text) 'face text))))
        (puthash "tags" ["inbox" "replied"] read)
        (let ((after (romacs-mail-tree--format-row read ctx place)))
          (should-not (string-search dot (aref after 1)))
          (should-not (memq 'bold (ensure-list (get-text-property 0 'face (aref after 3)))))
          (should-not (memq 'bold (ensure-list (get-text-property (string-search "er." text) 'face (aref after 4)))))
          (should (memq 'romacs-mail-match (ensure-list (get-text-property (string-search "Deep" text) 'face (aref after 4)))))
          (should (= (string-width (aref cells 1)) (string-width (aref after 1))))
          (should (string-search (romacs-mail-glyph 'hit) (aref after 1)))
          (should (equal (string-search "Deeper." text) (string-search "Deeper." (aref after 4)))))))))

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
