;;; gnosis-test-dashboard-native.el --- Native collection contracts -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.
;; Author: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Exercise native command dispatch, paged growth and retired views.

;;; Code:
(require 'gnosis-test-helpers)
(require 'gnosis-dashboard)
(require 'gnosis-test-dashboard-file-owner)
(require 'gnosis-test-popup)
(require 'gnosis-dashboard-table)

(defmacro gnosis-test-dashboard-native--with-view (&rest body)
  "Run BODY with disposable data, windows and a fresh dashboard."
  (declare (indent 0) (debug t))
  `(gnosis-test-with-db
     (let ((before (buffer-list))
           (current-prefix-arg nil)
           (prefix-arg nil)
           (gnosis-dashboard-buffer-name " *Gnosis native test*")
           (gnosis-dashboard-timer-delay 0.01))
       (unwind-protect
           (save-window-excursion
             (cl-loop for id from 1
                      for text in '("Zulu" "Alpha" "Echo" "Bravo" "Charlie")
                      do (gnosis-test--add-basic-thema text "Answer" nil nil id))
             ,@body)
         (dolist (buffer (seq-difference (buffer-list) before))
           (when (buffer-live-p buffer)
             (with-current-buffer buffer (set-buffer-modified-p nil))
             (kill-buffer buffer)))))))

(defun gnosis-test-dashboard-native--drain ()
  "Finish growing the current paged collection."
  (should (romacs-list-rows-grow))
  (should (cdr (romacs-list-rows-held))))

(defun gnosis-test-dashboard-native--header-event ()
  "Return an event on the real native first-column header."
  (let* ((header (car (last header-line-format)))
         (pos (text-property-not-all 0 (length header)
                                     'tabulated-list-column-name nil header)))
    (list 'mouse-1 (list (selected-window) 'header-line '(0 . 0)
                        0 (cons header pos)))))

(defun gnosis-test-dashboard-native--header-sort (event)
  "Dispatch EVENT through its native header map and command remapping."
  (let* ((object (posn-object (event-start event)))
         (map (get-text-property (cdr object) 'keymap (car object)))
         (command (lookup-key map [header-line mouse-1])))
    (should (memq command '(tabulated-list-col-sort romacs-list-rows-col-sort)))
    (funcall (or (command-remapping command) command) event)))

(defun gnosis-test-dashboard-native--open (view)
  "Open VIEW before testing its retired commands."
  (pcase view
    ('themata (gnosis-dashboard-output-themata '(1 2 3 4 5)))
    ('tags (gnosis-dashboard-output-tags))
    ('nodes (gnosis-dashboard-output-nodes))
    ('history (gnosis-dashboard-history '((20260101 3 1))))))

(ert-deftest gnosis-dashboard-native-retired-routes ()
  "Native keys, headers and retained reverts preserve successor drafts."
  (dolist (view '(themata tags nodes history))
    (dolist (transition '(associate detach mode))
      (gnosis-test-dashboard-native--with-view
        (gnosis-test-dashboard-native--open view)
        (let ((header (gnosis-test-dashboard-native--header-event))
              (revert revert-buffer-function)
              (commands (mapcar (lambda (key) (key-binding (kbd key)))
                                (pcase view
                                  ('nodes '("}" "{" "/" "C-s"))
                                  ((or 'themata 'tags) '("S" "}" "{" "/" "C-s"))
                                  (_ '("S" "}" "{"))))))
          (gnosis-test-dashboard-file--draft)
          (pcase transition
            ('detach (set-visited-file-name nil t))
            ('mode (text-mode)))
          (let* ((before (gnosis-test-dashboard-file--snapshot))
                 (columns (if (eq view 'history) 'tabulated-list-format 'romacs-list-rows-columns))
                 (order (if (eq view 'history) 'tabulated-list-sort-key 'romacs-list-rows--view))
                 (format (copy-tree (symbol-value columns) t))
                 (sort-key (copy-tree (symbol-value order))))
            (dolist (command commands)
              (let ((current-prefix-arg 0))
                (should-error (call-interactively command) :type 'user-error)))
            (if (eq transition 'mode)
                ;; Core header dispatch is a no-op outside tabulated-list.
                (gnosis-test-dashboard-native--header-sort header)
              (should-error (gnosis-test-dashboard-native--header-sort header)))
            (should-error (funcall revert nil t))
            (unless (eq transition 'mode)
              (if (not (eq view 'history))
                  (should-not romacs-list-rows--source)
                (should-error (tabulated-list-print t) :type 'user-error)))
            (accept-process-output nil 0.03)
            (should (equal-including-properties
                     (car before) (car (gnosis-test-dashboard-file--snapshot))))
            (should (equal before (gnosis-test-dashboard-file--snapshot)))
            (should (equal format (symbol-value columns)))
            (should (equal sort-key (symbol-value order)))))))))

(defun gnosis-test-dashboard-native--invoke (route transition key popup command)
  "Try KEY through ROUTE after TRANSITION, using the retained POPUP or COMMAND."
  (pcase route
    ;; Retain the old sort map without restoring its owner.
    ('key
     (let ((overriding-local-map gnosis-dashboard-nodes-sort-map))
       (execute-kbd-macro (kbd key))))
    ('popup
     ;; The native binding survives association/detachment;
     ;; after mode loss exercise its retained launcher.
     (if (eq transition 'mode)
         (call-interactively popup)
       (execute-kbd-macro (kbd "s")))
     (should (get-buffer-window keymap-popup--buffer-name))
     (execute-kbd-macro (kbd key)))
    ('retained (call-interactively command))))

(ert-deftest gnosis-dashboard-native-retired-node-sorts ()
  "Named sort keys, popups and retained commands preserve successor state."
  (dolist (transition '(associate detach mode))
    (dolist (route '(key popup retained))
      (dolist (key '("C-t" "l" "b" "t"))
        (ert-info ((format "%s / %s / %s" transition route key))
          (gnosis-test-with-db
            (gnosis-test-popup-with-buffer
              (gnosis-test-popup--nodes)
              (let ((command (lookup-key gnosis-dashboard-nodes-sort-map
                                         (kbd key)))
                    (popup (key-binding (kbd "s"))))
                (gnosis-test-dashboard-file--draft)
                (pcase transition
                  ('detach (set-visited-file-name nil t))
                  ('mode (text-mode)))
                ;; Give the successor nonempty state even after mode reset.
                (setq-local header-line-format
                            (propertize "Successor header λ" 'face 'warning))
                (setq-local romacs-list-rows--view '(:order (("Successor" . desc))))
                (setq-local gnosis-dashboard--selected-ids '(successor))
                (add-text-properties (point-min) (point-max) '(face italic))
                (goto-char (+ (point-min) 3))
                (let ((before (gnosis-test-dashboard-file--snapshot))
                      (sort-key (copy-tree (romacs-list-rows-view)))
                      (format (copy-tree romacs-list-rows-columns t)))
                  (should-error
                   (gnosis-test-dashboard-native--invoke route transition key popup command)
                   :type 'user-error)
                  (should (equal before (gnosis-test-dashboard-file--snapshot)))
                  (should (equal-including-properties (car before) (buffer-string)))
                  (should (equal-including-properties
                           (nth 5 before) header-line-format))
                  (should (equal sort-key (romacs-list-rows-view)))
                  (should (equal format romacs-list-rows-columns)))
                (set-buffer-modified-p nil)))))))))

(ert-deftest gnosis-dashboard-native-original-order ()
  "Unsort restores search order after duplicates, missing rows, edits and deletion."
  (gnosis-test-dashboard-native--with-view
    (cl-letf (((symbol-function 'gnosis-collect-thema-ids)
               (lambda (&rest _) '(4 2 4 99 5 1 3 2))))
      (gnosis-dashboard-search-thema "answer"))
    (should (equal '(4 2 5 1 3) (gnosis-test-dashboard--visible-ids)))
    (execute-kbd-macro (kbd "m m"))
    (gnosis-dashboard--goto-id 4)
    (execute-kbd-macro (kbd "C-0 S"))
    (gnosis-test-dashboard-native--drain)
    (should (equal '(2 4 5 3 1) (gnosis-test-dashboard--visible-ids)))
    (gnosis-update 'themata '(= keimenon "Updated") '(= id 3))
    (gnosis-dashboard-update-entry 3)
    (gnosis-delete-themata '(1))
    (gnosis-dashboard--remove-entries '(1))
    (execute-kbd-macro (kbd "C-0 S C-- 1 S"))
    (gnosis-test-dashboard-native--drain)
    (should (equal '(4 2 5 3) (gnosis-test-dashboard--visible-ids)))
    (should (= 4 (gnosis-dashboard--row-id)))
    (gnosis-test-dashboard--assert-marks '(2 4))))

(ert-deftest gnosis-dashboard-native-columns-and-refresh ()
  "Cold native sort, movement, header and width commands work on fast rows."
  (gnosis-test-dashboard-native--with-view
    (gnosis-update 'themata '(= keimenon "Άλφα 界 λ") '(= id 1))
    (gnosis-dashboard-output-themata '(1 2 3 4 5))
    (move-to-column 3)
    (should (equal "Keimenon" (get-text-property (point) 'tabulated-list-column-name)))
    (execute-kbd-macro (kbd "M-<right>"))
    (should (equal "Hypothesis" (get-text-property (point) 'tabulated-list-column-name)))
    (execute-kbd-macro (kbd "M-<left> S"))
    (gnosis-test-dashboard-native--drain)
    (gnosis-dashboard--goto-id 5)
    (move-to-column 3)
    (should (equal "Keimenon" (get-text-property (point) 'tabulated-list-column-name)))
    (gnosis-dashboard-update-entry 5)
    (gnosis-dashboard--goto-id 5)
    (move-to-column 3)
    (execute-kbd-macro (kbd "m"))
    (gnosis-dashboard--goto-id 5)
    (move-to-column 3)
    (let ((width (caddar romacs-list-rows-columns)))
      (execute-kbd-macro (kbd "}"))
      (should (= (1+ width) (caddar romacs-list-rows-columns)))
      (execute-kbd-macro (kbd "{"))
      (should (= width (caddar romacs-list-rows-columns))))
    (gnosis-test-dashboard-native--header-sort
     (gnosis-test-dashboard-native--header-event))
    (should (= 5 (gnosis-dashboard--row-id)))
    (gnosis-test-dashboard--assert-marks '(5))
    (execute-kbd-macro (kbd "g"))
    (gnosis-test-dashboard-native--drain)
    (should (= 5 (length (gnosis-test-dashboard--visible-ids))))))

(ert-deftest gnosis-dashboard-native-history-lifetime ()
  "History refresh and public reopen cannot revive a detached former owner."
  (gnosis-test-dashboard-native--with-view
    (gnosis-study-accept-practice
     (list :mode 'practice :thema-id 1 :session-id "native-session" :attempt 1
           :event-id "native-event" :reviewed-at-us 1789606800000000 :outcome 'success))
    (gnosis-dashboard-history)
    (execute-kbd-macro (kbd "g RET"))
    (with-current-buffer "*Gnosis Practice Evidence*"
      (should (string-search "native-event" (buffer-string))))
    (switch-to-buffer "*Gnosis History*")
    (gnosis-test-dashboard-file--draft)
    (set-visited-file-name nil t)
    (rename-buffer "*Gnosis History*")
    (let ((before (gnosis-test-dashboard-file--snapshot)))
      (should-error (call-interactively #'gnosis-dashboard-history-refresh)
                    :type 'user-error)
      (should-error (gnosis-dashboard-history) :type 'user-error)
      (should (equal before (gnosis-test-dashboard-file--snapshot))))))

(ert-deftest gnosis-dashboard-native-first-paint-reads-one-page ()
  "Opening all never asks for IDs.  Growth, sorting and filtering keep marks."
  (gnosis-test-dashboard-native--with-view
    (cl-loop for id from 6 to 180 do
             (gnosis-test--add-basic-thema (format "Item %03d" id) "Answer" nil nil id))
    (cl-letf (((symbol-function 'gnosis-collect-thema-ids) (lambda (&rest _) (error "ID scan"))))
      (gnosis-dashboard-view-all-themata))
    (should (eq gnosis-dashboard-themata-current-ids 'all))
    (should (< 0 (car (romacs-list-rows-held)) 180))
    (gnosis-dashboard-mark-toggle)
    (gnosis-test-dashboard-native--drain)
    (should (equal (number-sequence 1 180) (gnosis-dashboard--shown-ids)))
    (gnosis-dashboard--goto-id 179)
    (gnosis-dashboard-mark-toggle)
    (romacs-list-rows-sort 0)
    (gnosis-test-dashboard-native--drain)
    (gnosis-test-dashboard--assert-marks '(1 179))
    (romacs-list-rows--filter "Item 179" nil)
    (gnosis-test-dashboard-native--drain)
    (should (equal '(179) (gnosis-dashboard--target-ids)))
    (should (equal '(179) (gnosis-test-dashboard--marked-ids)))
    (revert-buffer nil t)
    (gnosis-test-dashboard-native--drain)
    (should (equal '(179) (gnosis-dashboard--shown-ids)))
    (should (equal '("Keimenon") (gnosis-test-dashboard--sort-key)))
    (romacs-list-rows--filter "" nil)
    (gnosis-test-dashboard-native--drain)
    (gnosis-test-dashboard--assert-marks '(1 179))))

(defun gnosis-test-dashboard-native--bulk-fixture ()
  "Add targets spanning several pages and one outside the requested subset."
  (cl-loop for id from 6 to 14
           for group = (if (memq id '(8 9 10 11)) "other" "match")
           do (gnosis-test--add-basic-thema
               (format "Topic %d" id) "Answer" (list (format "old_%s%d" group id)) nil id)))

(defun gnosis-test-dashboard-native--bulk-filter (filter)
  "Apply FILTER through the dashboard key while only the first page is held."
  (when filter
    (cl-letf (((symbol-function 'romacs-list-read-filter)
               (lambda (_before show) (funcall show filter))))
      (call-interactively (key-binding (kbd "/")))))
  (should (equal filter (romacs-list-rows-filter-text)))
  (should-not (cdr (romacs-list-rows-held)))
  (should-not gnosis-dashboard--selected-ids))

(ert-deftest gnosis-dashboard-native-mark-all-pages ()
  "M replaces an existing mark with every match, and suspend acts on that set."
  (dolist (filter '("match" nil))
    (ert-info ((format "Filter %S" filter))
      (gnosis-test-dashboard-native--with-view
        (gnosis-test-dashboard-native--bulk-fixture)
        (let ((romacs-list-rows-limit 2)
              (expected (if filter '(6 7 12 13) (number-sequence 6 13))))
          (gnosis-dashboard-output-themata (number-sequence 6 13))
          (setq-local romacs-list-rows-slice 2)
          (gnosis-test-dashboard-native--bulk-filter filter)
          (call-interactively (key-binding (kbd "m")))
          (should (equal '(6) gnosis-dashboard--selected-ids))
          (call-interactively (key-binding (kbd "M")))
          (should (equal expected gnosis-dashboard--selected-ids))
          (should (equal '(6 7) (gnosis-dashboard--shown-ids)))
          (should (equal '(6 7) (gnosis-test-dashboard--marked-ids)))
          (romacs-list-rows-last)
          (should (equal '(12 13) (gnosis-test-dashboard--marked-ids)))
          (cl-letf (((symbol-function 'y-or-n-p) #'always))
            (call-interactively (key-binding (kbd "s"))))
          (should (equal expected
                         (seq-filter #'gnosis-suspended-p (number-sequence 1 14))))
          (should-not gnosis-dashboard--selected-ids))))))

(ert-deftest gnosis-dashboard-native-mark-new-tag-after-sort ()
  "A tag first seen on a sort can be deleted alone or with an older mark."
  (dolist (mixed '(t nil))
    (gnosis-test-with-db
      (gnosis-test--add-basic-thema "A" "Answer" '("Alpha") nil 1)
      (gnosis-test--add-basic-thema "B" "Answer" '("Bravo") nil 2)
      (gnosis-test-dashboard--with-view
        (gnosis-dashboard-output-tags)
        (should (equal '("Alpha" "Bravo") (gnosis-dashboard--shown-ids)))
        (gnosis-test--add-basic-thema "C" "Answer" '("Charlie") nil 3)
        (romacs-list-rows-sort 0)
        (should (romacs-list-rows-current-p))
        (should (equal '("Alpha" "Bravo" "Charlie") (gnosis-dashboard--shown-ids)))
        (when mixed
          (gnosis-dashboard--goto-id "Alpha")
          (call-interactively (key-binding (kbd "m"))))
        (gnosis-dashboard--goto-id "Charlie")
        (call-interactively (key-binding (kbd "m")))
        (should (equal (if mixed '("Charlie" "Alpha") '("Charlie"))
                       gnosis-dashboard--selected-ids))
        (cl-letf (((symbol-function 'y-or-n-p) #'always))
          (call-interactively (key-binding (kbd "d"))))
        (should-not (gnosis-get-tags-for-ids '(3)))
        (should (equal (unless mixed '("Alpha")) (gnosis-get-tags-for-ids '(1))))
        (should (equal '("Bravo") (gnosis-get-tags-for-ids '(2))))))))

(ert-deftest gnosis-dashboard-native-bulk-rename-pages ()
  "Rename every matching tag across pages and leave excluded tags alone."
  (dolist (filter '("match" nil))
    (ert-info ((format "Filter %S" filter))
      (gnosis-test-dashboard-native--with-view
        (gnosis-test-dashboard-native--bulk-fixture)
        (let ((romacs-list-rows-limit 2)
              (answers (list "^old_" "new_")))
          (gnosis-dashboard-output-tags (gnosis-get-tags-for-ids (number-sequence 6 13)))
          (setq-local romacs-list-rows-slice 2)
          (gnosis-test-dashboard-native--bulk-filter filter)
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (pop answers)))
                    ((symbol-function 'y-or-n-p) #'always))
            (call-interactively (key-binding (kbd "R"))))
          (cl-loop for id from 6 to 14
                   for other = (<= 8 id 11)
                   for prefix = (if (or (= id 14) (and filter other)) "old" "new")
                   do (should (equal (list (format "%s_%s%d" prefix (if other "other" "match") id))
                                     (gnosis-get-tags-for-ids (list id))))))))))

(ert-deftest gnosis-dashboard-native-bulk-link-pages ()
  "Link matching themata across pages, including matches beyond a gap."
  (dolist (filter '("match" nil))
    (ert-info ((format "Filter %S" filter))
      (gnosis-test-dashboard-native--with-view
        (gnosis-test-dashboard-native--bulk-fixture)
        (gnosis--insert-into 'nodes '(["topic" "topic.org" "Topic" "1" nil nil nil]))
        (let ((romacs-list-rows-limit 2))
          (gnosis-dashboard-output-themata (number-sequence 6 13))
          (setq-local romacs-list-rows-slice 2)
          (gnosis-test-dashboard-native--bulk-filter filter)
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Topic"))
                    ((symbol-function 'gnosis-completing-read) (lambda (&rest _) "Topic"))
                    ((symbol-function 'y-or-n-p) #'always))
            (call-interactively (key-binding (kbd "b"))))
          (should (equal (if filter '(6 7 12 13) (number-sequence 6 13))
                         (mapcar #'car (gnosis-sqlite-select
                                        gnosis-db "SELECT source FROM thema_links ORDER BY source"))))
          (should (equal "[[id:topic][Topic]] 13" (gnosis-get 'keimenon 'themata '(= id 13))))
          (should (equal "Topic 14" (gnosis-get 'keimenon 'themata '(= id 14)))))))))

(ert-deftest gnosis-dashboard-native-failed-read-keeps-page ()
  "A locked query leaves the previous view usable and can be retried."
  (gnosis-test-dashboard-native--with-view
    (gnosis-dashboard-output-themata '(5 3 1))
    (gnosis-dashboard-mark-toggle)
    (let ((text (buffer-string)))
      (cl-letf (((symbol-function 'sqlite-select)
                 (lambda (&rest _) (signal 'sqlite-locked-error '("database is locked")))))
        (should-error (gnosis-dashboard-view-all-themata) :type 'sqlite-error)
        (should-error (romacs-list-rows-sort 0) :type 'sqlite-error))
      (should (equal-including-properties text (buffer-string)))
      (should (= 3 (gnosis-dashboard--row-id)))
      (gnosis-test-dashboard--assert-marks '(5))
      (romacs-list-rows-sort 0)
      (gnosis-test-dashboard-native--drain)
      (should (equal '(5 3 1) (gnosis-dashboard--shown-ids))))))

(ert-deftest gnosis-dashboard-native-subset-growth ()
  "Restore in the middle of ranked pages and keep removed IDs out on refresh."
  (gnosis-test-dashboard-native--with-view
    (cl-loop for id from 6 to 150 do
             (gnosis-test--add-basic-thema (format "Item %03d" id) "Answer" nil nil id))
    (let ((ids (reverse (number-sequence 1 150))))
      (gnosis-dashboard-output-themata (append '(150 149 404) ids) 70)
      (should (= (gnosis-dashboard--row-id) 70))
      (gnosis-test-dashboard-native--drain)
      (should (equal ids (gnosis-dashboard--shown-ids)))
      (gnosis-delete-themata '(80))
      (gnosis-dashboard--remove-entries '(80))
      (gnosis-test--add-basic-thema "New item with reused ID" "Answer" nil nil 80)
      (gnosis-dashboard-update-entry 80)
      (gnosis-test-dashboard-native--drain)
      (should (equal (remove 80 ids) (gnosis-dashboard--shown-ids))))))

(provide 'gnosis-test-dashboard-native)
;;; gnosis-test-dashboard-native.el ends here
