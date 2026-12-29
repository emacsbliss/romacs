;;; gnosis-test-dashboard-hardening.el --- Dashboard ownership tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:

;; Exercise refresh and paged rendering with disposable SQLite data.

;;; Code:

(require 'ert)
(require 'gnosis-anki)
(require 'gnosis-dashboard)
(require 'gnosis-study)
(require 'gnosis-test-helpers)
(require 'warm-restart-gnosis)

(defmacro gnosis-test-dashboard--with-view (&rest body)
  "Run BODY in an isolated dashboard."
  (declare (indent 0) (debug t))
  `(let* ((buffer (generate-new-buffer " *gnosis-dashboard-hardening*"))
          (gnosis-dashboard-buffer-name (buffer-name buffer)))
     (unwind-protect
         (save-window-excursion
           (with-current-buffer buffer (gnosis-dashboard-mode))
           ,@body)
       (when (buffer-live-p buffer) (kill-buffer buffer)))))

(defun gnosis-test-dashboard--visible-ids ()
  "Return displayed row IDs in order without moving point."
  (gnosis-dashboard--shown-ids))

(defun gnosis-test-dashboard--cell (index)
  "Return the displayed cell at zero-based INDEX."
  (aref (plist-get (romacs-list-row) :cells) (1+ index)))

(defun gnosis-test-dashboard--sort-key ()
  "The name and direction of the sorted column."
  (let* ((order (car (plist-get (romacs-list-rows-view) :order)))
         (column (seq-find (lambda (col) (equal (car order) (plist-get (nthcdr 3 col) :sort)))
                           romacs-list-rows-columns)))
    (cons (car column) (eq (cdr order) 'desc))))

(defun gnosis-test-dashboard--counts-fixture ()
  "Give one node independent counts of 2, 10 and 3, and one no links."
  (gnosis--insert-into 'nodes '(["hub" "a.org" "A\"z" "1" nil nil nil]
                                ["pair" "b.org" "A#" "1" nil nil nil]
                                ["zero" "c.org" "A\\z" "1" nil nil nil]))
  (gnosis--insert-into 'node-links '(["hub" "p1"] ["hub" "p2"]))
  (dotimes (i 12)
    (let ((id (format "p%d" i)))
      (gnosis--insert-into 'nodes (list (vector id id "Parent" "1" nil nil nil)))
      (gnosis--insert-into 'node-links (list (vector id (if (< i 10) "hub" "pair"))))
      (gnosis-test--add-basic-thema id "A" (list (if (< i 10) "A\"z" "A#")) nil (1+ i))))
  (gnosis--insert-into 'thema-links '([1 "hub"] [2 "hub"] [3 "hub"])))

(defun gnosis-test-dashboard--count-arrow (name arrow)
  "Check the header shows ARROW on NAME and the count stays right aligned."
  (let* ((header (nth 2 header-line-format))
         (at (string-search (string arrow) header))
         (column (assoc name romacs-list-rows-columns)))
    (should at)
    (should (equal name (get-text-property at 'tabulated-list-column-name header)))
    (should (eq 'right (plist-get (nthcdr 3 column) :align)))
    (should (>= (nth 2 column) (+ 3 (length name))))))

(ert-deftest gnosis-dashboard-count-manual-width ()
  "Manual edits keep their widths across sorts while other counts still fit."
  (gnosis-test-with-db
    (gnosis-test-dashboard--counts-fixture)
    (gnosis-test-dashboard--with-view
      (let ((width 34))
        (cl-letf (((symbol-function 'romacs-list-columns) (lambda (_buffer) width)))
          (gnosis-dashboard-output-nodes)
          (move-to-column 3)
          (call-interactively (key-binding (kbd "{")))
          (should (= 4 (caddar romacs-list-rows-columns)))
          (romacs-list-rows-sort 1)
          (should (= 4 (caddar romacs-list-rows-columns)))
          (gnosis-test-dashboard--count-arrow "Links" ?▼)
          (setq width 120)
          (funcall romacs-list-fit-function)
          (let ((wide (caddar romacs-list-rows-columns)))
            (should (> wide 5))
            (move-to-column 3)
            (call-interactively (key-binding (kbd "}")))
            (romacs-list-rows-sort 2)
            (should (= (1+ wide) (caddar romacs-list-rows-columns)))
            (gnosis-test-dashboard--count-arrow "Backlinks" ?▼))
          (setq width 34)
          (funcall romacs-list-fit-function)
          (should (= 5 (caddar romacs-list-rows-columns)))
          (gnosis-test-dashboard--count-arrow "Backlinks" ?▼)
          (setq width 39)
          (funcall romacs-list-fit-function)
          (move-to-column 3)
          (call-interactively (key-binding (kbd "{")))
          (move-to-column 8)
          (call-interactively (key-binding (kbd "}")))
          (should (equal '(4 8 12 10) (mapcar #'caddr romacs-list-rows-columns)))
          ;; Links now fits at its manual width.  That edit must outlive the sort.
          (romacs-list-rows-sort 1)
          (should (equal '(4 8 11 10) (mapcar #'caddr romacs-list-rows-columns)))
          (romacs-list-rows-sort 2)
          (should (equal '(4 8 12 10) (mapcar #'caddr romacs-list-rows-columns))))))))

(ert-deftest gnosis-dashboard-count-sort-arrows ()
  "Show count sort arrows after opening, sorting and narrowing a table."
  (gnosis-test-with-db
    (gnosis-test-dashboard--counts-fixture)
    (gnosis-test-dashboard--with-view
      (let ((width 120))
        (cl-letf (((symbol-function 'romacs-list-columns) (lambda (_buffer) width)))
          (gnosis-dashboard-output-nodes)
          (gnosis-test-dashboard--count-arrow "Backlinks" ?▲)
          (dolist (size '(120 24 34))
            (setq width size)
            (funcall romacs-list-fit-function)
            (cl-loop for name in '("Links" "Backlinks" "Themata") for index from 1 do
                     (romacs-list-rows-sort index)
                     (gnosis-test-dashboard--count-arrow name ?▼)
                     (romacs-list-rows-sort index)
                     (gnosis-test-dashboard--count-arrow name ?▲)
                     (should (seq-every-p (lambda (col) (>= (nth 2 col) 3))
                                          (cdr romacs-list-rows-columns)))
                     (should (= size (+ romacs-list-rows-padding
                                        (cl-loop for col in romacs-list-rows-columns
                                                 sum (+ (nth 2 col) (plist-get (nthcdr 3 col) :gap))))))))
          (gnosis-dashboard-output-tags)
          (romacs-list-rows-sort 1)
          (gnosis-test-dashboard--count-arrow "Total Themata" ?▼)
          (should (= 15 (caddar romacs-list-rows-columns)))
          (setq width 120)
          (funcall romacs-list-fit-function)
          (romacs-list-rows-sort 1)
          (gnosis-test-dashboard--count-arrow "Total Themata" ?▲)
          (should (= 42 (caddar romacs-list-rows-columns))))))))

(ert-deftest gnosis-dashboard-hardening-counts-nodes ()
  "Native paging orders independent counts numerically and unquoted titles literally."
  (gnosis-test-with-db
    (gnosis-test-dashboard--counts-fixture)
    (gnosis-test-dashboard--with-view
      (gnosis-dashboard-output-nodes '("pair" "zero" "hub"))
      (should (derived-mode-p 'romacs-list-rows-table-mode))
      (should (eq (key-binding (kbd "S")) #'gnosis-dashboard-nodes-study))
      (should (equal '("Backlinks" . t) (gnosis-test-dashboard--sort-key)))
      (should (equal '("hub" "pair" "zero") (gnosis-dashboard--shown-ids)))
      (should (equal '("A\"z" "2" "10" "3") (mapcar #'gnosis-test-dashboard--cell '(0 1 2 3))))
      (gnosis-dashboard--goto-id "zero")
      (should (equal '("A\\z" "0" "0" "0") (mapcar #'gnosis-test-dashboard--cell '(0 1 2 3))))
      (should (eq 'gnosis-dashboard-dim (get-text-property 0 'face (gnosis-test-dashboard--cell 1))))
      (gnosis-dashboard-mark-toggle)
      (gnosis-dashboard-nodes-sort-by-title)
      (should (equal '("hub" "pair" "zero") (gnosis-dashboard--shown-ids)))
      (dolist (command '(gnosis-dashboard-nodes-sort-by-links gnosis-dashboard-nodes-sort-by-themata
                         gnosis-dashboard-nodes-sort-by-backlinks))
        (gnosis-dashboard--goto-id "zero")
        (call-interactively command)
        (should (equal "hub" (gnosis-dashboard--row-id))))
      (romacs-list-rows-sort 2)
      (should (equal '("zero" "pair" "hub") (gnosis-dashboard--shown-ids)))
      (call-interactively (key-binding (kbd "g")))
      (should (equal '("zero" "pair" "hub") (gnosis-dashboard--shown-ids)))
      (should (equal '("zero") gnosis-dashboard--selected-ids)))))

(ert-deftest gnosis-dashboard-hardening-counts-tags ()
  "Quoted names and numeric counts sort over pages, retaining empty membership."
  (gnosis-test-with-db
    (gnosis-test-dashboard--counts-fixture)
    (gnosis-test-dashboard--with-view
      (gnosis-dashboard-output-tags '("A\"z" "A#" "A#" "gone"))
      (should (equal '("A\"z" "A#") (gnosis-dashboard--shown-ids)))
      (gnosis-dashboard-output-tags nil)
      (should (derived-mode-p 'romacs-list-rows-table-mode))
      (call-interactively (key-binding (kbd "g")))
      (should-not (gnosis-dashboard--shown-ids))
      (gnosis-dashboard-output-tags)
      (let ((romacs-list-rows-limit 1))
        (romacs-list-rows-sort 1)
        (romacs-list-rows-first)
        (should (equal '("A#") (gnosis-dashboard--shown-ids)))
        (should (equal "2" (gnosis-test-dashboard--cell 1))))
      (should (romacs-list-rows-grow))
      (should (equal '("A#" "A\"z") (gnosis-dashboard--shown-ids)))
      (gnosis-dashboard--goto-id "A\"z")
      (should (equal "10" (gnosis-test-dashboard--cell 1)))
      (romacs-list-rows-sort 0)
      (should (equal '("A\"z" "A#") (gnosis-dashboard--shown-ids)))
      (should (equal "A\"z" (gnosis-dashboard--row-id))))))

(defun gnosis-test-dashboard--reattach (retire)
  "Run RETIRE, then refresh the view and use its new source."
  (gnosis-test-with-db
    (gnosis-test--add-basic-thema "Bravo" "Answer" nil nil 1)
    (gnosis-test-dashboard--with-view
      (gnosis-dashboard-view-all-themata)
      (gnosis-test--add-basic-thema "Alpha" "Answer" nil nil 2)
      (funcall retire)
      (should-not romacs-list-rows--source)
      (should-error (gnosis-dashboard--rows-sort 0) :type 'user-error)
      (revert-buffer nil t)
      (should romacs-list-rows--source)
      (should (eq gnosis-dashboard--database gnosis-db))
      (should (equal '(1 2) (gnosis-dashboard--shown-ids)))
      (gnosis-dashboard--rows-sort 0)
      (should (equal '(2 1) (gnosis-dashboard--shown-ids))))))

(ert-deftest gnosis-dashboard-hardening-refresh-canceled-view ()
  "A live DB alone gives no command authority after cancellation."
  (gnosis-test-dashboard--reattach #'gnosis-dashboard--cancel-load))

(ert-deftest gnosis-dashboard-hardening-refresh-closed-db ()
  "Refresh can reopen the database after warm restart teardown."
  (gnosis-test-dashboard--reattach #'warm-restart--gnosis-close-db))

(ert-deftest gnosis-dashboard-hardening-refresh-external-deletion ()
  "Refresh excludes externally deleted IDs from the visible collection."
  (gnosis-test-with-db
    (let ((id (gnosis-test--add-basic-thema "Question" "Answer")))
      (gnosis-test-dashboard--with-view
        (gnosis-dashboard-output-themata (list id))
        (with-temp-buffer (gnosis-delete-themata (list id)))
        (call-interactively (local-key-binding (kbd "g")))
        (romacs-list-rows-grow)
        (should-not (gnosis-test-dashboard--visible-ids))
        (should-not gnosis-dashboard-themata-current-ids)
        (should-error (gnosis-dashboard--target-ids t) :type 'user-error)))))

(ert-deftest gnosis-dashboard-hardening-independent-render-owners ()
  "A second dashboard must not replace or cancel the first buffer's state."
  (gnosis-test-with-db
    (let ((ids (cl-loop for n below 3
                        collect (gnosis-test--add-basic-thema
                                 (format "Question %d" n) "Answer"))))
      (gnosis-test-dashboard--with-view
        (gnosis-dashboard-output-themata ids)
        (setq gnosis-dashboard--selected-ids (list (car ids)))
        (let ((other (generate-new-buffer " *gnosis-dashboard-other*")))
          (unwind-protect
              (let ((gnosis-dashboard-buffer-name (buffer-name other)))
                (with-current-buffer other (gnosis-dashboard-mode))
                (gnosis-dashboard-output-themata (list (nth 2 ids)))
                (romacs-list-rows-grow)
                (with-current-buffer buffer
                  (should (equal ids gnosis-dashboard-themata-current-ids))
                  (should (equal ids (gnosis-test-dashboard--visible-ids)))
                  (should (equal (list (car ids)) gnosis-dashboard--selected-ids)))
                (with-current-buffer other
                  (should (equal (list (nth 2 ids))
                                 (gnosis-test-dashboard--visible-ids)))))
            (kill-buffer other)))))))

(ert-deftest gnosis-dashboard-hardening-restore-yields-to-point-motion ()
  "Growing the table preserves the row and column chosen after restoring point."
  (gnosis-test-with-db
    (let ((ids (cl-loop for n below 3
                        collect (gnosis-test--add-basic-thema
                                 (format "Question %d" n) "Answer"))))
      (gnosis-test-dashboard--with-view
        (gnosis-dashboard-output-themata ids (nth 2 ids))
        (should (equal (nth 2 ids) (gnosis-dashboard--row-id)))
        (romacs-list-rows-grow)
        (forward-line -1)
        (move-to-column 6)
        (romacs-list-rows-grow)
        (should (equal (nth 1 ids) (gnosis-dashboard--row-id)))
        (should (= 6 (current-column)))))))

(ert-deftest gnosis-dashboard-hardening-visit-selected-node-id ()
  "Visit follows the selected ID even when two native Org nodes share a title."
  (gnosis-test-with-db
    (let ((gnosis-nodes-dir gnosis-dir)
          (org-modules nil)
          (org-id-track-globally nil)
          (org-id-locations nil)
          node-buffers)
      (unwind-protect
          (progn
            (dolist (id '("node-a" "node-b"))
              (let ((file (concat id ".org")))
                (with-temp-file (expand-file-name file gnosis-dir)
                  (insert (format ":PROPERTIES:\n:ID: %s\n:END:\n#+title: Shared\n" id)))
                (gnosis--insert-into 'nodes `([,id ,file "Shared" 0 nil "0" "hash"]))))
            (gnosis-test-dashboard--with-view
              (gnosis-dashboard-output-nodes '("node-a" "node-b"))
              (gnosis-dashboard--goto-id "node-b")
              (call-interactively (local-key-binding (kbd "RET")))
              (push (current-buffer) node-buffers)
              (should (equal (expand-file-name "node-b.org" gnosis-dir)
                             buffer-file-name))
              (should (equal "node-b" (org-id-get)))))
        (dolist (buffer node-buffers)
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest gnosis-dashboard-hardening-sorted-bulk-suspend ()
  "The native suspension command preserves the active sort and selected row."
  (gnosis-test-with-db
    (dolist (id '(100 101 102 103))
      (gnosis-test--add-basic-thema
       (format "Question %d" id) "Answer" nil nil id (if (< id 102) 0 1)))
    (gnosis-test-dashboard--with-view
      (gnosis-dashboard-output-themata '(100 101 102 103))
      (romacs-list-rows-sort 5)
      (dolist (id '(100 102))
        (gnosis-dashboard--goto-id id)
        (call-interactively (local-key-binding (kbd "m"))))
      (gnosis-dashboard--goto-id 100)
      (move-to-column 6)
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (call-interactively (local-key-binding (kbd "s"))))
      (romacs-list-rows-grow)
      (should (equal '("Due") (gnosis-test-dashboard--sort-key)))
      (should (equal '(101 100 102 103) (gnosis-test-dashboard--visible-ids)))
      (should (equal '("New" "Suspended" "Suspended" "Suspended")
                     (mapcar (lambda (row) (aref (plist-get row :cells) 6))
                             (romacs-list-shown-rows))))
      (should (equal 100 (gnosis-dashboard--row-id)))
      (should (= 6 (current-column)))
      (should-not gnosis-dashboard--selected-ids))))

(ert-deftest gnosis-dashboard-hardening-sort-nil-hypotheses ()
  "Absent hypotheses and nil list elements contribute no visible text."
  (gnosis-test-with-db
    (cl-loop for id from 1
             for value in '(nil ("Alpha") (nil "Zulu") ("Alpha" nil "Beta" nil) ("nil"))
             do (gnosis-test--add-basic-thema "Question" "Answer" nil nil id)
             (sqlite-execute gnosis-db "UPDATE themata SET hypothesis = ? WHERE id = ?"
                             (list (gnosis-sqlite--serialize value) id)))
    (gnosis-test-dashboard--with-view
      (gnosis-dashboard-view-all-themata)
      (gnosis-dashboard--rows-sort 1)
      (should (equal '("" "Alpha" "Alpha, Beta" "Zulu" "nil")
                     (mapcar (lambda (row) (aref (plist-get row :cells) 2))
                             (romacs-list-shown-rows)))))))

(ert-deftest gnosis-dashboard-hardening-sort-after-bare-link ()
  "Keep bare links and sort subsequent described links by label."
  (gnosis-test-with-db
    (gnosis-test--add-basic-thema "[[id:x]] [[id:z][Alpha]]" "Answer" nil nil 1)
    (gnosis-test--add-basic-thema "[[id:x]] [[id:a][Bravo]]" "Answer" nil nil 2)
    (gnosis-test-dashboard--with-view
      (gnosis-dashboard-view-all-themata)
      (gnosis-dashboard--rows-sort 0)
      (should (equal '("[[id:x]] Alpha" "[[id:x]] Bravo")
                     (mapcar (lambda (row) (aref (plist-get row :cells) 1))
                             (romacs-list-shown-rows)))))))

(ert-deftest gnosis-dashboard-hardening-sort-displayed-text ()
  "Sort the rendered strings even when brackets or trimming change the key."
  (gnosis-test-with-db
    (cl-loop for id from 1
             for question in '("m[0][1] see [[id:x][Label]]" "m[0][1] see Z"
                               "a [[x] y [[id:b][L]]" "a S" "Other")
             for items in '(("\nAlpha" "Beta") ("\n" "Beta") ("[[id:x][ Al]]")
                            ("Aardvark") ("Az"))
             do (gnosis-test--add-basic-thema question items items nil id)
             (gnosis-sqlite-execute gnosis-db "UPDATE themata SET hypothesis = ? WHERE id = ?"
                                    (list items id)))
    (gnosis-test-dashboard--with-view
      (gnosis-dashboard-view-all-themata)
      (dotimes (column 4)
        (let ((cells (lambda ()
                       (mapcar (lambda (row) (aref (plist-get row :cells) (1+ column)))
                               (romacs-list-shown-rows)))))
          (let ((expected (sort (funcall cells) #'string<)))
            (should (= (length expected) 5))
            (romacs-list-rows-sort column)
            (should (equal expected (funcall cells)))
            (romacs-list-rows-sort column)
            (should (equal (reverse expected) (funcall cells)))))))))

(ert-deftest gnosis-dashboard-hardening-sort-link-labels ()
  "Text order follows displayed link labels, including in list cells."
  (gnosis-test-with-db
    (gnosis-test--add-basic-thema "Bravo" "[[id:abc-123][Alpha]]" nil nil 1)
    (gnosis-test--add-basic-thema "[[id:abc-123][Alpha]]" "Bravo" nil nil 2)
    (gnosis-test--add-basic-thema "A[[id:b][l]][[https://example.org][pha]] 2" "(Zulu)" nil nil 3)
    (gnosis-test--add-basic-thema "\"Quoted\"" "Charlie" nil nil 4)
    (gnosis-test-dashboard--with-view
      (let ((romacs-list-rows-limit 2))
        (gnosis-dashboard-view-all-themata)
        (romacs-list-rows-sort 0)
        (romacs-list-rows-first)
        (should (equal '(4 2) (gnosis-dashboard--shown-ids))))
      (romacs-list-rows-grow)
      (should (equal '(4 2 3 1) (gnosis-dashboard--shown-ids)))
      (gnosis-dashboard--goto-id 3)
      (should (equal "Alpha 2" (gnosis-test-dashboard--cell 0)))
      (romacs-list-rows-sort 2)
      (should (equal '(3 1 2 4) (gnosis-dashboard--shown-ids)))
      (romacs-list-rows-sort 2)
      (should (equal '(4 2 1 3) (gnosis-dashboard--shown-ids))))))

(ert-deftest gnosis-dashboard-hardening-sorted-delete-during-append ()
  "Deleting a sorted row keeps the next row selected as the table grows."
  (gnosis-test-with-db
    (let ((ids (mapcar (lambda (question)
                        (gnosis-test--add-basic-thema question "Answer"))
                      '("Charlie" "Alice" "Bob" "Aaron"))))
      (gnosis-test-dashboard--with-view
        (gnosis-dashboard-output-themata ids)
        (romacs-list-rows-sort 0)
        (gnosis-dashboard--goto-id (nth 1 ids))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
          (call-interactively (local-key-binding (kbd "d"))))
        (romacs-list-rows-grow)
        (should (equal '("Keimenon") (gnosis-test-dashboard--sort-key)))
        (should (equal (list (nth 3 ids) (nth 2 ids) (nth 0 ids))
                       (gnosis-test-dashboard--visible-ids)))
        ;; Alice's next row in the ascending list is Bob.
        (should (equal (nth 2 ids) (gnosis-dashboard--row-id)))))))

(ert-deftest gnosis-dashboard-hardening-sorted-all-delete ()
  "A marked row before point shifts the rank of the surviving successor."
  (gnosis-test-with-db
    (cl-loop for id from 1
             for question in '("Bravo" "Delta" "Echo" "Charlie" "Alpha")
             do (gnosis-test--add-basic-thema question "Answer" nil nil id))
    (gnosis-test-dashboard--with-view
      (gnosis-dashboard-view-all-themata)
      (romacs-list-rows-sort 0)
      (dolist (id '(5 4))
        (gnosis-dashboard--goto-id id)
        (gnosis-dashboard-mark-toggle))
      (gnosis-dashboard--goto-id 4)
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (call-interactively (local-key-binding (kbd "d"))))
      (romacs-list-rows-grow)
      (should (equal '(1 2 3) (gnosis-dashboard--shown-ids)))
      (should (equal 2 (gnosis-dashboard--row-id))))))

(defun gnosis-test-dashboard--rank-fixture ()
  "Seed different Keimenon and Answer orders, with ID 4 in the middle by answer."
  (cl-loop for id from 1
           for answer in '("Bravo" "Delta" "Echo" "Charlie" "Alpha")
           do (gnosis-test--add-basic-thema (format "Q%d" (- 6 id)) answer nil nil id)))

(defun gnosis-test-dashboard--delete-pair (before at)
  "Mark BEFORE and AT, then delete both with point on AT."
  (dolist (id (list before at))
    (gnosis-dashboard--goto-id id)
    (gnosis-dashboard-mark-toggle))
  (gnosis-dashboard--goto-id at)
  (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
    (call-interactively (local-key-binding (kbd "d"))))
  (romacs-list-rows-grow))

(ert-deftest gnosis-dashboard-hardening-rank-failed-switch ()
  "A failed page read after sorting cannot replace the displayed Answer ranks."
  (gnosis-test-with-db
    (gnosis-test-dashboard--rank-fixture)
    (gnosis-test-dashboard--with-view
      (gnosis-dashboard-view-all-themata)
      (romacs-list-rows-sort 2)
      (let ((cache gnosis-dashboard--rank-cache)
            (select (symbol-function 'sqlite-select)))
        (should cache)
        (cl-letf (((symbol-function 'sqlite-select)
                   (lambda (db sql &rest args)
                     (if (string-search "json_each" sql)
                         (signal 'sqlite-locked-error '("database is locked"))
                       (apply select db sql args)))))
          (should-error (romacs-list-rows-sort 0) :type 'sqlite-error))
        (should (equal '("Answer") (gnosis-test-dashboard--sort-key)))
        (should (equal '(5 1 4 2 3) (gnosis-dashboard--shown-ids)))
        (should (eq cache gnosis-dashboard--rank-cache)))
      (gnosis-test-dashboard--delete-pair 5 4)
      (should (equal '(1 2 3) (gnosis-dashboard--shown-ids)))
      (should (= 2 (gnosis-dashboard--row-id))))))

(ert-deftest gnosis-dashboard-hardening-rank-format-quit ()
  "An interrupted page leaves the displayed ranks usable for multi-delete."
  (dolist (stage '(gnosis-dashboard--themata-cells romacs-insert-rows))
    (ert-info ((symbol-name stage))
      (gnosis-test-with-db
        (gnosis-test-dashboard--rank-fixture)
        (gnosis-test-dashboard--with-view
          (gnosis-dashboard-view-all-themata)
          (romacs-list-rows-sort 2)
          (gnosis-dashboard--goto-id 4)
          (let ((cache gnosis-dashboard--rank-cache)
                (pos (point)) (text (buffer-string)))
            (should cache)
            (cl-letf (((symbol-function stage) (lambda (&rest _) (signal 'quit nil))))
              (should (eq 'quit (condition-case nil (romacs-list-rows-sort 0) (quit 'quit)))))
            (should (= pos (point)))
            (should (equal-including-properties text (buffer-string)))
            (should (equal '("Answer") (gnosis-test-dashboard--sort-key)))
            (should (eq cache gnosis-dashboard--rank-cache)))
          (gnosis-test-dashboard--delete-pair 5 4)
          (should (equal '(1 2 3) (gnosis-dashboard--shown-ids)))
          (should (= 2 (gnosis-dashboard--row-id))))))))

(ert-deftest gnosis-dashboard-hardening-rank-quit ()
  "Quitting during key generation preserves the old page and permits a retry."
  (gnosis-test-with-db
    (gnosis-test-dashboard--rank-fixture)
    (gnosis-test-dashboard--with-view
      (gnosis-dashboard-view-all-themata)
      (gnosis-dashboard--goto-id 3)
      (let ((text (buffer-string)) (pos (point)) (view (romacs-list-rows-view))
            (cell (symbol-function 'gnosis-dashboard--text-cell)) (count 0))
        (cl-letf (((symbol-function 'gnosis-dashboard--text-cell)
                   (lambda (value)
                     (when (= (cl-incf count) 2) (setq quit-flag t))
                     (funcall cell value))))
          (should (eq 'quit (condition-case nil (romacs-list-rows-sort 0) (quit 'quit)))))
        (should (= count 2))
        (should (equal-including-properties text (buffer-string)))
        (should (equal view (romacs-list-rows-view)))
        (should (= pos (point)))
        (should-not gnosis-dashboard--rank-cache))
      (romacs-list-rows-sort 0)
      (should (equal '(5 4 3 2 1) (gnosis-dashboard--shown-ids)))
      (should (= 3 (gnosis-dashboard--row-id))))))

(ert-deftest gnosis-dashboard-hardening-rank-cached-pages ()
  "Send just each page to SQLite, sorting once until another connection writes."
  (gnosis-test-with-db
    (gnosis-test-dashboard--rank-fixture)
    (gnosis-test-dashboard--with-view
      (gnosis-dashboard-view-all-themata)
      (let ((sorted (symbol-function 'gnosis-dashboard--sorted-ids))
            (json (symbol-function 'gnosis-dashboard--json-ids))
            (sorts 0) pages)
        (cl-letf (((symbol-function 'gnosis-dashboard--sorted-ids)
                   (lambda (&rest args) (cl-incf sorts) (apply sorted args)))
                  ((symbol-function 'gnosis-dashboard--json-ids)
                   (lambda (ids) (push ids pages) (funcall json ids))))
          (let ((romacs-list-rows-limit 2))
            (romacs-list-rows-sort 2)
            (romacs-list-rows-first)
            (should (equal '(5 1) (gnosis-dashboard--shown-ids))))
          (let ((romacs-list-rows-slice 2)) (romacs-list-rows-grow))
          (should (equal '(5 1 4 2 3) (gnosis-dashboard--shown-ids)))
          (should (= sorts 1))
          (should (member '(4 2) pages))
          (should (member '(3) pages))
          (should (seq-every-p (lambda (ids) (<= (length ids) 2)) pages))
          (let ((other (sqlite-open gnosis-test--db-file)))
            (unwind-protect
                (gnosis-sqlite-execute other "UPDATE themata SET answer=? WHERE id=3" '(("A")))
              (sqlite-close other)))
          (should-not (romacs-list-rows-current-p))
          (romacs-list-rows-redraw)
          (romacs-list-rows-grow)
          (should (= sorts 2))
          (should (equal '(3 5 1 4 2) (gnosis-dashboard--shown-ids))))))))

(ert-deftest gnosis-dashboard-hardening-rank-descending-subset ()
  "In descending subsets use display order even when a save delayed redraw."
  (dolist (deferred '(nil t))
    (gnosis-test-with-db
      (gnosis-test-dashboard--rank-fixture)
      (gnosis-test-dashboard--with-view
        (gnosis-dashboard-output-themata '(4 5 3 1))
        (romacs-list-rows-sort 2)
        (romacs-list-rows-sort 2)
        (should (equal '(3 4 1 5) (gnosis-dashboard--shown-ids)))
        (when deferred
          (save-restriction
            (narrow-to-region (point-min) (pos-bol 2))
            (gnosis-dashboard-update-entry 3))
          (should-not gnosis-dashboard--rank-cache))
        (gnosis-test-dashboard--delete-pair 3 4)
        (should (equal '(1 5) (gnosis-dashboard--shown-ids)))
        (should (equal '(5 1) gnosis-dashboard-themata-current-ids))
        (should (= 1 (gnosis-dashboard--row-id)))))))

(ert-deftest gnosis-dashboard-hardening-sorted-native-edit-save ()
  "Edit and save re-sorts changed text and retires the previous source."
  (require 'gnosis-export-import)
  (gnosis-test-with-db
    (let ((ids (mapcar (lambda (question)
                        (gnosis-test--add-basic-thema question "Answer"))
                      '("Charlie" "Alice" "Bob" "Aaron")))
          (register-alist nil)
          (org-id-track-globally nil))
      (unwind-protect
          (gnosis-test-dashboard--with-view
            (gnosis-dashboard-output-themata ids)
            (romacs-list-rows-sort 0)
            (romacs-list-rows-sort 0)
            (gnosis-dashboard--goto-id (car ids))
            (call-interactively (local-key-binding (kbd "RET")))
            (should (derived-mode-p 'gnosis-edit-mode))
            (goto-char (point-min))
            (should (search-forward "Charlie" nil t))
            (replace-match "Aardvark" t t)
            (call-interactively (local-key-binding (kbd "C-c C-c")))
            (should (eq buffer (current-buffer)))
            (should (equal "Aardvark" (gnosis-get 'keimenon 'themata
                                                   `(= id ,(car ids)))))
            (romacs-list-rows-grow)
            (should (equal '("Keimenon" . t) (gnosis-test-dashboard--sort-key)))
            (should (equal (list (nth 2 ids) (nth 1 ids) (nth 3 ids) (car ids))
                           (gnosis-test-dashboard--visible-ids)))
            (should (equal (car ids) (gnosis-dashboard--row-id)))
            (let ((old romacs-list-rows--source))
              (gnosis-dashboard-output-themata (list (nth 2 ids)))
              (should-error (romacs-rows-ask old nil 'first 1 #'ignore) :type 'user-error)
              (should (equal (list (nth 2 ids)) (gnosis-test-dashboard--visible-ids)))))
        (when-let* ((edit (get-buffer "*Gnosis Edit*")))
          (kill-buffer edit))))))

(ert-deftest gnosis-dashboard-hardening-kill-retires-real-timer ()
  "Killing a paged view cancels growth and rejects late delivery."
  (gnosis-test-with-db
    (gnosis-test-dashboard--with-view
      (dotimes (i 160)
        (gnosis-test--add-basic-thema "Question" "Answer" nil nil (1+ i)))
      (gnosis-dashboard-view-all-themata)
      (let ((timer romacs-list-rows--timer)
            (source romacs-list-rows--source))
        (should (timerp timer))
        (kill-buffer buffer)
        (should-not (memq timer timer-idle-list))
        (with-temp-buffer
          (rename-buffer gnosis-dashboard-buffer-name)
          (insert "Unrelated replacement")
          (romacs-list-rows--turn buffer)
          (should-error (romacs-rows-ask source nil 'first 1 #'ignore) :type 'user-error)
          (should (equal "Unrelated replacement" (buffer-string))))))))

(ert-deftest gnosis-dashboard-hardening-multiline-refresh-suspend ()
  "Refresh and row replacement flatten display, not stored answers, hints or tags."
  (gnosis-test-with-db
    (let* ((items (gnosis-anki--parse-cloze-note
                   (concat "{{c1::alpha<br>beta::first<br>hint}} and {{c2::gamma}}"
                           "\x1f")
                   " test " (make-hash-table :test 'equal)
                   (make-hash-table :test 'equal)))
           (buffer (generate-new-buffer " *gnosis-dashboard-multiline*"))
           (gnosis-dashboard-buffer-name (buffer-name buffer)))
      (unwind-protect
          (save-window-excursion
            (gnosis-anki--bulk-insert-chunk
             gnosis-db items '(801 802) (gnosis--today-int) "two\nlines")
            (with-current-buffer buffer (gnosis-dashboard-mode))
            (gnosis-dashboard-output-themata '(801 802))
            (dolist (step '(("g" . 0) ("s" . 1) ("s" . 0)))
              (goto-char (point-min))
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                (call-interactively (local-key-binding (kbd (car step)))))
              (should (equal '(801 802) (gnosis-test-dashboard--visible-ids)))
              (should (= (cdr step) (gnosis-get 'suspended 'scheduler-state
                                               '(= thema-id 801))))
              (should (equal (if (= (cdr step) 1) "Suspended" "New")
                             (gnosis-test-dashboard--cell 5)))
              (should (equal "alpha beta and gamma"
                             (gnosis-test-dashboard--cell 0)))
              (should (equal "first hint" (gnosis-test-dashboard--cell 1)))
              (should (equal "alpha beta" (gnosis-test-dashboard--cell 2)))
              (should (member "two lines"
                              (split-string (gnosis-test-dashboard--cell 3) ", ")))
              (should (equal '("alpha\nbeta")
                             (gnosis-get 'answer 'themata '(= id 801))))
              (should (equal '("first\nhint")
                             (gnosis-get 'hypothesis 'themata '(= id 801))))
              (should (equal '("test" "two\nlines")
                             (sort (gnosis-select 'tag 'thema-tag
                                                  '(= thema-id 801) t)
                                   #'string<)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(provide 'gnosis-test-dashboard-hardening)
;;; gnosis-test-dashboard-hardening.el ends here
