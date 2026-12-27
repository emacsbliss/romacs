;;; warm-restart-secrets-tests.el --- No secret reaches an image -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Text marked `romacs-secret' is starred wherever data that is carried
;; can hold it, and what holds it here stays as it is.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'warm-restart)

(defvar warm-restart-secrets-tests--local nil "A package's data, carried with its buffer.")

(defun warm-restart-secrets-tests--secret () (propertize "UNIQUESECRET" 'romacs-secret t))

(defun warm-restart-secrets-tests--holders ()
  "A secret in each container an image carries, as (NAME . VALUE)."
  (let ((secret #'warm-restart-secrets-tests--secret))
    (list (cons 'list (list "a" (funcall secret) 'b))
          (cons 'pair (cons "a" (funcall secret)))
          (cons 'vector (vector "a" (vector (funcall secret))))
          (cons 'table-value (let ((table (make-hash-table :test #'equal))) (puthash "k" (list (funcall secret)) table) table))
          (cons 'table-key (let ((table (make-hash-table :test #'equal))) (puthash (funcall secret) "v" table) table))
          (cons 'property (propertize "a" 'hint (vector (funcall secret)))))))

(defmacro warm-restart-secrets-tests--with (&rest body)
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (make-temp-file "romacs-wr-secrets-" t)))
          (warm-restart-directory (expand-file-name "images/" dir))
          (romacs-checkpoint-directory (expand-file-name "checkpoints/" dir))
          (romacs-checkpoint--owner-pid nil) (romacs-checkpoint--file nil)
          (romacs-checkpoint--last-signature nil) (romacs-checkpoint--last-ids nil)
          (register-alist nil) (warm-restart-image-part-functions nil)
          (buffer (generate-new-buffer "wrs-notes")))
     (unwind-protect
         (progn (with-current-buffer buffer (text-mode) (buffer-enable-undo) (insert "typed notes"))
                ,@body)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-directory dir t))))

(defun warm-restart-secrets-tests--bytes (file)
  (with-temp-buffer (insert-file-contents-literally file) (buffer-string)))

(defun warm-restart-secrets-tests--command (answer &optional hook command)
  "Answer the restart command with ANSWER and stop before writing its image."
  (let ((noninteractive nil)
        (warm-restart-before-handover-functions (and hook (list hook))))
    (cl-letf (((symbol-function 'read-char-choice) answer)
              ((symbol-function 'warm-restart--write) (lambda (&rest _) (throw 'writing t))))
      (catch 'writing (call-interactively (or command #'romacs-restart))))))

(defun warm-restart-secrets-tests--request ()
  "Give a forced request its first idle look."
  (let ((warm-restart--request nil) (warm-restart-last-result nil)
        (warm-restart-obstacle-functions nil))
    (unwind-protect
        (cl-letf (((symbol-function 'current-idle-time) (lambda () '(0 10 0 0))))
          (warm-restart-request :force t)
          (warm-restart--request-check warm-restart--request)
          (plist-get (warm-restart-request-state) :obstacles))
      (warm-restart-cancel))))

(ert-deftest warm-restart-asks-before-leaving-out-an-encrypted-file ()
  (warm-restart-secrets-tests--with
    (with-current-buffer buffer (setq buffer-file-name (expand-file-name "notes.gpg" dir)))
    (let ((prompts nil))
      (should-error
       (warm-restart-secrets-tests--command
        (lambda (prompt &rest _) (push prompt prompts) (if (cdr prompts) ?c ?d))
        (lambda () (with-current-buffer buffer (insert "later edit"))))
       :type 'user-error)
      (should (= (length prompts) 2))
      (dolist (prompt prompts) (should (string-search (buffer-name buffer) prompt)))
      (setq prompts nil)
      (should (warm-restart-secrets-tests--command
               (lambda (prompt &rest _) (push prompt prompts) (if (cdr prompts) ?c ?d))))
      (should (= (length prompts) 1)))))

(ert-deftest warm-restart-asks-before-starring-pasted-text ()
  (warm-restart-secrets-tests--with
    (with-current-buffer buffer
      (set-visited-file-name (expand-file-name "notes.txt" dir))
      (insert (warm-restart-secrets-tests--secret))
      (narrow-to-region 1 4))
    (let (prompts)
      (should (warm-restart-secrets-tests--command
               (lambda (prompt &rest _) (push prompt prompts) ?s)))
      (should (= (length prompts) 1))
      (should (string-search (buffer-name buffer) (car prompts)))
      (should (string-search "UNIQUESECRET" (warm-restart-secrets-tests--bytes (buffer-file-name buffer))))
      (should-not (warm-restart-secrets-tests--request)))))

(ert-deftest warm-restart-force-waits-for-an-encrypted-file ()
  (warm-restart-secrets-tests--with
    (with-current-buffer buffer (setq buffer-file-name (expand-file-name "notes.gpg" dir)))
    (should (seq-some (lambda (why) (string-search (buffer-name buffer) why))
                      (warm-restart-secrets-tests--request)))))

(ert-deftest warm-restart-force-waits-for-pasted-secrets ()
  (warm-restart-secrets-tests--with
    (with-current-buffer buffer (insert (warm-restart-secrets-tests--secret)))
    (should (seq-some (lambda (why) (string-search (buffer-name buffer) why))
                      (warm-restart-secrets-tests--request)))))

(defvar romacs-server-name)

(ert-deftest warm-restart-refuses-text-left-out-while-writing ()
  (warm-restart-secrets-tests--with
    (let ((romacs-server-name "wrs")
          (warm-restart-image-part-functions
           (list (lambda () (with-current-buffer buffer (setq-local warm-restart-left-out t)) nil))))
      (with-temp-file (warm-restart-pending-file romacs-server-name) (insert "previous"))
      (cl-letf (((symbol-function 'romacs-restart--spawn) (lambda (_) (ert-fail "Started despite late loss"))))
        (let ((err (should-error (romacs-restart t) :type 'user-error)))
          (should (string-search (buffer-name buffer) (error-message-string err)))))
      (should (equal "previous" (warm-restart-secrets-tests--bytes (warm-restart-pending-file romacs-server-name)))))))

(ert-deftest warm-restart-needs-no-answer-for-views-or-saved-files ()
  (warm-restart-secrets-tests--with
    (with-current-buffer buffer
      (set-visited-file-name (expand-file-name "saved.txt" dir))
      (save-buffer)
      (setq-local warm-restart-left-out t))
    (with-temp-buffer
      (rename-buffer "*wr-generated*" t)
      (insert (warm-restart-secrets-tests--secret))
      (special-mode)
      (setq-local warm-restart-regenerable t)
      (should (warm-restart-secrets-tests--command (lambda (&rest _) (ert-fail "Asked about a view"))))
      (should-not (warm-restart-secrets-tests--request)))))

(ert-deftest warm-restart-asks-once-for-a-kept-out-file-and-its-view ()
  (warm-restart-secrets-tests--with
    (with-current-buffer buffer
      (set-visited-file-name (expand-file-name "private.txt" dir))
      (setq-local warm-restart-left-out t))
    (with-current-buffer (make-indirect-buffer buffer "wrs-view") (insert "typed"))
    (let ((obstacles (warm-restart-secrets-tests--request)) prompts)
      (should (warm-restart-secrets-tests--command
               (lambda (prompt &rest _) (push prompt prompts) (if (cdr prompts) ?c ?s))))
      (should (= (length prompts) 1))
      (should (string-search (buffer-name buffer) (car prompts)))
      (should-not (buffer-modified-p buffer))
      (should (= (length obstacles) 1))
      (should (string-search (buffer-name buffer) (car obstacles))))))

(ert-deftest warm-restart-reports-the-editable-view-of-a-kept-out-read-only-base ()
  (warm-restart-secrets-tests--with
    (with-current-buffer buffer
      (special-mode)
      (setq-local warm-restart-left-out t))
    (with-current-buffer (make-indirect-buffer buffer "wrs-editable")
      (insert "typed in the view")
      (let ((obstacles (warm-restart-secrets-tests--request)))
        (should (= (length obstacles) 1))
        (should (string-search (buffer-name) (car obstacles)))))))

(ert-deftest warm-restart-skips-buffers-killed-during-a-question ()
  (dolist (kill-current '(nil t))
    (warm-restart-secrets-tests--with
      (with-current-buffer buffer (setq-local warm-restart-left-out t))
      (with-temp-buffer
        (rename-buffer "wrs-other" t)
        (insert "also typed")
        (setq-local warm-restart-left-out t)
        (let ((other (current-buffer)) prompts)
          (should
           (warm-restart-secrets-tests--command
            (lambda (prompt &rest _)
              (push prompt prompts)
              (if (cdr prompts) ?d
                (let* ((named (if (string-search (buffer-name buffer) prompt) buffer other))
                       (next (if (eq named buffer) other buffer)))
                  (kill-buffer (if kill-current named next)))
                (if kill-current ?s ?d)))))
          (should (= (length prompts) (if kill-current 2 1))))))))

(ert-deftest warm-restart-replans-after-saving-at-handover ()
  (warm-restart-secrets-tests--with
    (with-current-buffer buffer
      (set-visited-file-name (expand-file-name "first.txt" dir))
      (save-buffer)
      (setq-local warm-restart-left-out t))
    (with-temp-buffer
      (rename-buffer "wrs-later" t)
      (setq-local warm-restart-left-out t)
      (let ((later (current-buffer)) prompts)
        (should (warm-restart-secrets-tests--command
                 (lambda (prompt &rest _)
                   (push prompt prompts)
                   (if (cdr prompts) ?d
                     (with-current-buffer later (insert "typed during save"))
                     ?s))
                 (lambda () (with-current-buffer buffer (insert "typed during handover")))))
        (should (= (length prompts) 2))
        (should (string-search (buffer-name later) (car prompts)))))))

(ert-deftest warm-restart-emacs-command-offers-the-same-choice ()
  (warm-restart-secrets-tests--with
    (with-current-buffer buffer (setq-local warm-restart-left-out t))
    (let (question)
      (should (warm-restart-secrets-tests--command
               (lambda (prompt &rest _) (setq question prompt) ?d) nil #'restart-emacs))
      (should (string-search (buffer-name buffer) question)))))

(ert-deftest warm-restart-approval-follows-redaction-not-fontification ()
  (warm-restart-secrets-tests--with
    (with-current-buffer buffer (insert (warm-restart-secrets-tests--secret)))
    (dolist (property '(face romacs-secret))
      (let (prompts)
        (should (warm-restart-secrets-tests--command
                 (lambda (prompt &rest _) (push prompt prompts) ?d)
                 (lambda ()
                   (with-current-buffer buffer
                     (with-silent-modifications (put-text-property 1 4 property 'bold))))))
        (should (= (length prompts) (if (eq property 'face) 1 2)))))))

(ert-deftest warm-restart-ignores-internal-kept-out-buffers ()
  (with-temp-buffer
    (setq-local warm-restart-left-out t)
    (insert "private staging text")
    (should (warm-restart-secrets-tests--command (lambda (&rest _) (ert-fail "Asked about staging"))))
    (should-not (warm-restart-secrets-tests--request))))

(ert-deftest warm-restart-secrets-in-any-container-are-starred ()
  (pcase-dolist (`(,name . ,value) (warm-restart-secrets-tests--holders))
    (ert-info ((format "%s" name))
      (let ((before (prin1-to-string value)))
        (warm-restart-secrets-tests--with
          (set-register ?a value)
          (with-current-buffer buffer
            (setq-local desktop-locals-to-save (append '(warm-restart-secrets-tests--local desktop-locals-to-save)
                                                       (default-value 'desktop-locals-to-save)))
            (setq-local warm-restart-secrets-tests--local value)
            (push (list 'apply #'ignore value) buffer-undo-list)
            (push (cons nil (list 'hint value 1 5)) buffer-undo-list))
          (let ((warm-restart-image-part-functions (list (lambda () (cons 'wrs-part value)))))
            (dolist (file (list (warm-restart-write) (plist-get (romacs-checkpoint-now) :file)))
              (should-not (string-search "UNIQUESECRET" (warm-restart-secrets-tests--bytes file)))
              ;; Carried, but for its secret.
              (let* ((form (car (warm-restart--read file)))
                     (record (cl-find "wrs-notes" (plist-get form :buffers)
                                      :key (lambda (r) (plist-get r :name)) :test #'equal)))
                (should (assq 'warm-restart-secrets-tests--local (plist-get record :locals)))
                (unless (plist-get form :checkpoint)
                  (should (assq ?a (plist-get form :registers)))
                  (should (assq 'wrs-part (plist-get form :parts))))))))
        (should (equal (prin1-to-string value) before))))))

(ert-deftest warm-restart-secrets-a-circular-register-is-carried ()
  (warm-restart-secrets-tests--with
    (let ((ring (list 1 (warm-restart-secrets-tests--secret))))
      (setcdr (cdr ring) ring)
      (set-register ?c ring)
      (let ((carried (alist-get ?c (plist-get (car (warm-restart--read (warm-restart-write))) :registers))))
        (should (equal (list (nth 0 carried) (nth 1 carried)) (list 1 (make-string 12 ?*))))
        (should (eq (nthcdr 2 carried) carried))))))

(ert-deftest warm-restart-secrets-in-circular-data-are-starred ()
  (let* ((secret (warm-restart-secrets-tests--secret)) (shared (vector secret "b"))
         (ring (list "a" shared shared)))
    (setcdr (last ring) ring)
    (aset shared 1 ring)
    (dolist (keep '(nil t))
      (let ((copy (warm-restart--strip ring keep)))
        (should (equal (aref (nth 1 copy) 0) (make-string 12 ?*)))
        (should (eq (nth 1 copy) (nth 2 copy)))
        (should (eq (nthcdr 3 copy) copy))
        (should (eq (aref (nth 1 copy) 1) copy))))
    (should (equal-including-properties (aref shared 0) (warm-restart-secrets-tests--secret)))))

(ert-deftest warm-restart-secrets-data-without-one-is-not-copied ()
  (let ((value (list "a" (vector 1 (propertize "b" 'face 'bold)) (make-hash-table))))
    (should (eq (warm-restart--strip value t) value)))
  ;; A register's strings lose their properties all the same.
  (should (equal-including-properties (warm-restart--strip (vector (propertize "b" 'face 'bold))) ["b"])))

;; `print-secrets' is what stars these: nothing looks into them before the print.
(ert-deftest warm-restart-secrets-a-buffer-s-name-is-starred ()
  (warm-restart-secrets-tests--with
    (with-current-buffer buffer
      (rename-buffer (concat "wrs-" (warm-restart-secrets-tests--secret)))
      (setq default-directory (concat dir (warm-restart-secrets-tests--secret) "/")))
    (dolist (file (list (warm-restart-write) (plist-get (romacs-checkpoint-now) :file)))
      (should-not (string-search "UNIQUESECRET" (warm-restart-secrets-tests--bytes file)))
      (let ((records (plist-get (car (warm-restart--read file)) :buffers)))
        (should (cl-find (concat "wrs-" (make-string 12 ?*)) records :key (lambda (r) (plist-get r :name)) :test #'equal))))))

;; Two names that differ only in their secret are one name starred.
(ert-deftest warm-restart-secrets-names-starred-alike-lose-no-text ()
  (warm-restart-secrets-tests--with
    (let ((texts '("first text" "second text")) (names '("AAAA" "BBBB")) file)
      (cl-flet ((ours () (seq-filter (lambda (b) (string-prefix-p "wrs-twin-" (buffer-name b))) (buffer-list)))
                (discard (b) (with-current-buffer b (set-buffer-modified-p nil)) (kill-buffer b)))
        (unwind-protect
            (progn
              (cl-mapc (lambda (name text)
                         (with-current-buffer (generate-new-buffer "wrs-twin")
                           (text-mode) (insert text)
                           (rename-buffer (concat "wrs-twin-" (propertize name 'romacs-secret t)))))
                       names texts)
              (setq file (warm-restart-write))
              (mapc #'discard (ours))
              (warm-restart-restore-image file)
              (should (equal (sort (mapcar (lambda (b) (with-current-buffer b (buffer-string))) (ours)) #'string<) texts)))
          (mapc #'discard (ours)))))))

(ert-deftest warm-restart-secrets-a-file-visited-by-a-marked-name-comes-back ()
  ;; Its path pasted from a decrypted buffer is marked, and names a file all the same.
  (warm-restart-secrets-tests--with
    (let ((path (expand-file-name "plan.txt" dir)) visiting
          ;; Under HOME the name is abbreviated and expanded anew, without the mark.
          (abbreviated-home-dir "\\`\\'."))
      (write-region "on disk\n" nil path nil 'silent)
      (unwind-protect
          (progn
            (setq visiting (find-file-noselect (propertize path 'romacs-secret t)))
            (with-current-buffer visiting
              (should (warm-restart--secret-p buffer-file-name))
              (set-register ?p (copy-marker 3)))
            (let ((form (car (warm-restart--read (warm-restart-write)))))
              (should (cl-find path (plist-get form :buffers) :key (lambda (r) (plist-get r :file)) :test #'equal))
              (should (equal (alist-get ?p (plist-get form :registers)) (list 'file-query path 3))))
            (with-current-buffer visiting (goto-char (point-max)) (insert "typed"))
            (dolist (file (list (warm-restart-write) (plist-get (romacs-checkpoint-now) :file)))
              (should (cl-find path (plist-get (car (warm-restart--read file)) :buffers)
                               :key (lambda (r) (plist-get r :file)) :test #'equal))))
        (when visiting (with-current-buffer visiting (set-buffer-modified-p nil)) (kill-buffer visiting))))))

(ert-deftest warm-restart-secrets-what-else-marked-text-carries-is-left-out ()
  ;; org-crypt puts a checksum of the text on it, a link its address.
  (let ((value (list (propertize "UNIQUESECRET" 'romacs-secret t 'org-crypt-checksum "CHECKSUM"
                                 'htmlize-link '(:uri "UNIQUESECRET")))))
    (warm-restart-secrets-tests--with
      (with-current-buffer buffer
        (setq-local desktop-locals-to-save (append '(warm-restart-secrets-tests--local desktop-locals-to-save)
                                                   (default-value 'desktop-locals-to-save)))
        (setq-local warm-restart-secrets-tests--local value)
        (push (list 'apply #'ignore value) buffer-undo-list))
      (let ((warm-restart-image-part-functions (list (lambda () (cons 'wrs-part value)))))
        (dolist (file (list (warm-restart-write) (plist-get (romacs-checkpoint-now) :file)))
          (let ((bytes (warm-restart-secrets-tests--bytes file)))
            (should (string-search (make-string 12 ?*) bytes))
            (should-not (string-search "UNIQUESECRET" bytes))
            (should-not (string-search "CHECKSUM" bytes))))))))

;; Its stars are data, whatever its properties held.
(ert-deftest warm-restart-secrets-marked-text-with-a-marker-on-it-is-carried ()
  (warm-restart-secrets-tests--with
    (with-current-buffer buffer
      (let ((value (list "a" (propertize "UNIQUESECRET" 'romacs-secret t 'at (point-marker)))))
        (setq-local desktop-locals-to-save (append '(warm-restart-secrets-tests--local desktop-locals-to-save)
                                                   (default-value 'desktop-locals-to-save)))
        (setq-local warm-restart-secrets-tests--local value)
        (push (list 'apply #'ignore value) buffer-undo-list)))
    (dolist (file (list (warm-restart-write) (plist-get (romacs-checkpoint-now) :file)))
      (let ((record (cl-find "wrs-notes" (plist-get (car (warm-restart--read file)) :buffers)
                             :key (lambda (r) (plist-get r :name)) :test #'equal)))
        (should (equal (alist-get 'warm-restart-secrets-tests--local (plist-get record :locals)) (list "a" (make-string 12 ?*))))
        (should-not (plist-get record :undo-cut))))))

;; Whether text is secret is its own doing, never the current buffer's.
(ert-deftest warm-restart-secrets-no-alias-or-default-marks-text ()
  (warm-restart-secrets-tests--with
    (let ((data (list (propertize "OPENDATA" 'hidden t) (warm-restart-secrets-tests--secret)))
          (kill-ring (list (propertize "OPENKILL" 'hidden t))) (kill-ring-yank-pointer nil))
      (set-register ?o (propertize "OPENREGISTER" 'hidden t))
      (cl-flet ((locally () (setq-local char-property-alias-alist '((romacs-secret hidden)) default-text-properties '(romacs-secret t))))
        (with-current-buffer buffer
          (locally)
          (insert (propertize "OPENTEXT" 'hidden t))
          (setq-local desktop-locals-to-save (append '(warm-restart-secrets-tests--local desktop-locals-to-save)
                                                     (default-value 'desktop-locals-to-save)))
          (setq-local warm-restart-secrets-tests--local data)
          ;; With a marker on it, only its being a secret would make it data.
          (push (list 'apply #'ignore (propertize "OPENUNDO" 'hidden t 'at (point-marker))) buffer-undo-list))
        (dolist (from (list buffer (current-buffer)))
          (with-temp-buffer
            (when (eq from buffer) (locally))
            (should-not (romacs-secret-string-p (car data)))
            (should (romacs-secret-string-p (cadr data)))
            (should (equal (warm-restart-redacted (apply #'concat data)) (concat "OPENDATA" (make-string 12 ?*))))
            (dolist (file (list (warm-restart-write) (plist-get (romacs-checkpoint-now) :file)))
              (let* ((form (car (warm-restart--read file))) (bytes (warm-restart-secrets-tests--bytes file))
                     (record (cl-find "wrs-notes" (plist-get form :buffers) :key (lambda (r) (plist-get r :name)) :test #'equal)))
                (should-not (string-search "UNIQUESECRET" bytes))
                (should (string-search "typed notesOPENTEXT" bytes))
                (should (equal (alist-get 'warm-restart-secrets-tests--local (plist-get record :locals))
                               (list "OPENDATA" (make-string 12 ?*))))
                (should (plist-get record :undo-cut))
                (unless (plist-get form :checkpoint)
                  (should (equal (plist-get form :kill-ring) '("OPENKILL")))
                  (should (equal (alist-get ?o (plist-get form :registers)) "OPENREGISTER")))))))))))

(provide 'warm-restart-secrets-tests)
;;; warm-restart-secrets-tests.el ends here
