;;; romacs-checkpoint-recovery-tests.el --- Checkpoint destinations  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

(require 'cl-lib)
(require 'ert)
(require 'ert-x)
(require 'romacs-checkpoint)
(require 'warm-restart-buffer)
(require 'romacs-checkpoint-test-support)

(ert-deftest romacs-checkpoint-recovery-requests-a-hash-only-when-needed ()
  (let ((record '(:modtime (26000 100) :disk-meta (:size 5 :inode 7) :hash "draft"))
        (same '(:exists t :modtime (26000 100) :size 5 :inode 7))
        (replaced '(:exists t :modtime (26000 100) :size 5 :inode 8)))
    (should (eq (romacs-checkpoint--file-recovery-action t replaced record) 'beside))
    (should (eq (romacs-checkpoint--file-recovery-action nil same record) 'restore-file))
    (should (eq (romacs-checkpoint--file-recovery-action nil replaced record) 'check-hash))
    (should (eq (romacs-checkpoint--file-recovery-action nil same '(:hash "draft")) 'check-hash))
    (should (eq (romacs-checkpoint--file-recovery-action nil replaced '(:name "notes"))
                'conflict-beside))
    (should (eq (romacs-checkpoint--file-recovery-action nil '(:exists t :hash nil) record)
                'conflict-beside))
    (should (eq (romacs-checkpoint--file-recovery-action nil '(:exists t :hash nil) nil)
                'conflict-beside))))

(ert-deftest romacs-checkpoint-recovery-skips-content-read-for-edited-visitor ()
  (ert-with-temp-file file :suffix ".txt" :text "original"
    (let ((visitor (find-file-noselect file))
          (record (list :strategy 'file :file file :hash "draft")))
      (unwind-protect
          (with-current-buffer visitor
            (insert "edits")
            (cl-letf (((symbol-function 'romacs-checkpoint--file-hash)
                       (lambda (&rest _) (ert-fail "Read file despite local edits"))))
              (should (eq (romacs-checkpoint--record-action record) 'beside))))
        (with-current-buffer visitor (set-buffer-modified-p nil))
        (kill-buffer visitor)))))

(ert-deftest romacs-checkpoint-recovery-keeps-a-clean-file-visitor ()
  (ert-with-temp-file file :suffix ".txt" :text "original"
    (let* ((visitor (find-file-noselect file))
           (record (list :name (buffer-name visitor) :id 1 :strategy 'text
                         :directory (file-name-directory file) :mode 'fundamental-mode
                         :point 1 :blob 0 :modified t))
           (buffers (make-hash-table)))
      (unwind-protect
          (let* ((result (romacs-checkpoint--recover-record record ["draft"] buffers))
                 (draft (gethash 1 buffers)))
            (with-current-buffer visitor
              (should (equal buffer-file-name file))
              (should (equal (buffer-string) "original"))
              (should-not (buffer-modified-p))
              (save-buffer))
            (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string)) "original"))
            (should (eq (plist-get result :action) 'beside))
            (should-not (eq draft visitor))
            (with-current-buffer draft
              (should-not buffer-file-name)
              (should (buffer-modified-p))
              (should buffer-offer-save)
              (should (equal (buffer-string) "draft"))))
        (dolist (buffer (list visitor (gethash 1 buffers)))
          (when (buffer-live-p buffer)
            (with-current-buffer buffer (set-buffer-modified-p nil))
            (kill-buffer buffer)))))))

(ert-deftest romacs-checkpoint-recovery-checks-the-owner-of-shared-text ()
  (ert-with-temp-file file :suffix ".txt" :text "original"
    (let* ((visitor (find-file-noselect file))
           (name (generate-new-buffer-name "notes"))
           (record (list :name name :strategy 'text))
           (view (make-indirect-buffer visitor name)))
      (unwind-protect
          (should (eq (romacs-checkpoint--record-action record) 'beside))
        (kill-buffer view)
        (kill-buffer visitor))
      (with-temp-buffer
        (rename-buffer name)
        (should (eq (romacs-checkpoint--record-action record) 'restore-text))))))

(defun romacs-checkpoint-recovery-tests--visit-link (link &optional before-capture)
  "Visit LINK, edit, call BEFORE-CAPTURE if given, then capture and close."
  (let* ((find-file-visit-truename nil)
         (visitor (find-file-noselect link)))
    (unwind-protect
        (with-current-buffer visitor
          (should (equal buffer-file-name link))
          (insert "draft")
          (when before-capture (funcall before-capture))
          (romacs-checkpoint--disk-meta
           (list :strategy 'file :file buffer-file-name :modtime (visited-file-modtime)
                 :hash (buffer-hash))))
      (with-current-buffer visitor (set-buffer-modified-p nil))
      (kill-buffer visitor))))

(ert-deftest romacs-checkpoint-recovery-restores-unchanged-link-target ()
  (ert-with-temp-directory dir :suffix "-checkpoint"
    (let ((target (expand-file-name "target" dir)) (link (expand-file-name "link" dir)))
      (with-temp-file target (insert "original"))
      (make-symbolic-link target link)
      (set-file-times target '(26000 100))
      (let ((record (romacs-checkpoint-recovery-tests--visit-link link)))
        (should (eq (romacs-checkpoint--record-action record) 'restore-file))))))

(defun romacs-checkpoint-recovery-tests--replace-target (target)
  "Replace TARGET with another eight-byte file of the same timestamp."
  (let ((replacement (make-temp-file (concat target "-") nil nil "replaced")))
    (set-file-times replacement (file-attribute-modification-time (file-attributes target)))
    (rename-file replacement target t)))

(ert-deftest romacs-checkpoint-recovery-detects-link-target-replaced-before-capture ()
  (ert-with-temp-directory dir :suffix "-checkpoint"
    (let ((target (expand-file-name "target" dir)) (link (expand-file-name "link" dir)))
      (with-temp-file target (insert "original"))
      (make-symbolic-link target link)
      (let ((record (romacs-checkpoint-recovery-tests--visit-link
                     link (lambda () (romacs-checkpoint-recovery-tests--replace-target target)))))
        (should (eq (romacs-checkpoint--record-action record) 'conflict-beside))
        (should-not (plist-get record :disk-meta))))))

(ert-deftest romacs-checkpoint-recovery-detects-changed-link-target ()
  (ert-with-temp-directory dir :suffix "-checkpoint"
    (let ((target (expand-file-name "target" dir)) (link (expand-file-name "link" dir)))
      (with-temp-file target (insert "original"))
      (make-symbolic-link target link)
      (set-file-times target (file-attribute-modification-time (file-attributes link)))
      (let ((record (romacs-checkpoint-recovery-tests--visit-link link)))
        (romacs-checkpoint-recovery-tests--replace-target target)
        (should (eq (romacs-checkpoint--record-action record) 'conflict-beside))))))

(ert-deftest romacs-checkpoint-recovery-conflict-keeps-file-coding ()
  "Saving the recovered copy preserves its encoding and line endings."
  (pcase-dolist (`(,coding ,edit ,expected)
                 '((iso-latin-1-dos "été" iso-latin-1-dos)
                   (utf-16le-with-signature-dos "Ω" utf-16le-with-signature-dos)
                   (iso-latin-1-dos "Ω" utf-8-dos)))
    (rct--with
      (let* ((file (let ((coding-system-for-write coding)) (rct--file "draft.txt" "café\n")))
             (visitor (let ((coding-system-for-read coding)) (find-file-noselect file)))
             (copy (expand-file-name "copy.txt" rct-root)))
        (with-current-buffer visitor (goto-char (point-max)) (insert edit "\n"))
        (rct--crash)
        (rct--forget visitor)
        (rct--file "draft.txt" "different\n")
        (romacs-checkpoint-recover)
        (with-current-buffer "draft.txt (recovered)" (write-file copy))
        (should (equal (rct--bytes file) "different\n"))
        (should (equal (rct--bytes copy)
                       (encode-coding-string (concat "café\n" edit "\n") expected)))))))

(defun romacs-checkpoint-recovery-tests--archive-image (file mode text &optional unibyte)
  "An image as d1592632d2 wrote it, carrying TEXT for FILE."
  (let* ((image (expand-file-name "listing.image" rct-root))
         (disk (romacs-checkpoint--disk-state file)))
    (with-temp-buffer
      (when unibyte (set-buffer-multibyte nil))
      (insert text)
      (let ((record (list :id "old" :name (file-name-nondirectory file) :mode mode
                          :directory default-directory :point 37
                          :coding (if (member (file-name-extension file) '("zip" "jar"))
                                      'no-conversion-multibyte 'no-conversion)
                          :strategy 'file :hash (buffer-hash) :size (buffer-size)
                          :modified t :typed t :unibyte unibyte :file file :blob 0
                          :modtime (plist-get disk :modtime)
                          :disk-meta (list :size (plist-get disk :size) :inode (plist-get disk :inode)))))
        (romacs--session-image-settle
         (romacs--session-image-write
          image (warm-restart--print (list :schema warm-restart--schema :transcripts t :buffers (list record)))
          (list (current-buffer))) 30)))
    image))

(defun romacs-checkpoint-recovery-tests--rollback ()
  "A rollback can leave the complete edited tar in a tar-mode record."
  (rct--with
    (require 'tar-mode)
    (let* ((default-directory (file-name-as-directory rct-root))
           (warm-restart-directory (expand-file-name "restart/"))
           (end (make-string (* 19 512) 0))
           (file (rct--file "edited.tar" (make-string 10240 0)))
           (bytes (concat (tar-header-serialize (tar-new-regular-file-header "new" 0) t) end)))
      (warm-restart-restore-image (romacs-checkpoint-recovery-tests--archive-image file 'tar-mode bytes t))
      (should (get-file-buffer file))
      (with-current-buffer (get-file-buffer file)
        (should (eq major-mode 'tar-mode))
        (save-buffer))
      (should (equal (rct--bytes file) bytes)))))

(ert-deftest romacs-checkpoint-recovery-never-saves-a-listing-over-the-archive ()
  ;; A failed tar parse left the same listing in Fundamental mode in the next image.
  (pcase-dolist (`(,path ,name ,mode . ,flags)
                 '((checkpoint "a.tar" tar-mode) (restart "a.tar.gz" tar-mode)
                   (deferred "a.tar" fundamental-mode) (checkpoint "a.tar.gz" fundamental-mode)
                   (restart "a.zip" archive-mode) (checkpoint "a.zip" fundamental-mode)
                   (restart "a.txz" fundamental-mode) (restart "a.jar" fundamental-mode)
                   (restart "a.zip" archive-mode bytes) (checkpoint "a.tar" tar-mode bytes)))
    (rct--with
      (let* ((default-directory (file-name-as-directory rct-root))
             (warm-restart-directory (expand-file-name "restart/"))
             (zip (member (file-name-extension name) '("zip" "jar")))
             (listing (if zip (concat "M    Mode     Si       Date&time         Filename\n"
                                      "- ----------  --  --------------------  ----------------\nPK\3\4")
                        " -rw-------  author/staff        31 a\n"))
             (file (rct--file name (if zip (concat "PK\5\6" (make-string 18 0)) (make-string 1024 0))))
             (bytes (rct--bytes file))
             (image (romacs-checkpoint-recovery-tests--archive-image file mode listing (and flags t)))
             (warm-restart--defer (eq path 'deferred)))
        (when (and (not (eq path 'restart)) (eq mode 'fundamental-mode))
          (set-file-times file (time-subtract (current-time) 60)))
        (if (eq path 'checkpoint)
            (romacs-checkpoint--recover-image (romacs-checkpoint--image image))
          (warm-restart-restore-image image))
        (let ((copy (expand-file-name "listing.txt"))
              (buffer (seq-find (lambda (b) (with-current-buffer b (equal (buffer-string) listing))) (buffer-list))))
          (should buffer)
          (warm-restart--wake buffer)
          (with-current-buffer buffer
            (let ((visited buffer-file-name) (notice header-line-format))
              (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) copy)))
                (save-buffer))
              (should (equal (rct--bytes file) bytes))
              (should-not visited)
              (should-not (get-file-buffer file))
              (should (string-search "listing" notice))
              (should (file-exists-p copy))))))))
  (romacs-checkpoint-recovery-tests--rollback))

(ert-deftest romacs-checkpoint-recovery-unibyte-edit-of-utf-16 ()
  "Writing a recovered byte buffer as UTF-16 would replace high bytes with spaces."
  (rct--with
    (let* ((coding 'utf-16le-with-signature-dos)
           (file (let ((coding-system-for-write coding)) (rct--file "draft.txt" "δοκιμή\n")))
           (visitor (let ((coding-system-for-read coding)) (find-file-noselect file)))
           (copy (expand-file-name "copy.bin" rct-root))
           (bytes (with-current-buffer visitor
                    (toggle-enable-multibyte-characters)
                    (insert (unibyte-string 0 255 10))
                    (buffer-string))))
      (rct--crash)
      (rct--forget visitor)
      (rct--file "draft.txt" "changed\n")
      (romacs-checkpoint-recover)
      (with-current-buffer "draft.txt (recovered)" (write-file copy))
      (should (equal (rct--bytes copy) bytes))
      (should (equal (rct--bytes file) "changed\n")))))

(ert-deftest romacs-checkpoint-recovery-saved-raw-bytes ()
  "Only a literal visit skips decompression and line-ending conversion."
  (dolist (coding '(no-conversion literal raw-text-dos raw-text-mac))
    (rct--with
      (let* ((bytes (unibyte-string 0 255 13 10))
             (name (if (memq coding '(no-conversion literal)) "raw.bin.gz" "raw.bin"))
             (file (let ((coding-system-for-write 'no-conversion)) (rct--file name bytes)))
             (literal (eq coding 'literal))
             (visitor (let ((coding-system-for-read (unless literal coding)))
                        (find-file-noselect file nil literal))))
        (with-current-buffer visitor
          (set-buffer-multibyte nil)
          (goto-char (point-max))
          (insert "edited\n")
          (rct--crash)
          (save-buffer))
        (rct--forget visitor)
        (let ((result (car (romacs-checkpoint-recover))))
          (should (eq (plist-get (car (plist-get result :records)) :action) 'already-saved))
          (should-not (get-buffer (concat name " (recovered)"))))))))

;;; romacs-checkpoint-recovery-tests.el ends here
