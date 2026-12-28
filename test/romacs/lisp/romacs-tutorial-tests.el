;;; romacs-tutorial-tests.el --- The Romacs tutorial  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'flyspell)
(require 'romacs-tutorial)
(require 'warm-restart)

(defmacro romacs-tutorial-tests--in (&rest body)
  "Run BODY in a fresh tutorial, then kill it."
  `(save-window-excursion
     (unwind-protect
         (progn (romacs-tutorial t) ,@body)
       (kill-buffer "*Romacs tutorial*"))))

(ert-deftest romacs-tutorial-sections-by-style ()
  (let ((text "Intro\n* All\na\n* Move :emacs:\nb\n* Move :vim:\nc\n"))
    (should (equal (romacs-tutorial--sections text "emacs") '(("All" . "a") ("Move" . "b"))))
    (should (equal (romacs-tutorial--sections text "vim") '(("All" . "a") ("Move" . "c"))))))

(ert-deftest romacs-tutorial-names-real-commands ()
  "Every command it teaches exists."
  (load "romacs-bundled-autoloads" nil t)
  (let ((text (romacs-manual--text "tutorial.org")) (start 0) (count 0))
    (while (string-match romacs-tutorial--markup text start)
      (setq start (match-end 0))
      (when (match-beginning 1)
        (setq count (1+ count))
        (ert-info ((match-string 1 text))
          (should (commandp (intern-soft (match-string 1 text)))))))
    (should (> count 40))))

(ert-deftest romacs-tutorial-is-for-practice ()
  "It shows keys, takes edits, and undo cannot take the text itself."
  (romacs-tutorial-tests--in
   (should (search-forward "C-n moves to the next line" nil t))
   (should-not (save-excursion (goto-char (point-min)) (re-search-forward "[~=][a-z-]+[~=]\\|:vim:" nil t)))
   (should (search-forward "C-c C-c interrupts" nil t))
   (should-not (buffer-modified-p))
   (should-not buffer-undo-list)
   (let ((text (buffer-string)))
     (insert "x")
     (undo-boundary)
     (undo)
     (should (equal (buffer-string) text)))))

(ert-deftest romacs-tutorial-keeps-your-place ()
  "Coming back keeps the practice text; a prefix argument starts again."
  (romacs-tutorial-tests--in
   (insert "mine")
   (romacs-tutorial)
   (should (string-prefix-p "mine" (buffer-string)))
   (romacs-tutorial t)
   (should (string-prefix-p "Start here" (buffer-string)))))

(ert-deftest romacs-tutorial-comes-back-after-a-restart ()
  "Its text and its page do, touched or not, and seen at once or later."
  (dolist (typed '("" "mine"))
    (dolist (unseen '(nil t))
      (let* ((dir (make-temp-file "romacs-tutorial-" t))
             (warm-restart-directory (expand-file-name "images/" dir))
             (process-environment (cons (concat "XDG_STATE_HOME=" dir) process-environment))
             page text image)
        (unwind-protect
            (progn
              (romacs-tutorial-tests--in
               (insert typed)
               (setq page romacs-measure text (buffer-string) image (warm-restart-write))
               (set-buffer-modified-p nil))
              (let ((warm-restart--defer unseen)) (warm-restart-restore-image image))
              (with-current-buffer "*Romacs tutorial*"
                (warm-restart--wake (current-buffer))
                (should (integerp page))
                (should (equal romacs-measure page))
                (should (equal (buffer-string) text))))
          (when-let* ((buffer (get-buffer "*Romacs tutorial*")))
            (with-current-buffer buffer (set-buffer-modified-p nil))
            (kill-buffer buffer))
          (delete-directory dir t))))))

(ert-deftest romacs-tutorial-is-not-spell-checked ()
  (let ((on global-flyspell-mode))
    (unwind-protect
        (progn
          (global-flyspell-mode 1)
          (romacs-tutorial-tests--in (should-not flyspell-mode)))
      (global-flyspell-mode (if on 1 -1)))))

(ert-deftest romacs-tutorial-teaches-vim-keys-to-vim ()
  (require 'evil)
  (unwind-protect
      (progn
        (evil-mode 1)
        (romacs-tutorial-tests--in
         (should (search-forward "You start in Normal state" nil t))
         (should-not (search-forward "yank" nil t))))
    (evil-mode -1)))

;;; romacs-tutorial-tests.el ends here
