;;; romacs-complete-at-point-tests.el --- Choosing beside text  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Supply just the missing display in batch.  Exercise the command loop,
;; including the package's mode hooks and completion callbacks.

;;; Code:

(require 'ert)
(require 'romacs-complete)

(defmacro romacs-capf-tests--with-source (&rest body)
  (declare (indent 0))
  `(save-window-excursion
     (delete-other-windows)
     (with-temp-buffer
       (switch-to-buffer (current-buffer))
       (let (shown (completion-in-region-function #'romacs-capf--begin)
             (completion-styles '(basic))
             (completion-at-point-functions
              (list (lambda () (list 1 (point) '("alpha" "alpine" "atom"))))))
         (cl-letf (((symbol-function 'romacs-capf--room) (lambda () '(0 0 40 4 1 0)))
                   ((symbol-function 'romacs-popup-show)
                    (lambda (_kind buffer &rest args) (setq shown (cons buffer args))))
                   ((symbol-function 'romacs-popup-hide) (lambda (buffer) (when (eq buffer (car shown)) (setq shown nil)))))
           (unwind-protect (progn ,@body) (romacs-capf-cancel)))))))

(ert-deftest romacs-capf-choose-in-place ()
  (romacs-capf-tests--with-source
    (split-window-right)
    (split-window-below)
    (let ((win (selected-window)) (edges (mapcar #'window-edges (window-list)))
          (source (current-buffer)) exits modes)
      (setq-local romacs-complete--scroll 9 romacs-complete--index 42)
      (add-hook 'completion-in-region-mode-hook
                (lambda () (push (list (current-buffer) completion-in-region-mode) modes)) nil t)
      (setq completion-at-point-functions
            (list (lambda ()
                    (let ((at (point)))
                      (list 1 at (list "alpha" (propertize "alpine" 'item at) "atom")
                            :exit-function
                            (lambda (name status)
                              (push (list (current-buffer) status (get-text-property 0 'item name) at completion-in-region-mode) exits)
                              (insert "!")))))))
      (insert "a")
      (buffer-enable-undo)
      (execute-kbd-macro (kbd "C-M-i l"))
      (should (eq win (selected-window)))
      (should (equal edges (mapcar #'window-edges (window-list))))
      (should completion-in-region-mode)
      (should (= 2 (buffer-local-value 'romacs-complete--total romacs-capf--card)))
      (undo-boundary)
      (use-local-map (make-sparse-keymap))
      (local-set-key [return] #'newline)
      (execute-kbd-macro (vconcat (kbd "C-n") [return]))
      (should (equal (buffer-string) "alpine!"))
      (should (equal exits (list (list source 'finished 3 3 nil))))
      (should (equal modes (list (list source nil) (list source t))))
      (should (equal (list romacs-complete--scroll romacs-complete--index) '(9 42)))
      (undo-boundary)
      (undo)
      (should (equal (buffer-string) "al")))))

(ert-deftest romacs-capf-return-sends-the-line ()
  (romacs-capf-tests--with-source
    (let (sent)
      (use-local-map (make-sparse-keymap))
      (local-set-key (kbd "RET") (lambda () (interactive) (setq sent (buffer-string))))
      (insert "a")
      (execute-kbd-macro (kbd "C-M-i RET"))
      (should (equal sent "a"))
      (should-not completion-in-region-mode))))

(ert-deftest romacs-capf-stale-row ()
  (romacs-capf-tests--with-source
    (insert "a")
    (execute-kbd-macro (kbd "C-M-i C-n"))
    (use-local-map (make-sparse-keymap))
    (local-set-key [f6] (lambda () (interactive) (insert "t") (call-interactively (key-binding (kbd "TAB")))))
    (execute-kbd-macro (kbd "<f6>"))
    (should (equal (buffer-string) "at"))
    (should completion-in-region-mode)
    (execute-kbd-macro (kbd "TAB"))
    (should (equal (buffer-string) "atom"))
    (should-not completion-in-region-mode)))

(ert-deftest romacs-capf-failed-exit ()
  (romacs-capf-tests--with-source
    (setq completion-at-point-functions
          (list (lambda ()
                  (list 1 (point) '("alpha" "atom")
                        :exit-function (lambda (&rest _) (error "Cannot finish"))))))
    (buffer-enable-undo)
    (insert "a")
    (execute-kbd-macro (kbd "C-M-i"))
    (should-error (call-interactively (key-binding (kbd "TAB"))))
    (should-not completion-in-region-mode)
    (should (equal (buffer-string) "a"))))

(ert-deftest romacs-capf-leave ()
  (dolist (key '("<escape>" "C-g" "z" "C-x o" "<f7>" "<f8>"))
    (romacs-capf-tests--with-source
      (split-window-right)
      (use-local-map (make-sparse-keymap))
      (local-set-key [f7] (lambda () (interactive) (kill-buffer (current-buffer))))
      (local-set-key [f8] (lambda () (interactive) (romacs-capf--deleted (selected-frame))))
      (insert "a")
      (execute-kbd-macro (kbd "C-M-i"))
      (should completion-in-region-mode)
      (execute-kbd-macro (kbd key))
      (should-not completion-in-region-mode)
      (should-not romacs-capf--source)
      (should-not shown)
      (should-not (eq (key-binding (kbd "C-n")) #'romacs-capf-next))
      (should-not (memq #'completion-in-region--postch post-command-hook))
      (should-not (memq #'romacs-capf--before pre-command-hook)))))

(ert-deftest romacs-capf-region-lifetime ()
  (romacs-capf-tests--with-source
    (let* ((valid t) (completion-in-region-mode-predicate (lambda () valid)))
      (insert "a")
      (completion-in-region 1 2 '("alpha" "atom"))
      (should shown)
      (setq valid nil)
      (execute-kbd-macro (kbd "C-e"))
      (should-not shown)
      (add-hook 'completion-in-region-mode-hook
                (lambda () (when completion-in-region-mode (completion-in-region-mode -1))) nil t)
      (execute-kbd-macro (kbd "C-M-i"))
      (should-not romacs-capf--source)
      (should-not shown))))

(ert-deftest romacs-capf-help-switch ()
  (romacs-capf-tests--with-source
    (let ((completion-auto-deselect t))
      (insert "a")
      (execute-kbd-macro (kbd "C-M-i"))
      (completion-help-at-point)
      (should-not shown)
      (should (minibuffer--completions-visible))
      (execute-kbd-macro (kbd "C-M-i l"))
      (should shown)
      (should-not (minibuffer--completions-visible))
      (should-not (memq #'completions--after-change after-change-functions)))))

(ert-deftest romacs-capf-moving-field ()
  (romacs-capf-tests--with-source
    (insert "> a")
    (let ((start (copy-marker 3)))
      (setq completion-at-point-functions
            (list (lambda () (list start (point) '("alpha" "atom")))))
      (execute-kbd-macro (kbd "C-M-i C-n"))
      (save-excursion (goto-char 1) (insert "output\n"))
      (execute-kbd-macro (kbd "C-e"))
      (should (= 1 (buffer-local-value 'romacs-complete--index romacs-capf--card)))
      (execute-kbd-macro (kbd "TAB"))
      (should (looking-back "alpha" start)))))

(ert-deftest romacs-capf-one-line ()
  (romacs-capf-tests--with-source
    (cl-letf (((symbol-function 'romacs-capf--room)
               (lambda () (setq romacs-capf--side 'above) '(0 100 40 1 10 2))))
      (insert "a")
      (completion-in-region
       1 2 (lambda (s pred action)
             (if (eq action 'metadata)
                 '(metadata (group-function . (lambda (name transform) (if transform name "Group"))))
               (complete-with-action action '("alpha" "atom") s pred))))
      (should (equal (plist-get (cdr shown) :anchor) '(0 . 86)))
      (should (string-match-p "atom" (with-current-buffer (car shown) (buffer-string))))
      (execute-kbd-macro (kbd "TAB"))
      (should (equal (buffer-string) "atom")))))

(ert-deftest romacs-capf-package-context ()
  (romacs-capf-tests--with-source
    (let* (calls
           (check (lambda (step)
                    (push (list step minibuffer-completion-table minibuffer-completion-predicate) calls)))
           (table (lambda (s pred action)
                    (when (eq action t) (funcall check 'match))
                    (complete-with-action action '("alpha" "atom") s pred)))
           (completion-extra-properties
            (list :annotation-function (lambda (_) (funcall check 'decorate) "")
                  :exit-function (lambda (&rest _) (funcall check 'exit)))))
      (insert "a")
      (completion-in-region 1 2 table #'always)
      (execute-kbd-macro (kbd "TAB"))
      (dolist (step '(match decorate exit))
        (should (equal (cdr (assq step calls)) (list table #'always)))))))

(ert-deftest romacs-capf-interrupted-table ()
  (romacs-capf-tests--with-source
    (let (pending interrupt)
      (insert "a")
      (completion-in-region
       1 2 (lambda (s pred action)
             (if (and interrupt (eq action t)) (progn (setq pending t) nil)
               (complete-with-action action '("alpha" "alpine" "atom") s pred))))
      (setq interrupt t)
      (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) pending)))
        (execute-kbd-macro (kbd "l")))
      (should shown)
      (should completion-in-region-mode)
      (setq interrupt nil)
      (execute-kbd-macro (kbd "p TAB"))
      (should (equal (buffer-string) "alpha")))))

(ert-deftest romacs-capf-directory-before-suffix ()
  (romacs-capf-tests--with-source
    (let ((default-directory (file-name-as-directory (make-temp-file "capf" t))) exits)
      (unwind-protect
          (progn
            (dolist (name '("dirA" "dirB"))
              (make-directory name)
              (write-region "x" nil (concat name "/apple") nil 'silent))
            (setq completion-at-point-functions
                  (list (lambda ()
                          (list 1 (point-max) #'completion-file-name-table
                                :exit-function (lambda (name status) (push (list name status) exits))))))
            (insert "dirA/a")
            (goto-char 4)
            (execute-kbd-macro (kbd "C-M-i"))
            (should completion-in-region-mode)
            (should (equal exits '(("dirA/" exact))))
            (should (equal (buffer-string) "dirA/a"))
            (should (= (point) 6))
            (execute-kbd-macro (kbd "TAB"))
            (should (equal (buffer-string) "dirA/apple")))
        (delete-directory default-directory t)))))

(provide 'romacs-complete-at-point-tests)
;;; romacs-complete-at-point-tests.el ends here
