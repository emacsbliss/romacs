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
       (let ((completion-in-region-function #'romacs-capf--begin)
             (completion-styles '(basic))
             (completion-at-point-functions
              (list (lambda () (list 1 (point) '("alpha" "alpine" "atom"))))))
         (cl-letf (((symbol-function 'romacs-capf--room) (lambda () '(0 0 40 4 1 0)))
                   ((symbol-function 'romacs-popup-show) #'always))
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
                              (push (list (current-buffer) status (get-text-property 0 'item name)) exits)
                              (insert "!")))))))
      (insert "a")
      (buffer-enable-undo)
      (execute-kbd-macro (kbd "C-M-i l"))
      (should (eq win (selected-window)))
      (should (equal edges (mapcar #'window-edges (window-list))))
      (should completion-in-region-mode)
      (should (= 2 (buffer-local-value 'romacs-complete--total romacs-capf--card)))
      (undo-boundary)
      (execute-kbd-macro (kbd "C-n RET"))
      (should (equal (buffer-string) "alpine!"))
      (should (equal exits (list (list source 'finished 3))))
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
      (should-not romacs-capf--source))))

(provide 'romacs-complete-at-point-tests)
;;; romacs-complete-at-point-tests.el ends here
