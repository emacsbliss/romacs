;;; rectangle-copy-tests.el --- Copying tabbed rectangles  -*- lexical-binding: t -*-

(require 'ert)
(require 'rect)

(ert-deftest rectangle-preview-stable-columns ()
  "Each replacement must measure source columns without the previous display."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "0123456789\na\tb\n日本語abc\n0123456789\n")
      (let ((rectangle--string-preview-state (list nil 3 (- (point-max) 5)))
            spans)
        (dolist (text '("X" "XY" "XYZ" "" "W"))
          (rectangle--update-preview (selected-window) text)
          (let ((now (mapcar (lambda (ol) (cons (overlay-start ol) (overlay-end ol)))
                             (nthcdr 3 rectangle--string-preview-state))))
            (unless spans (setq spans now))
            (should (= (length now) 4))
            (should (equal spans now))))))))

(ert-deftest rectangle-preview-exit-after-window-change ()
  "Minibuffer exit must remove the source hook even if its window changed."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "abc")
      (let ((rectangle--string-preview-state (list nil 1 3))
            (rectangle--preview-source (current-buffer))
            (rectangle--string-preview-window (selected-window)))
        (rectangle--string-preview)
        (should (memq #'rectangle--preview-scroll window-scroll-functions))
        (with-temp-buffer
          (set-window-buffer (selected-window) (current-buffer)))
        (rectangle--string-erase-preview)
        (should-not (memq #'rectangle--preview-scroll window-scroll-functions))
        (should-not (overlays-in 1 3))))))

(ert-deftest rectangle-copy-tabbed-read-only-rows ()
  (with-temp-buffer
    (setq tab-width 4)
    (insert (propertize "α\t\tb" 'face 'bold) "\nshort\n123456789")
    (setq buffer-read-only t)
    (let ((rows (extract-rectangle (point-min) (point-max))))
      (should (equal rows '("α       b" "short    " "123456789")))
      (should (eq (get-text-property 0 'face (car rows)) 'bold))
      (should-not (get-text-property 1 'face (car rows)))
      (should (eq (get-text-property 8 'face (car rows)) 'bold))
      (should (= (point) (point-max))))))

(ert-deftest rectangle-copy-from-inside-tab ()
  (with-temp-buffer
    (setq tab-width 4)
    (insert "12345678\n\tx\t\n12345678")
    (should (equal (extract-rectangle (+ (point-min) 2) (point-max))
                   '("345678" "  x   " "345678")))))

;;; rectangle-copy-tests.el ends here
