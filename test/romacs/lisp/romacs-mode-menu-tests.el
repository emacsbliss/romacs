;;; romacs-mode-menu-tests.el --- Tests for universal mode menu and grouped prefix menus  -*- lexical-binding: t -*-

(require 'ert)
(require 'keymap-popup)
(require 'romacs-mode-menu)

(ert-deftest romacs-mode-menu-humanise-strips-mode-prefix ()
  (should (equal (romacs-mode-menu--humanise-name "dired-mark-files-regexp" 'dired-mode)
                 "Mark files regexp"))
  (should (equal (romacs-mode-menu--humanise-name "vc-prefix-map" 'vc-dir-mode)
                 "Vc"))
  (should (equal (romacs-mode-menu--humanise-name "find-file-other-window" 'fundamental-mode)
                 "Find file other window")))

(ert-deftest romacs-mode-menu-register-and-inheritance ()
  (let ((romacs-mode-menu--modes (make-hash-table :test 'eq))
        (parent-sym (make-symbol "test-parent-mode"))
        (child-sym (make-symbol "test-child-mode")))
    (put child-sym 'derived-mode-parent parent-sym)
    (romacs-mode-menu-register parent-sym 'parent-menu-target)
    (with-temp-buffer
      (setq major-mode child-sym)
      (should (eq (romacs-mode-menu--registered-major) 'parent-menu-target)))
    (romacs-mode-menu-register child-sym 'child-menu-target)
    (with-temp-buffer
      (setq major-mode child-sym)
      (should (eq (romacs-mode-menu--registered-major) 'child-menu-target)))))

(ert-deftest romacs-mode-menu-fallback-groups-local-bindings ()
  (require 'proced)
  (with-temp-buffer
    (let ((map (make-sparse-keymap))
          (noninteractive nil)
          (mode-name "Proced: user by -%CPU")
          (this-command 'proced-help))
      (keymap-set map "?" this-command)
      (keymap-set map "n" #'next-line)
      (keymap-set map "d" #'delete-char)
      (keymap-set map "k" #'delete-char)
      (keymap-set map "DEL" #'delete-char)
      (keymap-set map "C-c C-t" #'forward-word)
      (keymap-set map "M-a" #'backward-sentence)
      (keymap-set map "a" #'self-insert-command)
      (use-local-map map)
      (let* ((fallback (romacs-mode-menu--fallback-keymap))
             (rows (keymap-popup--collect-descriptions fallback))
             (groups (mapcar (lambda (g) (plist-get g :name)) (apply #'append rows))))
        (should (keymapp fallback))
        (should (equal (keymap-popup--meta fallback 'description) mode-name))
        (should-not (keymap-popup-command-description fallback this-command))
        (should (equal groups '("Commands" "Mode")))
        ;; self-insert-command must not pollute the menu.
        (should-not (keymap-popup-command-description fallback #'self-insert-command))
        (let ((text (keymap-popup--render rows)))
          (should (string-search "DEL / d  Delete char" text))
          (should-not (string-search "Next line" text)))
        (should (eq (keymap-lookup fallback "k") #'delete-char))))))

(ert-deftest romacs-mode-menu-group-follows-shown-key ()
  "Comint shows its short binding for Show output with the ordinary commands."
  (require 'comint)
  (with-temp-buffer
    (comint-mode)
    (let* ((map (romacs-mode-menu--fallback-keymap))
           (groups (apply #'append (keymap-popup--collect-descriptions map)))
           (commands (seq-find (lambda (g) (equal (plist-get g :name) "Commands")) groups)))
      (should (seq-some (lambda (e) (equal (plist-get e :key) "C-M-l"))
                        (plist-get commands :entries))))))

(ert-deftest romacs-mode-menu-deletion-is-an-edit ()
  (let* ((map (define-keymap "n" #'forward-word "k" #'kill-line
                             "DEL" #'backward-delete-char-untabify))
         (menu (romacs-mode-menu--fallback-keymap map))
         (entries (keymap-popup--flatten-with-groups (keymap-popup--collect-descriptions menu))))
    (should (equal (mapcar (lambda (e) (plist-get e :command)) entries)
                   '(backward-delete-char-untabify kill-line forward-word)))))

(ert-deftest romacs-mode-menu-alternative-keys ()
  (let* ((key (keymap-popup-alias-key '("k" "x")))
         (line (romacs-mode-menu--render-entry-line key "Send signal" nil 0)))
    (should (equal line "  k / x  Send signal"))
    (should (eq (get-text-property 2 'face line) 'keymap-popup-key))
    (should (eq (get-text-property 4 'face line) 'romacs-popup-also))
    (should (eq (get-text-property 6 'face line) 'keymap-popup-key))
    (should (= (get-text-property 7 'romacs-grid-align line) 9))
    (dolist (keys '(("/" "s") ("C-/" "C-_") ("C-c /" "C-c ]") ("RET" "C-/")))
      (should (equal (keymap-popup--display-key (keymap-popup-alias-key keys)) (car keys))))))

(ert-deftest romacs-mode-menu-bookmark-aliases ()
  "Keep the shortest aliases on screen and every binding on the map."
  (require 'bookmark)
  (with-temp-buffer
    (bookmark-bmenu-mode)
    (let* ((map (romacs-mode-menu--target-keymap (romacs-mode-menu--registered-major)))
           (rows (keymap-popup--collect-descriptions map))
           (text (keymap-popup--render (keymap-popup--resolve-descriptions rows map))))
      (should (string-search "RET / f  Open bookmark" text))
      (should-not (string-search "C-c C-c" text))
      (should (string-search "s  Save bookmarks" text))
      (should-not (string-search "C-x C-s" text))
      (dolist (key '("RET" "f" "j" "C-c C-c"))
        (should (eq (keymap-lookup map key) #'bookmark-bmenu-this-window)))
      (should (eq (keymap-lookup map "C-x C-s") #'bookmark-bmenu-save)))))

(ert-deftest romacs-mode-menu-xref-preview-follows-its-binding ()
  (require 'xref)
  (with-temp-buffer
    (xref--xref-buffer-mode)
    (use-local-map (copy-keymap (current-local-map)))
    (keymap-unset (current-local-map) "C-o")
    (keymap-set (current-local-map) "v" #'xref-show-location-at-point)
    (let* ((map (romacs-mode-menu--target-keymap (romacs-mode-menu--registered-major)))
           (rows (keymap-popup--collect-descriptions map))
           (text (keymap-popup--render (keymap-popup--resolve-descriptions rows map))))
      (should (string-search "v  Preview" text))
      (should (string-search "q  Close" text))
      (should (string-search "TAB  Open and close" text))
      (should-not (string-search "C-o  Preview" text)))))

(ert-deftest romacs-mode-menu-xref-commands ()
  "Keep map order within commands and motions, then show the list controls."
  (require 'xref)
  (with-temp-buffer
    (xref--xref-buffer-mode)
    (let* ((map (romacs-mode-menu--fallback-keymap))
           (groups (apply #'append (keymap-popup--collect-descriptions map))))
      (should (equal (mapcar (lambda (group) (plist-get group :name)) groups)
                     '("Commands" "List")))
      (should (equal (mapcar (lambda (entry) (plist-get entry :description))
                            (plist-get (car groups) :entries))
                     '("Change to xref edit mode" "Quit and pop marker stack"
                       "Show location at point" "Quit and goto xref" "Goto xref"
                       "Query replace in results" "Previous line" "Next line"
                       "Previous group" "Next group"))))))

(ert-deftest romacs-mode-menu-unnamed-prefix ()
  (let ((map (make-sparse-keymap)))
    (keymap-set map "s f" #'find-file)
    (keymap-set map "s F" #'find-file)
    (should (equal (cadar (romacs-mode-menu--collect-entries map)) "Find file"))
    (keymap-set map "s b" #'switch-to-buffer)
    (should (equal (cadar (romacs-mode-menu--collect-entries map)) "More"))))

(ert-deftest romacs-mode-menu-escape-on-displayed-prefix ()
  (dolist (prefix '([24] [27] [27 27]))
    (let ((romacs-popup--card (list prefix)))
      (cl-letf (((symbol-function 'this-single-command-keys) (lambda () (vconcat prefix [escape]))))
        (should (equal (condition-case nil (romacs-mode-menu--escape nil) (quit 'quit))
                       (if (equal prefix [24]) 'quit [27])))))))

(ert-deftest romacs-mode-menu-prefix-quit-respects-bindings ()
  (let ((romacs-mode-menu-prefix-hints t)
        (last-command-event ?\C-g)
        (this-command nil))
    (cl-letf (((symbol-function 'this-single-command-keys) (lambda () [24 52 7])))
      (romacs-mode-menu--prefix-quit)
      (should (eq this-command 'keyboard-quit))
      (setq this-command 'ignore)
      (romacs-mode-menu--prefix-quit)
      (should (eq this-command 'ignore))
      (setq this-command nil last-command-event ?x)
      (romacs-mode-menu--prefix-quit)
      (should-not this-command))))

(ert-deftest romacs-mode-menu-curated-prefix-renders-grouped-pages ()
  (let ((romacs-mode-menu--prefixes (make-hash-table :test 'equal))
        (prefix-map (make-sparse-keymap)))
    (keymap-set prefix-map "f" #'find-file)
    (keymap-set prefix-map "b" #'switch-to-buffer)
    (keymap-popup-attach prefix-map
                         '(:group "Files"
                           "f" ("Find file" find-file)
                           :group "Buffers"
                           "b" ("Switch buffer" switch-to-buffer))
                         :description "Workspace")
    (romacs-mode-menu-register-prefix "<f9>" prefix-map)
    (with-temp-buffer
      (let ((local (make-sparse-keymap)))
        (define-key local [f9] prefix-map)
        (use-local-map local)
        (let* ((res (romacs-mode-menu--prefix-pages [f9] 20 80))
               (title (car res))
               (pages (cdr res))
               (text (string-join (car pages) "\n")))
          (should (equal title "Workspace"))
          (should (= (length pages) 1))
          (should (string-search "Files" text))
          (should (string-search "Buffers" text))
          (should (string-search "Find file" text))
          (should (string-search "Switch buffer" text)))))))

(ert-deftest romacs-mode-menu-strips-prefix-from-mode-map ()
  (let ((romacs-mode-menu--modes (make-hash-table :test 'eq))
        (romacs-mode-menu--prefixes (make-hash-table :test 'equal))
        (mode-map (make-sparse-keymap))
        (test-mode (make-symbol "test-strip-mode")))
    (keymap-set mode-map "C-c C-t" #'forward-word)
    (keymap-set mode-map "TAB" #'indent-for-tab-command)
    (keymap-popup-attach mode-map
                         '(:group "Structure"
                           "C-c C-t" ("Toggle state" forward-word)
                           "TAB" ("Cycle" indent-for-tab-command))
                         :description "Demo Mode")
    (romacs-mode-menu-register test-mode mode-map)
    (with-temp-buffer
      (setq major-mode test-mode)
      (use-local-map mode-map)
      (let* ((res (romacs-mode-menu--prefix-pages (kbd "C-c") 20 80))
             (text (string-join (cadr res) "\n")))
        (should (equal (car res) "Demo Mode"))
        (should (string-search "C-t" text))
        (should (string-search "Toggle state" text))
        (should-not (string-search "Cycle" text))))))

(ert-deftest romacs-mode-menu-mode-binds-custom-key ()
  (let ((orig romacs-mode-menu-key)
        (was-on romacs-mode-menu-mode))
    (unwind-protect
        (progn
          (romacs-mode-menu-mode 1)
          (should (eq (keymap-lookup global-map "C-;") #'romacs-mode-menu))
          (should (eq (keymap-lookup global-map "C-c ?") #'romacs-mode-menu))
          (setopt romacs-mode-menu-key "C-c C-m")
          (should-not (eq (keymap-lookup global-map "C-;") #'romacs-mode-menu))
          (should-not (eq (keymap-lookup global-map "C-c ?") #'romacs-mode-menu))
          (should (eq (keymap-lookup global-map "C-c C-m") #'romacs-mode-menu)))
      (setopt romacs-mode-menu-key orig)
      (romacs-mode-menu-mode (if was-on 1 -1)))))

(ert-deftest romacs-mode-menu-not-shadowed-by-flyspell ()
  (require 'flyspell)
  (let ((was-on romacs-mode-menu-mode))
    (unwind-protect
        (progn
          (romacs-mode-menu-mode 1)
          (with-temp-buffer
            (let ((flyspell-mode t))
              (should (eq (key-binding (kbd "C-;")) #'romacs-mode-menu))
              (should (eq (key-binding (kbd "C-c ?")) #'romacs-mode-menu))
              (should (eq (key-binding (kbd "C-c C-;"))
                          #'flyspell-auto-correct-previous-word)))))
      (romacs-mode-menu-mode (if was-on 1 -1)))))

(ert-deftest romacs-mode-menu-preserves-occupied-prefix-and-local-binding ()
  (let ((was-on romacs-mode-menu-mode))
    (unwind-protect
        (progn
          (romacs-mode-menu-mode 1)
          (with-temp-buffer
            (let ((map (make-sparse-keymap)))
              (define-key map [?\C-c] #'forward-char)
              (use-local-map map)
              (should (eq (key-binding [?\C-c]) #'forward-char))))
          (with-temp-buffer
            (let ((map (make-sparse-keymap)))
              (keymap-set map "C-c ?" #'describe-mode)
              (use-local-map map)
              (should (eq (key-binding (kbd "C-c ?")) #'describe-mode)))))
      (romacs-mode-menu-mode (if was-on 1 -1)))))

(ert-deftest romacs-mode-menu-curated-prefix-drops-shadowed-entry ()
  (with-temp-buffer
    (let ((local (make-sparse-keymap)))
      (keymap-set local "C-x k" #'bury-buffer)
      (use-local-map local)
      (let* ((res (romacs-mode-menu--prefix-pages (kbd "C-x") 24 100))
             (page1 (string-join (cadr res) "\n")))
        (should (string-search "Bury buffer" page1))
        (should-not (string-search "Kill buffer" page1))))))

(ert-deftest romacs-mode-menu-help-prefix-omits-broken-paging-footer ()
  (let* ((res (romacs-mode-menu--prefix-pages (kbd "C-h") 24 100))
         (pages (cdr res))
         (text (romacs-mode-menu--format-prefix-page (kbd "C-h") (car res) pages 0)))
    (should (= (length pages) 1))
    (should-not (string-search "C-h more" text))
    (should-not (string-search "C-h next" text))
    (should (string-search "Dismiss" text))))

(ert-deftest romacs-mode-menu-restores-raw-global-menu-item-filter ()
  (let ((was-on romacs-mode-menu-mode)
        (orig-key romacs-mode-menu-key)
        (raw-item '(menu-item "" forward-char
                              :filter (lambda (cmd)
                                        (if (derived-mode-p 'text-mode)
                                            #'backward-char cmd)))))
    (unwind-protect
        (progn
          (romacs-mode-menu-mode -1)
          (define-key global-map (kbd "C-c ?") raw-item)
          (romacs-mode-menu-mode 1)
          (should (eq (keymap-lookup global-map "C-c ?") #'romacs-mode-menu))
          (romacs-mode-menu-mode -1)
          (with-temp-buffer
            (should (eq (key-binding (kbd "C-c ?")) #'forward-char)))
          (with-temp-buffer
            (text-mode)
            (should (eq (key-binding (kbd "C-c ?")) #'backward-char))))
      (define-key global-map (kbd "C-c ?") nil)
      (setopt romacs-mode-menu-key orig-key)
      (romacs-mode-menu-mode (if was-on 1 -1)))))

(ert-deftest romacs-mode-menu-multi-key-and-stripped-overrides-show-under-mode ()
  (with-temp-buffer
    (let ((local (make-sparse-keymap)))
      (keymap-set local "M-s h r" #'bury-buffer)
      (use-local-map local)
      (let* ((res (romacs-mode-menu--prefix-pages (kbd "M-s") 24 100))
             (page1 (string-join (cadr res) "\n")))
        (should (string-search "Mode" page1))
        (should (string-search "Bury buffer" page1))
        (should-not (string-search "Highlight regexp" page1)))))
  (require 'org)
  (with-temp-buffer
    (org-mode)
    (let ((local (copy-keymap org-mode-map)))
      (keymap-set local "C-c C-s" #'bury-buffer)
      (use-local-map local)
      (let* ((res (romacs-mode-menu--prefix-pages (kbd "C-c") 24 100))
             (page1 (string-join (cadr res) "\n")))
        (should (string-search "Mode" page1))
        (should (string-search "Bury buffer" page1))
        (should-not (string-search "Schedule task" page1))))))

(ert-deftest romacs-mode-menu-omits-keymap-popup-metadata-row ()
  (let* ((res (romacs-mode-menu--prefix-pages (kbd "C-x") 24 100))
         (all (mapconcat (lambda (p) (string-join p "\n")) (cdr res) "\n")))
    (should res)
    (should-not (string-search "<keymap-popup>" all))))

(ert-deftest romacs-mode-menu-omits-shadowed-menu-key-from-prefix ()
  (let ((romacs-mode-menu--modes (make-hash-table :test 'eq))
        (romacs-mode-menu--prefixes (make-hash-table :test 'equal))
        (mode-map (make-sparse-keymap))
        (test-mode (make-symbol "test-shadow-mode"))
        (was-on romacs-mode-menu-mode))
    (keymap-set mode-map "C-c ?" #'describe-mode)
    (keymap-set mode-map "C-c C-t" #'forward-word)
    (keymap-popup-attach mode-map
                         '(:group "Actions"
                           "C-c ?" ("Old help" describe-mode)
                           "C-c C-t" ("Toggle state" forward-word))
                         :description "Shadow Mode")
    (romacs-mode-menu-register test-mode mode-map)
    (unwind-protect
        (progn
          (romacs-mode-menu-mode 1)
          (with-temp-buffer
            (setq major-mode test-mode)
            (use-local-map mode-map)
            (let* ((res (romacs-mode-menu--prefix-pages (kbd "C-c") 20 80))
                   (text (string-join (cadr res) "\n")))
              (should (string-search "Toggle state" text))
              (should-not (string-search "Old help" text)))))
      (romacs-mode-menu-mode (if was-on 1 -1)))))

(provide 'romacs-mode-menu-tests)
;;; romacs-mode-menu-tests.el ends here
