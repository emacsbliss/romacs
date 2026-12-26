;;; eshell-remote-command-tests.el --- Explicit local and remote Eshell commands -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'tramp)
(require 'eshell)
(require 'esh-mode)
(require 'esh-proc)

(defvar eshell-rm-interactive-query)
(defvar eshell-cp-interactive-query)
(defvar eshell-last-output-end)
(defvar eshell-last-input-end)
(defvar eshell-foreground-command)
(defvar eshell-history-file-name)
(defvar eshell-last-dir-ring-file-name)
(defvar eshell-virtual-targets)
(defvar bookmark-alist)
(defvar dired-vc-rename-file)
(defvar hfy-tags-rmap)
(defvar vc-dir-buffers)
(defvar eshell-aliases-file)
(defvar eshell-user-names)
(defvar eshell-user-timestamp)
(defvar eshell-command-aliases-list)

(defconst eshell-remote-command-tests--marker-script
  "printf '%s|%s' \"$INSIDE_EMACS\" \"$ESHELL_REMOTE_TEST_LOCAL\""
  "Shell code printing INSIDE_EMACS and a variable that must stay local.")

(defvar eshell-remote-command-tests--typed nil
  "Whether commands are typed at the prompt of an Eshell buffer.
Eshell runs a simple one there without its iterative evaluator.")

(defun eshell-remote-command-tests--type (command)
  "Type COMMAND in a new Eshell buffer and return what it prints."
  (with-current-buffer (generate-new-buffer "*eshell*")
    (unwind-protect
        (progn
          (eshell-mode)
          (goto-char (point-max))
          (insert command)
          (eshell-send-input)
          (with-timeout (10 (error "`%s' did not end" command))
            (while eshell-foreground-command (accept-process-output nil 0.01)))
          (buffer-substring-no-properties
           eshell-last-input-end
           (or (text-property-any eshell-last-input-end (point-max) 'field 'prompt) (point-max))))
      (setq-local kill-buffer-hook nil) ; It saves the history again.
      (kill-buffer))))

(defun eshell-remote-command-tests--result (command)
  "Run COMMAND and return its result as text without the last newline."
  (string-remove-suffix
   "\n" (if eshell-remote-command-tests--typed (eshell-remote-command-tests--type command)
          (let ((result (eshell-command-result command))) (if result (eshell-stringify result) "")))))

(defmacro eshell-remote-command-tests--with-mock-dir (&rest body)
  "Run BODY with `default-directory' a fresh `/mock:' directory.
Do so for commands evaluated by a program, then for typed ones."
  (declare (indent 0))
  `(dolist (eshell-remote-command-tests--typed '(nil t))
    (let* ((tmp (make-temp-file "eshell-remote-command-" t))
          (default-directory (concat "/mock:local:" tmp "/"))
          (process-environment
           (append '("INSIDE_EMACS=probe,eshell" "ESHELL_REMOTE_TEST_LOCAL=secret")
                   process-environment)))
     (unwind-protect (progn ,@body)
       (ignore-errors (delete-directory tmp t))))))

(defun eshell-remote-command-tests--expected ()
  "The marker output a remote process should print."
  (format "probe,eshell,tramp:%s|" tramp-version))

(ert-deftest eshell-remote-command-inside-emacs-tagged-once ()
  (should (equal (romacs-remote--inside-emacs "30.1,eshell" "v1")
                 "30.1,eshell,tramp:v1"))
  (should (equal (romacs-remote--inside-emacs "30.1,eshell,tramp:v1" "v1")
                 "30.1,eshell,tramp:v1")))

(ert-deftest eshell-remote-command-process-file-carries-only-inside-emacs ()
  (eshell-remote-command-tests--with-mock-dir
    (with-temp-buffer
      (should (eql 0 (process-file "sh" nil t nil "-c"
                                   eshell-remote-command-tests--marker-script)))
      (should (equal (buffer-string) (eshell-remote-command-tests--expected))))))

(ert-deftest eshell-remote-command-make-process-carries-only-inside-emacs ()
  (eshell-remote-command-tests--with-mock-dir
    (let* ((out "")
           (proc (make-process
                  :name "eshell-remote-env"
                  :command (list "sh" "-c" eshell-remote-command-tests--marker-script)
                  :connection-type 'pipe
                  :file-handler t
                  :filter (lambda (_p chunk) (setq out (concat out chunk)))
                  :sentinel #'ignore))
           (deadline (+ (float-time) 5)))
      (while (and (process-live-p proc) (< (float-time) deadline))
        (accept-process-output proc 0.05))
      (should (eq (process-status proc) 'exit))
      (should (equal out (eshell-remote-command-tests--expected))))))

(ert-deftest eshell-remote-command-kill-signals-on-the-host ()
  "In a remote directory `kill' never signals the local process of that id."
  (eshell-remote-command-tests--with-mock-dir
    (let ((process (let ((default-directory "/")) (make-process :name "sleeper" :command '("sleep" "60") :noquery t)))
          (here nil))
      (unwind-protect
          (cl-letf (((symbol-function 'internal-default-signal-process) (lambda (&rest args) (push args here) 0)))
            (eshell/kill "-TERM" (process-id process))
            (with-timeout (5) (while (process-live-p process) (accept-process-output process 0.05)))
            (should-not here)
            (should (equal (list (process-status process) (process-exit-status process)) '(signal 15)))
            (should-error (eshell/kill "-TERM" 999999999)))
        (when (process-live-p process) (kill-process process))))))

(ert-deftest eshell-remote-command-local-prefix-runs-locally ()
  "\"/local:\" names Eshell's local host from a local or remote directory."
  (let* ((tmp (make-temp-file "eshell-remote-command-" t))
         (local (format "%s,eshell\n" emacs-version)))
    (unwind-protect
        (dolist (dir (list (file-name-as-directory tmp)
                           (concat "/mock:local:" tmp "/")))
          (let ((default-directory dir))
            (should (equal (list dir (eshell-command-result
                                      "/local:sh -c 'echo $INSIDE_EMACS'"))
                           (list dir local)))))
      (ignore-errors (delete-directory tmp t)))))

;; The host "local" is this machine, so no effect tells the two apart: what
;; is recorded is the file that a name means where an operation is given it.
(defun eshell-remote-command-tests--meant (name)
  "NAME with the host that a file operation called here takes it to be on."
  (if (file-name-absolute-p name) (expand-file-name name) name))

(defun eshell-remote-command-tests--meant-by (function place &rest commands)
  "Run Eshell COMMANDS; return what argument PLACE of each call of FUNCTION means."
  (let* ((names nil) (record (lambda (&rest args) (push (eshell-remote-command-tests--meant (nth place args)) names))))
    (unwind-protect
        (progn (advice-add function :before record)
               (mapc #'eshell-remote-command-tests--result commands))
      (advice-remove function record))
    (nreverse names)))

(defun eshell-remote-command-tests--names (dir &rest commands)
  "Run Eshell COMMANDS in DIR; return the names given to delete and copy files."
  (let ((default-directory dir) (names nil) (eshell-rm-interactive-query nil) (eshell-cp-interactive-query nil))
    (eshell-remote-command-tests--result "echo")      ; Loads the modules first.
    (cl-letf (((symbol-function 'delete-file) (lambda (file &rest _) (push (eshell-remote-command-tests--meant file) names)))
              ((symbol-function 'copy-file)
               (lambda (&rest files)
                 (dolist (file (take 2 files)) (push (eshell-remote-command-tests--meant file) names)))))
      (mapc #'eshell-remote-command-tests--result commands))
    (mapcar #'substring-no-properties (nreverse names))))

(ert-deftest eshell-remote-command-absolute-names-are-the-hosts ()
  "`rm /tmp/x' in a remote directory means the file that `cat /tmp/x' shows."
  (eshell-remote-command-tests--with-mock-dir
    (let* ((local (concat tmp "/")) (x (concat tmp "/x")))
      (dolist (name '("x" "y")) (write-region name nil (concat local name) nil 'silent))
      (dolist (host '("/mock:local:" ""))
        (let ((far (lambda (name) (concat host name)))
              (home (file-local-name (expand-file-name (concat host "~/x")))))
          (should (equal (eshell-remote-command-tests--names
                          (concat host local) (concat "rm " x) "rm ~/x" (concat "rm " tmp "/*") (concat "rm " tmp "/x*(.)")
                          (format "cp %s ~/y" x) (format "cp /mock:other:%s y" x))
                         (append (mapcar far (list x home x (concat tmp "/y") x x (concat (file-name-directory home) "y")))
                                 (list (concat "/mock:other:" x) "y"))))
          ;; What programs are given has no host, whether typed, from ~ or a glob.
          (let ((default-directory (concat host local)))
            (should (equal (eshell-remote-command-tests--result (format "*echo %s ~/x %s/x*" x tmp)) (string-join (list x home x) " ")))
            (should (equal (eshell-remote-command-tests--result "*echo ~/none*") (concat (file-name-directory home) "none*")))
            (should (equal (eshell-remote-command-tests--result (format "cat %s | cat" x)) "x"))))))))

(ert-deftest eshell-remote-command-output-file-is-the-hosts ()
  "The file of $<COMMAND> is made, read and deleted on the host."
  (eshell-remote-command-tests--with-mock-dir
    (eshell-remote-command-tests--result "echo")
    (let ((made nil) (make (symbol-function 'make-temp-file)) (deleted nil) (delete (symbol-function 'delete-file)))
      (cl-letf (((symbol-function 'make-temp-file) (lambda (&rest args) (car (push (apply make args) made))))
                ((symbol-function 'delete-file) (lambda (file &rest args) (push (expand-file-name file) deleted) (apply delete file args))))
        (should (equal (eshell-remote-command-tests--result "cat $<echo text>") "text"))
        (let ((name (eshell-remote-command-tests--result "*echo $<echo text>")))
          (should (equal (car deleted) (concat "/mock:local:" name)))
          (should (equal made deleted))
          (should-not (seq-filter #'file-exists-p deleted))
          ;; As part of an argument too, and Lisp is given the host's name.
          (write-region "text\n" nil (concat tmp "/file") nil 'silent)
          (should (equal (eshell-remote-command-tests--result "*grep -f$<echo text> file") "text"))
          ;; In the directory it is used in, not the one it is read in.
          (setq made nil)
          (let ((there default-directory) (default-directory "/"))
            (should (equal (eshell-remote-command-tests--result (format "cd %s; cat $<echo text>" there)) "text")))
          (should (equal (mapcar #'file-remote-p made) '("/mock:local:"))))))))

(ert-deftest eshell-remote-command-writes-goes-and-links-on-the-host ()
  "A redirection, `cd' and `ln -s' mean the host's names too."
  (eshell-remote-command-tests--with-mock-dir
    (eshell-remote-command-tests--result "echo")
    (let ((written nil) (find (symbol-function 'find-file-noselect)))
      (cl-letf (((symbol-function 'find-file-noselect) (lambda (file &rest args) (push (expand-file-name file) written) (apply find file args))))
        (eshell-remote-command-tests--result (format "echo text > %s/out" tmp))
        (eshell-remote-command-tests--result "echo text > /dev/null"))
      (should (equal written (list (concat "/mock:local:" tmp "/out")))))
    (eshell-remote-command-tests--result (format "ln -s %s/out link" tmp))
    (should (equal (file-symlink-p (concat tmp "/link")) (concat tmp "/out")))
    (let ((names nil))
      (cl-letf (((symbol-function 'cd) (lambda (dir) (push (expand-file-name dir) names) dir)))
        (dolist (command '("cd /usr" "cd" "cd /:/usr")) (eshell-remote-command-tests--result command)))
      (should (equal names (list "/:/usr" (expand-file-name "/mock:local:~") "/mock:local:/usr"))))))

(ert-deftest eshell-remote-command-lisp-functions-take-the-hosts-names ()
  "A Lisp function typed as a command is given what is typed, and acts on the host's files."
  (eshell-remote-command-tests--with-mock-dir
    (eshell-remote-command-tests--result "echo")
    (dolist (case '((delete-file "/tmp/x") (delete-directory "/tmp/x" "t") (make-directory "~/x") (rename-file "x" "/tmp/y")
                    (write-region "/text" "nil" "/tmp/x") (make-symbolic-link "/tmp/x" "/tmp/link") (vc-delete-file "/tmp/x")))
      (let ((given nil) (typed (mapconcat (lambda (part) (format "%s" part)) case " ")))
        (dolist (command (list typed (concat "funcall " typed)))
          (cl-letf (((symbol-function (car case))
                     (lambda (&rest args) (setq given (cons (expand-file-name "/tmp/x") args)) nil)))
            (eshell-remote-command-tests--result command))
          (should (equal (cons command given)
                         `(,command "/mock:local:/tmp/x"
                           ,@(mapcar (lambda (arg) (if (string-prefix-p "~" arg) (file-local-name (expand-file-name (concat "/mock:local:" arg))) arg))
                                     (cdr case))))))))))

(ert-deftest eshell-remote-command-names-read-in-another-buffer-are-the-hosts ()
  "A command that opens its file from a temporary buffer still means the host's."
  (eshell-remote-command-tests--with-mock-dir
    (eshell-remote-command-tests--result "echo")
    (let ((file (concat tmp "/file.el")) (eshell-history-file-name (concat tmp "/history")))
      (write-region ";;; file.el --- x -*- lexical-binding: t -*-\n" nil file nil 'silent)
      (write-region "ls\n" nil eshell-history-file-name nil 'silent)
      (pcase-dolist (`(,function ,place ,command)
                     '((insert-file-contents 0 "cat %s") (insert-file-contents 0 "history -r %s") (write-region 2 "history -w %s")
                       (write-region 2 "write-abbrev-file %s") (insert-file-contents-literally 0 "package-install-file %s")))
        (should (equal (cons command (seq-uniq (seq-filter (lambda (name) (string-suffix-p file name))
                                                           (eshell-remote-command-tests--meant-by function place (format command file)))))
                       (list command (concat "/mock:local:" file))))))))

(ert-deftest eshell-remote-command-eshells-own-files-stay-here ()
  "Aliases, history and directories are saved on this machine, and so is what a visited file saves."
  (eshell-remote-command-tests--with-mock-dir
    (eshell-remote-command-tests--result "echo")
    (let* ((name (lambda (file) (concat tmp "/" file)))
           (eshell-aliases-file (funcall name "alias")) (eshell-history-file-name (funcall name "history"))
           (eshell-last-dir-ring-file-name (funcall name "lastdir")) (eshell-command-aliases-list nil))
      (write-region "ls\n" nil eshell-history-file-name nil 'silent)
      (should (equal (eshell-remote-command-tests--meant-by 'find-file-noselect 0 "alias ll 'ls -l $*'") (list eshell-aliases-file)))
      (should (equal (eshell-remote-command-tests--meant-by 'write-region 2 "history -w") (list eshell-history-file-name)))
      (let ((eshell-user-names nil) (eshell-user-timestamp nil))
        (should (equal (eshell-remote-command-tests--meant-by 'insert-file-contents 0 "eshell-user-id root")
                       (list eshell-aliases-file eshell-history-file-name "/etc/passwd"))))
      (should (equal (eshell-remote-command-tests--meant-by 'write-region 2 "cd /; eshell-write-last-dir-ring") (list eshell-last-dir-ring-file-name))))
    (let* ((there nil) (find-file-hook (list (lambda () (setq there (expand-file-name "/x"))))))
      (eshell-remote-command-tests--result (format "find-file %s/new" tmp))
      (kill-buffer "new")
      (should (equal there "/x")))))

(ert-deftest eshell-remote-command-shows-names-as-typed ()
  "No host is added to what a command prints or a program is given."
  (eshell-remote-command-tests--with-mock-dir
    (let ((home (file-local-name (expand-file-name "/mock:local:~"))))
      (pcase-dolist (`(,command . ,printed)
                     `(("echo ~/x" . ,(concat home "/x")) ("*echo ~/x; echo $_" . ,(concat home "/x\n" home "/x")) ("*echo ${echo a ~/x}" . ,(concat "a " home "/x"))
                       ("*echo ~/x(:h)" . ,(concat home "/")) ("ignore ${setq f ~/x}; *echo $f" . ,(concat home "/x"))))
        (should (equal (cons command (eshell-remote-command-tests--result command)) (cons command printed))))
      (eshell-remote-command-tests--result "echo ~/x > out")
      (should (equal (with-temp-buffer (insert-file-contents "out") (buffer-string)) (concat home "/x"))))))

(ert-deftest eshell-remote-command-ls-and-predicates-look-on-the-host ()
  "They read no attributes on this machine, of a link's target or a reference file either."
  (eshell-remote-command-tests--with-mock-dir
    (write-region "" nil (concat tmp "/ref") nil 'silent)
    (make-symbolic-link (concat tmp "/ref") (concat tmp "/link"))
    (eshell-remote-command-tests--result "echo")
    (let ((read (eshell-remote-command-tests--meant-by 'file-attributes 0 (concat "ls -l " tmp) (format "echo %s/*(m-'%s/ref')" tmp tmp))))
      (should (member (concat "/mock:local:" tmp "/ref") read))
      (should-not (seq-remove (lambda (name) (or (file-remote-p name) (string-prefix-p "/etc/" name))) read)))))

;; The function is called from the filter or sentinel of the program.
(ert-deftest eshell-remote-command-piped-names-are-the-hosts ()
  "A name that a program prints into a Lisp function is the host's."
  (eshell-remote-command-tests--with-mock-dir
    (should (equal (eshell-remote-command-tests--names
                    default-directory "*printf '/tmp/x\\n/tmp/y\\n' | map-lines #'delete-file" "*printf /tmp/z | accumulate #'delete-file")
                   '("/mock:local:/tmp/x" "/mock:local:/tmp/y" "/mock:local:/tmp/z")))))

(ert-deftest eshell-remote-command-redirected-names-are-the-hosts ()
  "A name that a program prints into a Lisp target is the host's."
  (eshell-remote-command-tests--with-mock-dir
    (let ((eshell-virtual-targets '(("/dev/delete" delete-file nil))))
      (should (equal (eshell-remote-command-tests--names default-directory "*printf /tmp/x > /dev/delete")
                     '("/mock:local:/tmp/x"))))))

(defvar eshell-remote-command-tests--calls nil "Callbacks run, each with what it takes \"/x\" for.")

(ert-deftest eshell-remote-command-callbacks-see-this-machine ()
  "What a timer, a worker's result or another program saves while a command waits stays here."
  (eshell-remote-command-tests--with-mock-dir
    (setq eshell-remote-command-tests--calls nil)
    (let* ((note (lambda (what) (push (cons what (expand-file-name "/x")) eshell-remote-command-tests--calls)))
           (process (let ((default-directory "/"))
                      (make-process :name "elsewhere" :command '("sh" "-c" "sleep 0.1; echo out") :noquery t
                                    :filter (lambda (&rest _) (funcall note 'filter))
                                    :sentinel (lambda (&rest _) (funcall note 'sentinel)))))
           (timer (run-at-time 0.1 nil note 'timer)))
      (isolate-on-done (isolate-spawn '(lambda () (sleep-for 0.1))) (lambda (_) (funcall note 'isolate)))
      (unwind-protect (eshell-remote-command-tests--result "(let ((end (+ (float-time) 5))) (while (and (cl-set-difference (quote (timer filter sentinel isolate)) (mapcar (function car) eshell-remote-command-tests--calls)) (< (float-time) end)) (accept-process-output nil 0.05) (isolate-await (isolate-spawn (quote identity) 2) 5)))")
        (cancel-timer timer)
        (delete-process process))
      (should (equal (seq-uniq (sort eshell-remote-command-tests--calls))
                     '((filter . "/x") (isolate . "/x") (sentinel . "/x") (timer . "/x")))))))

(ert-deftest eshell-remote-command-special-events-see-this-machine ()
  "So does what a file notification, read while a command waits, saves."
  (let* ((absolute-file-names-on-host t) (default-directory "/mock:local:/tmp/") (name nil)
         (special-event-map (make-sparse-keymap)))
    (define-key special-event-map [noted] (lambda () (interactive) (setq name (expand-file-name "/x"))))
    (should (equal (expand-file-name "/x") "/mock:local:/x"))
    (should (romacs--special-event '(noted)))
    (should (equal name "/x"))))

(ert-deftest eshell-remote-command-quoted-directory-is-local ()
  (eshell-remote-command-tests--with-mock-dir
    (should (equal (eshell-remote-command-tests--result "cd /:/usr; *pwd; expand-file-name x") "/usr\n/:/usr/x"))))

(ert-deftest eshell-remote-command-lisp-grep-searches-the-host ()
  (eshell-remote-command-tests--with-mock-dir
    (write-region "text\n" nil (concat tmp "/file") nil 'silent)
    (should (equal (eshell-remote-command-tests--meant-by 'find-file-noselect 0 (format "eshell-poor-mans-grep (list \"text\" \"%s/file\")" tmp))
                   (list (concat default-directory "file"))))))

;; The host's disk is this one, so these say that only the host has the directory.
(ert-deftest eshell-remote-command-quoted-directory-is-never-the-hosts ()
  "`cd' to a quoted name that this machine lacks fails, and stays."
  (eshell-remote-command-tests--with-mock-dir
    (make-directory (concat tmp "/only-on-host"))
    (let* ((there default-directory)
           (only (lambda (is name) (and (or (file-remote-p (expand-file-name name)) (not (string-search "only-on-host" name))) (funcall is name)))))
      (unwind-protect
          (progn
            (advice-add 'file-directory-p :around only)
            (advice-add 'file-accessible-directory-p :around only)
            (should (equal (string-replace "\n" "" (eshell-remote-command-tests--result (format "cd /:%s/only-on-host; expand-file-name x" tmp)))
                           (concat "cd: No such directory: /:" tmp "/only-on-host" there "x"))))
        (advice-remove 'file-directory-p only)
        (advice-remove 'file-accessible-directory-p only)))))

(ert-deftest eshell-remote-command-quoted-home-is-local ()
  (eshell-remote-command-tests--with-mock-dir
    (let ((process-environment (cons (concat "HOME=" tmp) process-environment)))
      (should (equal (eshell-remote-command-tests--result "cd /:~; expand-file-name x") (concat tmp "/x"))))))

(ert-deftest eshell-remote-command-compiles-the-hosts-directory ()
  "`byte-recompile-directory' reads its argument in its log buffer and in the buffers to save."
  (eshell-remote-command-tests--with-mock-dir
    (write-region ";;; -*- lexical-binding: t -*-\n" nil (concat tmp "/file.el") nil 'silent)
    (let ((noninteractive nil) (searched nil))
      (cl-letf (((symbol-function 'save-some-buffers) (lambda (_arg pred) (with-temp-buffer (setq buffer-file-name "/x.el") (funcall pred) (setq buffer-file-name nil))))
                ((symbol-function 'file-in-directory-p) (lambda (_file dir) (push (expand-file-name dir) searched) nil)))
        (should (equal (seq-uniq (seq-filter (lambda (name) (string-suffix-p (concat tmp "/file.el") name))
                                             (eshell-remote-command-tests--meant-by 'insert-file-contents 0 (format "byte-recompile-directory %s 0" tmp))))
                       (list (concat default-directory "file.el"))))
        (should (equal searched (list (concat "/mock:local:" tmp))))))))

(ert-deftest eshell-remote-command-renames-the-hosts-file ()
  "A buffer that visits it goes on to the host's new name."
  (eshell-remote-command-tests--with-mock-dir
    (write-region "text" nil (concat tmp "/a") nil 'silent)
    (let ((dired-vc-rename-file nil) (buffer (find-file-noselect (concat default-directory "a"))))
      (unwind-protect
          (progn (eshell-remote-command-tests--result (format "dired-rename-file %s/a %s/b t" tmp tmp))
                 (should (equal (buffer-file-name buffer) (concat default-directory "b"))))
        (kill-buffer buffer)))))

(ert-deftest eshell-remote-command-renames-the-hosts-directory ()
  "Its Dired buffer goes on to the host's new name."
  (eshell-remote-command-tests--with-mock-dir
    (make-directory (concat tmp "/old"))
    (let ((dired-vc-rename-file nil) (buffer (dired-noselect (concat default-directory "old"))))
      (unwind-protect
          (progn (eshell-remote-command-tests--result (format "dired-rename-file %s/old %s/new t" tmp tmp))
                 (should (equal (buffer-local-value 'default-directory buffer) (concat default-directory "new/"))))
        (kill-buffer buffer)))))

(ert-deftest eshell-remote-command-writes-from-another-buffer-on-the-host ()
  "What a function writes from a buffer of its own goes to the host's file."
  (eshell-remote-command-tests--with-mock-dir
    (eshell-remote-command-tests--result "echo")
    (dolist (library '(profiler faceup loaddefs-gen bookmark gdb-mi ediff ediff-util)) (require library))
    (let ((out (concat tmp "/out")) (written nil) (ediffed nil) (bookmark-alist nil))
      (make-directory (concat tmp "/src"))
      (write-region "text" nil (concat tmp "/src/file") nil 'silent)
      (with-current-buffer (setq ediffed (get-buffer-create "ediffed")) (insert "text"))
      (dolist (command '("(with-temp-file \"%s\" (insert \"text\"))"
                         "profiler-write-profile (profiler-make-profile :log (make-hash-table)) %s" "faceup-write-file %s" "bookmark-write-file %s"
                         "(loaddefs-generate (list default-directory) \"%s\" nil \"text\")" "gdb-save-window-configuration %s"
                         "ediff-save-buffer-in-file (get-buffer \"ediffed\") %s")) ; Last: its buffer goes on to visit the file.
        (ignore-errors (delete-file out))
        (push (list command (seq-uniq (seq-filter (lambda (name) (and name (string-suffix-p out name)))
                                                  (eshell-remote-command-tests--meant-by 'write-region 2 (format command out)))))
              written))
      (should-not (seq-remove (lambda (entry) (equal (cadr entry) (list (concat "/mock:local:" out)))) written))
      (kill-buffer ediffed))))

(ert-deftest eshell-remote-command-exports-to-the-host ()
  (eshell-remote-command-tests--with-mock-dir
    (require 'htmlfontify)
    (make-directory (concat tmp "/src"))
    (write-region "text" nil (concat tmp "/src/file") nil 'silent)
    (let ((hfy-tags-rmap (list (list (concat tmp "/src") (make-hash-table)))))
      (cl-letf (((symbol-function 'hfy-list-files) (lambda (_dir) '("file"))) ((symbol-function 'hfy-subtract-maps) #'ignore)
                ((symbol-function 'hfy-prepare-index) #'ignore) ((symbol-function 'hfy-prepare-tag-map) #'ignore))
        (should (equal (eshell-remote-command-tests--meant-by 'write-region 2 (format "htmlfontify-copy-and-link-dir %s/src %s/html" tmp tmp))
                       (list (concat default-directory "html/file.html"))))))))

(ert-deftest eshell-remote-command-moves-a-working-tree-on-the-host ()
  (eshell-remote-command-tests--with-mock-dir
    (require 'vc-dir)
    (make-directory (concat tmp "/from"))
    (let* ((buffer (generate-new-buffer "tree")) (vc-dir-buffers (list buffer)) (here default-directory))
      (with-current-buffer buffer (setq default-directory (concat here "from/")))
      (unwind-protect
          (cl-letf (((symbol-function 'vc-call-backend) #'ignore) ((symbol-function 'project-forget-project) #'ignore)
                    ((symbol-function 'project-current) #'ignore))
            (eshell-remote-command-tests--result (format "vc-move-working-tree (quote Git) %s/from %s/to" tmp tmp))
            (should (equal (buffer-local-value 'default-directory buffer) (concat here "to/"))))
        (kill-buffer buffer)))))

(defun eshell-remote-command-tests--complete (&rest commands)
  "Complete COMMANDS in an Eshell; return them and the names looked up."
  (let ((asked nil) (complete (symbol-function 'completion-file-name-table)))
    (with-temp-buffer
      (eshell-mode)
      (cl-letf (((symbol-function 'completion-file-name-table)
                 (lambda (name pred action)
                   (when (memq action '(nil t lambda)) (push name asked)) ; Others read no file.
                   (funcall complete name pred action))))
        (list (mapcar (lambda (command)
                        (goto-char (point-max))
                        (insert command)
                        (completion-at-point)
                        (substring-no-properties
                         (string-trim-right (delete-and-extract-region eshell-last-output-end (point-max)))))
                      commands)
              asked)))))

(ert-deftest eshell-remote-command-completes-absolute-names-on-the-host ()
  "They complete as they are typed, for programs and for Eshell's commands."
  (eshell-remote-command-tests--with-mock-dir
    (write-region "" nil (concat default-directory "a-long-name") nil 'silent)
    (pcase-let ((`(,completed ,asked) (eshell-remote-command-tests--complete (concat "*cat " tmp "/a-lo") (concat "rm " tmp "/a-lo"))))
      (should (equal completed (list (concat "*cat " tmp "/a-long-name") (concat "rm " tmp "/a-long-name"))))
      (should asked)
      (should-not (seq-remove #'file-remote-p asked)))))

(ert-deftest eshell-remote-command-completes-names-that-have-a-host ()
  "A name from ~ or on another host is looked up as it is."
  (eshell-remote-command-tests--with-mock-dir
    (let* ((home (file-local-name (expand-file-name "/mock:local:~/")))
           (file (let ((default-directory "/")) (make-temp-file (concat home "eshell-long-name-"))))
           (typed (substring (file-name-nondirectory file) 0 -2)))
      (unwind-protect
          (pcase-let ((`(,completed ,asked)
                       (eshell-remote-command-tests--complete (concat "cat ~/" typed) (concat "cat /mock:other:" home typed) (concat "cat /:" home typed))))
            (should (equal completed (list (concat "cat ~/" (file-name-nondirectory file)) (concat "cat /mock:other:" file) (concat "cat /:" file))))
            (should-not (seq-filter (lambda (name) (file-remote-p (file-local-name name))) asked)))
        (delete-file file)))))

;;; eshell-remote-command-tests.el ends here
