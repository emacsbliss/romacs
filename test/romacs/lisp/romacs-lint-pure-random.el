;;; romacs-lint-pure-random.el --- Random programs against the purity rule  -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; Does the purity rule miss a way to change a caller's value?  Each program
;; stores what it is given in values of its own and then changes something it
;; reaches through those.  One that changed its argument when run has to be
;; reported.  Most of the functions it calls are no list kept here: the machine
;; is asked which there are, and each that the rule lets a core call is called,
;; to see whether it changes an argument or returns a part of one.  Run it after a change of
;; romacs-lint-fresh.el or romacs-lint-pure.el:
;;
;;     HOST -Q --batch -L lisp/elisp/tools \
;;         -l test/romacs/lisp/romacs-lint-pure-random.el \
;;         -f romacs-lint-pure-random-batch SEED COUNT [REVISION]
;;
;; prints each that was missed, and exits with 1 if one was.  The rule has
;; holes that are known.  With REVISION only a program that the rule reported
;; there counts: a hole that the change made.  Silence is no proof: a rare
;; shape takes some seeds and some ten thousand programs.
;;
;; Without -L the rule of the host is judged, not the one of this checkout.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'cl-seq)
(require 'cl-extra)
(load (expand-file-name "romacs-lint-pure-tests" (file-name-directory load-file-name)) nil t)

(defconst romacs-lint-pure-random--root (locate-dominating-file load-file-name "Cargo.lock"))

;;;; Values

(defconst romacs-lint-pure-random--values
  '((list (list 1 2) (list 3 (list 4 5)) (list (list 6)) 1 (list 1 (list 7))) (list 3 1 2) (list :a (list 1) 1 (list 2))
    (list (string ?a ?b) (string ?c)) (vector 2 1) (vector (list 1) (list 2)) (string ?b ?a)
    (let ((h (make-hash-table))) (puthash 1 (list 1) h) h))
  "Forms that make a value which can be changed.")

(defconst romacs-lint-pure-random--atoms
  '(nil nil nil t 0 1 2 9 ?z :a #'identity #'car #'numberp #'< #'list (lambda (_) t) (lambda (p q) (list q p)))
  "Forms for an argument that is no such value.")

(defconst romacs-lint-pure-random--most 200 "How many objects a value may have.")

(defun romacs-lint-pure-random--objects (value)
  "The objects in VALUE that can be changed.
Signal an error where there is no end of them."
  (let ((pending (list value)) (count 0) found)
    (while pending
      (let ((object (pop pending)))
        (when (or (consp object) (hash-table-p object) (and (arrayp object) (> (length object) 0)))
          (when (> (cl-incf count) romacs-lint-pure-random--most) (signal 'circular-list nil))
          (push object found)
          (cond ((consp object) (push (car object) pending) (push (cdr object) pending))
                ((vectorp object) (setq pending (append object pending)))
                ((hash-table-p object) (maphash (lambda (key item) (push key pending) (push item pending)) object))))))
    found))

(defun romacs-lint-pure-random--image (value)
  "The text of VALUE, with what it holds twice."
  (let ((print-circle t)) (prin1-to-string value)))

;;;; What the machine can do to a value

(defvar romacs-lint-pure-random--calls nil
  "For each function the calls (NAME FORM...) that do something of note.
Each FORM is one of the values above, itself, or one of the atoms.")

(defun romacs-lint-pure-random--findings (forms)
  "What the rule says of FORMS, strings of a core, as (DEFINITION . KIND)."
  (cl-loop for text in (apply #'romacs-lint-pure-tests--core "(require 'seq)" "(require 'cl-seq)" "(require 'cl-extra)" forms)
           when (string-match "in \\([^ :]+\\).*?\\[purity-\\([a-z]+\\)\\]" text)
           collect (cons (match-string 1 text) (match-string 2 text))))

(defun romacs-lint-pure-random--function-p (name)
  "Whether NAME says of itself that it is called for its value.
None that starts a process, should the rule forget to report one."
  (and (functionp name) (not (string-match-p "\\`romacs-\\|process\\|--\\|[^[:alnum:]*+/<=>-]" (symbol-name name)))
       (if (subrp (indirect-function name))
           (memq (romacs--subr-effect (indirect-function name)) '(pure reads calls mutates-args mutates-calls))
         (or (member (file-name-base (or (symbol-file name 'defun) "")) '("seq" "cl-seq" "cl-extra"))
             (function-get name 'side-effect-free) (function-get name 'important-return-value)))))

(defun romacs-lint-pure-random--functions ()
  "The functions to try, in an order that a seed can count on.
The rule judges each before it is called: one that may do more than change
its arguments could start a program, and its finding would hide others."
  (let ((barred (make-hash-table :test #'equal)) names)
    (mapatoms (lambda (name) (when (romacs-lint-pure-random--function-p name) (push name names))))
    (pcase-dolist (`(,definition . ,kind)
                   (romacs-lint-pure-random--findings
                    (cl-loop for name in names
                             collect (format "(defun trial-%s (x) %S)" name (cons name (make-list (car (func-arity name)) 'x))))))
      (unless (member kind '("argument" "shared")) (puthash definition t barred)))
    (sort (seq-remove (lambda (name) (gethash (format "trial-%s" name) barred)) names) #'string<)))

(defun romacs-lint-pure-random--arguments (name)
  "Random arguments for NAME, as in `romacs-lint-pure-random--calls'."
  (pcase-let* ((`(,least . ,most) (func-arity name)) (most (if (integerp most) (min most (+ least 3)) (+ least 3))))
    (cl-loop repeat (+ least (random (1+ (- most least))))
             collect (seq-random-elt (if (< (random 5) 3) romacs-lint-pure-random--values romacs-lint-pure-random--atoms)))))

(defun romacs-lint-pure-random--notable-p (name forms)
  "Whether NAME, called with FORMS, changes a value or returns a part of one."
  (ignore-errors
    (let* ((values (mapcar (lambda (form) (eval form t)) forms)) (inhibit-message t) (standard-output #'ignore)
           (held (romacs-lint-pure-random--objects values)) (before (romacs-lint-pure-random--image values))
           (result (apply name values)))
      (or (not (equal before (romacs-lint-pure-random--image values)))
          (cl-intersection (romacs-lint-pure-random--objects result) held :test #'eq)))))

(defun romacs-lint-pure-random--learn (tries)
  "The calls worth making, found with TRIES calls of each function."
  (cl-loop for name in (romacs-lint-pure-random--functions)
           for calls = (cl-loop repeat tries for forms = (romacs-lint-pure-random--arguments name)
                                when (and (seq-some #'romacs-lint-pure-random--value-p forms) (romacs-lint-pure-random--notable-p name forms))
                                collect (cons name forms))
           when calls collect (delete-dups calls)))

;;;; Programs

(defconst romacs-lint-pure-random--forms
  '((PLACE (puthash KEY PLACE h) (puthash KEY (list 1 2) h) (gethash KEY h PLACE) (gethash KEY h) (car PLACE)
           (cdr PLACE) (cadr PLACE) (last PLACE) (or PLACE PLACE) (if (gethash 1 h) PLACE PLACE) (cond (PLACE) (t PLACE))
           (cons PLACE PLACE) (list PLACE PLACE) (append PLACE PLACE) (hash-table-values h) (hash-table-keys h)
           (seq-group-by #'identity PLACE) (plist-get PLACE KEY) (plist-put PLACE KEY PLACE) (assq 1 PLACE) (alist-get 1 PLACE)
           (let ((e PLACE)) INNER) (helper PLACE PLACE))
    (GIVEN x x (car x) (cdr x) (list x) (cons 1 x))
    (STORE (setcdr PLACE ITEM) (setcar PLACE ITEM) (nconc PLACE ITEM) (plist-put PLACE 1 ITEM) (setq VARIABLE ITEM)
           (push ITEM VARIABLE) (push ITEM (cdr PLACE)) (push ITEM (gethash KEY h)) (setf (alist-get 1 VARIABLE) ITEM)
           (setf (gethash 1 h) ITEM) (puthash KEY ITEM h) (puthash ITEM 1 h) (puthash 2 ITEM (puthash 1 (make-hash-table) h))
           (maphash (lambda (_ e) (setcdr INNER ITEM)) h) (dolist (e PLACE) (setcdr INNER ITEM))
           (dotimes (_ 2) STORE (setq VARIABLE PLACE)) (let ((f (lambda () STORE))) (setq VARIABLE PLACE) (funcall f)))
    (CHANGE (nreverse PLACE) (setcar PLACE 9) (setcdr PLACE 9) (aset PLACE 0 ?z) (nconc PLACE (list 9))
            (dolist (e PLACE) (setcar INNER 9)) (maphash (lambda (_ e) (nreverse INNER)) h)
            (maphash (lambda (e _) (setcar INNER 9)) h))
    (HELPER (if a (helper nil a) b) (progn (setq a b) a) (list a b) (cons a b) (mapcar (lambda (a) a) b) (or a b) (car a))
    (KEY 1 2) (VARIABLE l m))
  "What each word of a program stands for, one of these.")

(defun romacs-lint-pure-random--value-p (form)
  "Whether FORM, itself, is one of `romacs-lint-pure-random--values'."
  (memq form romacs-lint-pure-random--values))

(defun romacs-lint-pure-random--spell (call)
  "CALL, now and then through `apply'."
  (if (= (random 8) 0) `(apply #',(car call) (list ,@(cdr call))) call))

(defun romacs-lint-pure-random--fill (form item depth &optional inner)
  "FORM with its words filled in at random, ITEM for what is stored.
INNER means that `e' is bound.  Only DEPTH more places are in a place."
  (pcase form
    ('ITEM item)
    ('INNER (romacs-lint-pure-random--fill 'PLACE item depth t))
    ('CALL (romacs-lint-pure-random--fill
            (romacs-lint-pure-random--spell
             (cl-loop for part in (seq-random-elt (seq-random-elt romacs-lint-pure-random--calls))
                      collect (if (and (romacs-lint-pure-random--value-p part) (= (random 2) 0)) 'PLACE part)))
            item (1- depth) inner))
    ((and 'PLACE (guard (or (<= depth 0) (= (random 3) 0)))) (seq-random-elt (if inner '(e l m) '(l m))))
    ((and (or 'PLACE 'STORE 'CHANGE) (guard (= (random 8) 0))) (romacs-lint-pure-random--fill 'CALL item depth inner))
    ((and (pred symbolp) (let `(,_ . ,choices) (assq form romacs-lint-pure-random--forms)))
     (romacs-lint-pure-random--fill (seq-random-elt choices) item (if (memq form '(PLACE STORE)) (1- depth) depth) inner))
    (`(,head . ,rest)
     (cons (romacs-lint-pure-random--fill head item depth inner) (romacs-lint-pure-random--fill rest item depth inner)))
    (_ form)))

(defun romacs-lint-pure-random--program ()
  "A program (GIVEN HELPER BODY): the form of X, and two bodies.
BODY stores X and then changes something."
  (cl-flet ((fill (form item depth) (romacs-lint-pure-random--fill form item depth)))
    (list (if (= (random 3) 0) (seq-random-elt romacs-lint-pure-random--values) (car romacs-lint-pure-random--values))
          (fill 'HELPER nil 0)
          `(let* ((h (make-hash-table)) (l (list (list 1 2) (list 3))) (m (list 1 (list 2))))
             ,@(when (= (random 2) 0) (list (fill 'STORE (fill 'PLACE nil 1) 2)))
             ,(fill 'STORE (fill 'GIVEN nil 0) 2)
             ,@(when (= (random 2) 0) (list (fill 'STORE (fill 'PLACE nil 1) 2)))
             ,(fill 'CHANGE nil 3)))))

(defconst romacs-lint-pure-random--changes
  '((setcar l 9) (setcdr l 9) (nreverse l) (aset l 0 ?z) (puthash 1 9 l) (setcar (car l) 9) (setcar (cdr l) 9) (setcar (last l) 9) (setcar (car (last l)) 9)
    (aset (car l) 0 ?z) (setcar (aref l 0) 9) (setcar (plist-get l 1) 9) (setcar (gethash 1 l) 9)
    (setcar (car m) 9) (nreverse m) (setcar (aref m 0) 9) (setcar (gethash 1 m) 9) (setcar (plist-get m 1) 9))
  "Changes of L, what a call returned, or of M, another value it was given.")

(defun romacs-lint-pure-random--short-programs (call)
  "The programs that give CALL their argument and make one of the changes then.
In a longer one the rule may see one change and miss another."
  (let* ((values (seq-filter #'romacs-lint-pure-random--value-p call)) (given (seq-random-elt values)) (other (car (remq given values)))
         (form (cl-loop for part in call
                        collect (cond ((not (romacs-lint-pure-random--value-p part)) part) ((eq part given) 'x) ((eq part other) 'm) (part)))))
    (cl-loop for change in romacs-lint-pure-random--changes
             collect (list given nil `(let* ((m ,other) (l ,(romacs-lint-pure-random--spell form))) ,change)))))

;;;; Running them

;; A program may tie a list to itself, or a table's loop may feed the table.

(defun romacs-lint-pure-random--maphash (function table)
  "Call FUNCTION on what TABLE has now."
  (dolist (key (hash-table-keys table)) (funcall function key (gethash key table))))

(defmacro romacs-lint-pure-random--dolist (spec &rest body)
  "As `dolist' for SPEC and BODY, on the elements there are now."
  `(dolist (,(car spec) (let ((items ,(cadr spec))) (romacs-lint-pure-random--objects items) (copy-sequence items))) ,@body))

(defun romacs-lint-pure-random--safe ()
  "An alist from each function that programs call to a safe one.
That signals an error for a value without end.  `list' is a type too."
  (cl-loop for name in (remq 'list (delete-dups (append '(nreverse nconc append last plist-put plist-get assq alist-get seq-group-by)
                                            (mapcar #'caar romacs-lint-pure-random--calls))))
           for safe = (intern (format "romacs-lint-pure-random--safe-%s" name))
           do (let ((name name))
                (defalias safe (lambda (&rest arguments) (romacs-lint-pure-random--objects arguments) (apply name arguments))))
           collect (cons name safe)))

(defun romacs-lint-pure-random--guarded (form safe)
  "Expanded FORM with the functions of SAFE called instead."
  (pcase form
    ((or (pred atom) `(quote . ,_)) form)
    (`(function ,(and name (pred symbolp))) `(function ,(alist-get name safe name)))
    (`(,head . ,rest)
     (cons (if (symbolp head) (alist-get head safe head) (romacs-lint-pure-random--guarded head safe))
           (cl-loop for part in rest collect (romacs-lint-pure-random--guarded part safe))))))

(defun romacs-lint-pure-random--runnable (form safe)
  "FORM of a program as it is run, calling the functions of SAFE."
  (let ((loops '((maphash . romacs-lint-pure-random--maphash) (dolist . romacs-lint-pure-random--dolist))))
    (romacs-lint-pure-random--guarded (macroexpand-all (cl-sublis loops form)) safe)))

(defun romacs-lint-pure-random--changes-p (program safe)
  "Whether PROGRAM, run with the functions of SAFE, changes the value it is given."
  (pcase-let* ((`(,given ,helper ,body) program) (given (eval given t)) (before (romacs-lint-pure-random--image given)) (inhibit-message t))
    (ignore-errors
      (defalias 'helper (eval `(lambda (a b) ,(romacs-lint-pure-random--runnable helper safe)) t))
      (funcall (eval `(lambda (x) ,(romacs-lint-pure-random--runnable body safe)) t) given))
    (not (equal before (romacs-lint-pure-random--image given)))))

;;;; Judging them

(defun romacs-lint-pure-random--silent (programs)
  "Those of PROGRAMS that the rule does not say change what they are given."
  (cl-loop
   for some in (seq-partition programs 500) nconc
   (let ((reported (make-hash-table :test #'equal)))
     (pcase-dolist (`(,definition . ,kind)
                    (romacs-lint-pure-random--findings
                     (cl-loop for (_ helper body) in some for i from 0 for name = (intern (format "helper-%d" i))
                              collect (format "(defun %s (a b) %S)\n(defun trial-%d (x) %S)" name (cl-subst name 'helper helper)
                                              i (cl-subst name 'helper body)))))
       (when (member kind '("argument" "shared")) (puthash (string-remove-prefix "helper-" (string-remove-prefix "trial-" definition)) t reported)))
     (cl-loop for program in some for i from 0 unless (gethash (number-to-string i) reported) collect program))))

(defun romacs-lint-pure-random--rule (revision)
  "The text of the rule's files as they are at REVISION of this checkout."
  (let ((default-directory romacs-lint-pure-random--root)
        (process-environment (append '("GIT_DIR" "GIT_WORK_TREE" "GIT_INDEX_FILE") process-environment)))
    (cl-loop for name in '("romacs-lint-fresh" "romacs-lint-pure")
             collect (with-temp-buffer
                       (unless (eq 0 (call-process "git" nil t nil "show" (format "%s:lisp/elisp/tools/%s.el" revision name)))
                         (error "No %s at %s: %s" name revision (buffer-string)))
                       (buffer-string)))))

(defun romacs-lint-pure-random--load (texts)
  "Load TEXTS, the files of a rule, over the rule there is."
  (dolist (text texts)
    (let ((file (make-temp-file "romacs-lint-rule" nil ".el" text)))
      (unwind-protect (load file nil t) (delete-file file)))))

(defun romacs-lint-pure-random-run (seed count &optional revision)
  "Run the short programs of every call and COUNT longer ones.
The string SEED chooses them.  Return those that the rule misses, with
REVISION only those that it reported there."
  (random seed)
  (let* ((older (and revision (romacs-lint-pure-random--rule revision)))
         (calls (setq romacs-lint-pure-random--calls (romacs-lint-pure-random--learn 150)))
         (safe (romacs-lint-pure-random--safe))
         (programs (nconc (cl-loop for some in calls nconc (mapcan #'romacs-lint-pure-random--short-programs some))
                          (cl-loop repeat count collect (romacs-lint-pure-random--program))))
         (changed (seq-filter (lambda (program) (romacs-lint-pure-random--changes-p program safe)) programs))
         (missed (romacs-lint-pure-random--silent changed)))
    (message "%d functions, %d programs, %d change what they are given, %d missed"
             (length calls) (length programs) (length changed) (length missed))
    (if (not older) missed
      (romacs-lint-pure-random--load older)
      (cl-set-difference missed (romacs-lint-pure-random--silent missed) :test #'eq))))

(defun romacs-lint-pure-random-batch ()
  "Run the SEED, COUNT and perhaps REVISION of the command line and exit."
  (let ((missed (romacs-lint-pure-random-run (pop command-line-args-left) (string-to-number (pop command-line-args-left))
                                             (pop command-line-args-left))))
    (pcase-dolist (`(,given ,helper ,body) missed) (message "Missed: x %S, (helper a b) %S: %S" given helper body))
    (kill-emacs (if missed 1 0))))

(provide 'romacs-lint-pure-random)
;;; romacs-lint-pure-random.el ends here
