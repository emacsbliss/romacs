;;; library-ui-search.el --- The Library screen's search line  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Maintainer: Thanos Apollo <public@thanosapollo.org>

;;; Commentary:
;; A search as the Library screen shows it, in a box over what it finds, and
;; as it is typed: `library-ui-search-read' completes its fields and values
;; where the cursor is, over that line and drawn as it is.

;;; Code:

(require 'library)
(require 'library-ui-look)
(require 'romacs-page-draw)
(require 'romacs-complete-state)
(require 'romacs-truncate)
(require 'romacs-ui-field-read)

(defvar library-ui-search-history nil "The searches typed.")

;;;; What may be typed

(defvar library-ui-search--asked nil
  "What the core said last of an input: ((TEXT . AT) . (BEG END CANDIDATES)).
What completes, draws and marks the same input asks once.")

(defun library-ui-search--ask (text at)
  "What may stand AT in the search TEXT, as `library-query-complete' says:
nothing where one of that stands already."
  (unless (equal (car library-ui-search--asked) (cons text at))
    (setq library-ui-search--asked
          (cons (cons text at)
                (pcase (library-query-complete text at)
                  ((and `(,beg ,end ,values) (guard (assoc-string (substring text beg end) values t)))
                   (list beg end nil))
                  (found found)))))
  (cdr library-ui-search--asked))

(defun library-ui-search--prefix-p (raw)
  "Whether RAW is an unfinished field prefix for the current input."
  (let* ((candidates
          (if (minibufferp)
              (nth 2 (library-ui-search--ask (minibuffer-contents-no-properties)
                                             (max 0 (- (point) (minibuffer-prompt-end)))))
            (nth 3 library-ui-search--asked)))
         (entry (assoc raw candidates)))
    (and entry (null (cadr entry)))))

(defun library-ui-search--table (string _pred action)
  "A completion table of what may stand at the end of the search STRING.
`library-ui-search--all' alone says what: it knows where the cursor is."
  (pcase action
    ('metadata '(metadata (category . library-query) (display-sort-function . identity)
                          (affixation-function . library-ui-search--affixes)
                          (romacs-complete-term-prefix-p . library-ui-search--prefix-p)))
    (`(boundaries . ,after)
     (let ((at (length string)))
       (pcase (library-ui-search--ask (concat string after) at)
         (`(,beg ,end ,(pred consp)) `(boundaries ,beg . ,(- end at)))
         (_ `(boundaries ,at . 0)))))
    ('nil string)))

(defun library-ui-search--try (string _table _pred point)
  "Complete STRING at POINT if one value alone may stand there.
Else it stays, which is an answer too: no other style is asked."
  (pcase (library-ui-search--ask string point)
    (`(,beg ,end ((,value ,count . ,_)))
     (pcase-let ((`(,before . ,after)
                  (romacs-complete-join-term
                   (concat (substring string 0 beg) value)
                   (substring string end)
                   (null count))))
       (cons (concat before after) (length before))))
    (_ (cons string point))))

(defvar-local library-ui-search-suggest t "Whether to list words under the input.")

(defun library-ui-search--all (string _table _pred point)
  "What may stand at POINT in STRING, whatever comes after it."
  (when library-ui-search-suggest
    (pcase (library-ui-search--ask string point)
      (`(,beg ,_ ,(and candidates (pred consp))) (nconc (mapcar #'car candidates) beg)))))

(add-to-list 'completion-styles-alist
             '(library-ui-search library-ui-search--try library-ui-search--all
                                 "A Library search, as its core reads it."))
(add-to-list 'completion-category-defaults '(library-query (styles library-ui-search)))

(defconst library-ui-search--examples
  '(("type:" . "book, paper, film") ("tag:" . "a subject") ("year:" . "2015, >2015, 2010..2015")
    ("is:" . "reading, done, new"))
  "What each field takes, as its name is listed; for \"in:\" see
`library-ui-search--sources'.")

(defvar library-ui-search--sources nil "Some sources there are, in words, once asked for in a read.")

(defun library-ui-search--sources ()
  "The sources with the most items, in words."
  (with-memoization library-ui-search--sources
    (let ((names (delq nil (mapcar #'car (library-count-by 'source nil 3)))))
      (if names (romacs-truncate (string-join names ", ") 40) "a source"))))

(defun library-ui-search--example (value)
  "What VALUE takes if it is a field's name, or nothing."
  (if (equal value "in:") (library-ui-search--sources)
    (alist-get value library-ui-search--examples "" nil #'equal)))

(defun library-ui-search--affixes (values)
  "VALUES as they are listed: an icon before, where any has one, how many items
have one after, or after a field, in the accent, what it takes."
  (let* ((found (mapcar (lambda (value) (cdr (assoc value (nth 3 library-ui-search--asked))))
                        values))
         (counts (mapcar (lambda (candidate)
                           (if (car candidate) (romacs-grouped (car candidate)) ""))
                         found))
         (icons (mapcar (lambda (candidate)
                          (library-ui--icon (cadr candidate) (if (eq (cadr candidate) 'tag) 'romacs-ui-info 'romacs-ui-accent)))
                        found))
         (none (if (seq-every-p #'string-empty-p icons) "" "  "))
         (width (seq-max (cons 0 (mapcar #'string-width values))))
         (room (seq-max (cons 0 (mapcar #'length counts)))))
    (cl-mapcar (lambda (value icon count)
                 (list (if (string-suffix-p ":" value) (library-ui-search-field value) value)
                       (if (string-empty-p icon) none (concat icon " "))
                       (concat (make-string (+ 3 (- width (string-width value))
                                               (if (string-empty-p count) 0 (- room (length count))))
                                            ?\s)
                               (library-ui--muted (if (string-empty-p count) (library-ui-search--example value) count)))))
               values icons counts)))

;;;; What is shown

(defun library-ui-search-field (text)
  "TEXT, an example of what may be typed: a field's name in the accent, and
what is after it muted."
  (let ((name (if (string-match "\\`[a-z]+:" text) (match-end 0) 0)))
    (concat (propertize (substring text 0 name) 'face 'romacs-ui-accent)
            (library-ui--muted (substring text name)))))

(defvar-keymap library-ui-search-line-map
  :doc "Keys of the mouse on the search line, which library-ui.el adds to."
  "<down-mouse-1>" #'ignore)

(defun library-ui-search--typing-p (text span at)
  "Whether what is at SPAN in the search TEXT, unknown, is still typed AT it."
  (and at (<= (car span) at (cdr span))
       (let ((token (substring text (car span) (cdr span))))
         (or (string-match-p ":\\'\\|\\`-?year:[0-9.]*\\'" token)
             (nth 2 (library-ui-search--ask text at))))))

(defun library-ui-search--look (term)
  "The look of TERM's box, of a field and its values, or nil for a word."
  (when-let* ((field (plist-get term :field)))
    (if (plist-get term :not) 'warning
      (pcase field ("type" 'accent) ("tag" 'info) ("is" 'success) (_ 'muted)))))

(defun library-ui-search--typed-look (token)
  "The look of TOKEN's box, which finds nothing yet: its field's."
  (if (string-match "\\`\\(-\\)?\\([a-z]+\\):" token)
      (library-ui-search--look (list :field (match-string 2 token) :not (match-string 1 token)))
    'muted))

(defun library-ui-search--parts (text query at)
  "The search TEXT, whose QUERY is parsed, part by part: (PARTS . IGNORED).
Each part is (BEG END LOOK), LOOK its box's or nil for one without.  IGNORED
are the spans nothing is known by, unless still typed AT it."
  (let* ((terms (seq-filter (lambda (term) (plist-get term :beg)) (plist-get query :terms)))
         (parts (mapcar (pcase-lambda ((and term (map :beg :end))) (list beg end (library-ui-search--look term)))
                        terms))
         (ignored nil))
    (pcase-dolist ((and span `(,beg . ,end)) (plist-get query :unknown))
      (let ((typing (library-ui-search--typing-p text span at)))
        (unless typing (push span ignored))
        ;; One of a term's values is drawn with the term.
        (unless (seq-some (lambda (term) (<= (plist-get term :beg) beg end (plist-get term :end))) terms)
          (push (list beg end (and typing (library-ui-search--typed-look (substring text beg end)))) parts))))
    (cons (sort parts :key #'car) (nreverse ignored))))

(defconst library-ui-search--box-room 3
  "The pixels between a blank at the side of a part's text and its box's edge,
where the cursor stands clear of that.")

(defun library-ui-search--box (text look &optional side)
  "TEXT in LOOK's box, a blank at each side of it, which SIDE pixels are round."
  (romacs-ui-tag text :look look :bleed (cons (+ library-ui-search--box-room (or side 0)) (if side 0 -3))))

(defun library-ui-search--part (text part ignored)
  "PART of the search TEXT as it shows, with what is in the spans IGNORED said."
  (pcase-let* ((`(,beg ,end ,look) part)
               (words (substring text beg end))
               (drawn (if look (library-ui-search--box words look) words))
               (start (if look (1- beg) beg)))
    (pcase-dolist (`(,from . ,to) ignored drawn)
      (when (<= beg from to end)
        (add-face-text-property (- from start) (- to start) 'library-ui-ignored nil drawn)))))

(defun library-ui-search--words (text spans)
  "What is at SPANS in TEXT."
  (mapcar (pcase-lambda (`(,beg . ,end)) (substring-no-properties text beg end)) spans))

(defun library-ui-search--drawn (text query at)
  "TEXT, whose QUERY is parsed, part by part: (DRAWN . IGNORED).
IGNORED is what nothing is known by, unless it is still typed AT it."
  (pcase-let ((`(,parts . ,ignored) (library-ui-search--parts text query at)))
    (cons (mapconcat (lambda (part) (library-ui-search--part text part ignored)) parts " ")
          (library-ui-search--words text ignored))))

(defun library-ui-search--end (width)
  "The column at which a search line WIDTH columns wide ends: a column before its
box does, as what is typed there has one for the cursor."
  (1- (library-ui-inner width)))

(defun library-ui-search--notes (ignored count width)
  "What stands at the right of the search line, WIDTH columns wide: the words
IGNORED and COUNT, a text."
  (let ((notes (delq nil (list (and ignored (concat (string-join ignored ", ") " ignored")) count))))
    (if (and notes (>= width 44)) (library-ui--muted (string-join notes " · ")) "")))

(defun library-ui-search-line (width drawn &optional ignored count uneven)
  "The search line, WIDTH columns wide: DRAWN, and at its right the words
IGNORED and COUNT, a text.  UNEVEN says that wider windows show it as well
\(`library-ui-uneven-p')."
  (let* ((right (library-ui-search--notes ignored count width))
         (inner (library-ui-search--end width))
         (room (- inner (if (string-empty-p right) 0 (+ 3 (string-width right)))))
         (left (romacs-truncate (concat (romacs-ui-field-mark) drawn) (max 10 room)))
         ;; Plain spaces where they do, as in the rows (`library-ui-results--joined'):
         ;; a display property makes each paint of the page several times slower.
         (end (cond ((string-empty-p right) "")
                    (uneven (romacs-ui-field-at-right right 0))
                    (t (concat (make-string (max 1 (- inner (string-width right) (string-width left))) ?\s) right)))))
    (propertize
     (romacs-page-field-over (concat left end "\n"))
     'keymap library-ui-search-line-map 'mouse-face 'highlight 'pointer 'hand 'help-echo "Search the Library")))

(defun library-ui-search-head (text query width &optional at count uneven)
  "The search TEXT, whose QUERY is parsed, over what it finds, COUNT of them.
AT is where the cursor is in it while it is typed.  WIDTH and UNEVEN are
`library-ui-search-line''s."
  (pcase-let ((`(,drawn . ,ignored) (library-ui-search--drawn text query at)))
    (library-ui-search-line width (if (string-empty-p text) (library-ui--muted "All") drawn)
                            ignored count uneven)))

;; For a header line, which reads a % as the start of a construct, and which
;; is made for each redisplay.
(defun library-ui-search-brief (text count room)
  "The search TEXT and COUNT, a text, in ROOM columns; nil where they have none."
  (let* ((text (if (string-empty-p text) "All" text)) (width (string-width text))
         (count (if count (concat " · " count) ""))
         (left (- room (string-width count))))
    (when (>= left (min 8 width))
      (library-ui--muted
       (string-replace "%" "%%" (concat (if (> width left) (romacs-truncate text left) text)
                                        count))))))

;;;; Typing it

(defun library-ui-search-words ()
  "The words offered at point in the search minibuffer."
  (nth 2 (library-ui-search--ask (minibuffer-contents-no-properties) (- (point) (minibuffer-prompt-end)))))

(defun library-ui-search--typed-keys ()
  "The commands of this minibuffer to know where the cursor is, each with what
it does."
  (let ((offered (length (library-ui-search-words))))
    `(,@(and (> offered 0) '((romacs-complete-insert . "complete")))
      (exit-minibuffer . "keep") (abort-minibuffers . "cancel") (minibuffer-keyboard-quit . "cancel")
      ,@(and (> offered 1) '((next-line . "next") (previous-line . "previous"))))))

(defun library-ui-search--draw-part (start text part)
  "Draw the PART of the search TEXT that has a box, TEXT being at START.
The box is on the part alone, and reaches over the blanks beside it: over
the space before, where the first is, and the second.  With the cursor on
these it stays beside the text it is at."
  (pcase-let ((`(,beg ,end ,look) part) (blank (propertize " " 'cursor t)))
    (when look
      (let ((beg (+ start beg)) (end (+ start end))
            (box (library-ui-search--box (substring text beg end) look (default-font-width))))
        (romacs-ui-field-overlay (1- beg) beg 'before-string blank)
        (apply #'romacs-ui-field-overlay beg end 'after-string blank (text-properties-at 1 box))))))

(defvar-local library-ui-search--count nil
  "How many this screen's search finds, and so the input that is typed over it:
\(COUNT WIDTH TEXT END), COUNT a text or nil, WIDTH the columns of the search
line, TEXT what was searched and END the column of the input it all ends at, or
nil for the last in each window.")

(defvar-local library-ui-search--ignored nil "The words of the input that are ignored.")

(defun library-ui-search--typed-note ()
  "What is at the input's right, as the search line says it, and where it ends.
How many are found is only said of what was searched for."
  (pcase library-ui-search--count
    (`(,count ,(and width (pred identity)) ,text ,end)
     (cons (library-ui-search--notes
            library-ui-search--ignored
            (and (equal (string-trim text) (string-trim (minibuffer-contents-no-properties))) count) width)
           end))))

(defun library-ui-search-counted (count width text)
  "Say COUNT, a text or nil, how many TEXT finds, at the right of the search
typed over this screen, now or once one is, as the search line does, WIDTH
columns wide."
  (let ((counted (list count width text
                       ;; Where plain spaces have it at rest.
                       (unless (library-ui-uneven-p)
                         (library-ui-search--end width)))))
    (setq library-ui-search--count counted)
    (pcase-dolist (`(,_ . ,minibuffer) romacs-ui-field-readings)
      (when (buffer-live-p minibuffer)
        (with-current-buffer minibuffer
          (setq library-ui-search--count counted)
          (romacs-ui-field-draw-note))))))

(defun library-ui-search-renew ()
  "Suggest from what the Library has now in each search typed over this screen."
  (when romacs-ui-field-readings
    (setq library-ui-search--asked nil library-ui-search--sources nil)
    (romacs-ui-field-suggest-again)))

(defun library-ui-search--draw-text (text)
  "Draw TEXT, the input, as the search line has it, and return the columns of
the blanks in its boxes."
  (pcase-let* ((start (minibuffer-prompt-end))
               (`(,parts . ,ignored) (library-ui-search--parts text (library-query text) (- (point) start))))
    (dolist (part parts) (library-ui-search--draw-part start text part))
    (pcase-dolist (`(,beg . ,end) ignored)
      (romacs-ui-field-overlay (+ start beg) (+ start end) 'face 'library-ui-ignored 'priority 1))
    (setq library-ui-search--ignored (library-ui-search--words text ignored))
    (* 2 (seq-count (lambda (part) (nth 2 part)) parts))))

(defun library-ui-search-read (text show hint &optional keys)
  "Read a search over the search line of the selected window, TEXT at first,
calling SHOW with it and where the cursor is in it, each time that changes.
HINT returns what the line says while there is none.
KEYS, if given, returns the commands to show while typing."
  (setq library-ui-search--asked nil library-ui-search--sources nil)
  (let ((screen (current-buffer)))
    (minibuffer-with-setup-hook
        (lambda ()
          (setq-local completion-styles nil) ; but the search's own
          ;; Said once this prompt has its place, whose width it needs.
          (setq library-ui-search--count (buffer-local-value 'library-ui-search--count screen)))
      (romacs-ui-field-read #'library-ui-search--table 'library-ui-search-history text
                            :keys (or keys #'library-ui-search--typed-keys) :changed show
                            :draw #'library-ui-search--draw-text :note #'library-ui-search--typed-note
                            :hint (lambda ()
                                    (setq library-ui-search--ignored nil)
                                    (library-ui--muted (substring-no-properties (or (funcall hint) ""))))))))

(provide 'library-ui-search)
;;; library-ui-search.el ends here
