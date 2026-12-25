;;; treesit-typing.el --- scaling probe  -*- lexical-binding: t -*-

;; Twenty letters typed in the middle of a parsed Rust buffer of N lines, about
;; 1 and 4 MB.  Each reparse reuses the items around it and compares no more of
;; the two trees than differs: the size of the buffer costs nothing.
(scaling-probe treesit-typing :n 20000 :k 4 :budget 0.25
  :setup (with-current-buffer (get-buffer-create " scaling-treesit-typing")
           (dotimes (i n)
             (insert (format "fn f%d(x: u32) -> u32 { let y = x + %d; y * 2 }\n" i i)))
           (let ((parser (treesit-parser-create 'rust)))
             (treesit-parser-add-notifier parser #'ignore)
             (treesit-parser-root-node parser)
             (goto-char (/ (point-max) 2))
             parser))
  :body (with-current-buffer (treesit-parser-buffer it)
          (dotimes (_ 20)
            (insert "x")
            (treesit-parser-root-node it))))
