;;; gnutls-negotiate-tests.el --- Tests for a failed negotiation  -*- lexical-binding: t; -*-

(require 'ert)
(require 'gnutls)

(ert-deftest gnutls-negotiate-without-a-process-spares-the-buffer-s-own ()
  "A failed lookup's nil deletes no process: nil names the current buffer's."
  (with-temp-buffer
    (let ((own (make-pipe-process :name "own" :buffer (current-buffer) :noquery t)))
      (unwind-protect
          (progn
            (should-error (gnutls-negotiate :process nil :hostname "localhost")
                          :type 'wrong-type-argument)
            (should (process-live-p own)))
        (delete-process own)))))

(provide 'gnutls-negotiate-tests)
;;; gnutls-negotiate-tests.el ends here
