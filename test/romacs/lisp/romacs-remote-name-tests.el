;;; romacs-remote-name-tests.el --- Remote file-name components -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'romacs-remote)

(ert-deftest romacs-remote-unparsed-name-is-local ()
  "The handler regexp also matches local names containing colons."
  (should-not (file-remote-p "/urn:nbn:de"))
  (should (equal (file-name-nondirectory "/urn:nbn:de") "urn:nbn:de"))
  (should (equal (file-name-directory "/urn:nbn:de") "/"))
  (should (equal (file-name-as-directory "/foo:h:/x") "/foo:h:/x/"))
  (should (equal (directory-file-name "/foo:h:/x/") "/foo:h:/x")))

(ert-deftest romacs-remote-name-has-only-one-prefix ()
  "The local part of a remote name can itself look like a remote name."
  (let ((file "/ssh:outer:/ssh:inner:"))
    (should (equal (file-name-nondirectory file) "ssh:inner:"))
    (should (equal (file-name-directory file) "/ssh:outer:/"))
    (should (equal (file-name-as-directory file) "/ssh:outer:/ssh:inner:/"))
    (should (equal (directory-file-name (concat file "/")) file)))
  (should (equal (file-name-as-directory "/ssh:outer:") "/ssh:outer:/"))
  (should (equal (directory-file-name "/ssh:outer:/") "/ssh:outer:/")))

(provide 'romacs-remote-name-tests)
;;; romacs-remote-name-tests.el ends here
