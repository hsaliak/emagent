;;; emagent-compile-test.el --- Each file compiles alone -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `make compile' compiles every file in one Emacs, where an earlier
;; file can make a variable known to a later one.  MELPA and native
;; compilation compile each file in a fresh Emacs, so this test does
;; the same, and fails on any warning.

;;; Code:

(require 'ert)
(require 'emagent-test-helpers)

(defun emagent-compile-test--package-dirs ()
  "Return the directories of the two packages."
  (let ((root (expand-file-name ".." emagent-test-dir)))
    (mapcar (lambda (name) (expand-file-name name root))
            '("emagent-acp-client" "emagent"))))

(defun emagent-compile-test--problem (emacs directory dirs file)
  "Compile FILE alone with EMACS, writing output to DIRECTORY.
DIRS go on the load path.  Return a message when it warns, or nil."
  (with-temp-buffer
    (let ((status (apply #'call-process emacs nil t nil
                         "-Q" "--batch"
                         (append
                          (mapcan (lambda (dir) (list "-L" dir)) dirs)
                          (list "--eval" "(setq byte-compile-error-on-warn t)"
                                "--eval" (format "(setq byte-compile-dest-file-function
 (lambda (file) (expand-file-name (file-name-nondirectory file) %S)))"
                                                 directory)
                                "-f" "batch-byte-compile" file)))))
      (unless (eql status 0)
        (format "%s: %s" (file-name-nondirectory file)
                (string-trim (buffer-string)))))))

(ert-deftest emagent-compile-each-file-compiles-alone ()
  "Every package file byte-compiles without a warning in a fresh Emacs."
  (let ((emacs (expand-file-name invocation-name invocation-directory))
        (directory (make-temp-file "emagent-compile" t))
        (dirs (emagent-compile-test--package-dirs))
        (problems nil))
    (unwind-protect
        (dolist (dir dirs)
          (dolist (file (directory-files dir t "\\.el\\'"))
            (when-let* ((problem (emagent-compile-test--problem
                                  emacs directory dirs file)))
              (push problem problems))))
      (delete-directory directory t))
    (should-not problems)))

(provide 'emagent-compile-test)

;;; emagent-compile-test.el ends here
