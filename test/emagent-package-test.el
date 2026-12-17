;;; emagent-package-test.el --- Packaging checks -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Checks of the package layout that `package-vc-install' sees: one
;; directory for each package, headers, and autoloads.  The startup
;; check loads the generated autoloads in a new Emacs and requires that
;; no package file is loaded and no process starts (AGENTS.md,
;; "Startup cost is zero").

;;; Code:

(require 'ert)
(require 'lisp-mnt)
(require 'emagent-test-helpers)

(defconst emagent-package-test--root (expand-file-name ".." emagent-test-dir)
  "The repository root.")

(defun emagent-package-test--dir (package)
  "Return the source directory of PACKAGE."
  (expand-file-name package emagent-package-test--root))

(ert-deftest emagent-package-layout-and-headers ()
  "Each package has its own directory and a main file with full headers."
  (pcase-dolist (`(,package . ,requires)
                 '(("emagent-acp" . ((emacs "29.1")))
                   ("emagent" . ((emacs "29.1") (emagent-acp "0.1.0")))))
    (let ((main (expand-file-name (concat package ".el") (emagent-package-test--dir package))))
      (should (file-exists-p main))
      (lm-with-file main
        (should (lm-header "Version"))
        (should (lm-header "URL"))
        (should (equal (car (read-from-string (lm-header "Package-Requires"))) requires))))
    ;; Every file of a directory is named PACKAGE.el or PACKAGE-MODULE.el,
    ;; as MELPA requires.
    (dolist (file (directory-files (emagent-package-test--dir package) nil "\\.el\\'"))
      (should (string-match-p (format "\\`%s[-.]" package) file))
      (when (equal package "emagent")
        (should-not (string-match-p "\\`emagent-acp[-.]" file))))))

(ert-deftest emagent-package-autoloads-cost-nothing ()
  "Loading the autoloads defines the commands and loads no package code."
  (let* ((out (make-temp-file "emagent-autoloads" t))
         (emacs (expand-file-name invocation-name invocation-directory))
         (code
          `(progn
             (require 'loaddefs-gen)
             (dolist (dir ',(list (emagent-package-test--dir "emagent-acp")
                                  (emagent-package-test--dir "emagent")))
               (let ((file (expand-file-name
                            (concat (file-name-nondirectory dir) "-autoloads.el") ,out)))
                 (loaddefs-generate dir file)
                 (add-to-list 'load-path dir)
                 (load file nil t)))
             (princ (format "%S" (list (featurep 'emagent) (featurep 'emagent-acp)
                                       (featurep 'org) (length (process-list))
                                       (and (fboundp 'emagent) (autoloadp (symbol-function 'emagent)))
                                       (commandp 'emagent-refine)
                                       (commandp 'emagent-list-sessions)
                                       (commandp 'emagent-diff-mode)
                                       (commandp 'emagent-menu)
                                       (featurep 'emagent-menu)
                                       (featurep 'emagent-sessions)))))))
    (unwind-protect
        (with-temp-buffer
          (should (eql 0 (call-process emacs nil t nil "-Q" "--batch"
                                       "--eval" (prin1-to-string code))))
          (goto-char (point-max))
          (backward-sexp)
          (should (equal (read (current-buffer)) '(nil nil nil 0 t t t t t nil nil))))
      (delete-directory out t))))

(provide 'emagent-package-test)

;;; emagent-package-test.el ends here
