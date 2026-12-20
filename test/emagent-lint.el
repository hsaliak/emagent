;;; emagent-lint.el --- Lint checks for emagent -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `emagent-lint-batch' runs checkdoc on the files on the command
;; line, and package-lint when it is installed.  It exits non-zero on
;; any warning.  `make lint-deps' installs package-lint into .lint/.
;;
;; The repository holds two packages, `emagent-acp' and `emagent', so
;; each file is linted against the main file of its own package.

;;; Code:

(require 'cl-lib)
(require 'checkdoc)
(require 'check-declare)
(require 'package)

(defconst emagent-lint--root
  (file-name-directory (directory-file-name
                        (file-name-directory (or load-file-name buffer-file-name))))
  "The repository root.")

(defun emagent-lint--main-file (file)
  "Return the main file of the package that FILE belongs to."
  (let ((package (if (string-match-p "\\`emagent-acp[-.]" (file-name-nondirectory file))
                     "emagent-acp"
                   "emagent")))
    (expand-file-name (concat package "/" package ".el") emagent-lint--root)))

(defun emagent-lint--checkdoc (file)
  "Return the checkdoc problems of FILE as strings."
  (with-current-buffer (find-file-noselect file)
    (let ((checkdoc-diagnostic-buffer "*checkdoc*")
          (problems nil))
      (cl-letf (((symbol-function 'checkdoc-create-error)
                 (lambda (text start _end &optional _unfixable)
                   (push (format "%s:%d: %s" file (line-number-at-pos start) text)
                         problems)
                   nil)))
        (checkdoc-current-buffer t))
      (nreverse problems))))

(defvar package-lint-main-file)
(declare-function package-lint-buffer "package-lint")

(defun emagent-lint--package-lint (file)
  "Return the package-lint problems of FILE as strings."
  (with-current-buffer (find-file-noselect file)
    (let ((package-lint-main-file (emagent-lint--main-file file)))
      (mapcar (lambda (issue) (format "%s:%d: %s" file (car issue) (nth 3 issue)))
              (package-lint-buffer)))))

(defun emagent-lint--local-dependency ()
  "Return the descriptor of the local ACP package for package-lint."
  (with-temp-buffer
    (insert-file-contents (emagent-lint--main-file "emagent-acp.el"))
    (package-buffer-info)))

(defun emagent-lint-batch ()
  "Lint the files in `command-line-args-left' and exit."
  (let ((package-user-dir (expand-file-name ".lint/elpa" emagent-lint--root))
        (files command-line-args-left)
        (problems nil))
    (setq command-line-args-left nil)
    (package-initialize)
    (dolist (file files)
      (setq problems (append problems (emagent-lint--checkdoc file))))
    (if (not (require 'package-lint nil t))
        (let ((help "package-lint is not installed; run `make lint-deps'."))
          (if (equal (getenv "LINT_REQUIRE_PACKAGE_LINT") "1")
              (push help problems)
            (message "%s  Only checkdoc ran." help)))
      ;; package-lint also accepts installed package descriptors.  Supply
      ;; the metadata from the local ACP library before either package ships.
      (let ((package-alist (cons (list 'emagent-acp (emagent-lint--local-dependency))
                                 package-alist)))
        (dolist (file files)
          (setq problems (append problems (emagent-lint--package-lint file))))))
    (mapc (lambda (problem) (message "%s" problem)) problems)
    (kill-emacs (if problems 1 0))))

(defun emagent-lint-check-declare-batch ()
  "Check declarations in `command-line-args-left' and exit."
  (let ((files command-line-args-left)
        (warn (symbol-function 'check-declare-warn))
        (failed nil))
    (setq command-line-args-left nil)
    ;; Malformed declarations emit a warning but do not enter the returned list.
    (cl-letf (((symbol-function 'check-declare-warn)
               (lambda (&rest args)
                 (setq failed t)
                 (apply warn args))))
      (apply #'check-declare-files files))
    (kill-emacs (if failed 1 0))))

(provide 'emagent-lint)

;;; emagent-lint.el ends here
