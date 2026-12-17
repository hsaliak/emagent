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

(defun emagent-lint--add-local-package-lint ()
  "Put the package-lint of `make lint-deps' on `load-path', if present."
  (dolist (dir (file-expand-wildcards
                (expand-file-name ".lint/elpa/package-lint-*" emagent-lint--root)))
    (add-to-list 'load-path dir)))

(defun emagent-lint-batch ()
  "Lint the files in `command-line-args-left' and exit."
  (let ((files command-line-args-left)
        (problems nil))
    (setq command-line-args-left nil)
    (emagent-lint--add-local-package-lint)
    (dolist (file files)
      (setq problems (append problems (emagent-lint--checkdoc file))))
    (if (not (require 'package-lint nil t))
        (message "package-lint is not installed; run `make lint-deps'.  Only checkdoc ran.")
      ;; The packages are not in an archive, so package-lint cannot
      ;; see that `emagent' may depend on `emagent-acp'.
      (let ((package-archive-contents
             (cons (list 'emagent-acp
                         (package-desc-create :name 'emagent-acp :version '(0 1 0)))
                   (bound-and-true-p package-archive-contents))))
        (dolist (file files)
          (setq problems (append problems (emagent-lint--package-lint file))))))
    (mapc (lambda (problem) (message "%s" problem)) problems)
    (kill-emacs (if problems 1 0))))

(provide 'emagent-lint)

;;; emagent-lint.el ends here
