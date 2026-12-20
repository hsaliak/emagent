;;; emagent-package.el --- Build and test the MELPA recipes -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Build from the working tree, then install in a separate Emacs process.

;;; Code:

(require 'package)
(require 'lisp-mnt)
(require 'seq)

(eval-when-compile
  ;; An interpreted install also loads this file, without package-build.
  (when (bound-and-true-p byte-compile-current-file)
    (require 'package-build)))

(declare-function package-recipe-lookup "ext:package-recipe" (name))
(declare-function package-build-expand-files-spec "ext:package-build" (rcp &optional assert repo spec))
(declare-function package-build--build-package "ext:package-build" (rcp files))
(declare-function package-build-dump-archive-contents "ext:package-build" (&optional file pretty-print))

(defun emagent-package-build ()
  "Build both recipe tarballs and a local package archive index."
  (require 'package-build)
  (let ((package-build-archive-dir
         (file-name-as-directory (expand-file-name (getenv "EMAGENT_PACKAGE_ARCHIVE_DIR"))))
        (package-build-recipes-dir (expand-file-name "test/recipes")))
    (make-directory package-build-archive-dir t)
    (dolist (name '("emagent-acp" "emagent"))
      (let* ((recipe (package-recipe-lookup name))
             (files (package-build-expand-files-spec recipe t default-directory))
             (libraries (directory-files name nil "\\`[^.].*\\.el\\'"))
             (packaged (seq-filter (lambda (file) (string-suffix-p ".el" file))
                                    (mapcar #'cdr files)))
             (main (car (rassoc (concat name ".el") files))))
        (unless main
          (error "Recipe %s is missing its main library" name))
        (setq packaged (sort packaged #'string<))
        (unless (equal libraries packaged)
          (error "Recipe %s packages Elisp files %S, expected %S" name packaged libraries))
        (oset recipe version (lm-version main))
        (oset recipe time 0)
        ;; Use MELPA's tarball builder without fetching or checking out a ref.
        (package-build--build-package recipe files)))
    (package-build-dump-archive-contents)))

(defun emagent-package-install ()
  "Install emagent and its declared dependency in a fresh package directory."
  (let* ((user-emacs-directory (file-name-as-directory (make-temp-file "emagent-install-" t)))
         (package-user-dir (expand-file-name "elpa" user-emacs-directory))
         (package-archives
          `(("local" . ,(file-name-as-directory (getenv "EMAGENT_PACKAGE_ARCHIVE_DIR"))))))
    (unwind-protect
        (progn
          (package-initialize)
          (package-refresh-contents)
          (package-install 'emagent)
          (dolist (library '(emagent-acp emagent))
            (let ((file (locate-library (symbol-name library))))
              (unless (and file (file-in-directory-p file package-user-dir))
                (error "%s was not installed from the local archive" library)))
            (require library)))
      (delete-directory user-emacs-directory t))))

(provide 'emagent-package)

;;; emagent-package.el ends here
