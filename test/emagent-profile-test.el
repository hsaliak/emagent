;;; emagent-profile-test.el --- Conformance profile lint -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Enforces docs/CONFORMANCE.org rules 1 to 3: the package code names no
;; agent and never reads or writes `_meta'.  Only the agent registry
;; and attribution headers may name agents.

;;; Code:

(require 'ert)
(require 'emagent-test-helpers)

(defconst emagent-profile-test--registry "emagent-agents.el"
  "The only package file that may name an agent in code.")

(defconst emagent-profile-test--forbidden
  '("claude" "codex" "agy" "antigravity" "gemini" "grok" "goose" "rovo")
  "Agent names that the package code must not contain.")

(defun emagent-profile-test--package-files ()
  "Return the package source files, without tests."
  (let ((root (expand-file-name ".." emagent-test-dir)))
    (append (directory-files (expand-file-name "emagent-acp" root) t "\\.el\\'")
            (directory-files (expand-file-name "emagent" root) t "\\.el\\'"))))

(defun emagent-profile-test--hits (file regexp &optional skip-credits)
  "Return lines of FILE matching REGEXP, ignoring case.
With SKIP-CREDITS, omit Assisted-by lines from the package header."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((case-fold-search t) (hits nil))
      (goto-char (point-min))
      (when (and skip-credits (re-search-forward "^;;; Commentary:" nil t))
        (save-restriction
          (narrow-to-region (point-min) (point))
          (goto-char (point-min))
          (while (re-search-forward "^;; Assisted-by: .+$" nil t)
            (replace-match ""))))
      (goto-char (point-min))
      (while (re-search-forward regexp nil t)
        (push (format "%s:%d: %s" (file-name-nondirectory file)
                      (line-number-at-pos)
                      (string-trim (buffer-substring (line-beginning-position)
                                                     (line-end-position))))
              hits)
        (forward-line 1))
      (nreverse hits))))

(ert-deftest emagent-profile-no-agent-names ()
  "Agent names appear only in the agent registry and attribution headers."
  (let ((regexp (concat "\\_<" (regexp-opt emagent-profile-test--forbidden) "\\_>"))
        (hits nil))
    (dolist (file (emagent-profile-test--package-files))
      (unless (equal (file-name-nondirectory file) emagent-profile-test--registry)
        (setq hits (append hits (emagent-profile-test--hits file regexp t)))))
    (should (equal hits nil))))

(ert-deftest emagent-profile-no-meta ()
  "No package file reads or writes `_meta'."
  (let ((hits nil))
    (dolist (file (emagent-profile-test--package-files))
      (setq hits (append hits (emagent-profile-test--hits file ":_meta\\|\"_meta\""))))
    (should (equal hits nil))))

(provide 'emagent-profile-test)

;;; emagent-profile-test.el ends here
