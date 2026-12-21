;;; emagent-keybindings-test.el --- Keybindings cheat sheet drift test -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Verifies that every keybinding in emagent's keymaps, project minor
;; mode, and transient menu is documented in docs/keybindings.org, and
;; that docs/keybindings.org contains no stale keybinding rows.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emagent)
(require 'emagent-menu)
(require 'emagent-refine)
(require 'emagent-review)
(require 'emagent-sessions)
(require 'emagent-status)
(require 'emagent-test-helpers)

(defconst emagent-keybindings-test--keymaps
  '(emagent-command-map
    emagent-mode-map
    emagent-sessions-mode-map
    emagent-diff-mode-map
    emagent-transcript-review-mode-map
    emagent-handoff-mode-map
    emagent-refine-preview-mode-map
    emagent-status-mode-map
    emagent-traffic-mode-map)
  "Keymap symbols whose direct bindings must appear in docs/keybindings.org.")

(defun emagent-keybindings-test--doc-file ()
  "Return the absolute path to docs/keybindings.org."
  (expand-file-name "../docs/keybindings.org" emagent-test-dir))

(defun emagent-keybindings-test--normalize-key (key)
  "Return a canonical key description string for KEY."
  (key-description (kbd key)))

(defun emagent-keybindings-test--doc-entries ()
  "Parse (NORMALIZED-KEY . COMMAND) table rows from docs/keybindings.org."
  (let ((file (emagent-keybindings-test--doc-file))
        (entries nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (while (re-search-forward
              "^|[[:space:]]*~\\([^~]+\\)~[^|]*|[[:space:]]*~\\([^~]+\\)~[[:space:]]*|"
              nil t)
        (let ((key (emagent-keybindings-test--normalize-key (match-string 1)))
              (cmd (intern (match-string 2))))
          (push (cons key cmd) entries))))
    (nreverse entries)))

(defun emagent-keybindings-test--keymap-entries (keymap &optional prefix)
  "Return (KEY . COMMAND) bindings defined directly in KEYMAP.
PREFIX is a key vector accumulated while descending prefix sub-keymaps."
  (let ((entries nil))
    (map-keymap-internal
     (lambda (event def)
       (let ((seq (vconcat prefix (vector event))))
         (cond
          ((and (consp def) (keymapp def))
           (setq entries
                 (nconc (emagent-keybindings-test--keymap-entries def seq)
                        entries)))
          ((eq (car-safe def) 'menu-item)
           (when (symbolp (nth 2 def))
             (push (cons (key-description seq) (nth 2 def)) entries)))
          ((and (symbolp def) def)
           (push (cons (key-description seq) def) entries)))))
     keymap)
    entries))

(defun emagent-keybindings-test--transient-entries (node)
  "Return (KEY . COMMAND) suffix bindings from transient layout NODE."
  (cond
   ((vectorp node)
    (cl-loop for item across node
             nconc (emagent-keybindings-test--transient-entries item)))
   ((and (consp node) (eq (nth 1 node) 'transient-suffix))
    (let* ((plist (nth 2 node))
           (key (plist-get plist :key))
           (cmd (plist-get plist :command)))
      (when (and (stringp key) (symbolp cmd))
        (list (cons (emagent-keybindings-test--normalize-key key) cmd)))))
   ((consp node)
    (cl-loop for item in node
             nconc (emagent-keybindings-test--transient-entries item)))
   (t nil)))

(defun emagent-keybindings-test--project-entries ()
  "Return (KEY . COMMAND) bindings installed by `emagent-project-mode'."
  (let ((was-enabled emagent-project-mode))
    (unwind-protect
        (progn
          (unless was-enabled (emagent-project-mode 1))
          (let ((key (where-is-internal #'emagent-project project-prefix-map t)))
            (when key
              (list (cons (emagent-keybindings-test--normalize-key
                           (concat "C-x p " (key-description key)))
                          #'emagent-project)))))
      (unless was-enabled (emagent-project-mode -1)))))

(defun emagent-keybindings-test--code-entries ()
  "Return (SOURCE KEY . COMMAND) entries for all emagent keybindings."
  (with-temp-buffer
    ;; `emagent-traffic-mode' binds RET in its mode body.
    (emagent-traffic-mode))
  (let ((entries nil))
    (dolist (sym emagent-keybindings-test--keymaps)
      (dolist (pair (emagent-keybindings-test--keymap-entries (symbol-value sym)))
        (push (cons sym pair) entries)))
    (dolist (pair (emagent-keybindings-test--project-entries))
      (push (cons 'emagent-project-mode pair) entries))
    (dolist (pair (emagent-keybindings-test--transient-entries
                   (get 'emagent-menu 'transient--layout)))
      (push (cons 'emagent-menu pair) entries))
    (nreverse entries)))

(ert-deftest emagent-keybindings-documented ()
  "Every emagent keybinding is documented in docs/keybindings.org."
  (let* ((documented (emagent-keybindings-test--doc-entries))
         (code (emagent-keybindings-test--code-entries))
         (missing (cl-remove-if (lambda (entry) (member (cdr entry) documented))
                                code)))
    (should (> (length documented) 0))
    (should (> (length code) 0))
    (should (equal missing nil))))

(ert-deftest emagent-keybindings-no-stale-docs ()
  "Every keybinding row in docs/keybindings.org matches a real binding."
  (let* ((documented (emagent-keybindings-test--doc-entries))
         (code (mapcar #'cdr (emagent-keybindings-test--code-entries)))
         (stale (cl-remove-if (lambda (pair) (member pair code))
                              documented)))
    (should (equal stale nil))))

(provide 'emagent-keybindings-test)

;;; emagent-keybindings-test.el ends here
