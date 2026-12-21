;;; emagent-menu.el --- The transient menu of an emagent chat -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `emagent-menu' is one `transient' menu for the chat buffer: send,
;; cancel, the config options and the mode of the session, the
;; permission policy, review, and the views.  Transient is part of
;; Emacs 29.1, and this file loads only when the menu is first used.
;;
;; The config options come from the session, not from this file: each
;; option that the agent advertises gets a key (1, 2, ...) and shows its
;; current value.  An agent without options or commands shows no key
;; for them.  No entry depends on which agent is connected.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'emagent)

(defmacro emagent-menu--in-chat (&rest body)
  "Run BODY in the chat buffer that the menu was opened from.
Transient formats descriptions in a temporary buffer.  The version
bundled with Emacs 29 lacks `transient-scope', so use the original
buffer recorded by Transient while the menu is active."
  (declare (indent 0))
  `(with-current-buffer (if (buffer-live-p transient--original-buffer)
                            transient--original-buffer
                          (current-buffer))
     ,@body))

(defun emagent-menu--session ()
  "Return the session of the chat that the menu belongs to, or nil."
  (emagent-menu--in-chat
    (and emagent--buffer-view (emagent--view-session emagent--buffer-view))))

(defun emagent-menu--title ()
  "Return the title of the menu: the agent, the session title and the state."
  (emagent-menu--in-chat
    (if-let* ((view emagent--buffer-view))
        (let ((session (emagent--view-session view)))
          (concat (propertize (emagent-acp-connection-name (emagent--view-connection view))
                              'face 'transient-heading)
                  (if-let* ((title (and session (emagent-acp-session-title session))))
                      (concat " · " (emagent--one-line title))
                    "")
                  "  " (propertize (emagent--state-text view) 'face 'shadow)))
      "emagent")))

(defun emagent-menu--option (n)
  "Return the Nth config option of the session of the menu, or nil."
  (when-let* ((session (emagent-menu--session)))
    (nth n (append (emagent-acp-session-config-options session) nil))))

(defun emagent-menu--option-description (n)
  "Return the menu text of the Nth config option, or nil."
  (when-let* ((option (emagent-menu--option n)))
    (format "%s: %s" (plist-get option :name)
            (propertize (emagent--config-current option) 'face 'transient-value))))

(defun emagent-menu--set-option (n)
  "Ask for a value of the Nth config option of the current chat and set it."
  (let ((session (emagent--session))
        (option (nth n (append (emagent-acp-session-config-options (emagent--session)) nil))))
    (unless option (user-error "The agent advertises no such option"))
    (emagent--set-option session option)))

(defmacro emagent-menu--define-option-commands (count)
  "Define the commands `emagent-menu-option-0' and the like, COUNT of them."
  `(progn
     ,@(mapcar (lambda (n)
                 `(defun ,(intern (format "emagent-menu-option-%d" n)) ()
                    ,(format "Change config option number %d of this session." (1+ n))
                    (interactive)
                    (emagent-menu--set-option ,n)))
               (number-sequence 0 (1- count)))))

(emagent-menu--define-option-commands 6)

(defun emagent-menu-mode ()
  "Change the mode of this session, for an agent that has no mode option."
  (interactive)
  (emagent--set-mode (emagent--session)))

(defun emagent-menu--legacy-mode-p ()
  "Return non-nil when the session has modes but no config option for them."
  (when-let* ((session (emagent-menu--session)))
    (and (emagent-acp-session-modes session)
         (null (emagent--category-option session "mode")))))

(defun emagent-menu--many-options-p ()
  "Return non-nil when the session has more options than the menu has keys."
  (when-let* ((session (emagent-menu--session)))
    (> (length (emagent-acp-session-config-options session)) 6)))

(defun emagent-menu--has-commands-p ()
  "Return non-nil when the agent advertises commands."
  (when-let* ((session (emagent-menu--session)))
    (> (length (emagent-acp-session-commands session)) 0)))

(defun emagent-menu--can-list-p ()
  "Return non-nil when the agent can list its sessions."
  (when-let* ((session (emagent-menu--session)))
    (emagent-acp-agent-capability (emagent-acp-session-connection session)
                                  :sessionCapabilities :list)))

(defun emagent-menu--has-attachments-p ()
  "Return non-nil when the chat has queued attachments."
  (emagent-menu--in-chat
    (and emagent--buffer-view
         (consp (emagent--view-attachments emagent--buffer-view)))))

(defun emagent-menu--policy-description ()
  "Return the menu text of the permission policy."
  (format "Permissions: %s"
          (propertize (if-let* ((session (emagent-menu--session)))
                          (symbol-name (emagent-session-policy session))
                        "-")
                      'face 'transient-value)))

;;;###autoload (autoload 'emagent-menu "emagent-menu" nil t)
(transient-define-prefix emagent-menu ()
  "Show the menu of the commands of this chat."
  [:description emagent-menu--title
   ["Prompt"
    ("s" "Send" emagent-send)
    ("c" "Agent command…" emagent-send-command :if emagent-menu--has-commands-p)
    ("k" "Cancel" emagent-cancel)
    ("r" "Resend last" emagent-resend-last)
    ("H" "Search history…" emagent-search-history)
    ("y" "Copy last response" emagent-yank-last-response)]
   ["Attachments"
    ("a" "Attach file…" emagent-attach-file)
    ("b" "Attach buffer…" emagent-attach-buffer)
    ("P" "Paste image" emagent-paste-image)
    ("x" "Remove attachment…" emagent-remove-attachment :if emagent-menu--has-attachments-p)
    ("X" "Clear attachments" emagent-clear-attachments :if emagent-menu--has-attachments-p)]
   ["Session"
    ("1" emagent-menu-option-0
     :description (lambda () (emagent-menu--option-description 0))
     :if (lambda () (emagent-menu--option 0)))
    ("2" emagent-menu-option-1
     :description (lambda () (emagent-menu--option-description 1))
     :if (lambda () (emagent-menu--option 1)))
    ("3" emagent-menu-option-2
     :description (lambda () (emagent-menu--option-description 2))
     :if (lambda () (emagent-menu--option 2)))
    ("4" emagent-menu-option-3
     :description (lambda () (emagent-menu--option-description 3))
     :if (lambda () (emagent-menu--option 3)))
    ("5" emagent-menu-option-4
     :description (lambda () (emagent-menu--option-description 4))
     :if (lambda () (emagent-menu--option 4)))
    ("6" emagent-menu-option-5
     :description (lambda () (emagent-menu--option-description 5))
     :if (lambda () (emagent-menu--option 5)))
    ("m" "Mode…" emagent-menu-mode :if emagent-menu--legacy-mode-p)
    ("p" emagent-set-permission-policy :description emagent-menu--policy-description)
    ("o" "Other options…" emagent-config :if emagent-menu--many-options-p)
    ("S" "Switch session…" emagent-switch-session :if emagent-menu--can-list-p)]
   ["Review"
    ("d" "Diff of the changes" emagent-diff-review)
    ("v" "Transcript" emagent-transcript-review)
    ("w" "Side panes" emagent-show-side-panes)
    ("e" "Export as Org" emagent-export-org)
    ("h" "Hand off to another agent…" emagent-handoff)]
   ["View"
    ("f" "Toggle tool folds" emagent-toggle-tool-calls :transient t)
    ("t" "Fold tool calls" emagent-fold-tool-calls :transient t)
    ("T" "Unfold tool calls" emagent-unfold-tool-calls :transient t)
    ("i" "Status" emagent-status)
    ("u" "Next active chat" emagent-next-active)
    ("l" "All sessions" emagent-list-sessions)]])

(provide 'emagent-menu)

;;; emagent-menu.el ends here
