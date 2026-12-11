;;; emagent-chat-test-helpers.el --- Chat helpers for emagent UI tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A chat buffer on the fake transport, and helpers to drive it.

;;; Code:

(require 'ert)
(require 'emagent-test-helpers)
(require 'emagent)

(defvar emagent-test--caps
  '(:loadSession t :promptCapabilities (:embeddedContext t)
    :sessionCapabilities (:list nil :close nil))
  "Agent capabilities for the UI tests.")

(cl-defstruct (emagent-test-chat (:constructor emagent-test-chat--make))
  "A chat buffer on the fake transport."
  connection wire view session)

(defun emagent-test--reply (chat result)
  "Answer the last request on the wire of CHAT with RESULT."
  (let ((rpc (emagent-acp-connection-rpc (emagent-test-chat-connection chat))))
    (emagent-test-feed rpc (list :jsonrpc "2.0"
                                 :id (plist-get (emagent-test-wire-last (emagent-test-chat-wire chat)) :id)
                                 :result result))))

(cl-defun emagent-test-chat (&key (id "s1") connection wire on-exit)
  "Return a chat with a ready session ID.
Reuse CONNECTION and WIRE to put a second session on one connection.
A new connection calls ON-EXIT when its agent exits."
  (unless connection
    (let* ((pair (emagent-test-rpc)))
      (setq wire (cdr pair)
            connection (emagent-acp-connect
                        :rpc (car pair) :name "fake"
                        :permission-handler #'emagent--permission-handler
                        :on-exit on-exit))
      (emagent-test-feed (car pair) (list :jsonrpc "2.0" :id 0
                                          :result (list :protocolVersion 1
                                                        :agentCapabilities emagent-test--caps)))))
  (let* ((view (emagent--make-view connection temporary-file-directory))
         (chat (emagent-test-chat--make :connection connection :wire wire :view view)))
    (emagent--new-session view)
    (emagent-test--reply chat (list :sessionId id))
    (setf (emagent-test-chat-session chat) (emagent--view-session view))
    (emagent-test--render chat)
    chat))

(defun emagent-test--render (chat)
  "Render CHAT now, also an incomplete line."
  (emagent--render (emagent-test-chat-view chat) t))

(defun emagent-test--update (chat &rest update)
  "Feed the session/update UPDATE to CHAT."
  (emagent-test-feed (emagent-acp-connection-rpc (emagent-test-chat-connection chat))
                     (list :jsonrpc "2.0" :method "session/update"
                           :params (list :sessionId (emagent-acp-session-id (emagent-test-chat-session chat))
                                         :update update))))

(defun emagent-test--say (chat text &optional kind)
  "Feed a message chunk with TEXT (KIND default agent_message_chunk) to CHAT."
  (emagent-test--update chat :sessionUpdate (or kind "agent_message_chunk")
                        :content (list :type "text" :text text)))

(defun emagent-test--body (chat)
  "Return the transcript text of CHAT, after the header."
  (let ((view (emagent-test-chat-view chat)))
    (with-current-buffer (emagent--view-buffer view)
      (buffer-substring-no-properties (point-min) (emagent--view-output view)))))

(defun emagent-test--prompt (chat text)
  "Send TEXT from CHAT; return the session/prompt request."
  (emagent-send-text (emagent-test-chat-view chat) text)
  (emagent-test-wire-last (emagent-test-chat-wire chat)))

(defun emagent-test--end-turn (chat &optional reason)
  "Answer the prompt of CHAT with the stop REASON (default end_turn)."
  (let ((prompt (seq-find (lambda (m) (equal (plist-get m :method) "session/prompt"))
                          (reverse (emagent-test-wire-messages (emagent-test-chat-wire chat))))))
    (emagent-test-feed (emagent-acp-connection-rpc (emagent-test-chat-connection chat))
                       (list :jsonrpc "2.0" :id (plist-get prompt :id)
                             :result (list :stopReason (or reason "end_turn")))))
  (emagent-test--render chat))

(defun emagent-test--kill (chat)
  "Kill the buffer of CHAT without the busy-session question."
  (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
    (kill-buffer (emagent--view-buffer (emagent-test-chat-view chat)))))

(defmacro emagent-test-with-chat (var &rest body)
  "Bind VAR to a new chat around BODY and kill its buffer after."
  (declare (indent 1))
  `(let* ((emagent-permission-prompt nil)
          (emagent-history-file (make-temp-file "emagent-history"))
          (emagent--history-loaded t)
          (emagent-history nil)
          (,var (emagent-test-chat)))
     (unwind-protect (progn ,@body)
       (emagent-test--kill ,var)
       (delete-file emagent-history-file))))

(defun emagent-test--org-well-formed-p (text)
  "Return non-nil when every Org block in TEXT is closed in order."
  (let ((open nil) (ok t))
    (dolist (line (split-string text "\n"))
      (cond ((string-match "\\`[ \t]*#\\+begin_\\([a-z]+\\)" line)
             (if open (setq ok nil) (setq open (match-string 1 line))))
            ((string-match "\\`[ \t]*#\\+end_\\([a-z]+\\)" line)
             (if (equal open (match-string 1 line)) (setq open nil) (setq ok nil)))
            ((and open (string-match-p "\\`\\*+ " line)) (setq ok nil))))
    (and ok (null open))))

(provide 'emagent-chat-test-helpers)

;;; emagent-chat-test-helpers.el ends here
