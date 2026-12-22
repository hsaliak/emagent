;;; emagent-agents.el --- The agent registry of emagent -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The list of ACP agents that `emagent' can start.  This is the only
;; package file that may name an agent (docs/CONFORMANCE.org rule 2).
;; An entry holds only how to start the agent: no behavior depends on
;; which agent it is.

;;; Code:

(defgroup emagent nil
  "Chat with ACP agents in Org buffers."
  :group 'tools
  :prefix "emagent-")

(defcustom emagent-agents
  '(("Claude" :command ("npx" "--prefer-offline" "-y" "@agentclientprotocol/claude-agent-acp"))
    ("Codex" :command ("npx" "--prefer-offline" "-y" "@agentclientprotocol/codex-acp"))
    ("Antigravity" :command ("agy" "acp"))
    ("Rovo" :command ("rovo" "acp"))
    ;; `--leader` joins the grok process that already runs on this
    ;; machine, so a session it started (in a terminal, or from a phone)
    ;; is listed and can be resumed here, and both see the same turns.
    ("Grok" :command ("grok" "agent" "--leader" "stdio")
            :resume-command ("grok" "--resume")
            :open-sessions-file "~/.grok/active_sessions.json"
            :echoes-prompt t))
  "The ACP agents that `emagent' can start.
Each entry is (NAME . PLIST).  PLIST has `:command', a list of
strings, and optionally `:environment', either a list of
\"VAR=VALUE\" strings added to the environment of the agent, or a
function of no arguments that returns that list.  The function is
called each time the agent starts, so a value that Emacs has to
read on demand, such as an API key in `auth-source', need not be
stored here.  `:config-options' is an alist of (CONFIG-ID . VALUE)
pairs applied in order to each new session via
`session/set_config_option', where CONFIG-ID is the option id
string and VALUE is a string for `select' options or a boolean
\(t or nil) for `boolean' options.  `:resume-command', a
command list, opens a session in the agent's own terminal with
the session id appended, and `:open-sessions-file' names a JSON
file of objects with `session_id' and `pid' fields listing
sessions the agent's terminal processes have open.  Only
`emagent-herdr-mode' reads these two keys; the core of emagent
ignores them.  `:echoes-prompt', when non-nil, says the agent
echoes a prompt back as a `user_message_chunk' without a
`messageId'; the chat hides that echo while the prompt runs."
  :type '(alist :key-type (string :tag "Name")
                :value-type (plist :options ((:command (repeat string))
                                             (:config-options
                                              (alist :key-type (string :tag "Option ID")
                                                     :value-type (choice (string :tag "Value")
                                                                         (boolean :tag "Toggle"))))
                                             (:resume-command (repeat string))
                                             (:open-sessions-file string)
                                             (:echoes-prompt boolean)
                                             (:environment (choice (repeat string)
                                                                   function)))))
  :group 'emagent)

(defcustom emagent-default-agent nil
  "The name of the agent that `emagent' starts without asking.
When nil, `emagent' asks, with the last used agent as the default."
  :type '(choice (const :tag "Ask" nil) string)
  :group 'emagent)

(defun emagent-agent (name)
  "Return the registry plist of the agent NAME, or nil."
  (cdr (assoc name emagent-agents)))

(provide 'emagent-agents)

;;; emagent-agents.el ends here
