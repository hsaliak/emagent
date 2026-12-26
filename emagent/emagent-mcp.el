;;; emagent-mcp.el --- Remote MCP servers for emagent sessions -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `emagent-mcp-servers' lists remote (HTTP) MCP servers that every
;; session gets, on every agent that advertises
;; `mcpCapabilities.http'.  A server may need no credentials, static
;; headers (literal, or from `auth-source'), or an OAuth login that
;; emagent does itself (`emagent-mcp-login-browser' or `emagent-mcp-login-headless', see `emagent-oauth').
;; The agent gets the server URL and an access token in the ACP
;; `mcpServers' of `session/new', `session/load' and `session/resume';
;; emagent stays out of the MCP traffic.
;;
;; Credentials are resolved when a session starts.  An expired access
;; token is refreshed first.  When the tokens behind a running session
;; change (refresh, login, logout), the chat reconnects the session
;; before its next prompt, where the agent can close and resume.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-parse)
(require 'emagent-acp)

;; Load the OAuth and auth-source code only when a server needs it.
(autoload 'emagent-oauth-secure-url-p "emagent-oauth")
(autoload 'emagent-oauth-token "emagent-oauth")
(autoload 'emagent-oauth-token-valid-p "emagent-oauth")
(autoload 'emagent-oauth-refreshable-p "emagent-oauth")
(autoload 'emagent-oauth-refresh "emagent-oauth")
(autoload 'emagent-oauth-login "emagent-oauth")
(autoload 'emagent-oauth-logout "emagent-oauth")
(declare-function auth-source-pick-first-password "auth-source" (&rest spec))

(defgroup emagent-mcp nil
  "Remote MCP servers for emagent sessions."
  :group 'emagent
  :prefix "emagent-mcp-")

(defcustom emagent-mcp-servers nil
  "Remote MCP servers to give every chat session, as an alist (NAME . PLIST).
NAME is a symbol; the agent sees the server as \"emagent-NAME\", so
it never clashes with a server in the agent's own configuration.
PLIST has these keys:

  :url           The https URL of the MCP server (required).
  :auth          `oauth2' for browser or headless login.
  :oauth-resource OAuth resource URL (defaults to :url).  An override
                 must share the HTTPS origin of :url.  Servers with
                 the same resource share a login.
  :headers       Static headers, an alist (HEADER . VALUE).  VALUE is
                 a string, or (auth-source . QUERY) where QUERY is a
                 plist for `auth-source-search' plus an optional
                 `:format' (default \"%s\") applied to the secret.
  :client-id     OAuth client id, for servers without Dynamic Client
                 Registration.
  :callback-port Fixed loopback port for the login redirect.
  :scopes        OAuth scopes, a list of strings.

For example:

  ((linear :url \"https://mcp.linear.app/mcp\" :auth oauth2)
   (internal :url \"https://mcp.example.com/mcp\"
             :headers ((\"Authorization\" auth-source
                        :host \"mcp.example.com\" :format \"Bearer %s\"))))

Only agents that advertise HTTP MCP servers get them, and only chats:
the one-shot sessions of `emagent-refine' get none.  Only the
global value is used, so directory-local values cannot send your
credentials to another server."
  :type '(alist :key-type (symbol :tag "Name")
                :value-type (plist :tag "Options"))
  :risky t
  :group 'emagent-mcp)

;;;; Resolving

(defun emagent-mcp--servers ()
  "Return the global value of `emagent-mcp-servers'."
  (default-value 'emagent-mcp-servers))

(defun emagent-mcp--wire-name (name)
  "Return the name that the agent sees for the server NAME."
  (format "emagent-%s" name))

(defun emagent-mcp--oauth-p (plist)
  "Return non-nil when the server PLIST logs in with OAuth."
  (eq (plist-get plist :auth) 'oauth2))

(defun emagent-mcp--https-origin (url)
  "Return the host and effective port of HTTPS URL, or nil."
  (when (stringp url)
    (let ((parsed (url-generic-parse-url url)))
      (and (equal (url-type parsed) "https")
           (url-host parsed)
           (not (url-user parsed))
           (not (url-target parsed))
           (cons (url-host parsed) (url-port parsed))))))

(defun emagent-mcp--resource (plist)
  "Return the OAuth resource of server PLIST, checking any override."
  (let ((url (plist-get plist :url))
        (resource (plist-get plist :oauth-resource)))
    (if (not resource) url
      (let ((origin (emagent-mcp--https-origin url)))
        (unless (and origin (equal origin (emagent-mcp--https-origin resource)))
          (user-error ":oauth-resource must share the HTTPS origin of :url"))
        resource))))

(defun emagent-mcp-resolve (connection callback)
  "Build the MCP servers for a session on CONNECTION, then call CALLBACK.
CALLBACK gets a resolution plist: `:servers', the vector for
`mcpServers'; `:notes', messages for the chat; and `:tokens', an
alist (RESOURCE . ACCESS-TOKEN) of the OAuth servers, the token nil when
there was none.  CALLBACK is called at once unless a token needs a
refresh.  With servers, resolve them from a timer: reading secrets
may ask for a passphrase, which must not happen in the drain of the
transport."
  (let ((servers (emagent-mcp--servers)))
    (cond
     ((null servers) (funcall callback (list :servers [])))
     ((not (emagent-acp-agent-capability connection :mcpCapabilities :http))
      (funcall callback
               (list :servers []
                     :notes (list (format "%s can't use emagent MCP servers (no HTTP MCP support)"
                                          (emagent-acp-connection-name connection))))))
     (t (emagent-mcp--later (lambda () (emagent-mcp--resolve-all servers callback)))))))

(defun emagent-mcp--later (function)
  "Call FUNCTION from a timer, outside the current callback."
  (run-at-time 0 nil function))

(defun emagent-mcp--resolve-all (servers callback)
  "Resolve each of SERVERS, then call CALLBACK with the resolution.
A server whose resolution signals is left out with a note, so
CALLBACK is always called."
  (let ((results (make-vector (length servers) nil))
        (pending (length servers)))
    (seq-do-indexed
     (lambda (server index)
       (let* ((done nil)
              (finish (lambda (result)
                        (unless done
                          (setq done t)
                          (aset results index result)
                          (when (zerop (cl-decf pending))
                            (funcall callback (emagent-mcp--resolution results)))))))
         (condition-case err
             (emagent-mcp--resolve-server (car server) (cdr server) finish)
           ;; A quit, say at a passphrase prompt, leaves the server out too.
           ((error quit)
            ;; An error after FINISH ran comes from CALLBACK: pass it on.
            (if done
                (signal (car err) (cdr err))
              (funcall finish (emagent-mcp--left-out server err)))))))
     servers)))

(defun emagent-mcp--left-out (server err)
  "Return the result of SERVER, an entry of `emagent-mcp-servers', for ERR.
An OAuth server keeps its resource, so a later login reconnects the
session."
  (let ((plist (cdr server)))
    (append (list :note (format "%s left out: %s" (emagent-mcp--wire-name (car server))
                                (error-message-string err)))
            (when-let* ((resource (and (emagent-mcp--oauth-p plist)
                                       (ignore-errors (emagent-mcp--resource plist)))))
              (list :token (cons resource nil))))))

(defun emagent-mcp--resolution (results)
  "Combine the per-server RESULTS into a resolution plist."
  (cl-flet ((keep (key) (seq-keep (lambda (result) (plist-get result key)) results)))
    (list :servers (vconcat (keep :entry)) :notes (keep :note) :tokens (keep :token))))

(defun emagent-mcp--resolve-server (name plist callback)
  "Resolve the server NAME with PLIST and call CALLBACK with a result plist.
The result has `:entry' (an McpServer plist, or nil to leave the
server out), `:note' and, for OAuth, `:token' (RESOURCE . ACCESS-TOKEN)."
  (let ((url (plist-get plist :url))
        (wire (emagent-mcp--wire-name name)))
    (if (not (emagent-oauth-secure-url-p url))
        (funcall callback (list :note (format "%s left out: its :url must use https" wire)))
      (let ((headers (emagent-mcp--static-headers plist)))
        (cond
         ((stringp headers)
          (funcall callback (list :note (format "%s left out: %s" wire headers))))
         ((emagent-mcp--oauth-p plist)
          (emagent-mcp--with-token wire url (emagent-mcp--resource plist) headers callback))
         (t (funcall callback (list :entry (emagent-mcp--entry wire url headers)))))))))

(defun emagent-mcp--entry (wire url headers)
  "Return the McpServer plist named WIRE for URL with the alist HEADERS."
  (list :type "http" :name wire :url url
        :headers (vconcat (mapcar (lambda (header)
                                    (list :name (car header) :value (cdr header)))
                                  headers))))

(defun emagent-mcp--static-headers (plist)
  "Return the static headers of the server PLIST as an alist of strings.
Return a message string instead when a value cannot be resolved."
  (catch 'fail
    (mapcar (lambda (header)
              (let ((value (condition-case err
                               (emagent-mcp--header-value (cdr header))
                             (error (throw 'fail (format "its %s header: %s" (car header)
                                                         (error-message-string err)))))))
                (unless (stringp value)
                  (throw 'fail (format "no value for its %s header" (car header))))
                (cons (car header) value)))
            (plist-get plist :headers))))

(defun emagent-mcp--header-value (value)
  "Return the string of the header VALUE, or nil.
VALUE is a string or (auth-source . QUERY), as in `emagent-mcp-servers'."
  (cond
   ((stringp value) value)
   ((eq (car-safe value) 'auth-source)
    (require 'auth-source)
    (let ((secret (apply #'auth-source-pick-first-password
                         (cl-loop for (key item) on (cdr value) by #'cddr
                                  unless (eq key :format) append (list key item)))))
      (and (stringp secret)
           (format (or (plist-get (cdr value) :format) "%s") secret))))))

(defun emagent-mcp--with-token (wire url resource headers callback)
  "Call CALLBACK with the result for the OAuth server WIRE at URL.
Use RESOURCE for OAuth and HEADERS for static headers.
Refresh an expiring token first."
  (let ((token (emagent-oauth-token resource))
        (done (lambda (token note)
                (funcall callback
                         (list :entry (and token (emagent-mcp--entry
                                                  wire url (emagent-mcp--authorize headers token)))
                               :note note
                               :token (cons resource (plist-get (emagent-oauth-token resource) :access-token)))))))
    (cond
     ((emagent-oauth-token-valid-p token) (funcall done token nil))
     ((emagent-oauth-refreshable-p resource token)
      (emagent-oauth-refresh
       resource
       (lambda (new message)
         ;; A login that finished meanwhile replaces a dropped refresh.
         (let ((new (or new (let ((current (emagent-oauth-token resource)))
                              (and (emagent-oauth-token-valid-p current) current)))))
           (funcall done new (and (not new)
                                  (format "%s left out: %s; M-x emagent-mcp-login-browser or M-x emagent-mcp-login-headless"
                                          wire message)))))))
     (t (funcall done nil (format "%s left out: not logged in; M-x emagent-mcp-login-browser or M-x emagent-mcp-login-headless" wire))))))

(defun emagent-mcp--authorize (headers token)
  "Return HEADERS with the bearer authorization of the plist TOKEN."
  (cons (cons "Authorization" (concat "Bearer " (plist-get token :access-token)))
        (seq-remove (lambda (header) (string-equal-ignore-case (car header) "authorization"))
                    headers)))

(defun emagent-mcp-stale-p (resolution)
  "Return non-nil when the OAuth tokens behind RESOLUTION should be renewed.
That is when a stored access token differs from the one the
session got (after a login, logout or refresh elsewhere), or when it
expires soon and a refresh may still work."
  (cl-loop for (resource . used) in (plist-get resolution :tokens)
           for token = (emagent-oauth-token resource)
           thereis (or (not (equal used (plist-get token :access-token)))
                       (and (not (emagent-oauth-token-valid-p token))
                            (emagent-oauth-refreshable-p resource token)))))

;;;; Commands

(defun emagent-mcp--read-server (prompt)
  "Read the name of an OAuth server of `emagent-mcp-servers' with PROMPT."
  (let ((names (cl-loop for (name . plist) in (emagent-mcp--servers)
                        when (emagent-mcp--oauth-p plist) collect (symbol-name name))))
    (unless names
      (user-error "No server in `emagent-mcp-servers' has :auth oauth2"))
    (intern (completing-read prompt names nil t))))

(defun emagent-mcp--server (name)
  "Return the plist of the server NAME of `emagent-mcp-servers'."
  (or (cdr (assq name (emagent-mcp--servers)))
      (user-error "No MCP server named %s" name)))

;;;###autoload
(defun emagent-mcp-login-browser (name)
  "Log in to MCP server NAME using a browser and a loopback listener."
  (interactive (list (emagent-mcp--read-server "Log in to MCP server: ")))
  (emagent-mcp--login name nil))

;;;###autoload
(defun emagent-mcp-login-headless (name)
  "Log in to MCP server NAME by pasting the browser redirect URL."
  (interactive (list (emagent-mcp--read-server "Log in to MCP server: ")))
  (emagent-mcp--login name t))

(defun emagent-mcp--login (name headless)
  "Log in to NAME, requesting a pasted callback when HEADLESS."
  (let* ((plist (emagent-mcp--server name))
         (resource (emagent-mcp--resource plist))
         (wire (emagent-mcp--wire-name name)))
    (emagent-oauth-login
     resource :headless headless
     :client-id (plist-get plist :client-id)
     :callback-port (plist-get plist :callback-port)
     :scopes (plist-get plist :scopes)
     :on-success (lambda (_)
                   (message "Logged in to %s; open chats use it from their next prompt" wire))
     :on-error (lambda (message) (message "Login to %s failed: %s" wire message)))))

;;;###autoload
(defun emagent-mcp-logout (name)
  "Forget the OAuth tokens of the MCP server NAME of `emagent-mcp-servers'.
Open chats drop the server at their next prompt."
  (interactive (list (emagent-mcp--read-server "Log out of MCP server: ")))
  (emagent-oauth-logout (emagent-mcp--resource (emagent-mcp--server name)))
  (message "Logged out of %s" (emagent-mcp--wire-name name)))

;;;; Status

(defun emagent-mcp-status-lines (connection)
  "Return lines that describe `emagent-mcp-servers' for CONNECTION."
  (when-let* ((servers (emagent-mcp--servers)))
    (cons (if (emagent-acp-agent-capability connection :mcpCapabilities :http)
              "MCP servers (emagent)"
            "MCP servers (emagent): not sent, the agent has no HTTP MCP support")
          (mapcar (lambda (server)
                    (format "  %-24s %s" (emagent-mcp--wire-name (car server))
                            (condition-case err
                                (emagent-mcp--auth-status (cdr server))
                              (user-error (error-message-string err)))))
                  servers))))

(defun emagent-mcp--auth-status (plist)
  "Describe the credentials of the server PLIST."
  (if (not (emagent-mcp--oauth-p plist))
      (if (plist-get plist :headers) "static headers" "no credentials")
    (let* ((token (emagent-oauth-token (emagent-mcp--resource plist)))
           (expires (plist-get token :expires-at)))
      (cond
       ((not token) "OAuth: not logged in")
       ((not expires) "OAuth: logged in")
       ((emagent-oauth-token-valid-p token)
	(format "OAuth: logged in, token expires %s" (format-time-string "%F %R" expires)))
       ((plist-get token :refresh-token) "OAuth: token expired, refreshes at next use")
       (t "OAuth: token expired; M-x emagent-mcp-login-browser or M-x emagent-mcp-login-headless")))))

(provide 'emagent-mcp)

;;; emagent-mcp.el ends here
