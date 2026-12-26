;;; emagent-oauth.el --- OAuth login for remote MCP servers -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The part of OAuth that the MCP authorization specification asks of
;; a native client, with Emacs built-ins only:
;;
;; - discovery of the authorization server through protected resource
;;   metadata (RFC 9728) and authorization server metadata (RFC 8414);
;; - Dynamic Client Registration (RFC 7591), or a configured client id;
;; - the authorization code flow with PKCE S256 (RFC 7636) and a
;;   loopback redirect on 127.0.0.1 (RFC 8252);
;; - resource indicators (RFC 8707), so a token is bound to its server;
;; - refresh, with refresh-token rotation.
;;
;; Tokens are kept in `emagent-oauth-store-file', a plstore whose
;; tokens and client secrets are encrypted with GnuPG.  Requests are
;; asynchronous and verify TLS certificates: a bad certificate is an
;; error, not a question.  Refresh tokens never leave this file;
;; `emagent-mcp' gives agents only access tokens.

;;; Code:

(require 'cl-lib)
(require 'button)
(require 'subr-x)
(require 'seq)
(require 'url)
(require 'url-http)
(require 'url-util)
(require 'plstore)
(require 'gnutls)
(require 'emagent-acp-json)

(defcustom emagent-oauth-store-file (locate-user-emacs-file "emagent-oauth.plist")
  "The plstore file for OAuth tokens and client registrations of MCP servers.
Tokens and client secrets are encrypted with GnuPG: to your key
when `plstore-encrypt-to' is set, else with a passphrase."
  :type 'file
  :group 'emagent-mcp)

(defcustom emagent-oauth-request-timeout 30
  "Seconds to wait for an authorization server to answer a request."
  :type 'natnum
  :group 'emagent-mcp)

(defcustom emagent-oauth-login-timeout 300
  "Seconds to wait for the browser to finish an MCP server login."
  :type 'natnum
  :group 'emagent-mcp)

(defconst emagent-oauth--client-name "Emacs emagent"
  "The client name sent with a Dynamic Client Registration.")

(defconst emagent-oauth--expiry-margin 60
  "Seconds before its expiry when an access token counts as expired.")

;;;; HTTP

(defvar emagent-oauth--request-function #'emagent-oauth--url-request
  "Function (METHOD URL HEADERS BODY CALLBACK) that sends one HTTP request.
CALLBACK is called with (STATUS JSON ERROR): the HTTP status code or
nil when no response came, the response body parsed as a JSON
object or nil, and an error message or nil.  Tests replace it.")

(defun emagent-oauth-secure-url-p (url)
  "Return non-nil for an https URL, or an http URL on a loopback address."
  (let ((parsed (and (stringp url) (url-generic-parse-url url))))
    (and parsed
         (url-host parsed)
         (or (equal (url-type parsed) "https")
             (and (equal (url-type parsed) "http")
                  (member (url-host parsed) '("127.0.0.1" "localhost" "[::1]")))))))

(defun emagent-oauth--url-request (method url headers body callback)
  "Send METHOD to URL with HEADERS and BODY through `url-retrieve'.
CALLBACK is as in `emagent-oauth--request-function'."
  (let* ((url-request-method method)
         (url-request-extra-headers (cons '("Accept" . "application/json") headers))
         (url-request-data (and body (encode-coding-string body 'utf-8)))
         ;; A certificate problem fails the request instead of asking.
         (gnutls-verify-error t)
         (done nil) (timer nil) (buffer nil)
         (once (lambda (code json error)
                 (unless done
                   (setq done t)
                   (when timer (cancel-timer timer))
                   (funcall callback code json error)))))
    (condition-case err
        (setq buffer (url-retrieve url (lambda (status)
                                         (unless done (emagent-oauth--url-done status once)))
                                   nil t t)
              timer (run-at-time emagent-oauth-request-timeout nil
                                 (lambda ()
                                   (funcall once nil nil
                                            (format "No answer in %d seconds"
                                                    emagent-oauth-request-timeout))
                                   (emagent-oauth--abandon buffer))))
      (error (funcall once nil nil (error-message-string err))))))

(defun emagent-oauth--abandon (buffer)
  "Stop the request of the `url-retrieve' BUFFER and kill BUFFER."
  (when (buffer-live-p buffer)
    (when-let* ((process (get-buffer-process buffer)))
      (delete-process process))
    (let ((kill-buffer-query-functions nil))
      (kill-buffer buffer))))

(defun emagent-oauth--url-done (status callback)
  "Parse the response in the current buffer and call CALLBACK.
STATUS is the status list of `url-retrieve'."
  (let ((code (bound-and-true-p url-http-response-status))
        (json nil))
    (unwind-protect
        (progn
          (goto-char (if (bound-and-true-p url-http-end-of-headers)
                         url-http-end-of-headers
                       (point-max)))
          (setq json (ignore-errors
                       (emagent-acp-json-parse
                        (decode-coding-string
                         (buffer-substring-no-properties (point) (point-max)) 'utf-8)))))
      (kill-buffer (current-buffer)))
    (funcall callback code (and (consp json) json)
             (and (not code) (format "%s" (or (plist-get status :error) "no response"))))))

(defun emagent-oauth--get (url callback)
  "GET the JSON document at URL; CALLBACK is as for the request function."
  (funcall emagent-oauth--request-function "GET" url nil nil callback))

(defun emagent-oauth--post-form (url params callback)
  "POST PARAMS, a list of (NAME VALUE), form-encoded to URL.
CALLBACK is as for the request function."
  (funcall emagent-oauth--request-function "POST" url
           '(("Content-Type" . "application/x-www-form-urlencoded"))
           (emagent-oauth--query params)
           callback))

(defun emagent-oauth--query (params)
  "Return PARAMS, a list of (NAME VALUE), as a query string.
Leave out the params whose VALUE is nil."
  (url-build-query-string (seq-filter #'cadr params)))

(defun emagent-oauth--post-json (url object callback)
  "POST the JSON OBJECT to URL; CALLBACK is as for the request function."
  (funcall emagent-oauth--request-function "POST" url
           '(("Content-Type" . "application/json"))
           (emagent-acp-json-serialize object)
           callback))

(defun emagent-oauth--error-text (status json error)
  "Describe a failed request from its STATUS, JSON body and ERROR."
  (or error
      (let ((code (plist-get json :error))
            (description (plist-get json :error_description)))
        (cond ((and (stringp code) (stringp description)) (format "%s (%s)" description code))
              ((stringp code) code)
              (t (format "HTTP %s" status))))))

;;;; Discovery

(defun emagent-oauth--vector (value)
  "Return VALUE when it is a JSON array, else an empty vector."
  (if (vectorp value) value []))

(defun emagent-oauth--trim (url)
  "Return URL without trailing slashes, or nil when it is not a string."
  (and (stringp url) (string-trim-right url "/")))

(defun emagent-oauth--well-known (url name)
  "Return the URLs of the well-known document NAME for URL.
The path-aware location comes first, then the one at the root."
  (let* ((parsed (url-generic-parse-url url))
         (origin (concat (url-type parsed) "://" (url-host parsed)
                         (if (url-portspec parsed) (format ":%d" (url-portspec parsed)) "")))
         (path (string-trim-right (or (car (url-path-and-query parsed)) "") "/")))
    (delete-dups (list (concat origin "/.well-known/" name path)
                       (concat origin "/.well-known/" name)))))

(defun emagent-oauth--first-json (urls accept on-success on-error what)
  "GET URLS in turn and call ON-SUCCESS with the first JSON that ACCEPT takes.
Call ON-ERROR with a message naming WHAT when none does."
  (if (null urls)
      (funcall on-error (format "No valid %s found" what))
    (emagent-oauth--get
     (car urls)
     (lambda (status json _error)
       (if (and (eql status 200) json (funcall accept json))
           (funcall on-success json)
         (emagent-oauth--first-json (cdr urls) accept on-success on-error what))))))

(defun emagent-oauth--server-urls (issuer)
  "Return the metadata URLs to try for the authorization server ISSUER."
  (delete-dups
   (append (emagent-oauth--well-known issuer "oauth-authorization-server")
           (emagent-oauth--well-known issuer "openid-configuration")
           (list (concat (emagent-oauth--trim issuer) "/.well-known/openid-configuration")))))

(defun emagent-oauth--discover (resource on-success on-error)
  "Find the authorization server of the MCP server RESOURCE.
Call ON-SUCCESS with a metadata plist (see `emagent-oauth--metadata'),
or ON-ERROR with a message."
  (emagent-oauth--first-json
   (emagent-oauth--well-known resource "oauth-protected-resource")
   (lambda (json) (equal (emagent-oauth--trim (plist-get json :resource))
                         (emagent-oauth--trim resource)))
   (lambda (resource-metadata)
     (let* ((servers (plist-get resource-metadata :authorization_servers))
            (issuer (and (vectorp servers) (seq-first servers))))
       (if (not (emagent-oauth-secure-url-p issuer))
           (funcall on-error "The server names no secure authorization server")
         (emagent-oauth--first-json
          (emagent-oauth--server-urls issuer)
          (lambda (json) (equal (emagent-oauth--trim (plist-get json :issuer))
                                (emagent-oauth--trim issuer)))
          (lambda (server-metadata)
            (emagent-oauth--metadata resource-metadata server-metadata on-success on-error))
          on-error "authorization server metadata"))))
   on-error "protected resource metadata"))

(defun emagent-oauth--metadata (resource-metadata server-metadata on-success on-error)
  "Check SERVER-METADATA and call ON-SUCCESS with what a login needs.
RESOURCE-METADATA gives the default scopes.  The plist has
`:issuer', `:authorization-endpoint', `:token-endpoint',
`:registration-endpoint' (or nil) and `:scopes' (or nil).  Call
ON-ERROR with a message when PKCE S256 is not offered or an
endpoint is not secure."
  (let ((authorize (plist-get server-metadata :authorization_endpoint))
        (token (plist-get server-metadata :token_endpoint))
        (register (plist-get server-metadata :registration_endpoint))
        (scopes (plist-get resource-metadata :scopes_supported)))
    (cond
     ((not (seq-contains-p (emagent-oauth--vector
                            (plist-get server-metadata :code_challenge_methods_supported))
                           "S256"))
      (funcall on-error "The authorization server does not offer PKCE S256"))
     ((not (and (emagent-oauth-secure-url-p authorize) (emagent-oauth-secure-url-p token)
                (or (not (stringp register)) (emagent-oauth-secure-url-p register))))
      (funcall on-error "The authorization server has an endpoint that is not secure"))
     (t (funcall on-success
                 (list :issuer (plist-get server-metadata :issuer)
                       :authorization-endpoint authorize
                       :token-endpoint token
                       :registration-endpoint (and (stringp register) register)
                       :scopes (and (vectorp scopes) (seq-every-p #'stringp scopes)
                                    (string-join scopes " "))))))))

;;;; Randomness and PKCE

(defun emagent-oauth--random-string ()
  "Return a random URL-safe string with about 256 bits of entropy.
`(random t)' reseeds the generator from the system's entropy source,
but the seed has only 32 bits on common systems, so eight reseeds
are hashed together.  This replaces the state of `random'."
  (let ((parts nil))
    (dotimes (_ 8)
      (random t)
      (dotimes (_ 2) (push (number-to-string (random)) parts)))
    (base64url-encode-string (secure-hash 'sha256 (string-join parts " ") nil nil t) t)))

(defun emagent-oauth--challenge (verifier)
  "Return the PKCE S256 code challenge of VERIFIER."
  (base64url-encode-string (secure-hash 'sha256 verifier nil nil t) t))

;;;; Storage

(defvar emagent-oauth--entries nil
  "Hash table of the entries of `emagent-oauth-store-file', or nil until read.
Keys are \"token RESOURCE\" and \"client ISSUER\"; values are plists.")

(defvar emagent-oauth--store nil
  "The open plstore of `emagent-oauth-store-file', decrypted once, or nil.")

(defvar emagent-oauth--unreadable nil
  "Non-nil when `emagent-oauth-store-file' could not be read.")

(defconst emagent-oauth--secret-keys '(:access-token :refresh-token :client-secret)
  "Keys whose values are stored encrypted.")

(defun emagent-oauth--table ()
  "Return the stored entries, reading the file the first time.
When the file cannot be read (say, the passphrase was not given),
there are no entries until the next login.  It reads the file again."
  (or emagent-oauth--entries
      (setq emagent-oauth--entries
            (let ((table (make-hash-table :test #'equal)))
              (condition-case err
                  (when (file-exists-p emagent-oauth-store-file)
                    (dolist (entry (plstore-find (emagent-oauth--open) nil))
                      (puthash (car entry) (cdr entry) table)))
                ;; A quit at the passphrase prompt counts as unreadable too.
                ((error quit)
                 (emagent-oauth--close)
                 (setq emagent-oauth--unreadable t)
                 (message "Cannot read %s: %s; retry login to read it again"
                          emagent-oauth-store-file (error-message-string err))))
              table))))

(defun emagent-oauth--open ()
  "Return the open store, opening it the first time."
  (or emagent-oauth--store
      (setq emagent-oauth--store (plstore-open emagent-oauth-store-file))))

(defun emagent-oauth--close ()
  "Close the open store; the next use opens the file again."
  (when emagent-oauth--store
    (ignore-errors (plstore-close emagent-oauth--store))
    (setq emagent-oauth--store nil)))

(defun emagent-oauth--entry (key)
  "Return the stored plist of KEY, or nil."
  (gethash key (emagent-oauth--table)))

(defun emagent-oauth--split (plist)
  "Return (PUBLIC . SECRET): the non-nil values of PLIST, by key kind."
  (cl-loop for (key value) on plist by #'cddr
           when value
           if (memq key emagent-oauth--secret-keys) append (list key value) into secret
           else append (list key value) into public
           finally return (cons public secret)))

(defun emagent-oauth--save (key plist)
  "Store PLIST under KEY, or delete KEY when PLIST is nil.
The change takes effect at once.  When the file cannot be written
\(or its passphrase prompt is cancelled), say so: the change then
lasts until Emacs exits."
  (if plist
      (puthash key plist (emagent-oauth--table))
    (remhash key (emagent-oauth--table)))
  (condition-case err
      (emagent-oauth--write key plist)
    ((error quit)
     (message "Cannot write %s: %s; the change lasts until Emacs exits"
              emagent-oauth-store-file (error-message-string err)))))

(defun emagent-oauth--write (key plist)
  "Write PLIST under KEY to `emagent-oauth-store-file'; nil deletes KEY."
  (let ((store (emagent-oauth--open)))
    (condition-case err
        (progn
          (if plist
              (let ((parts (emagent-oauth--split plist)))
                (plstore-put store key (car parts) (cdr parts)))
            (plstore-delete store key))
          (plstore-save store))
      (error (emagent-oauth--close)
             (signal (car err) (cdr err))))))

(defconst emagent-oauth--retry-delay 300
  "Seconds before a failed refresh of a resource is tried again.")

(defvar emagent-oauth--failed (make-hash-table :test #'equal)
  "Resource -> `float-time' of its last failed refresh.")

(defvar emagent-oauth--generations (make-hash-table :test #'equal)
  "Resource -> number of logins and logouts.
A token reply that started in an older generation is dropped, so it
cannot undo a newer login or logout.")

(defun emagent-oauth--token-key (resource)
  "Return the store key of the tokens of the MCP server RESOURCE."
  (concat "token " resource))

(defun emagent-oauth--client-key (issuer)
  "Return the store key of the client registered with ISSUER."
  (concat "client " issuer))

(defun emagent-oauth-token (resource)
  "Return the stored token plist of the MCP server RESOURCE, or nil.
It has `:access-token', and may have `:refresh-token' and
`:expires-at' (a `float-time')."
  (emagent-oauth--entry (emagent-oauth--token-key resource)))

(defun emagent-oauth-token-valid-p (token)
  "Return non-nil when the access token of the plist TOKEN is not expiring."
  (let ((expires (plist-get token :expires-at)))
    (and (plist-get token :access-token)
         (or (not expires)
             (> expires (+ (float-time) emagent-oauth--expiry-margin))))))

(defun emagent-oauth-logout (resource)
  "Forget the tokens of the MCP server RESOURCE.
A token request in flight for RESOURCE stores nothing."
  (cl-incf (gethash resource emagent-oauth--generations 0))
  (remhash resource emagent-oauth--failed)
  (emagent-oauth--save (emagent-oauth--token-key resource) nil))

(defun emagent-oauth--token-plist (json base)
  "Return BASE updated from the token response JSON, or nil.
Nil means that JSON has no bearer access token.  A response without
a refresh token keeps the refresh token of BASE."
  (let ((token (plist-get json :access_token))
        (type (plist-get json :token_type))
        (expires (plist-get json :expires_in))
        (refresh (plist-get json :refresh_token)))
    (when (and (stringp token) (stringp type) (string-equal-ignore-case type "bearer"))
      (let ((new (copy-sequence base)))
        (setq new (plist-put new :access-token token))
        (when (stringp refresh)
          (setq new (plist-put new :refresh-token refresh)))
        (plist-put new :expires-at (and (numberp expires) (+ (float-time) expires)))))))

;;;; Refresh

(defvar emagent-oauth--refreshing (make-hash-table :test #'equal)
  "Resource -> callbacks waiting for its refresh in flight.")

(defun emagent-oauth-refreshable-p (resource token)
  "Return non-nil when a refresh of TOKEN, the token of RESOURCE, may work.
That needs a refresh token, and no failed refresh in the last few
minutes."
  (and (plist-get token :refresh-token)
       (let ((failed (gethash resource emagent-oauth--failed)))
         (not (and failed (< (- (float-time) failed) emagent-oauth--retry-delay))))))

(defun emagent-oauth-refresh (resource callback)
  "Refresh the access token of the MCP server RESOURCE.
Call CALLBACK with the new token plist, or with nil and a message.
When the server rejects the refresh token, the stored tokens are
forgotten.  A failure holds off `emagent-oauth-refreshable-p' for a
few minutes.  Concurrent calls share one request, so a rotated
refresh token is used only once."
  (let ((waiting (gethash resource emagent-oauth--refreshing)))
    (puthash resource (cons callback waiting) emagent-oauth--refreshing)
    (unless waiting
      (let ((token (emagent-oauth-token resource))
            (finish (lambda (result message)
                      (let ((callbacks (gethash resource emagent-oauth--refreshing)))
                        (remhash resource emagent-oauth--refreshing)
                        (dolist (function (reverse callbacks))
                          (funcall function result message))))))
        (if (not (plist-get token :refresh-token))
            (progn (puthash resource (float-time) emagent-oauth--failed)
                   (funcall finish nil "No refresh token"))
          (emagent-oauth--request-token
           resource token
           `(("grant_type" "refresh_token")
             ("refresh_token" ,(plist-get token :refresh-token)))
           (lambda (new status json error)
             (emagent-oauth--refreshed resource new status json error finish))))))))

(defun emagent-oauth--refreshed (resource new status json error finish)
  "Call FINISH with the result of the refresh for RESOURCE.
NEW is the stored new token plist, or nil; STATUS, JSON and ERROR
are the response.  A failure delays the next refresh, unless a
newer login or logout replaced the token meanwhile."
  (cond
   (new (funcall finish new nil))
   ((eq status :superseded) (funcall finish nil error))
   (t
    (puthash resource (float-time) emagent-oauth--failed)
    (if (and status (member (plist-get json :error) '("invalid_grant" "invalid_client")))
        (progn (emagent-oauth-logout resource)
               (funcall finish nil (format "The login expired (%s)"
                                           (emagent-oauth--error-text status json error))))
      (funcall finish nil (emagent-oauth--error-text status json error))))))

(defun emagent-oauth--request-token (resource base params callback &optional login)
  "Ask for a token of RESOURCE with the grant PARAMS, a list of (NAME VALUE).
BASE is a token plist with the `:token-endpoint' and the client.
Store the new token, BASE updated from the response, and call
CALLBACK with it, the status, the JSON body and the error; the
token is nil when the request failed.  A reply after a login or
logout of RESOURCE that came later is dropped: the status is then
`:superseded'.  With LOGIN non-nil, the new token is such a login."
  (emagent-oauth--post-form
   (plist-get base :token-endpoint)
   `(,@params
     ("client_id" ,(plist-get base :client-id))
     ("client_secret" ,(plist-get base :client-secret))
     ("resource" ,resource))
   (let ((generation (gethash resource emagent-oauth--generations 0)))
     (lambda (status json error)
       (if (/= generation (gethash resource emagent-oauth--generations 0))
           (funcall callback nil :superseded nil "The login changed meanwhile")
         (let ((token (and (eql status 200) (emagent-oauth--token-plist json base))))
           (when token
             (remhash resource emagent-oauth--failed)
             (when login (cl-incf (gethash resource emagent-oauth--generations 0)))
             (emagent-oauth--save (emagent-oauth--token-key resource) token))
           (funcall callback token status json error)))))))

;;;; Login

(cl-defstruct (emagent-oauth--login (:constructor emagent-oauth--login-make)
                                    (:copier nil))
  "One browser login in progress."
  resource metadata client port scopes headless listener redirect-uri
  verifier state timer frame buffer on-success on-error done)

(cl-defun emagent-oauth-login (resource &key client-id callback-port scopes headless
                                        (on-success #'ignore)
                                        (on-error (lambda (message) (message "%s" message))))
  "Log in to the MCP server RESOURCE in the browser and store its tokens.
Discover its authorization server, register a client unless CLIENT-ID
is given, and use CALLBACK-PORT for the redirect if given.
With HEADLESS, show the login URL and accept a pasted redirect.
Otherwise open the browser and listen on 127.0.0.1.  SCOPES is a list of scope
strings; the default is the scopes that the server advertises.  Call
ON-SUCCESS with the token plist, or ON-ERROR with a message; the
default ON-ERROR shows the message."
  (unless (emagent-oauth-secure-url-p resource)
    (user-error "The MCP server URL must use https: %s" resource))
  ;; Read the store again, in case it could not be read before.
  (when emagent-oauth--unreadable
    (setq emagent-oauth--unreadable nil
          emagent-oauth--entries nil))
  (let ((frame (selected-frame)))
    (emagent-oauth--discover
     resource
     (lambda (metadata)
       (emagent-oauth--begin
        (emagent-oauth--login-make
         :resource resource :metadata metadata :frame frame :headless headless
         :client (and client-id (list :client-id client-id)) :port callback-port
         :scopes (if scopes (string-join scopes " ") (plist-get metadata :scopes))
         :on-success on-success :on-error on-error)))
     on-error)))

(defun emagent-oauth--fail (login message)
  "End LOGIN with the error MESSAGE."
  (unless (emagent-oauth--login-done login)
    (emagent-oauth--end login)
    (funcall (emagent-oauth--login-on-error login) message)))

(defun emagent-oauth--end (login)
  "Mark LOGIN done and stop its listener and timer."
  (setf (emagent-oauth--login-done login) t)
  (when (emagent-oauth--login-timer login)
    (cancel-timer (emagent-oauth--login-timer login)))
  (when (and (emagent-oauth--login-listener login)
             (process-live-p (emagent-oauth--login-listener login)))
    (delete-process (emagent-oauth--login-listener login)))
  (when-let* ((buffer (emagent-oauth--login-buffer login))
              ((buffer-live-p buffer)))
    (kill-buffer buffer)))

(defun emagent-oauth--prepare-redirect (login)
  "Return the callback port for LOGIN, or nil if the listener failed."
  (let* ((fixed (emagent-oauth--login-port login))
         (port (or fixed (plist-get (emagent-oauth--login-client login) :port))))
    (if (emagent-oauth--login-headless login)
        ;; The browser runs elsewhere.  Pick a dynamic port without binding it.
        (or port (+ 49152 (random 16384)))
      (let ((listener (emagent-oauth--listen login port)))
        (when (and (not listener) port (not fixed))
          ;; The cached client's port is taken: register a new client.
          (setf (emagent-oauth--login-client login) nil)
          (setq listener (emagent-oauth--listen login nil)))
        (when listener
          (setf (emagent-oauth--login-listener login) listener)
          (process-contact listener :service))))))

(defun emagent-oauth--begin (login)
  "Choose the client of LOGIN, prepare its redirect and authorize."
  (let ((metadata (emagent-oauth--login-metadata login))
        (port (emagent-oauth--login-port login)))
    (unless (emagent-oauth--login-client login)
      (let ((cached (emagent-oauth--entry (emagent-oauth--client-key
                                          (plist-get metadata :issuer)))))
        (when (or (not port) (eql port (plist-get cached :port)))
          (setf (emagent-oauth--login-client login) cached))))
    (setq port (emagent-oauth--prepare-redirect login))
    (when port
      (setf (emagent-oauth--login-port login) port
            (emagent-oauth--login-redirect-uri login)
            (format "http://127.0.0.1:%d/callback" port)))
    (cond
     ((not port)
      (emagent-oauth--fail login "Cannot listen on 127.0.0.1 for the login redirect"))
     ((emagent-oauth--login-client login) (emagent-oauth--authorize login))
     ((plist-get metadata :registration-endpoint) (emagent-oauth--register login))
     (t (emagent-oauth--fail
         login "The server needs a pre-registered client: set :client-id")))))

(defun emagent-oauth--register (login)
  "Register a client for LOGIN (RFC 7591), cache it and authorize."
  (let ((metadata (emagent-oauth--login-metadata login))
        (redirect (emagent-oauth--login-redirect-uri login)))
    (emagent-oauth--post-json
     (plist-get metadata :registration-endpoint)
     (list :client_name emagent-oauth--client-name
           :redirect_uris (vector redirect)
           :grant_types ["authorization_code" "refresh_token"]
           :response_types ["code"]
           :token_endpoint_auth_method "none")
     (lambda (status json error)
       (let ((id (plist-get json :client_id))
             (secret (plist-get json :client_secret)))
         (if (not (and (memql status '(200 201)) (stringp id)))
             (emagent-oauth--fail login (format "Client registration failed: %s"
                                                (emagent-oauth--error-text status json error)))
           (let ((client (list :client-id id
                               :client-secret (and (stringp secret) secret)
                               :port (emagent-oauth--login-port login))))
             (emagent-oauth--save (emagent-oauth--client-key (plist-get metadata :issuer)) client)
             (setf (emagent-oauth--login-client login) client)
             (emagent-oauth--authorize login))))))))

(defun emagent-oauth--authorization-url (login)
  "Return the authorization URL of LOGIN, with a new state and verifier."
  (let* ((verifier (emagent-oauth--random-string))
         (state (emagent-oauth--random-string))
         (endpoint (plist-get (emagent-oauth--login-metadata login) :authorization-endpoint)))
    (setf (emagent-oauth--login-verifier login) verifier
          (emagent-oauth--login-state login) state)
    (concat endpoint (if (string-search "?" endpoint) "&" "?")
            (emagent-oauth--query
             `(("response_type" "code")
               ("client_id" ,(plist-get (emagent-oauth--login-client login) :client-id))
               ("redirect_uri" ,(emagent-oauth--login-redirect-uri login))
               ("code_challenge" ,(emagent-oauth--challenge verifier))
               ("code_challenge_method" "S256")
               ("state" ,state)
               ("scope" ,(emagent-oauth--login-scopes login))
               ("resource" ,(emagent-oauth--login-resource login)))))))

(defun emagent-oauth--authorize (login)
  "Start the selected authorization flow for LOGIN."
  (let* ((url (emagent-oauth--authorization-url login))
         (host (url-host (url-generic-parse-url url))))
    (setf (emagent-oauth--login-timer login)
          (run-at-time emagent-oauth-login-timeout nil
                       #'emagent-oauth--fail login "The login timed out"))
    ;; Ask outside the callback of the request, where C-g works.
    (run-at-time 0 nil #'emagent-oauth--ask login url host)))

(defun emagent-oauth--show-url (login url host)
  "Display the full URL for LOGIN at HOST until the redirect or timeout."
  (let ((buffer (generate-new-buffer "*emagent MCP login*")))
    (setf (emagent-oauth--login-buffer login) buffer)
    (with-current-buffer buffer
      (special-mode)
      (setq-local truncate-lines nil)
      (let ((inhibit-read-only t))
        (insert (format "MCP login at %s\n\n" host))
        (insert "Open this URL in your browser. Press RET to copy it to the kill ring.\n"
                "Over SSH, you can also select the URL with your terminal.\n\n")
        (insert-text-button "Copy URL" 'follow-link t
                            'action (lambda (_)
                                      (kill-new url)
                                      (message "Login URL copied to the Emacs kill ring")))
        (insert "\n\n" url "\n\n")
        (insert "After login, the browser may show a connection error.\n"
                "Copy the full callback URL from the address bar and paste it here.\n\n")
        (insert-text-button "Paste callback URL" 'follow-link t
                            'action (lambda (_)
                                      (emagent-oauth--paste
                                       login (read-string "Callback URL: " nil t))))
        (insert "    ")
        (insert-text-button "Cancel login" 'follow-link t
                            'action (lambda (_) (emagent-oauth--fail login "Login cancelled")))
        (goto-char (point-min))
        (forward-button 1)))
    (pop-to-buffer-same-window buffer)))

(defun emagent-oauth--ask (login url host)
  "Present URL of LOGIN at HOST in the original frame."
  (unless (emagent-oauth--login-done login)
    (let ((frame (emagent-oauth--login-frame login)))
      (if (not (frame-live-p frame))
          (emagent-oauth--fail login "Login frame closed")
        (with-selected-frame frame
          (if (emagent-oauth--login-headless login)
              (emagent-oauth--show-url login url host)
            (emagent-oauth--ask-browser login url host)))))))

(defun emagent-oauth--ask-browser (login url host)
  "Ask before opening URL of LOGIN at HOST in the browser."
  (if (y-or-n-p (format "Log in at %s%s in your browser? " host
                        (if (string-match-p "xn--\\|[^[:ascii:]]" host)
                            " (an internationalized host name; check it)"
                          "")))
      (condition-case nil
          (browse-url url)
        (error (emagent-oauth--fail login "Cannot open browser, try M-x emagent-mcp-login-headless")))
    (emagent-oauth--fail login "Login cancelled")))

;;;; Loopback redirect

(defun emagent-oauth--listen (login port)
  "Listen on 127.0.0.1 PORT, or any port when nil, for the redirect of LOGIN.
Return the server process, or nil when the port cannot be used."
  (condition-case nil
      (make-network-process
       :name "emagent-oauth-redirect" :server t :host "127.0.0.1" :service (or port t)
       :family 'ipv4 :coding 'binary :noquery t
       :filter (lambda (process chunk) (emagent-oauth--receive login process chunk)))
    (file-error nil)))

(defun emagent-oauth--receive (login process chunk)
  "Collect CHUNK of a request to the listener of LOGIN on PROCESS.
Handle the request once its first line is complete."
  (let ((data (concat (or (process-get process 'emagent-data) "") chunk)))
    (process-put process 'emagent-data data)
    (cond
     ((string-match "\\`GET \\([^ ]+\\) HTTP/[0-9.]+\r?\n" data)
      (let ((target (url-generic-parse-url (match-string 1 data))))
        (if (equal (car (url-path-and-query target)) "/callback")
            (emagent-oauth--redirected
             login process (url-parse-query-string (or (cdr (url-path-and-query target)) "")))
          (emagent-oauth--respond process 404 "Not found."))))
     ((or (string-search "\n" data) (> (length data) 8192))
      (emagent-oauth--respond process 400 "Bad request.")))))

(defun emagent-oauth--respond (process status text)
  "Answer the HTTP request on PROCESS with STATUS and the page TEXT, and close."
  (let ((body (encode-coding-string
               (format "<!DOCTYPE html><html><body><p>%s</p></body></html>" text) 'utf-8)))
    (ignore-errors
      (process-send-string
       process (format "HTTP/1.1 %d %s\r\nContent-Type: text/html; charset=utf-8\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                       status (if (= status 200) "OK" "Error") (length body) body)))
    (delete-process process)))

(defun emagent-oauth--paste (login url)
  "Check the pasted callback URL for LOGIN without visiting it."
  (let ((url (string-trim url))
        (pattern (format "\\`http://\\(?:localhost\\|127\\.0\\.0\\.1\\):%d/callback\\?\\([^#[:space:]]+\\)\\'"
                         (emagent-oauth--login-port login))))
    (unless (string-match pattern url)
      (user-error "Paste the full loopback URL for this login"))
    (emagent-oauth--redirected login nil (url-parse-query-string (match-string 1 url)))))

(defun emagent-oauth--redirected (login process query)
  "Handle QUERY for LOGIN from PROCESS, or a pasted URL when nil."
  (let ((state (cdr (assoc "state" query)))
        (code (cdr (assoc "code" query)))
        (denied (assoc "error" query)))
    (cond
     ((or (emagent-oauth--login-done login)
          (not (emagent-oauth--login-state login))
          (not (equal state (list (emagent-oauth--login-state login)))))
      (if process (emagent-oauth--respond process 400 "This login link is not current.")
        (user-error "This callback does not match the current login")))
     (denied
      (when process (emagent-oauth--respond process 200 "Login refused.  Close this tab."))
      (emagent-oauth--fail login (format "The login was refused: %s" (cadr denied))))
     ((and (stringp (car code)) (not (string-empty-p (car code))) (null (cdr code)))
      (when process (emagent-oauth--respond process 200 "Code received.  Close this tab."))
      (emagent-oauth--end login)
      (emagent-oauth--exchange login (car code)))
     (process (emagent-oauth--respond process 400 "The redirect has no valid code."))
     (t (user-error "Expected one authorization code")))))

(defun emagent-oauth--exchange (login code)
  "Exchange the authorization CODE of LOGIN for tokens and store them."
  (let ((client (emagent-oauth--login-client login)))
    (emagent-oauth--request-token
     (emagent-oauth--login-resource login)
     (list :token-endpoint (plist-get (emagent-oauth--login-metadata login) :token-endpoint)
           :client-id (plist-get client :client-id)
           :client-secret (plist-get client :client-secret))
     `(("grant_type" "authorization_code")
       ("code" ,code)
       ("redirect_uri" ,(emagent-oauth--login-redirect-uri login))
       ("code_verifier" ,(emagent-oauth--login-verifier login)))
     (lambda (token status json error)
       (if token
           (funcall (emagent-oauth--login-on-success login) token)
         (funcall (emagent-oauth--login-on-error login)
                  (format "The token request failed: %s"
                          (emagent-oauth--error-text status json error)))))
     t)))

(provide 'emagent-oauth)

;;; emagent-oauth.el ends here
