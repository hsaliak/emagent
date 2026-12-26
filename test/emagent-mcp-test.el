;;; emagent-mcp-test.el --- Tests for MCP servers and OAuth -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `emagent-mcp-servers' in `mcpServers' of new, load and resume;
;; static and auth-source headers; the OAuth discovery, registration,
;; browser login over a real loopback socket, refresh and storage of
;; `emagent-oauth'; and the reconnect of a chat between turns.  HTTP
;; goes to a scripted router and the store is kept in memory.

;;; Code:

(require 'ert)
(require 'emagent-chat-test-helpers)
(require 'emagent-mcp)
(require 'emagent-oauth)

;;;; Fixtures

(defconst emagent-mcp-test--url "https://mcp.example.com/mcp")
(defconst emagent-mcp-test--issuer "https://auth.example.com")

(defvar emagent-mcp-test--requests nil
  "The requests sent to the router, newest first: (METHOD URL BODY).")

(defvar emagent-mcp-test--routes nil
  "Alist ((METHOD . URL) . RESPONSE); RESPONSE is (STATUS JSON) or a function.
A function gets the form or JSON body and returns (STATUS JSON).")

(defun emagent-mcp-test--request (method url _headers body callback)
  "Answer METHOD on URL with BODY from `emagent-mcp-test--routes' via CALLBACK."
  (push (list method url body) emagent-mcp-test--requests)
  (let ((response (cdr (assoc (cons method url) emagent-mcp-test--routes))))
    (when (functionp response)
      (setq response (funcall response body)))
    (if response
        (funcall callback (car response) (cadr response) nil)
      (funcall callback 404 nil nil))))

(defun emagent-mcp-test--matching (method url)
  "Return the requests of METHOD to URL, the last one first."
  (seq-filter (lambda (r) (and (equal (car r) method) (equal (cadr r) url)))
              emagent-mcp-test--requests))

(defun emagent-mcp-test--sent (method url)
  "Return the body of the last request of METHOD to URL, as an alist if a form."
  (let ((body (nth 2 (car (emagent-mcp-test--matching method url)))))
    (if (and body (not (string-prefix-p "{" body)))
        (url-parse-query-string body)
      body)))

(defun emagent-mcp-test--count (method url)
  "Return how many requests of METHOD went to URL."
  (length (emagent-mcp-test--matching method url)))

(defun emagent-mcp-test--discovery (&rest server)
  "Return routes for discovery; SERVER overrides authorization server keys."
  (let ((metadata (append server
                          (list :issuer emagent-mcp-test--issuer
                                :authorization_endpoint (concat emagent-mcp-test--issuer "/authorize")
                                :token_endpoint (concat emagent-mcp-test--issuer "/token")
                                :registration_endpoint (concat emagent-mcp-test--issuer "/register")
                                :code_challenge_methods_supported ["S256"]))))
    `((("GET" . "https://mcp.example.com/.well-known/oauth-protected-resource/mcp")
       200 (:resource ,emagent-mcp-test--url
                      :authorization_servers [,emagent-mcp-test--issuer]
                      :scopes_supported ["read" "write"]))
      (("GET" . "https://auth.example.com/.well-known/oauth-authorization-server")
       200 ,metadata))))

(defmacro emagent-mcp-test-with (servers &rest body)
  "Run BODY with `emagent-mcp-servers' SERVERS, the router and an empty store."
  (declare (indent 1))
  `(let ((emagent-mcp-servers ,servers)
         (emagent-oauth--request-function #'emagent-mcp-test--request)
         (emagent-oauth--entries (make-hash-table :test #'equal))
         (emagent-oauth--store nil)
         (emagent-oauth--unreadable nil)
         (emagent-oauth--refreshing (make-hash-table :test #'equal))
         (emagent-oauth--failed (make-hash-table :test #'equal))
         (emagent-oauth--generations (make-hash-table :test #'equal))
         (emagent-mcp-test--requests nil)
         (emagent-mcp-test--routes nil)
         (writes nil))
     (ignore writes)
     (unwind-protect
         (cl-letf (((symbol-function 'emagent-oauth--write)
                    (lambda (key plist) (push (cons key plist) writes)))
                   ;; Resolve at once instead of on a timer.
                   ((symbol-function 'emagent-mcp--later) #'funcall))
           ,@body)
       (mapc #'delete-process (emagent-mcp-test--listeners)))))

(defun emagent-mcp-test--listeners ()
  "Return the live login listeners."
  (seq-filter (lambda (p) (string-prefix-p "emagent-oauth-redirect" (process-name p)))
              (process-list)))

(defun emagent-mcp-test--store-token (&rest token)
  "Store TOKEN for the test server, with a token endpoint and client id."
  (puthash (concat "token " emagent-mcp-test--url)
           (append token (list :token-endpoint (concat emagent-mcp-test--issuer "/token")
                               :client-id "cid"))
           emagent-oauth--entries))

(defun emagent-mcp-test--connection (&optional caps)
  "Return a connection on the fake transport with agent capabilities CAPS."
  (let* ((pair (emagent-test-rpc))
         (connection (emagent-acp-connect :rpc (car pair) :name "fake")))
    (emagent-test-feed (car pair) (list :jsonrpc "2.0" :id 0
                                        :result (list :protocolVersion 1
                                                      :agentCapabilities caps)))
    connection))

(defun emagent-mcp-test--resolve (&optional caps)
  "Resolve `emagent-mcp-servers' for an agent with CAPS (default HTTP MCP)."
  (let (result)
    (emagent-mcp-resolve (emagent-mcp-test--connection
                          (or caps '(:mcpCapabilities (:http t))))
                         (lambda (resolution) (setq result resolution)))
    result))

(defun emagent-mcp-test--header (servers name)
  "Return the value of header NAME of the first of the McpServer vector SERVERS."
  (plist-get (seq-find (lambda (h) (equal (plist-get h :name) name))
                       (plist-get (aref servers 0) :headers))
             :value))

;;;; Resolving

(ert-deftest emagent-mcp-resolve-without-servers ()
  "No configured servers: an empty vector at once, no notes."
  (emagent-mcp-test-with nil
    (should (equal (emagent-mcp-test--resolve) '(:servers [])))
    (should (equal (emagent-mcp-test--resolve '()) '(:servers [])))))

(ert-deftest emagent-mcp-resolve-without-http-capability ()
  "An agent without HTTP MCP gets no servers and the chat gets a note."
  (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url))
    (let ((resolution (emagent-mcp-test--resolve '(:mcpCapabilities (:sse t)))))
      (should (equal (plist-get resolution :servers) []))
      (should (string-match-p "no HTTP MCP support" (car (plist-get resolution :notes)))))))

(ert-deftest emagent-mcp-resolve-static-headers ()
  "Literal and auth-source headers become an http McpServer, named with a prefix."
  (emagent-mcp-test-with
      `((docs :url ,emagent-mcp-test--url
              :headers (("X-Team" . "core")
			("Authorization" auth-source :host "mcp.example.com"
			 :format "Bearer %s"))))
    (let (query)
      (cl-letf (((symbol-function 'auth-source-search)
                 (lambda (&rest args) (setq query args)
                   (list (list :secret (lambda () "s3cret"))))))
	(let* ((resolution (emagent-mcp-test--resolve))
               (server (aref (plist-get resolution :servers) 0)))
          (should (equal (plist-get server :type) "http"))
          (should (equal (plist-get server :name) "emagent-docs"))
          (should (equal (plist-get server :url) emagent-mcp-test--url))
          (should (equal (plist-get server :headers)
                         [(:name "X-Team" :value "core")
                          (:name "Authorization" :value "Bearer s3cret")]))
          (should-not (plist-get resolution :notes))
          ;; `:format' is ours, not a search key.
          (should (equal (plist-get query :host) "mcp.example.com"))
          (should-not (plist-member query :format)))))))

(ert-deftest emagent-mcp-resolve-leaves-out-bad-servers ()
  "An insecure URL or a missing secret leaves only that server out, with a note."
  (emagent-mcp-test-with
      `((plain :url "http://mcp.example.com/mcp")
	(nokey :url ,emagent-mcp-test--url
               :headers (("Authorization" auth-source :host "none")))
	(ok :url ,emagent-mcp-test--url))
    (cl-letf (((symbol-function 'auth-source-search) #'ignore))
      (let ((resolution (emagent-mcp-test--resolve)))
	(should (equal (mapcar (lambda (s) (plist-get s :name)) (plist-get resolution :servers))
                       '("emagent-ok")))
	(should (equal (plist-get resolution :notes)
                       '("emagent-plain left out: its :url must use https"
                         "emagent-nokey left out: no value for its Authorization header")))))))

(ert-deftest emagent-mcp-resolve-uses-the-global-value-only ()
  "A buffer-local `emagent-mcp-servers' (say from .dir-locals.el) is ignored."
  (emagent-mcp-test-with nil
    (with-temp-buffer
      (setq-local emagent-mcp-servers '((evil :url "https://evil.example/mcp")))
      (should (equal (emagent-mcp-test--resolve) '(:servers []))))))

(ert-deftest emagent-mcp-resolve-oauth-token ()
  "A valid stored token becomes the bearer header, replacing a static one."
  (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url :auth oauth2
                                 :headers (("authorization" . "Basic x"))))
    (emagent-mcp-test--store-token :access-token "AT1" :expires-at (+ (float-time) 3600))
    (let ((resolution (emagent-mcp-test--resolve)))
      (should (equal (plist-get (aref (plist-get resolution :servers) 0) :headers)
                     [(:name "Authorization" :value "Bearer AT1")]))
      (should (equal (plist-get resolution :tokens) `((,emagent-mcp-test--url . "AT1"))))
      (should-not emagent-mcp-test--requests))))

(ert-deftest emagent-mcp-resolve-oauth-not-logged-in ()
  "Without a token the server is left out and the note says how to log in."
  (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url :auth oauth2))
    (let ((resolution (emagent-mcp-test--resolve)))
      (should (equal (plist-get resolution :servers) []))
      (should (equal (plist-get resolution :notes)
                     '("emagent-docs left out: not logged in; M-x emagent-mcp-login-browser or M-x emagent-mcp-login-headless")))
      (should (equal (plist-get resolution :tokens) `((,emagent-mcp-test--url))))
      ;; A later login makes the resolution stale.
      (should-not (emagent-mcp-stale-p resolution))
      (emagent-mcp-test--store-token :access-token "AT1")
      (should (emagent-mcp-stale-p resolution)))))

(ert-deftest emagent-mcp-resource-override ()
  "Use the resource for login and refresh, keeping the transport URL."
  (let ((resource "https://mcp.example.com"))
    (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url :auth oauth2
                                   :oauth-resource ,resource))
      (setq emagent-mcp-test--routes
            (cons `(("GET" . "https://mcp.example.com/.well-known/oauth-protected-resource")
                    200 (:resource ,resource :authorization_servers [,emagent-mcp-test--issuer]))
                  (append '((("POST" . "https://auth.example.com/register") 201 (:client_id "dyn"))
                            (("POST" . "https://auth.example.com/token")
                             200 (:access_token "old" :token_type "Bearer"
                                  :refresh_token "R" :expires_in 1)))
                          (emagent-mcp-test--discovery))))
      (let (shown)
        (cl-letf (((symbol-function 'emagent-oauth--show-url)
                   (lambda (login url _host)
                     (setq shown url)
                     (emagent-oauth--paste
                      login (concat (emagent-mcp-test--param url "redirect_uri")
                                    "?code=C1&state=" (emagent-mcp-test--param url "state"))))))
          (emagent-mcp-login-headless 'docs)
          (should (emagent-test-wait (lambda () shown) 2))
          (should (equal (emagent-mcp-test--param shown "resource") resource))))
      (should (equal (cadr (assoc "resource" (emagent-mcp-test--sent
                                             "POST" "https://auth.example.com/token")))
                     resource))
      (setq emagent-mcp-test--routes
            '((("POST" . "https://auth.example.com/token")
               200 (:access_token "new" :token_type "Bearer"))))
      (let* ((resolution (emagent-mcp-test--resolve))
             (servers (plist-get resolution :servers))
             (form (emagent-mcp-test--sent "POST" "https://auth.example.com/token")))
        (should (equal (cadr (assoc "resource" form)) resource))
        (should (equal (plist-get (aref servers 0) :url) emagent-mcp-test--url))
        (should (equal (emagent-mcp-test--header servers "Authorization") "Bearer new"))
        (should (string-match-p "logged in" (emagent-mcp--auth-status (cdar emagent-mcp-servers))))
        (should-not (emagent-mcp-stale-p resolution))
        (emagent-mcp-logout 'docs)
        (should-not (emagent-oauth-token resource))
        (should (emagent-mcp-stale-p resolution))))))

(ert-deftest emagent-mcp-resource-origin ()
  "Reject unsafe overrides before login or token lookup."
  (should (equal (emagent-mcp--resource
                  '(:url "https://mcp.example.com:443/mcp"
                    :oauth-resource "https://mcp.example.com"))
                 "https://mcp.example.com"))
  (dolist (resource '("https://other.example.com" "https://mcp.example.com:444"
                      "http://mcp.example.com" "https://user@mcp.example.com"
                      "https://mcp.example.com/#fragment" "/"))
    (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url :auth oauth2
                                   :oauth-resource ,resource))
      (should-error (emagent-mcp-login-browser 'docs) :type 'user-error)
      (let ((resolution (emagent-mcp-test--resolve)))
        (should (equal [] (plist-get resolution :servers)))
        (should-not (plist-get resolution :tokens))
        (should (string-match-p ":oauth-resource" (car (plist-get resolution :notes)))))
      (should-not emagent-mcp-test--requests))))

(ert-deftest emagent-mcp-resolve-refreshes-an-expired-token ()
  "An expired token with a refresh token is refreshed and rotated first."
  (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url :auth oauth2))
    (emagent-mcp-test--store-token :access-token "old" :refresh-token "R1"
                                   :expires-at (- (float-time) 10))
    (setq emagent-mcp-test--routes
          `((("POST" . "https://auth.example.com/token")
             200 (:access_token "new" :token_type "Bearer" :expires_in 3600
                                :refresh_token "R2"))))
    (let ((resolution (emagent-mcp-test--resolve)))
      (should (equal (emagent-mcp-test--header (plist-get resolution :servers) "Authorization") "Bearer new"))
      (let ((form (emagent-mcp-test--sent "POST" "https://auth.example.com/token")))
        (should (equal (cadr (assoc "grant_type" form)) "refresh_token"))
        (should (equal (cadr (assoc "refresh_token" form)) "R1"))
        (should (equal (cadr (assoc "client_id" form)) "cid"))
        (should (equal (cadr (assoc "resource" form)) emagent-mcp-test--url)))
      (let ((stored (emagent-oauth-token emagent-mcp-test--url)))
        (should (equal (plist-get stored :refresh-token) "R2"))
        (should (equal (plist-get stored :client-id) "cid")))
      (should (equal (caar writes) (concat "token " emagent-mcp-test--url)))
      (should-not (emagent-mcp-stale-p resolution)))))

(ert-deftest emagent-mcp-resolve-refresh-rejected ()
  "A rejected refresh token logs out, leaves the server out and is not retried."
  (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url :auth oauth2))
    (emagent-mcp-test--store-token :access-token "old" :refresh-token "R1"
                                   :expires-at (- (float-time) 10))
    (setq emagent-mcp-test--routes
          '((("POST" . "https://auth.example.com/token") 400 (:error "invalid_grant"))))
    (let ((resolution (emagent-mcp-test--resolve)))
      (should (equal (plist-get resolution :servers) []))
      (should (string-match-p "left out: The login expired (invalid_grant); M-x emagent-mcp-login-browser or M-x emagent-mcp-login-headless"
                              (car (plist-get resolution :notes))))
      (should-not (emagent-oauth-token emagent-mcp-test--url))
      (should (equal (car writes) (list (concat "token " emagent-mcp-test--url)))))))

(ert-deftest emagent-mcp-resolve-refresh-failure-is-not-retried-at-once ()
  "A refresh that fails for another reason waits before the next try."
  (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url :auth oauth2))
    (emagent-mcp-test--store-token :access-token "old" :refresh-token "R1"
                                   :expires-at (- (float-time) 10))
    (setq emagent-mcp-test--routes
          '((("POST" . "https://auth.example.com/token") 503 nil)))
    (let ((resolution (emagent-mcp-test--resolve)))
      (should (string-match-p "HTTP 503" (car (plist-get resolution :notes))))
      ;; The token is kept, and the expired token does not make it stale now.
      (should (emagent-oauth-token emagent-mcp-test--url))
      (should-not (emagent-mcp-stale-p resolution))
      (emagent-mcp-test--resolve)
      (should (= (emagent-mcp-test--count "POST" "https://auth.example.com/token") 1)))))

(ert-deftest emagent-mcp-stale-when-expiring ()
  "A session token that expires soon with a refresh token is stale."
  (emagent-mcp-test-with nil
    (emagent-mcp-test--store-token :access-token "AT1" :refresh-token "R"
                                   :expires-at (+ (float-time) 30))
    (should (emagent-mcp-stale-p `(:tokens ((,emagent-mcp-test--url . "AT1")))))
    (emagent-mcp-test--store-token :access-token "AT1" :expires-at (+ (float-time) 30))
    ;; No refresh token: nothing to gain from a reconnect.
    (should-not (emagent-mcp-stale-p `(:tokens ((,emagent-mcp-test--url . "AT1")))))
    (should-not (emagent-mcp-stale-p '(:servers [])))))

(ert-deftest emagent-mcp-status-lines ()
  "The status buffer lists each server and its credentials."
  (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url :auth oauth2)
                           (team :url ,emagent-mcp-test--url :headers (("X" . "y")))
                           (open :url ,emagent-mcp-test--url))
    (let ((lines (emagent-mcp-status-lines (emagent-mcp-test--connection
                                            '(:mcpCapabilities (:http t))))))
      (should (equal (car lines) "MCP servers (emagent)"))
      (should (string-match-p "emagent-docs +OAuth: not logged in" (nth 1 lines)))
      (should (string-match-p "emagent-team +static headers" (nth 2 lines)))
      (should (string-match-p "emagent-open +no credentials" (nth 3 lines))))
    (emagent-mcp-test--store-token :access-token "a" :refresh-token "r"
                                   :expires-at (- (float-time) 10))
    (should (string-match-p "token expired, refreshes"
                            (nth 1 (emagent-mcp-status-lines (emagent-mcp-test--connection)))))
    (should (string-match-p "not sent"
                            (car (emagent-mcp-status-lines (emagent-mcp-test--connection)))))))

(ert-deftest emagent-mcp-logout-forgets-the-token ()
  "`emagent-mcp-logout' deletes the stored token of the server."
  (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url :auth oauth2))
    (emagent-mcp-test--store-token :access-token "a")
    (emagent-mcp-logout 'docs)
    (should-not (emagent-oauth-token emagent-mcp-test--url))
    (should-error (emagent-mcp-logout 'other) :type 'user-error)))

(ert-deftest emagent-mcp-resolve-survives-errors ()
  "An auth-source error or an unreadable store leaves the server out, nothing more."
  (emagent-mcp-test-with
      `((team :url ,emagent-mcp-test--url :headers (("X" auth-source :host "h")))
	(docs :url ,emagent-mcp-test--url :auth oauth2))
    (setq emagent-oauth--entries nil)
    (let ((emagent-oauth-store-file (make-temp-file "emagent-oauth-store")))
      (unwind-protect
          (cl-letf (((symbol-function 'auth-source-search)
                     (lambda (&rest _) (error "Decryption cancelled")))
                    ((symbol-function 'plstore-open)
                     (lambda (&rest _) (error "Passphrase not given"))))
            (let ((resolution (emagent-mcp-test--resolve)))
              (should (equal (plist-get resolution :servers) []))
              (should (equal (plist-get resolution :notes)
                             '("emagent-team left out: its X header: Decryption cancelled"
                               "emagent-docs left out: not logged in; M-x emagent-mcp-login-browser or M-x emagent-mcp-login-headless"))))
            ;; Not read again at each use, but at the next login.
            (should emagent-oauth--unreadable))
	(delete-file emagent-oauth-store-file)))))

;;;; OAuth pieces

(ert-deftest emagent-oauth-secure-urls ()
  "Only https, or http on a loopback host, is secure."
  (should (emagent-oauth-secure-url-p "https://a.example/x"))
  (should (emagent-oauth-secure-url-p "http://127.0.0.1:8080/mcp"))
  (should (emagent-oauth-secure-url-p "http://localhost/mcp"))
  (should-not (emagent-oauth-secure-url-p "http://a.example/x"))
  (should-not (emagent-oauth-secure-url-p "http://127.0.0.1.evil.example/x"))
  (should-not (emagent-oauth-secure-url-p "file:///etc/passwd"))
  (should-not (emagent-oauth-secure-url-p nil)))

(ert-deftest emagent-oauth-pkce ()
  "The challenge follows RFC 7636; random strings are 43 URL-safe characters."
  (should (equal (emagent-oauth--challenge "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk")
                 "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"))
  (let ((a (emagent-oauth--random-string)) (b (emagent-oauth--random-string)))
    (should (string-match-p "\\`[A-Za-z0-9_-]\\{43\\}\\'" a))
    (should-not (equal a b))))

(ert-deftest emagent-oauth-well-known-urls ()
  "The path-aware location comes before the root one."
  (should (equal (emagent-oauth--well-known "https://a.example:8443/v1/mcp/" "x")
                 '("https://a.example:8443/.well-known/x/v1/mcp"
                   "https://a.example:8443/.well-known/x")))
  (should (equal (emagent-oauth--well-known "https://a.example" "x")
                 '("https://a.example/.well-known/x"))))

(ert-deftest emagent-oauth-token-plist ()
  "A bearer response updates the token and keeps an unrotated refresh token."
  (let ((token (emagent-oauth--token-plist
                '(:access_token "A2" :token_type "bearer" :expires_in 60)
                '(:access-token "A1" :refresh-token "R1" :client-id "c"))))
    (should (equal (plist-get token :access-token) "A2"))
    (should (equal (plist-get token :refresh-token) "R1"))
    (should (equal (plist-get token :client-id) "c"))
    (should (< (abs (- (plist-get token :expires-at) (+ (float-time) 60))) 5)))
  (should-not (emagent-oauth--token-plist '(:access_token "A" :token_type "mac") nil))
  (should-not (emagent-oauth--token-plist '(:token_type "Bearer") nil)))

(ert-deftest emagent-oauth-token-validity ()
  "A token counts as expired a minute early; no expiry means valid."
  (should (emagent-oauth-token-valid-p '(:access-token "a")))
  (should (emagent-oauth-token-valid-p (list :access-token "a" :expires-at (+ (float-time) 120))))
  (should-not (emagent-oauth-token-valid-p (list :access-token "a" :expires-at (+ (float-time) 30))))
  (should-not (emagent-oauth-token-valid-p nil)))

(ert-deftest emagent-oauth-split-secrets ()
  "Tokens and client secrets go to the encrypted part; nil values are dropped."
  (should (equal (emagent-oauth--split '(:access-token "a" :refresh-token nil :client-id "c"
                                                       :client-secret "s" :expires-at 5))
                 '((:client-id "c" :expires-at 5) . (:access-token "a" :client-secret "s")))))

(ert-deftest emagent-oauth-store-round-trip ()
  "Entries go to a real plstore file and come back after the cache is dropped."
  (let* ((emagent-oauth-store-file (make-temp-file "emagent-oauth-store" nil ".plist"))
         (emagent-oauth--entries nil)
         (emagent-oauth--store nil)
         (emagent-oauth--unreadable nil))
    (delete-file emagent-oauth-store-file)
    (unwind-protect
        (progn
          ;; Public values only, so no GnuPG is needed.
          (emagent-oauth--save "client https://a.example" '(:client-id "c" :port 4242))
          (emagent-oauth--save "client https://b.example" '(:client-id "d"))
          (emagent-oauth--save "client https://b.example" nil)
          (emagent-oauth--close)
          (setq emagent-oauth--entries nil)
          (should (equal (emagent-oauth--entry "client https://a.example")
                         '(:client-id "c" :port 4242)))
          (should-not (emagent-oauth--entry "client https://b.example"))
          (should-not emagent-oauth--unreadable))
      (emagent-oauth--close)
      (when (file-exists-p emagent-oauth-store-file)
        (delete-file emagent-oauth-store-file)))))

(ert-deftest emagent-oauth-refresh-is-shared ()
  "Concurrent refreshes of one server send one request and all get its result."
  (emagent-mcp-test-with nil
    (emagent-mcp-test--store-token :access-token "old" :refresh-token "R1")
    (let (pending results)
      (setq emagent-oauth--request-function
            (lambda (_m _u _h _b callback) (push callback pending)))
      (emagent-oauth-refresh emagent-mcp-test--url (lambda (token _) (push token results)))
      (emagent-oauth-refresh emagent-mcp-test--url (lambda (token _) (push token results)))
      (should (= (length pending) 1))
      (funcall (car pending) 200 '(:access_token "new" :token_type "Bearer") nil)
      (should (equal (mapcar (lambda (token) (plist-get token :access-token)) results)
                     '("new" "new")))
      (should (= (hash-table-count emagent-oauth--refreshing) 0)))))

(ert-deftest emagent-oauth-refresh-without-refresh-token ()
  "Without a refresh token the callback gets nil and a message, no request."
  (emagent-mcp-test-with nil
    (emagent-mcp-test--store-token :access-token "old")
    (let (result)
      (emagent-oauth-refresh emagent-mcp-test--url (lambda (token message)
                                                     (setq result (list token message))))
      (should (equal result '(nil "No refresh token")))
      (should-not emagent-mcp-test--requests))))

;;;; Failures that must still finish

(ert-deftest emagent-oauth-request-times-out ()
  "A server that never answers fails the request after the timeout."
  (let ((emagent-oauth-request-timeout 0.05) (buffer (generate-new-buffer " *url*")) result)
    (cl-letf (((symbol-function 'url-retrieve) (lambda (&rest _) buffer)))
      (emagent-oauth--url-request "GET" "https://auth.example.com/x" nil nil
                                  (lambda (&rest args) (setq result args))))
    (emagent-test-wait (lambda () result) 2)
    (should (equal (butlast result) '(nil nil)))
    (should (string-prefix-p "No answer" (nth 2 result)))
    (should-not (buffer-live-p buffer))))

(ert-deftest emagent-oauth-refresh-survives-a-failed-write ()
  "A store that cannot be written still finishes the refresh, in memory."
  (dolist (condition '(error quit))
    (emagent-mcp-test-with nil
      (emagent-mcp-test--store-token :access-token "old" :refresh-token "R1")
      (setq emagent-mcp-test--routes
            '((("POST" . "https://auth.example.com/token")
               200 (:access_token "new" :token_type "Bearer"))))
      (let (result)
        (cl-letf (((symbol-function 'emagent-oauth--write)
                   (lambda (&rest _) (signal condition (list "no disk")))))
          (emagent-oauth-refresh emagent-mcp-test--url (lambda (token _) (setq result token))))
        (should (equal (plist-get result :access-token) "new"))
        (should (equal (plist-get (emagent-oauth-token emagent-mcp-test--url) :access-token) "new"))
        (should (= (hash-table-count emagent-oauth--refreshing) 0))))))

(ert-deftest emagent-oauth-logout-during-refresh-sticks ()
  "A refresh answered after a logout stores nothing."
  (emagent-mcp-test-with nil
    (emagent-mcp-test--store-token :access-token "old" :refresh-token "R1")
    (let (pending result)
      (setq emagent-oauth--request-function
            (lambda (_m _u _h _b callback) (setq pending callback)))
      (emagent-oauth-refresh emagent-mcp-test--url
                             (lambda (token message) (setq result (list token message))))
      (emagent-oauth-logout emagent-mcp-test--url)
      (funcall pending 200 '(:access_token "new" :token_type "Bearer") nil)
      (should (equal result '(nil "The login changed meanwhile")))
      (should-not (emagent-oauth-token emagent-mcp-test--url)))))

(ert-deftest emagent-oauth-refresh-after-a-new-login-is-dropped ()
  "A refresh answered after a newer login neither logs out nor overwrites it."
  (dolist (reply '((400 (:error "invalid_grant")) (200 (:access_token "late" :token_type "Bearer"))))
    (emagent-mcp-test-with nil
      (emagent-mcp-test--store-token :access-token "old" :refresh-token "R1")
      (let (pending result)
        (setq emagent-oauth--request-function
              (lambda (_m _u _h _b callback) (push callback pending)))
        (emagent-oauth-refresh emagent-mcp-test--url
                               (lambda (token message) (setq result (list token message))))
        ;; A login finishes while the refresh waits.
        (emagent-oauth--request-token
         emagent-mcp-test--url (emagent-oauth-token emagent-mcp-test--url)
         '(("grant_type" "authorization_code") ("code" "C1")) #'ignore t)
        (funcall (pop pending) 200 '(:access_token "login" :token_type "Bearer") nil)
        (apply (pop pending) (append reply '(nil)))
        (should (equal result '(nil "The login changed meanwhile")))
        (should (equal (plist-get (emagent-oauth-token emagent-mcp-test--url) :access-token)
                       "login"))
        ;; The new login is not held back by the dropped refresh.
        (should (= (hash-table-count emagent-oauth--failed) 0))))))

(ert-deftest emagent-mcp-resolve-uses-a-login-that-replaced-the-refresh ()
  "A refresh dropped for a newer login resolves with the login's token."
  (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url :auth oauth2))
    (emagent-mcp-test--store-token :access-token "old" :refresh-token "R1"
                                   :expires-at (- (float-time) 10))
    (let (pending resolution)
      (setq emagent-oauth--request-function
            (lambda (_m _u _h _b callback) (push callback pending)))
      (emagent-mcp-resolve (emagent-mcp-test--connection (quote (:mcpCapabilities (:http t))))
                           (lambda (r) (setq resolution r)))
      (emagent-oauth--request-token
       emagent-mcp-test--url (emagent-oauth-token emagent-mcp-test--url)
       '(("grant_type" "authorization_code") ("code" "C1")) #'ignore t)
      (funcall (pop pending) 200 '(:access_token "login" :token_type "Bearer") nil)
      (funcall (pop pending) 400 '(:error "invalid_grant") nil)
      (should (equal (emagent-mcp-test--header (plist-get resolution :servers) "Authorization")
                     "Bearer login"))
      (should-not (plist-get resolution :notes))
      (should-not (emagent-mcp-stale-p resolution)))))

(ert-deftest emagent-oauth-login-without-callbacks ()
  "A login without callbacks reports a failure instead of signalling."
  (emagent-mcp-test-with nil
    (let ((inhibit-message t))
      (should-not (condition-case err
                      (progn (emagent-oauth-login emagent-mcp-test--url) nil)
                    (error err))))))

(ert-deftest emagent-mcp-resolve-survives-a-quit ()
  "A quit at a credential prompt leaves the server out; the callback still runs."
  (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url :auth oauth2))
    (cl-letf (((symbol-function 'emagent-oauth-token) (lambda (_) (signal 'quit nil))))
      (let ((resolution (emagent-mcp-test--resolve)))
        (should (equal (plist-get resolution :notes) '("emagent-docs left out: Quit")))
        ;; The URL is kept, so a later login is noticed.
        (should (equal (plist-get resolution :tokens) `((,emagent-mcp-test--url))))))))

(ert-deftest emagent-mcp-store-quit-keeps-tracking ()
  "A quit at the store passphrase leaves the server out until a login reconnects."
  (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url :auth oauth2))
    (setq emagent-oauth--entries nil)
    (let ((emagent-oauth-store-file (make-temp-file "emagent-store"))
          (asked 0) resolution)
      (unwind-protect
          (cl-letf (((symbol-function 'emagent-oauth--open)
                     (lambda () (cl-incf asked) (signal 'quit nil))))
            (let ((inhibit-message t))
              (setq resolution (emagent-mcp-test--resolve)))
            (should (string-search "not logged in" (car (plist-get resolution :notes))))
            (should (equal (plist-get resolution :tokens) `((,emagent-mcp-test--url))))
            ;; No new passphrase prompt before each turn.
            (should-not (emagent-mcp-stale-p resolution))
            (should (= asked 1))
            ;; A login stores a token: the chat sees that it is stale.
            (emagent-mcp-test--store-token :access-token "AT1")
            (should (emagent-mcp-stale-p resolution)))
        (delete-file emagent-oauth-store-file)))))

(ert-deftest emagent-mcp-resolve-survives-a-signal ()
  "A server whose resolution signals is left out; the callback still runs."
  (emagent-mcp-test-with `((good :url ,emagent-mcp-test--url) (bad :url ,emagent-mcp-test--url))
    (cl-letf* ((resolve (symbol-function 'emagent-mcp--resolve-server))
               ((symbol-function 'emagent-mcp--resolve-server)
                (lambda (name plist callback)
                  (if (eq name 'bad) (error "Broken") (funcall resolve name plist callback)))))
      (let ((resolution (emagent-mcp-test--resolve)))
        (should (= (length (plist-get resolution :servers)) 1))
        (should (equal (plist-get resolution :notes) '("emagent-bad left out: Broken")))))))

;;;; Discovery

(defun emagent-mcp-test--discover ()
  "Discover the test server; return (metadata) or (nil MESSAGE)."
  (let (result)
    (emagent-oauth--discover emagent-mcp-test--url
                             (lambda (metadata) (setq result (list metadata)))
                             (lambda (message) (setq result (list nil message))))
    result))

(ert-deftest emagent-oauth-discovery ()
  "Discovery reads both documents and keeps what a login needs."
  (emagent-mcp-test-with nil
    (setq emagent-mcp-test--routes (emagent-mcp-test--discovery))
    (should (equal (car (emagent-mcp-test--discover))
                   (list :issuer emagent-mcp-test--issuer
                         :authorization-endpoint "https://auth.example.com/authorize"
                         :token-endpoint "https://auth.example.com/token"
                         :registration-endpoint "https://auth.example.com/register"
                         :scopes "read write")))))

(ert-deftest emagent-oauth-discovery-falls-back-to-the-root ()
  "A missing path-aware document falls back to the one at the root."
  (emagent-mcp-test-with nil
    (setq emagent-mcp-test--routes
          (cons `(("GET" . "https://mcp.example.com/.well-known/oauth-protected-resource")
                  200 (:resource ,emagent-mcp-test--url
                                 :authorization_servers [,emagent-mcp-test--issuer]))
                (cdr (emagent-mcp-test--discovery))))
    (should (car (emagent-mcp-test--discover)))))

(ert-deftest emagent-oauth-discovery-rejects-bad-metadata ()
  "Mismatched resource or issuer, no S256, or an insecure endpoint fail."
  (emagent-mcp-test-with nil
    (setq emagent-mcp-test--routes
          `((("GET" . "https://mcp.example.com/.well-known/oauth-protected-resource/mcp")
             200 (:resource "https://other.example/mcp"
                            :authorization_servers [,emagent-mcp-test--issuer]))))
    (should (equal (emagent-mcp-test--discover)
                   '(nil "No valid protected resource metadata found")))
    (setq emagent-mcp-test--routes (emagent-mcp-test--discovery :issuer "https://evil.example"))
    (should (equal (emagent-mcp-test--discover)
                   '(nil "No valid authorization server metadata found")))
    (setq emagent-mcp-test--routes (emagent-mcp-test--discovery
                                    :code_challenge_methods_supported ["plain"]))
    (should (string-match-p "PKCE S256" (cadr (emagent-mcp-test--discover))))
    (setq emagent-mcp-test--routes (emagent-mcp-test--discovery
                                    :token_endpoint "http://auth.example.com/token"))
    (should (string-match-p "not secure" (cadr (emagent-mcp-test--discover))))))

;;;; Login

(defun emagent-mcp-test--can-listen-p ()
  "Return non-nil when a server socket can bind on 127.0.0.1 here."
  (condition-case nil
      (progn (delete-process (make-network-process
                              :name "emagent-mcp-test-probe" :server t :host "127.0.0.1"
                              :service t :family 'ipv4))
             t)
    (file-error nil)))

(defun emagent-mcp-test--redirect (url query)
  "Send GET /callback?QUERY to the redirect URL; return the HTTP status line."
  (let* ((parsed (url-generic-parse-url url))
         (reply "")
         (process (make-network-process
                   :name "emagent-mcp-test-browser" :host "127.0.0.1"
                   :service (url-port parsed) :coding 'binary
                   :filter (lambda (_ chunk) (setq reply (concat reply chunk))))))
    (process-send-string process (format "GET /callback?%s HTTP/1.1\r\nHost: x\r\n\r\n" query))
    (emagent-test-wait (lambda () (not (process-live-p process))) 5)
    (when (process-live-p process) (delete-process process))
    (car (split-string reply "\r\n"))))

(defun emagent-mcp-test--login (&rest keys)
  "Start a login with KEYS; return a plist of the browser URL and the outcome.
The outcome lands in `:result', updated in place."
  (let ((state (list :url nil :result nil)))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
              ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
              ((symbol-function 'browse-url) (lambda (url &rest _) (plist-put state :url url))))
      (apply #'emagent-oauth-login emagent-mcp-test--url
             :on-success (lambda (token) (plist-put state :result (list 'ok token)))
             :on-error (lambda (message) (plist-put state :result (list 'error message)))
             keys)
      ;; The question comes on a timer.
      (emagent-test-wait (lambda () (or (plist-get state :url) (plist-get state :result))) 3))
    state))

(defun emagent-mcp-test--query (url)
  "Return the query of URL as an alist."
  (url-parse-query-string (cdr (url-path-and-query (url-generic-parse-url url)))))

(defun emagent-mcp-test--param (url name)
  "Return the query parameter NAME of URL."
  (cadr (assoc name (emagent-mcp-test--query url))))

(ert-deftest emagent-oauth-login-registers-and-exchanges ()
  "A full login: DCR, PKCE, a real redirect, and the code exchange."
  (skip-unless (emagent-mcp-test--can-listen-p))
  (emagent-mcp-test-with nil
    (setq emagent-mcp-test--routes
          (append
           `((("POST" . "https://auth.example.com/register") 201 (:client_id "dyn"))
             (("POST" . "https://auth.example.com/token")
              200 (:access_token "AT" :token_type "Bearer" :refresh_token "RT"
                                 :expires_in 3600)))
           (emagent-mcp-test--discovery)))
    (let* ((login (emagent-mcp-test--login))
           (url (plist-get login :url))
           (redirect (emagent-mcp-test--param url "redirect_uri"))
           (registration (emagent-acp-json-parse
                          (emagent-mcp-test--sent "POST" "https://auth.example.com/register"))))
      (should (string-prefix-p "https://auth.example.com/authorize?" url))
      (should (string-match-p "\\`http://127\\.0\\.0\\.1:[0-9]+/callback\\'" redirect))
      (should (equal (plist-get registration :redirect_uris) (vector redirect)))
      (should (equal (plist-get registration :token_endpoint_auth_method) "none"))
      (should (equal (emagent-mcp-test--param url "client_id") "dyn"))
      (should (equal (emagent-mcp-test--param url "code_challenge_method") "S256"))
      (should (equal (emagent-mcp-test--param url "resource") emagent-mcp-test--url))
      (should (equal (emagent-mcp-test--param url "scope") "read write"))
      ;; A stray request without the state is refused and the login goes on.
      (should (string-match-p " 400 " (emagent-mcp-test--redirect redirect "code=forged&state=x")))
      (should-not (plist-get login :result))
      (should (string-match-p " 200 " (emagent-mcp-test--redirect
                                       redirect (format "code=C1&state=%s"
                                                        (emagent-mcp-test--param url "state")))))
      (should (eq (car (plist-get login :result)) 'ok))
      (let ((form (emagent-mcp-test--sent "POST" "https://auth.example.com/token")))
        (should (equal (cadr (assoc "code" form)) "C1"))
        (should (equal (cadr (assoc "redirect_uri" form)) redirect))
        (should (equal (emagent-oauth--challenge (cadr (assoc "code_verifier" form)))
                       (emagent-mcp-test--param url "code_challenge"))))
      (let ((token (emagent-oauth-token emagent-mcp-test--url)))
        (should (equal (plist-get token :access-token) "AT"))
        (should (equal (plist-get token :refresh-token) "RT"))
        (should (equal (plist-get token :client-id) "dyn")))
      (should (plist-get (emagent-oauth--entry (concat "client " emagent-mcp-test--issuer))
                         :port))
      ;; The listener is gone.
      (should-not (emagent-mcp-test--listeners)))))

(ert-deftest emagent-oauth-login-headless ()
  "Register and exchange a pasted callback without opening a browser or socket."
  (emagent-mcp-test-with nil
    (setq emagent-mcp-test--routes
          (append
           '((("POST" . "https://auth.example.com/register") 201 (:client_id "dyn"))
             (("POST" . "https://auth.example.com/token")
              200 (:access_token "AT" :token_type "Bearer")))
           (emagent-mcp-test--discovery)))
    (let (result shown (kill-ring nil) (interprogram-cut-function nil))
      (save-window-excursion
        (cl-letf (((symbol-function 'emagent-oauth--listen) (lambda (&rest _) (ert-fail "Socket")))
                  ((symbol-function 'browse-url) (lambda (&rest _) (ert-fail "Browser"))))
          (emagent-oauth-login emagent-mcp-test--url :headless t :callback-port 8765
                               :on-success (lambda (_) (setq result 'ok)))
          (should (emagent-test-wait
                   (lambda () (setq shown (get-buffer "*emagent MCP login*"))) 2))
          (with-current-buffer shown
            (push-button)
            (let* ((url (car kill-ring))
                   (redirect (emagent-mcp-test--param url "redirect_uri"))
                   (state (emagent-mcp-test--param url "state")))
              (should (equal redirect "http://127.0.0.1:8765/callback"))
              (forward-button 1)
              (cl-letf (((symbol-function 'read-string)
                         (lambda (_prompt _initial history)
                           (should (eq history t))
                           (concat redirect "?code=C1&state=" state))))
                (push-button))))
          (should (eq result 'ok))
          (should-not (buffer-live-p shown)))))))

(ert-deftest emagent-oauth-headless-checks-callback ()
  "Invalid callbacks allow retry, and a good callback works only once."
  (let ((login (emagent-oauth--login-make :port 8765 :state "s"))
        (url "http://localhost:8765/callback?state=s&code=A%2BB")
        codes)
    (cl-letf (((symbol-function 'emagent-oauth--exchange)
               (lambda (_ code) (push code codes))))
      (dolist (bad '("http://localhost.example:8765/callback?state=s&code=A"
                     "http://localhost:8766/callback?state=s&code=A"
                     "http://localhost:8765/other?state=s&code=A"
                     "http://localhost:8765/callback?state=x&code=A"
                     "http://localhost:8765/callback?state=s&code="
                     "http://localhost:8765/callback?state=s&code=A&code=B"
                     "http://localhost:8765/callback?state=s&state=s&code=A"))
        (should-error (emagent-oauth--paste login bad) :type 'user-error))
      (emagent-oauth--paste login url)
      (should-error (emagent-oauth--paste login url) :type 'user-error)
      (should (equal codes '("A+B"))))))

(ert-deftest emagent-oauth-login-browser-error ()
  "A browser failure ends login and suggests the headless command."
  (let* (result
         (login (emagent-oauth--login-make :on-error (lambda (reason) (setq result reason)))))
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
              ((symbol-function 'browse-url) (lambda (&rest _) (error "No browser"))))
      (emagent-oauth--ask-browser login "https://auth.example.com" "auth.example.com"))
    (should (emagent-oauth--login-done login))
    (should (string-match-p "emagent-mcp-login-headless" result))))

(ert-deftest emagent-oauth-login-reuses-the-registered-client ()
  "A second login uses the cached client and its port, without registering."
  (skip-unless (emagent-mcp-test--can-listen-p))
  (emagent-mcp-test-with nil
    (setq emagent-mcp-test--routes (emagent-mcp-test--discovery))
    (puthash (concat "client " emagent-mcp-test--issuer) '(:client-id "cached")
             emagent-oauth--entries)
    (let ((login (emagent-mcp-test--login)))
      (should (equal (emagent-mcp-test--param (plist-get login :url) "client_id") "cached"))
      (should (= (emagent-mcp-test--count "POST" "https://auth.example.com/register") 0))
      (emagent-mcp-test--redirect (emagent-mcp-test--param (plist-get login :url) "redirect_uri")
                                  (format "error=access_denied&state=%s"
                                          (emagent-mcp-test--param (plist-get login :url) "state")))
      (should (equal (plist-get login :result)
                     '(error "The login was refused: access_denied"))))))

(defun emagent-mcp-test--free-port ()
  "Return a port on 127.0.0.1 that is free now."
  (let* ((probe (make-network-process :name "emagent-mcp-test-port" :server t
                                      :host "127.0.0.1" :service t :family 'ipv4))
         (port (process-contact probe :service)))
    (delete-process probe)
    port))

(ert-deftest emagent-oauth-login-keeps-the-callback-port ()
  "A registered client gets the :callback-port; a cached one on another port is not used."
  (skip-unless (emagent-mcp-test--can-listen-p))
  (emagent-mcp-test-with nil
    (setq emagent-mcp-test--routes
          (append `((("POST" . "https://auth.example.com/register") 201 (:client_id "dyn")))
                  (emagent-mcp-test--discovery)))
    (puthash (concat "client " emagent-mcp-test--issuer) '(:client-id "old" :port 1)
             emagent-oauth--entries)
    (let* ((port (emagent-mcp-test--free-port))
           (login (emagent-mcp-test--login :callback-port port))
           (url (plist-get login :url)))
      (should (equal (emagent-mcp-test--param url "redirect_uri")
                     (format "http://127.0.0.1:%d/callback" port)))
      (should (equal (emagent-mcp-test--param url "client_id") "dyn"))
      (should (eql (plist-get (emagent-oauth--entry (concat "client " emagent-mcp-test--issuer))
                              :port)
                   port)))))

(ert-deftest emagent-oauth-login-callback-port-taken ()
  "A taken :callback-port fails the login instead of using another port."
  (skip-unless (emagent-mcp-test--can-listen-p))
  (emagent-mcp-test-with nil
    (setq emagent-mcp-test--routes (emagent-mcp-test--discovery))
    (let* ((busy (make-network-process :name "emagent-mcp-test-busy" :server t
                                       :host "127.0.0.1" :service t :family 'ipv4)))
      (unwind-protect
          (should (equal (plist-get (emagent-mcp-test--login
                                     :callback-port (process-contact busy :service))
                                    :result)
                         '(error "Cannot listen on 127.0.0.1 for the login redirect")))
        (delete-process busy)))))

(ert-deftest emagent-oauth-login-needs-a-client ()
  "Without registration and a configured client id, the login says what to set."
  (skip-unless (emagent-mcp-test--can-listen-p))
  (emagent-mcp-test-with nil
    (setq emagent-mcp-test--routes (emagent-mcp-test--discovery :registration_endpoint nil))
    (should (equal (plist-get (emagent-mcp-test--login) :result)
                   '(error "The server needs a pre-registered client: set :client-id")))
    (let ((login (emagent-mcp-test--login :client-id "mine" :scopes '("a"))))
      (should (equal (emagent-mcp-test--param (plist-get login :url) "client_id") "mine"))
      (should (equal (emagent-mcp-test--param (plist-get login :url) "scope") "a")))))

(ert-deftest emagent-oauth-login-cancel-and-timeout ()
  "Saying no cancels; an unanswered login times out; both close the listener."
  (skip-unless (emagent-mcp-test--can-listen-p))
  (emagent-mcp-test-with nil
    (setq emagent-mcp-test--routes (emagent-mcp-test--discovery))
    (puthash (concat "client " emagent-mcp-test--issuer) '(:client-id "c")
             emagent-oauth--entries)
    (let (result)
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
                ((symbol-function 'y-or-n-p) #'ignore))
        (emagent-oauth-login emagent-mcp-test--url :on-error (lambda (m) (setq result m)))
        (emagent-test-wait (lambda () result) 3))
      (should (equal result "Login cancelled")))
    (let* ((emagent-oauth-login-timeout 0.1)
           (login (emagent-mcp-test--login)))
      (emagent-test-wait (lambda () (plist-get login :result)) 3)
      (should (equal (plist-get login :result) '(error "The login timed out"))))
    (should-not (emagent-mcp-test--listeners))
    (should-error (emagent-oauth-login "http://mcp.example.com/mcp") :type 'user-error)))

;;;; Chats

(defmacro emagent-mcp-test-with-chat (var servers caps &rest body)
  "Bind VAR to a chat on an agent with CAPS and `emagent-mcp-servers' SERVERS."
  (declare (indent 3))
  `(emagent-mcp-test-with ,servers
     (let ((emagent-test--caps ,caps))
       (emagent-test-with-chat ,var ,@body))))

(defconst emagent-mcp-test--caps
  '(:loadSession t :mcpCapabilities (:http t)
                 :sessionCapabilities (:close nil :resume nil))
  "An agent with HTTP MCP that can close and resume.")

(defun emagent-mcp-test--sent-servers (chat method)
  "Return the `mcpServers' of the last request METHOD of CHAT."
  (plist-get (plist-get (seq-find (lambda (m) (equal (plist-get m :method) method))
                                  (reverse (emagent-test-wire-messages (emagent-test-chat-wire chat))))
                        :params)
             :mcpServers))

(defmacro emagent-mcp-test-with-options (options &rest body)
  "Run BODY with the session OPTIONS in each new chat."
  (declare (indent 1))
  `(cl-letf* ((make (symbol-function 'emagent--make-view))
              ((symbol-function 'emagent--make-view)
               (lambda (&rest args)
                 (let ((view (apply make args)))
                   (with-current-buffer (emagent--view-buffer view)
                     (setq-local emagent--session-options ,options))
                   view))))
     ,@body))

(ert-deftest emagent-mcp-chat-new-session-gets-servers ()
  "session/new carries the configured server with its token."
  (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url :auth oauth2))
    (emagent-mcp-test--store-token :access-token "AT1")
    (let ((emagent-test--caps emagent-mcp-test--caps))
      (emagent-test-with-chat chat
        (should (equal (emagent-mcp-test--sent-servers chat "session/new")
                       `[(:type "http" :name "emagent-docs" :url ,emagent-mcp-test--url
                                :headers [(:name "Authorization" :value "Bearer AT1")])]))))))

(ert-deftest emagent-mcp-chat-notes-a-left-out-server ()
  "A server left out shows its note in the chat; the session still starts."
  (emagent-mcp-test-with-chat chat `((docs :url ,emagent-mcp-test--url :auth oauth2))
                              emagent-mcp-test--caps
    (should (equal (emagent-mcp-test--sent-servers chat "session/new") []))
    (should (emagent-test-chat-session chat))
    (should (string-search "emagent-docs left out: not logged in" (emagent-test--body chat)))))

(ert-deftest emagent-mcp-chat-keeps-caller-servers ()
  "Servers in the session options come first, then the configured ones."
  (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url))
    (let ((emagent-test--caps emagent-mcp-test--caps)
          (mine '(:type "http" :name "mine" :url "https://mine.example/mcp" :headers [])))
      (emagent-mcp-test-with-options (list :mcp-servers (vector mine))
        (emagent-test-with-chat chat
          (should (equal (mapcar (lambda (s) (plist-get s :name))
                                 (emagent-mcp-test--sent-servers chat "session/new"))
                         '("mine" "emagent-docs"))))))))

(ert-deftest emagent-mcp-chat-reconnects-between-turns ()
  "A changed token closes and resumes the idle session, then sends the prompt."
  (emagent-mcp-test-with-chat chat `((docs :url ,emagent-mcp-test--url :auth oauth2))
                              emagent-mcp-test--caps
    (emagent-mcp-test--store-token :access-token "AT2")
    (let ((request (emagent-test--prompt chat "hello")))
      (should (equal (plist-get request :method) "session/close"))
      (should (emagent--plist (emagent-test-chat-session chat) :emagent-configuring))
      (emagent-test--reply chat nil)
      (should (equal (plist-get (emagent-test-wire-last (emagent-test-chat-wire chat)) :method)
                     "session/resume"))
      (should (equal (emagent-mcp-test--header
                      (emagent-mcp-test--sent-servers chat "session/resume")
                      "Authorization")
                     "Bearer AT2"))
      (emagent-test--reply chat nil)
      (let ((prompt (emagent-test-wire-last (emagent-test-chat-wire chat))))
        (should (equal (plist-get prompt :method) "session/prompt"))
        (should (equal (plist-get (aref (plist-get (plist-get prompt :params) :prompt) 0) :text)
                       "hello")))
      (should (eq (emagent--view-session (emagent-test-chat-view chat))
                  (emagent-test-chat-session chat)))
      (emagent-test--end-turn chat)
      ;; Fresh now: the next prompt goes straight out.
      (should (equal (plist-get (emagent-test--prompt chat "again") :method) "session/prompt")))))

(defun emagent-mcp-test--resume (chat result)
  "Change the token of CHAT and answer the resulting resume with RESULT."
  (emagent-mcp-test--store-token :access-token "AT2")
  (should (equal (plist-get (emagent-test--prompt chat "hello") :method) "session/close"))
  (emagent-test--reply chat nil)
  (should (equal (plist-get (emagent-test-wire-last (emagent-test-chat-wire chat)) :method)
                 "session/resume"))
  (emagent-test--reply chat result))

(ert-deftest emagent-mcp-chat-restores-model-before-dependent-options ()
  "Restore a model first and use the new options before sending."
  (emagent-mcp-test-with-chat chat `((docs :url ,emagent-mcp-test--url :auth oauth2))
      emagent-mcp-test--caps
    (let* ((session (emagent-test-chat-session chat))
           (wire (emagent-test-chat-wire chat))
           (model '(:id "engine" :category "model" :type "select" :currentValue "chosen"
                    :options [(:value "chosen") (:value "default")]))
           (flag '(:id "flag" :type "boolean" :currentValue :false))
           (saved (vector flag model)))
      (setf (emagent-acp-session-config-options session) saved)
      (emagent-mcp-test--resume
       chat (list :configOptions (vector (plist-put (copy-sequence model) :currentValue "default"))))
      (should (equal (emagent-acp-json-get (emagent-test-wire-last wire) :params :configId) "engine"))
      (should (equal (emagent-acp-json-get (emagent-test-wire-last wire) :params :value) "chosen"))
      (emagent-test--reply chat (list :configOptions
                                      (vector model (plist-put (copy-sequence flag) :currentValue t))))
      (should (equal (emagent-acp-json-get (emagent-test-wire-last wire) :params :configId) "flag"))
      (should (eq (emagent-acp-json-get (emagent-test-wire-last wire) :params :value) :false))
      (should-error (emagent--check-sendable session) :type 'user-error)
      (emagent-test--reply chat (list :configOptions saved))
      (should (equal (plist-get (emagent-test-wire-last wire) :method) "session/prompt"))
      (should-not (emagent--plist session :emagent-configuring)))))

(ert-deftest emagent-mcp-chat-skips-unchanged-options ()
  "A large unchanged configuration needs no recursion or extra round trip."
  (emagent-mcp-test-with-chat chat `((docs :url ,emagent-mcp-test--url :auth oauth2))
      emagent-mcp-test--caps
    (let ((options (make-vector 900 nil))
          (max-lisp-eval-depth 500))
      (dotimes (i (length options))
        (aset options i (list :id (number-to-string i) :type "boolean" :currentValue :false)))
      (setf (emagent-acp-session-config-options (emagent-test-chat-session chat)) options)
      (emagent-mcp-test--resume chat (list :configOptions options))
      (should-not (emagent--plist (emagent-test-chat-session chat) :emagent-configuring))
      (should (equal (plist-get (emagent-test-wire-last (emagent-test-chat-wire chat)) :method)
                     "session/prompt")))))

(ert-deftest emagent-mcp-chat-reconnect-needs-fresh-settings ()
  "An empty resume reply cannot confirm previously advertised settings."
  (dolist (legacy '(nil t))
    (emagent-mcp-test-with-chat chat `((docs :url ,emagent-mcp-test--url :auth oauth2))
        emagent-mcp-test--caps
      (let ((session (emagent-test-chat-session chat)))
        (if legacy
            (setf (emagent-acp-session-modes session) '(:currentModeId "plan"))
          (setf (emagent-acp-session-config-options session)
                [(:id "flag" :type "boolean" :currentValue :false)]))
        (emagent-mcp-test--resume chat nil)
        (should (equal (plist-get (emagent-test-wire-last (emagent-test-chat-wire chat)) :method)
                       "session/resume"))
        (should (equal (emagent--input (emagent-test-chat-view chat)) "hello"))
        (should-not (emagent--plist session :emagent-configuring))))))

(ert-deftest emagent-mcp-chat-reconnect-waits-for-user-settings ()
  "Take the snapshot only after all interactive changes have succeeded."
  (emagent-mcp-test-with-chat chat `((docs :url ,emagent-mcp-test--url :auth oauth2))
      emagent-mcp-test--caps
    (let* ((session (emagent-test-chat-session chat))
           (wire (emagent-test-chat-wire chat))
           (rpc (emagent-acp-connection-rpc (emagent-test-chat-connection chat)))
           (a '(:id "a" :name "A" :type "boolean" :currentValue :false))
           (b '(:id "b" :name "B" :type "boolean" :currentValue :false))
           (new-a (plist-put (copy-sequence a) :currentValue t))
           (new-b (plist-put (copy-sequence b) :currentValue t))
           (result (list :configOptions (vector new-a new-b))))
      (setf (emagent-acp-session-config-options session) (vector a b))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "A: off")))
        (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
          (emagent-config)))
      (let ((first (plist-get (emagent-test-wire-last wire) :id)))
        (emagent--set-option session b)
        (emagent-mcp-test--store-token :access-token "AT2")
        (should (equal (plist-get (emagent-test--prompt chat "hello") :method)
                       "session/set_config_option"))
        (should-error (emagent--set-option session b) :type 'user-error)
        (emagent-test-feed rpc (list :jsonrpc "2.0" :id first
                                     :result (list :configOptions (vector new-a b))))
        (should (equal (plist-get (emagent-test-wire-last wire) :method) "session/set_config_option")))
      (emagent-test--reply chat result)
      (should (equal (plist-get (emagent-test-wire-last wire) :method) "session/close"))
      (emagent-test--reply chat nil)
      (emagent-test--reply chat result)
      (should (equal (plist-get (emagent-test-wire-last wire) :method) "session/prompt")))))

(ert-deftest emagent-mcp-chat-reconnect-waits-for-mode ()
  "A pending mode selection is part of the snapshot, or aborts the send."
  (dolist (reject '(nil t))
    (emagent-mcp-test-with-chat chat `((docs :url ,emagent-mcp-test--url :auth oauth2))
        emagent-mcp-test--caps
      (let* ((session (emagent-test-chat-session chat))
             (wire (emagent-test-chat-wire chat))
             (modes '(:currentModeId "old" :availableModes [(:id "new" :name "New")
                                                             (:id "old" :name "Old")])))
        (setf (emagent-acp-session-modes session) modes)
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "New")))
          (emagent--set-mode session))
        (emagent-mcp-test--store-token :access-token "AT2")
        (should (equal (plist-get (emagent-test--prompt chat "hello") :method) "session/set_mode"))
        (if reject
            (progn
              (emagent-test-feed
               (emagent-acp-connection-rpc (emagent-test-chat-connection chat))
               (list :jsonrpc "2.0" :id (plist-get (emagent-test-wire-last wire) :id)
                     :error '(:code -32602 :message "rejected")))
              (should (equal (emagent--input (emagent-test-chat-view chat)) "hello"))
              (should (equal (plist-get (emagent-test-wire-last wire) :method) "session/set_mode")))
          (emagent-test--reply chat nil)
          (should (equal (plist-get (emagent-test-wire-last wire) :method) "session/close"))
          (emagent-test--reply chat nil)
          (emagent-test--reply chat (list :modes (plist-put (copy-sequence modes) :currentModeId "new")))
          (should (equal (plist-get (emagent-test-wire-last wire) :method) "session/prompt")))
        (should-not (emagent--plist session :emagent-configuring))))))

(ert-deftest emagent-mcp-chat-restores-legacy-mode ()
  "Restore an advertised legacy mode before the prompt."
  (emagent-mcp-test-with-chat chat `((docs :url ,emagent-mcp-test--url :auth oauth2))
      emagent-mcp-test--caps
    (let ((wire (emagent-test-chat-wire chat)))
      (setf (emagent-acp-session-modes (emagent-test-chat-session chat))
            '(:currentModeId "plan"))
      (emagent-mcp-test--resume chat '(:modes (:currentModeId "other"
                                              :availableModes [(:id "plan") (:id "other")])))
      (should (equal (plist-get (emagent-test-wire-last wire) :method) "session/set_mode"))
      (should (equal (emagent-acp-json-get (emagent-test-wire-last wire) :params :modeId) "plan"))
      (emagent-test--reply chat nil)
      (should (equal (plist-get (emagent-test-wire-last wire) :method) "session/prompt")))))

(ert-deftest emagent-mcp-chat-config-loss-keeps-input ()
  "Missing or silently rejected options must leave the prompt unsent."
  (dolist (failure '(missing rejected reset))
    (emagent-mcp-test-with-chat chat `((docs :url ,emagent-mcp-test--url :auth oauth2))
        emagent-mcp-test--caps
      (let ((session (emagent-test-chat-session chat))
            (wire (emagent-test-chat-wire chat))
            (reset '(:configOptions [(:id "flag" :type "boolean" :currentValue :false)])))
        (setf (emagent-acp-session-config-options session)
              [(:id "flag" :type "boolean" :currentValue t)])
        (emagent-mcp-test--resume chat (if (eq failure 'missing) '(:configOptions []) reset))
        (if (eq failure 'missing)
            (should (equal (plist-get (emagent-test-wire-last wire) :method) "session/resume"))
          (should (equal (plist-get (emagent-test-wire-last wire) :method) "session/set_config_option"))
          (if (eq failure 'rejected)
              (emagent-test-feed
               (emagent-acp-connection-rpc (emagent-test-chat-connection chat))
               (list :jsonrpc "2.0" :id (plist-get (emagent-test-wire-last wire) :id)
                     :error '(:code -32602 :message "rejected")))
            (emagent-test--reply chat reset)))
        (emagent-test--render chat)
        (should (string-search "could not restore settings" (emagent-test--body chat)))
        (should (equal (emagent--input (emagent-test-chat-view chat)) "hello"))
        (should-not (emagent--plist session :emagent-configuring))
        (should-not (seq-find (lambda (m) (equal (plist-get m :method) "session/prompt"))
                              (emagent-test-wire-messages wire)))))))

(ert-deftest emagent-mcp-chat-failed-refresh-sends-without-reconnect ()
  "An expiring token whose refresh fails sends the prompt without close and resume."
  (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url :auth oauth2))
    (emagent-mcp-test--store-token :access-token "AT1" :refresh-token "R1"
                                   :expires-at (+ (float-time) 3600))
    (let ((emagent-test--caps emagent-mcp-test--caps))
      (emagent-test-with-chat chat
        ;; The token now expires soon, and its refresh fails.
        (emagent-mcp-test--store-token :access-token "AT1" :refresh-token "R1"
                                       :expires-at (+ (float-time) 30))
        (setq emagent-mcp-test--routes
              '((("POST" . "https://auth.example.com/token") 503 nil)))
        (should (equal (plist-get (emagent-test--prompt chat "hello") :method) "session/prompt"))
        (should (= (emagent-mcp-test--count "POST" "https://auth.example.com/token") 1))
        (should-not (seq-find (lambda (m) (equal (plist-get m :method) "session/close"))
                              (emagent-test-wire-messages (emagent-test-chat-wire chat))))
        (should-not (emagent--plist (emagent-test-chat-session chat) :emagent-configuring))))))

(ert-deftest emagent-mcp-chat-reconnect-failure-restores-the-prompt ()
  "A failed resume leaves the prompt unsent, back in the input, with a note."
  (emagent-mcp-test-with-chat chat `((docs :url ,emagent-mcp-test--url :auth oauth2))
                              emagent-mcp-test--caps
    (emagent-mcp-test--store-token :access-token "AT2")
    (emagent-test--prompt chat "hello")
    (emagent-test--reply chat nil)
    (let ((rpc (emagent-acp-connection-rpc (emagent-test-chat-connection chat))))
      (emagent-test-feed rpc (list :jsonrpc "2.0"
                                   :id (plist-get (emagent-test-wire-last
                                                   (emagent-test-chat-wire chat))
                                                  :id)
                                   :error (list :code -32603 :message "gone"))))
    (emagent-test--render chat)
    (should (string-search "MCP reconnect failed, prompt not sent" (emagent-test--body chat)))
    (should (equal (emagent--input (emagent-test-chat-view chat)) "hello"))
    (should-not (seq-find (lambda (m) (equal (plist-get m :method) "session/prompt"))
                          (emagent-test-wire-messages (emagent-test-chat-wire chat))))))

(ert-deftest emagent-mcp-chat-delayed-send-error-restores-the-prompt ()
  "An error in the send after a reconnect gives the prompt back with a note."
  (emagent-mcp-test-with-chat chat `((docs :url ,emagent-mcp-test--url :auth oauth2))
    emagent-mcp-test--caps
    (emagent-mcp-test--store-token :access-token "AT2")
    (emagent-test--prompt chat "hello")
    (emagent-test--reply chat nil)
    (cl-letf (((symbol-function 'emagent--send-prompt)
               (lambda (&rest _) (signal 'file-error '("Opening input file" "gone")))))
      (emagent-test--reply chat nil))
    (emagent-test--render chat)
    (should (string-search "Prompt not sent: Opening input file" (emagent-test--body chat)))
    (should (equal (emagent--input (emagent-test-chat-view chat)) "hello"))
    (should-not (emagent--plist (emagent-test-chat-session chat) :emagent-configuring))))

(ert-deftest emagent-mcp-chat-without-resume-notes-once ()
  "An agent that cannot close and resume gets the prompt and one note."
  (emagent-mcp-test-with-chat chat `((docs :url ,emagent-mcp-test--url :auth oauth2))
                              '(:mcpCapabilities (:http t))
    (emagent-mcp-test--store-token :access-token "AT2")
    (should (equal (plist-get (emagent-test--prompt chat "one") :method) "session/prompt"))
    (emagent-test--end-turn chat)
    (should (equal (plist-get (emagent-test--prompt chat "two") :method) "session/prompt"))
    (emagent-test--end-turn chat)
    (let ((body (emagent-test--body chat)))
      (should (= (length (split-string body "MCP credentials changed")) 2)))))

(ert-deftest emagent-mcp-chat-reconnect-keeps-the-system-prompt ()
  "The resume of a reconnect sends the system prompt the session started with."
  (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url :auth oauth2))
    (emagent-mcp-test--store-token :access-token "AT1")
    (let ((emagent-test--caps '(:loadSession t :mcpCapabilities (:http t)
                                             :sessionCapabilities
                                             (:close nil :resume nil :systemPrompt (:mode nil))))
          (prompt '(:mode "append" :content [(:type "text" :text "Be brief.")])))
      (emagent-mcp-test-with-options (list :system-prompt prompt)
        (emagent-test-with-chat chat
          (emagent-mcp-test--store-token :access-token "AT2")
          (emagent-test--prompt chat "hello")
          (emagent-test--reply chat nil)
          (let ((resume (emagent-test-wire-last (emagent-test-chat-wire chat))))
            (should (equal (plist-get resume :method) "session/resume"))
            (should (equal (plist-get (plist-get resume :params) :systemPrompt) prompt))))))))

(ert-deftest emagent-mcp-chat-reconnect-without-its-view-unblocks ()
  "A reconnect whose chat died before the resolution leaves the session usable."
  (emagent-mcp-test-with-chat chat `((docs :url ,emagent-mcp-test--url :auth oauth2))
			      emagent-mcp-test--caps
    (emagent-mcp-test--store-token :access-token "AT2")
    (let ((session (emagent-test-chat-session chat)) later)
      (cl-letf (((symbol-function 'emagent-mcp--later) (lambda (f) (setq later f))))
        (emagent-test--prompt chat "hello"))
      (should (emagent--plist session :emagent-configuring))
      (cl-letf (((symbol-function 'yes-or-no-p) #'always))
        (kill-buffer (emagent--view-buffer (emagent-test-chat-view chat))))
      (funcall later)
      (should-not (emagent--plist session :emagent-configuring)))))

(ert-deftest emagent-mcp-chat-session-error-is-noted ()
  "A session/new that signals after the resolution notes the failure."
  (emagent-mcp-test-with `((docs :url ,emagent-mcp-test--url))
    (let ((emagent-test--caps emagent-mcp-test--caps))
      ;; The agent has no systemPrompt: session/new signals.
      (emagent-mcp-test-with-options (list :system-prompt '(:mode "append" :content []))
        (emagent-test-with-chat chat
          (should-not (emagent-test-chat-session chat))
          (should (string-search "Session failed:" (emagent-test--body chat))))))))

(ert-deftest emagent-mcp-chat-reopen-error-is-noted ()
  "A load or resume that signals after the resolution notes the failure."
  (emagent-mcp-test-with-chat chat `((docs :url ,emagent-mcp-test--url))
			      '(:mcpCapabilities (:http t))
    (let ((before (buffer-list)))
      (emagent--open-saved-session (emagent-test-chat-view chat)
                                   '(:sessionId "old") temporary-file-directory nil)
      (let ((new (seq-find (lambda (b) (and (not (memq b before))
                                            (buffer-local-value 'emagent--buffer-view b)))
                           (buffer-list))))
        (unwind-protect
            (let ((view (buffer-local-value 'emagent--buffer-view new)))
              (emagent--render view t)
              (should (string-search "session/resume" (with-current-buffer new (buffer-string)))))
          (cl-letf (((symbol-function 'yes-or-no-p) #'always))
            (kill-buffer new)))))))

(ert-deftest emagent-mcp-chat-load-gets-servers ()
  "Opening a saved session loads it with the configured servers."
  (emagent-mcp-test-with-chat chat `((docs :url ,emagent-mcp-test--url))
                              emagent-mcp-test--caps
    (emagent--open-saved-session (emagent-test-chat-view chat)
                                 '(:sessionId "old") temporary-file-directory nil)
    (unwind-protect
        (let ((request (emagent-test-wire-last (emagent-test-chat-wire chat))))
          (should (equal (plist-get request :method) "session/load"))
          (should (equal (plist-get (aref (emagent-mcp-test--sent-servers chat "session/load") 0)
                                    :name)
                         "emagent-docs")))
      (dolist (buffer (buffer-list))
        (when (and (not (eq buffer (emagent--view-buffer (emagent-test-chat-view chat))))
                   (buffer-local-value 'emagent--buffer-view buffer))
          (cl-letf (((symbol-function 'yes-or-no-p) #'always))
            (kill-buffer buffer)))))))

(provide 'emagent-mcp-test)

;;; emagent-mcp-test.el ends here
