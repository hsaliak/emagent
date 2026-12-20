;;; emagent-acp-traffic-test.el --- Tests for the traffic log -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The traffic log: line splitting across reads, direction envelopes,
;; redaction of secrets, the size cap, and reading logs and raw probes.

;;; Code:

(require 'ert)
(require 'emagent-test-helpers)
(require 'emagent-acp)
(require 'emagent-acp-traffic)

(defmacro emagent-traffic-test-with-file (var &rest body)
  "Bind VAR to a temporary log file name around BODY."
  (declare (indent 1))
  `(let ((,var (make-temp-file "emagent-traffic-" nil ".jsonl")))
     (unwind-protect (progn ,@body) (delete-file ,var))))

(ert-deftest emagent-acp-traffic-records-both-directions ()
  "Outgoing lines and incoming chunks become envelopes in order."
  (emagent-traffic-test-with-file file
    (let* ((recorder (emagent-acp-traffic-open file))
           (log (emagent-acp-traffic-function recorder)))
      (funcall log nil 'out "{\"jsonrpc\":\"2.0\",\"id\":0,\"method\":\"initialize\"}")
      (funcall log nil 'in "{\"jsonrpc\":\"2.0\",\"id\":0,")
      (funcall log nil 'in "\"result\":{}}\n{\"jsonrpc\":\"2.0\",\"method\":\"x\"}\n{\"jso")
      (funcall log nil 'fault "ignored")
      (emagent-acp-traffic-close recorder)
      (let ((messages (emagent-acp-traffic-read file)))
        (should (equal (mapcar #'car messages) '(out in in in)))
        (should (equal (plist-get (cdr (nth 0 messages)) :method) "initialize"))
        (should (equal (plist-get (cdr (nth 1 messages)) :result) nil))
        (should (equal (plist-get (cdr (nth 2 messages)) :method) "x"))
        ;; The incomplete last line is not JSON: it is marked, not lost.
        (should (equal (cdr (nth 3 messages)) '(:unparsed 5)))))))

(ert-deftest emagent-acp-traffic-filter-only-queues ()
  "The log function writes nothing until the flush."
  (emagent-traffic-test-with-file file
    (let* ((recorder (emagent-acp-traffic-open file))
           (log (emagent-acp-traffic-function recorder)))
      (funcall log nil 'in "{\"a\":1}\n")
      (should (= 0 (file-attribute-size (file-attributes file))))
      (should (emagent-acp-traffic-timer recorder))
      (emagent-acp-traffic-flush recorder)
      (should-not (emagent-acp-traffic-timer recorder))
      (should (= 1 (length (emagent-acp-traffic-read file)))))))

(ert-deftest emagent-acp-traffic-redacts-inside-a-secret-object ()
  "A secret key whose value is an object is redacted inside, not whole."
  (should (equal (emagent-acp-traffic-redact '(:token (:apiKey "s" :kind "bearer")))
                 (list :token (list :apiKey emagent-acp-traffic-redacted :kind "bearer")))))

(ert-deftest emagent-acp-traffic-redacts-secrets ()
  "Auth methods keep only id, name and type; env and header values go."
  (let* ((emagent-acp-traffic--paths '(("/tmp/u1/T" . "$TMPDIR") ("/home/me" . "~")))
         (message '(:result (:authMethods [(:id "key" :name "API key" :type "env_var"
                                           :description "Set /home/me/.key"
                                           :vars [(:name "SECRET")])]
                             :path "/home/me/project")
                    :params (:env [(:name "TOKEN" :value "s3cret")]
                             :mcpServers [(:headers [(:name "Authorization" :value "Bearer x")]
                                           :env (:A "b"))])))
         (redacted (emagent-acp-traffic-redact message)))
    (should (equal (emagent-acp-json-get redacted :result :authMethods)
                   [(:id "key" :name "API key" :type "env_var")]))
    (should (equal (emagent-acp-json-get redacted :result :path) "~/project"))
    (should (equal (emagent-acp-traffic-redact "cd /tmp/u1/T/x") "cd $TMPDIR/x"))
    (should (equal (emagent-acp-json-get redacted :params :env)
                   [(:name "TOKEN" :value "<redacted>")]))
    (let ((server (aref (emagent-acp-json-get redacted :params :mcpServers) 0)))
      (should (equal (plist-get server :headers) [(:name "Authorization" :value "<redacted>")]))
      (should (equal (plist-get server :env) '(:A "<redacted>"))))
    (should-not (string-search "s3cret" (emagent-acp-json-serialize redacted)))
    ;; The input is not changed.
    (should (equal (emagent-acp-json-get message :params :env) [(:name "TOKEN" :value "s3cret")]))))

(ert-deftest emagent-acp-traffic-redacts-secret-keys-anywhere ()
  "Account data in a non-ACP notification loses its secret values."
  (let ((redacted (emagent-acp-traffic-redact
                   '(:method "x/account" :params (:account (:email "me@example.org" :plan "pro")
                                                  :accounts [(:email "you@example.org"
                                                              :organization "Org Inc")]
                                                  :token "abc"
                                                  :user (:organization "Org" :plan "p"))))))
    (should (equal redacted '(:method "x/account"
                              :params (:account "<redacted>"
                                       :accounts "<redacted>"
                                       :token "<redacted>"
                                       :user (:organization "<redacted>" :plan "<redacted>")))))))

(ert-deftest emagent-acp-traffic-local-paths ()
  "The home and temporary directories, and their true names, are replaced."
  (let* ((emagent-acp-traffic--paths (emagent-acp-traffic--local-paths))
         (tmp (file-truename temporary-file-directory)))
    (should (equal (emagent-acp-traffic-redact (expand-file-name "a" tmp)) "$TMPDIR/a"))
    (should (equal (emagent-acp-traffic-redact (expand-file-name "~/a")) "~/a"))))

(ert-deftest emagent-acp-traffic-malformed-lines ()
  "Skip invalid and truncated JSON without losing the next message."
  (emagent-traffic-test-with-file file
    (write-region "invalid\n{\n{\"id\":1}\n" nil file nil 'silent)
    (emagent-acp-traffic-redact-file file)
    (should (equal (emagent-acp-traffic-read file t) '((:id 1))))))

(ert-deftest emagent-acp-traffic-redact-file-again ()
  "A recorded log can be redacted again in place."
  (emagent-traffic-test-with-file file
    (write-region "{\"t\":0,\"dir\":\"in\",\"msg\":{\"params\":{\"email\":\"me@example.org\"}}}\n"
                  nil file nil 'silent)
    (emagent-acp-traffic-redact-file file)
    (should (equal (cdr (car (emagent-acp-traffic-read file))) '(:params (:email "<redacted>"))))
    ;; A raw probe line, without the envelope, is redacted too.
    (write-region "{\"params\":{\"email\":\"me@example.org\"}}\n" nil file nil 'silent)
    (emagent-acp-traffic-redact-file file)
    (should (equal (cdr (car (emagent-acp-traffic-read file))) '(:params (:email "<redacted>"))))))

(ert-deftest emagent-acp-traffic-size-cap ()
  "Writing stops at the cap, with a truncated marker."
  (emagent-traffic-test-with-file file
    (let* ((emagent-acp-traffic-max-bytes 200)
           (recorder (emagent-acp-traffic-open file))
           (log (emagent-acp-traffic-function recorder)))
      (dotimes (i 20)
        (funcall log nil 'out (format "{\"jsonrpc\":\"2.0\",\"id\":%d,\"method\":\"m\"}" i)))
      (emagent-acp-traffic-close recorder)
      (funcall log nil 'out "{\"later\":1}")
      (should-not (emagent-acp-traffic-pending recorder))
      (should-not (emagent-acp-traffic-timer recorder))
      (should (< (file-attribute-size (file-attributes file)) 260))
      (let ((entries (emagent-acp-traffic-read file t)))
        (should (numberp (plist-get (car entries) :t)))
        (should (equal (car (last entries)) '(:truncated t)))))))

(ert-deftest emagent-acp-traffic-exclusive-file-must-remain-in-place ()
  "An exclusive capture stops if its file is moved."
  (let* ((directory (make-temp-file "emagent-traffic-" t))
         (file (expand-file-name "capture.jsonl" directory))
         (moved (expand-file-name "moved.jsonl" directory))
         (recorder (emagent-acp-traffic-open file t))
         (log (emagent-acp-traffic-function recorder)))
    (unwind-protect
        (progn
          (funcall log nil 'out "{\"method\":\"first\"}")
          (emagent-acp-traffic-flush recorder)
          (rename-file file moved)
          (should-error (emagent-acp-traffic-close recorder) :type 'file-error)
          (should-not (file-exists-p file))
          (should (= (length (emagent-acp-traffic-read moved)) 1))
          (funcall log nil 'out "{\"method\":\"later\"}")
          (should-not (emagent-acp-traffic-pending recorder))
          (should-not (emagent-acp-traffic-timer recorder)))
      (ignore-error file-error (emagent-acp-traffic-close recorder))
      (delete-directory directory t))))

(ert-deftest emagent-acp-traffic-through-connection ()
  "A connection with the recorder logs the initialize exchange."
  (emagent-traffic-test-with-file file
    (let* ((recorder (emagent-acp-traffic-open file))
           (pair (emagent-test-rpc :log-function (emagent-acp-traffic-function recorder)))
           (rpc (car pair)))
      (emagent-acp-connect :rpc rpc)
      ;; The fake transport does not log incoming text; feed the log directly.
      (funcall (emagent-acp-rpc-log-function rpc) rpc 'in
               "{\"jsonrpc\":\"2.0\",\"id\":0,\"result\":{\"protocolVersion\":1,\"authMethods\":[{\"id\":\"a\",\"name\":\"A\",\"description\":\"d\"}]}}\n")
      (emagent-acp-traffic-close recorder)
      (let ((messages (emagent-acp-traffic-read file)))
        (should (equal (emagent-acp-json-get (cdr (car messages)) :method) "initialize"))
        (should (equal (emagent-acp-json-get (cdr (cadr messages)) :result :authMethods)
                       [(:id "a" :name "A")]))))))

(ert-deftest emagent-acp-traffic-reads-raw-probes ()
  "A raw probe without envelopes reads with a nil direction."
  (let ((messages (emagent-acp-traffic-read
                   (expand-file-name "../docs/probes/claude-prompt-turn.jsonl" emagent-test-dir))))
    (should (equal (car (car messages)) nil))
    (should (equal (plist-get (cdr (car messages)) :method) "initialize"))))

(provide 'emagent-acp-traffic-test)

;;; emagent-acp-traffic-test.el ends here
