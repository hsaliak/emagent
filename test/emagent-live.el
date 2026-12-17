;;; emagent-live.el --- Opt-in conformance tests against real ACP agents -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make live AGENT=claude|codex|agy'.  These tests start
;; a real agent, cost tokens, and need a login.  They never run in the
;; default suite.
;;
;; The agent commands are test data.  The test code is the same for
;; every agent: it uses only the public API, and it chooses what to
;; test from the capabilities that the agent advertises.  A test that
;; the agent cannot take part in is skipped with the reason.
;;
;; With EMAGENT_LIVE_RECORD set to a directory, each test writes its
;; redacted traffic to DIR/AGENT-TEST.jsonl and a result line to
;; DIR/AGENT-results.jsonl.  The offline suite replays the traffic
;; (test/emagent-fixture-test.el); CONFORMANCE.org gets the results.

;;; Code:

(require 'ert)
(require 'emagent-test-helpers)
(require 'emagent-acp)
(require 'emagent-acp-fs)
(require 'emagent-acp-terminal)
(require 'emagent-acp-traffic)

(defconst emagent-live-agents
  '(("claude" "npx" "-y" "@agentclientprotocol/claude-agent-acp")
    ("codex" "npx" "-y" "@agentclientprotocol/codex-acp")
    ("agy" "agy" "acp"))
  "Agent name -> command, for the live tests.")

(defun emagent-live-agent ()
  "Return the name of the live agent."
  (or (getenv "EMAGENT_LIVE_AGENT") "claude"))

(defun emagent-live-command ()
  "Return the command of the live agent."
  (let ((command (cdr (assoc (emagent-live-agent) emagent-live-agents))))
    (unless command (error "Unknown live agent: %s" (emagent-live-agent)))
    (mapcar (lambda (arg) (if (string-prefix-p "~" arg) (expand-file-name arg) arg))
            command)))

;;;; Recording

(defvar emagent-live--recorders nil
  "Open traffic recorders of the running test.")

(defun emagent-live--record-dir ()
  "Return the fixture directory, or nil when recording is off."
  (when-let* ((dir (getenv "EMAGENT_LIVE_RECORD")))
    (unless (string-empty-p dir) (file-name-as-directory (expand-file-name dir)))))

(defun emagent-live--log-function (test)
  "Return a log function that records the traffic of TEST, or nil."
  (when-let* ((dir (emagent-live--record-dir)))
    (let* ((count (length emagent-live--recorders))
           (file (format "%s%s-%s%s.jsonl" dir (emagent-live-agent) test
                         (if (zerop count) "" (format "-%d" (1+ count)))))
           (recorder (emagent-acp-traffic-open file)))
      (push recorder emagent-live--recorders)
      (emagent-acp-traffic-function recorder))))

(defun emagent-live--result (test outcome &rest data)
  "Record the OUTCOME of TEST with DATA, a plist, in the results file."
  (message "LIVE %s %s %s %S" (emagent-live-agent) test outcome data)
  (when-let* ((dir (emagent-live--record-dir)))
    (write-region (concat (emagent-acp-json-serialize
                           (append (list :agent (emagent-live-agent) :test test
                                         :outcome outcome
                                         :date (format-time-string "%Y-%m-%d"))
                                   data))
                          "\n")
                  nil (concat dir (emagent-live-agent) "-results.jsonl") t 'silent)))

(defmacro emagent-live-deftest (name doc &rest body)
  "Define the live test NAME with DOC and BODY.
BODY runs in a fresh temporary directory bound to `dir'.  The
traffic recorders are closed and the agents stopped after it.  A
skip is recorded as a result."
  (declare (indent 2) (doc-string 2))
  (let ((test (string-remove-prefix "emagent-live-" (symbol-name name))))
    `(ert-deftest ,name ()
       ,doc
       (let ((dir (file-name-as-directory (file-truename (make-temp-file "emagent-live-" t))))
             (emagent-live--recorders nil)
             (emagent-live--connections nil)
             (emagent-acp-fs-confirm-function (lambda (&rest _) nil))
             (emagent-acp-terminal-confirm-function (lambda (&rest _) nil)))
         (unwind-protect
             (condition-case err
                 (progn ,@body)
               (ert-test-skipped
                (emagent-live--result ,test "skipped" :reason (format "%s" (cadr err)))
                (signal (car err) (cdr err))))
           (dolist (connection emagent-live--connections)
             (emagent-acp-disconnect connection))
           (emagent-test-wait (lambda () (seq-every-p (lambda (c) (not (emagent-acp-connection-live-p c)))
                                                      emagent-live--connections))
                              10)
           (mapc #'emagent-acp-traffic-close emagent-live--recorders)
           (delete-directory dir t))))))

;;;; Helpers

(defvar emagent-live--connections nil
  "Connections of the running test.")

(defun emagent-live--option (params kinds)
  "Return the optionId of the first option of PARAMS with a kind in KINDS."
  (seq-some (lambda (kind)
              (seq-some (lambda (o) (and (equal (plist-get o :kind) kind) (plist-get o :optionId)))
                        (plist-get params :options)))
            kinds))

(defun emagent-live-allow (_session params respond)
  "Permission handler: answer PARAMS with an allow option through RESPOND."
  (funcall respond (emagent-live--option params '("allow_once" "allow_always"))))

(defun emagent-live--connect (test &optional permission directory)
  "Connect to the live agent for TEST with the PERMISSION handler.
The connection serves fs and terminal requests.  DIRECTORY is the
process directory.  Return the ready connection."
  (let* ((ready nil) (failure nil)
         (connection (emagent-acp-connect
                      :command (emagent-live-command)
                      :directory directory
                      :permission-handler (or permission #'emagent-live-allow)
                      :request-handlers (append (emagent-acp-fs-handlers)
                                                (emagent-acp-terminal-handlers))
                      :log-function (emagent-live--log-function test)
                      :on-ready (lambda (_c) (setq ready t))
                      :on-error (lambda (_c e) (setq failure e)))))
    (push connection emagent-live--connections)
    (should (emagent-test-wait (lambda () (or ready failure)) 120))
    (should-not failure)
    connection))

(defun emagent-live--session (connection directory)
  "Return a new session on CONNECTION in DIRECTORY."
  (let (session failure)
    (emagent-acp-session-new connection directory
                             :on-success (lambda (s) (setq session s))
                             :on-error (lambda (e) (setq failure e)))
    (should (emagent-test-wait (lambda () (or session failure)) 120))
    (should-not failure)
    session))

(defun emagent-live--prompt (session text &optional timeout)
  "Send TEXT to SESSION and return the stop reason.
Wait at most TIMEOUT seconds (default 240)."
  (let (stop failure)
    (emagent-acp-prompt session (list (emagent-acp-text-block text))
                        :on-done (lambda (_s r) (setq stop r))
                        :on-error (lambda (_s e) (setq failure e)))
    (should (emagent-test-wait (lambda () (or stop failure)) (or timeout 240)))
    (should-not failure)
    stop))

(defun emagent-live--agent-text (session)
  "Return all agent message text of SESSION."
  (mapconcat #'emagent-acp-message-text
             (seq-filter (lambda (e) (and (emagent-acp-message-p e)
                                          (eq (emagent-acp-message-role e) 'agent)))
                         (emagent-acp-session-transcript session))
             ""))

(defun emagent-live--tools (session)
  "Return the tool calls of SESSION as (TITLE STATUS) lists."
  (mapcar (lambda (tool) (list (emagent-acp-tool-call-title tool) (emagent-acp-tool-call-status tool)))
          (seq-filter #'emagent-acp-tool-call-p (emagent-acp-session-transcript session))))

;;;; 1. A turn with a tool

(emagent-live-deftest emagent-live-turn-with-tool
    "A real agent runs a shell command in a turn and ends it normally."
  (let* ((connection (emagent-live--connect "turn-with-tool"))
         (session (emagent-live--session connection dir))
         (stop (emagent-live--prompt
                session "Run the shell command `echo emagent-live`, then reply with one short sentence.")))
    (should (equal stop "end_turn"))
    (should (emagent-live--tools session))
    (should (string-match-p "[[:alpha:]]" (emagent-live--agent-text session)))
    (emagent-live--result "turn-with-tool" "pass"
                          :tools (vconcat (mapcar #'vconcat (emagent-live--tools session)))
                          :faults (emagent-acp-connection-violations connection))))

;;;; 2. Permission: reject, then allow

(emagent-live-deftest emagent-live-permission-reject-and-allow
    "A rejected write does not happen; an allowed write does.
Skipped when the agent never asks for permission."
  (let* ((answers nil)
         (policy 'reject)
         (connection (emagent-live--connect
                      "permission"
                      (lambda (_s params respond)
                        (let ((option (emagent-live--option
                                       params (if (eq policy 'reject)
                                                  '("reject_once" "reject_always")
                                                '("allow_once" "allow_always")))))
                          (push (list policy (mapcar (lambda (o) (plist-get o :kind))
                                                     (plist-get params :options)))
                                answers)
                          (funcall respond option)))))
         (session (emagent-live--session connection dir))
         (rejected (expand-file-name "rejected.txt" dir))
         (allowed (expand-file-name "allowed.txt" dir)))
    (emagent-live--prompt session (format "Create the file %s with the content x. If you are not allowed, reply with the word denied and do nothing else." rejected))
    (let ((asked-on-reject (seq-filter (lambda (a) (eq (car a) 'reject)) answers)))
      (unless asked-on-reject
        (ert-skip (format "The agent did not ask for permission (the file was %s)"
                          (if (file-exists-p rejected) "written" "not written"))))
      (should-not (file-exists-p rejected)))
    (setq policy 'allow)
    (emagent-live--prompt session (format "Create the file %s with the content y." allowed))
    (should (file-exists-p allowed))
    (emagent-live--result "permission" "pass"
                          :requests (length answers)
                          :kinds (vconcat (seq-uniq (apply #'append (mapcar #'cadr answers)))))))

;;;; 3. Cancel during a tool

(emagent-live-deftest emagent-live-cancel-during-tool
    "Cancel while a tool runs; the turn ends with the stop reason cancelled."
  (let* ((connection (emagent-live--connect "cancel"))
         (session (emagent-live--session connection dir))
         (cancelled-at nil)
         (watch (lambda (session change)
                  (when (and (memq (plist-get change :type) '(tool-new tool-update))
                             (not cancelled-at))
                    (setq cancelled-at (float-time))
                    (run-at-time 0.5 nil #'emagent-acp-cancel session)))))
    (emagent-acp-session-subscribe session watch)
    (let* ((start (float-time))
           (stop (emagent-live--prompt
                  session "Run the shell command `sleep 30 && echo late`, wait for it, then reply with the word finished."
                  120)))
      (should cancelled-at)
      (emagent-live--result "cancel" (if (equal stop "cancelled") "pass" "fail")
                            :stop stop
                            :seconds-after-cancel (/ (round (* 10 (- (float-time) cancelled-at))) 10.0)
                            :seconds (/ (round (* 10 (- (float-time) start))) 10.0)
                            :tools (vconcat (mapcar #'vconcat (emagent-live--tools session))))
      ;; ACP: the agent MUST answer the prompt with cancelled.
      (should (equal stop "cancelled"))
      (dolist (tool (emagent-live--tools session))
        (should (member (cadr tool) '("completed" "failed" "cancelled")))))))

;;;; 4. Set a config option

(defun emagent-live--config-choice (session)
  "Return (OPTION NEW-VALUE) to change on SESSION, or nil.
The option is the first select option that is not of the model
category and has another value; else the first boolean option."
  (let ((options (append (emagent-acp-session-config-options session) nil)))
    (or (seq-some (lambda (o)
                    (and (equal (plist-get o :type) "select")
                         (not (equal (plist-get o :category) "model"))
                         (when-let* ((other (seq-find (lambda (v) (not (equal (plist-get v :value)
                                                                              (plist-get o :currentValue))))
                                                      (emagent-acp-config-option-values o))))
                           (list o (plist-get other :value)))))
                  options)
        (seq-some (lambda (o)
                    (and (equal (plist-get o :type) "boolean")
                         (list o (if (eq (plist-get o :currentValue) t) :false t))))
                  options))))

(defun emagent-live--set (session id value)
  "Set the config option ID of SESSION to VALUE and wait."
  (let (done failure)
    (emagent-acp-set-config-option session id value
                                   :on-success (lambda (_s) (setq done t))
                                   :on-error (lambda (e) (setq failure e)))
    (should (emagent-test-wait (lambda () (or done failure)) 60))
    (should-not failure)))

(emagent-live-deftest emagent-live-set-config-option
    "Change one advertised config option and set it back."
  (let* ((connection (emagent-live--connect "config"))
         (session (emagent-live--session connection dir))
         (choice (or (emagent-live--config-choice session)
                     (ert-skip "The agent advertises no config option to change")))
         (option (car choice))
         (id (plist-get option :id))
         (old (plist-get option :currentValue)))
    (emagent-live--set session id (cadr choice))
    (should (equal (plist-get (emagent-acp-session-config-option session id) :currentValue)
                   (cadr choice)))
    (emagent-live--set session id old)
    (should (equal (plist-get (emagent-acp-session-config-option session id) :currentValue) old))
    (emagent-live--result "config" "pass" :option id :type (plist-get option :type))))

;;;; 5. Load or resume

(emagent-live-deftest emagent-live-load-or-resume
    "A session continues on a new agent process, by load or resume."
  (let* ((first (emagent-live--connect "load-or-resume" nil dir))
         (load (emagent-acp-agent-capability first :loadSession))
         (resume (emagent-acp-agent-capability first :sessionCapabilities :resume)))
    (unless (or load resume)
      (ert-skip "The agent advertises neither loadSession nor resume"))
    (let* ((session (emagent-live--session first dir))
           (id (emagent-acp-session-id session)))
      (should (equal (emagent-live--prompt session "Remember the code word walrus. Reply with only: ok")
                     "end_turn"))
      (emagent-acp-disconnect first)
      (emagent-test-wait (lambda () (not (emagent-acp-connection-live-p first))) 10)
      (let* ((second (emagent-live--connect "load-or-resume" nil dir))
             (continued nil) (failure nil))
        (if load
            (emagent-acp-session-load second id dir
                                      :on-success (lambda (s) (setq continued s))
                                      :on-error (lambda (e) (setq failure e)))
          (emagent-acp-session-resume second id dir
                                      :on-success (lambda (s) (setq continued s))
                                      :on-error (lambda (e) (setq failure e))))
        (should (emagent-test-wait (lambda () (or continued failure)) 120))
        (should-not failure)
        (let ((replayed (seq-some (lambda (e) (and (emagent-acp-message-p e)
                                                   (eq (emagent-acp-message-role e) 'user)
                                                   (string-search "walrus" (emagent-acp-message-text e))))
                                  (emagent-acp-session-transcript continued))))
          ;; Load MUST replay the history; resume MUST NOT.
          (if load (should replayed) (should-not replayed))
          (should (equal (emagent-live--prompt continued "What was the code word? Reply with only the word.")
                         "end_turn"))
          (let ((text (emagent-live--agent-text continued)))
            (should (string-match-p "walrus" (downcase text))))
          (emagent-live--result "load-or-resume" "pass"
                                :method (if load "session/load" "session/resume")
                                :replayed (if replayed t :false)))))))

;;;; 6. Two sessions at once

(emagent-live-deftest emagent-live-two-sessions-at-once
    "Two sessions on one connection run turns at the same time."
  (let* ((connection (emagent-live--connect "two-sessions"))
         (a (emagent-live--session connection dir))
         (b (emagent-live--session connection dir))
         (stops nil))
    (dolist (pair (list (cons a "Reply with exactly: alpha")
                        (cons b "Reply with exactly: beta")))
      (emagent-acp-prompt (car pair) (list (emagent-acp-text-block (cdr pair)))
                          :on-done (lambda (s r) (push (cons s r) stops))
                          :on-error (lambda (s e) (push (cons s e) stops))))
    (should (emagent-test-wait (lambda () (= (length stops) 2)) 240))
    (dolist (stop stops) (should (equal (cdr stop) "end_turn")))
    (should (string-match-p "alpha" (emagent-live--agent-text a)))
    (should (string-match-p "beta" (emagent-live--agent-text b)))
    (should-not (string-match-p "beta" (emagent-live--agent-text a)))
    (should-not (string-match-p "alpha" (emagent-live--agent-text b)))
    (emagent-live--result "two-sessions" "pass"
                          :faults (emagent-acp-connection-violations connection))))

(provide 'emagent-live)

;;; emagent-live.el ends here
