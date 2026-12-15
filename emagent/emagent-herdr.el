;;; emagent-herdr.el --- Show emagent sessions in herdr-core terminals -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Optional herdr-core integration.  Turning on `emagent-herdr-mode'
;; makes a chat's session visible in a herdr-core terminal, so another
;; client such as a phone lists it and shows the conversation.
;;
;; It needs herdr-core's `hc' on `exec-path' and an agent entry in
;; `emagent-agents' that names `:resume-command' and optionally
;; `:open-sessions-file'.  Only this mode reads those two keys; the core
;; of emagent ignores them.  The terminal is started with `hc run' and
;; named after the session, so a session that a terminal already shows,
;; such as one started on a phone, is left alone.
;;
;; The terminal belongs to herdr-core.  Closing the last chat that
;; shows an idle session closes the terminal emagent started for it
;; (`emagent-herdr-close-on-detach').  A busy session keeps its
;; terminal, which closes when the session does.
;; `emagent-herdr-labels' labels the terminals it starts, for Herdrel
;; and herdr-app spaces.
;;
;;     (emagent-herdr-mode 1)

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'emagent)
(require 'emagent-acp-client)
(require 'emagent-acp-json)
(require 'emagent-agents)

(defgroup emagent-herdr nil
  "Show emagent sessions in herdr-core terminals."
  :group 'emagent
  :prefix "emagent-herdr-")

(defcustom emagent-herdr-close-on-detach t
  "Whether leaving a session closes the terminal emagent started for it.
When non-nil, the last chat that shows an idle session closes the
herdr-core terminal emagent started for that session, if it is still
alive.  A terminal emagent did not start is never closed.  A busy
session keeps its terminal until the session ends.  Set this to nil to
keep every terminal until its own client closes it."
  :type 'boolean
  :group 'emagent-herdr)

(defun emagent-herdr-directory-name (session)
  "Return the last component of SESSION's working directory.
A value function for `emagent-herdr-labels'."
  (when-let* ((directory (emagent-acp-session-cwd session)))
    (let ((name (file-name-nondirectory (directory-file-name directory))))
      (unless (string-empty-p name) name))))

(defcustom emagent-herdr-labels
  '(("herdrel.group" . emagent-herdr-directory-name)
    ("herdrel.client" . "emagent")
    ("herdr.space" . emagent-herdr-directory-name)
    ("herdr.tab" . "emagent"))
  "Labels put on terminals `emagent-herdr-mode' starts.
Each element is (KEY . VALUE); KEY is a label name and VALUE is a
string or a function called with the session that returns a string
or nil.  An empty value leaves that label out.

The default files each chat under its directory name: \"herdrel.group\"
for Herdrel and herdr-android, and \"herdr.space\" and \"herdr.tab\"
for herdr-app.  Set this to nil to start terminals without labels."
  :type '(repeat (cons (string :tag "Label key")
                       (choice (string :tag "Value")
                               (function :tag "Function of session"))))
  :group 'emagent-herdr)

(defvar emagent-herdr--owned (make-hash-table :test 'equal)
  "Map a session id to the terminal address emagent shows it in.")
(defvar emagent-herdr--watchers (make-hash-table :test 'equal)
  "Map a session id to the subscriber that closes its terminal.
The subscriber runs when the session closes, so a terminal kept for
work in progress is closed when the work ends or the connection goes.")

(defun emagent-herdr--parse (text)
  "Parse herdr-core JSON TEXT as a plist, or return nil when it is not JSON."
  (condition-case nil
      (emagent-acp-json-parse text)
    (error nil)))

(defun emagent-herdr--hc (hc args callback)
  "Run executable HC with ARGS asynchronously.
Call CALLBACK with the exit status and the standard output string
when the process ends.  The status is nil when it could not start."
  (let ((buffer (generate-new-buffer " *emagent-herdr-hc*"))
        (finished nil))
    (let ((finish
           (lambda (status)
             (unless finished
               (setq finished t)
               (let ((output (if (buffer-live-p buffer)
                                 (with-current-buffer buffer (buffer-string))
                               "")))
                 (when (buffer-live-p buffer)
                   (kill-buffer buffer))
                 (funcall callback status output))))))
      (condition-case nil
          (make-process
           :name "emagent-herdr-hc"
           :command (cons hc args)
           :connection-type 'pipe
           :noquery t
           :buffer buffer
           :filter (lambda (_process chunk)
                     (when (buffer-live-p buffer)
                       (with-current-buffer buffer (insert chunk))))
           :sentinel (lambda (process _event)
                       (when (memq (process-status process) '(exit signal failed))
                         (funcall finish (process-exit-status process)))))
        (error (funcall finish nil))))))

(defun emagent-herdr--safe-id-p (id)
  "Return non-nil when session ID is safe to pass to a terminal command."
  (and (stringp id)
       (not (string-empty-p id))
       (not (string-prefix-p "-" id))
       (string-match-p "\\`[A-Za-z0-9._-]+\\'" id)))

(defun emagent-herdr--agent-parts (session)
  "Return (AGENT . ENTRY) for SESSION, or nil when it has no registry entry."
  (when-let* ((connection (emagent-acp-session-connection session))
              (agent (emagent-acp-connection-name connection))
              (entry (emagent-agent agent)))
    (cons agent entry)))

(defun emagent-herdr--labels (session)
  "Return the labels for SESSION from `emagent-herdr-labels'.
Each is a \"KEY=VALUE\" string; empty values and keys are left out."
  (let (labels)
    (dolist (entry emagent-herdr-labels)
      (let* ((key (car entry))
             (value (cdr entry))
             (value (if (functionp value) (funcall value session) value)))
        (when (and (stringp key)
                   (not (string-empty-p key))
                   (stringp value)
                   (not (string-empty-p value)))
          (push (concat key "=" value) labels))))
    (nreverse labels)))

(defun emagent-herdr--session-in-terminal-p (session entry)
  "Return non-nil when a live terminal process already shows SESSION.
ENTRY is the agent registry plist."
  (when-let* ((file (plist-get entry :open-sessions-file))
              (path (expand-file-name file))
              (id (emagent-acp-session-id session)))
    (when (file-readable-p path)
      (when-let* ((object (emagent-herdr--parse
                           (with-temp-buffer
                             (insert-file-contents path)
                             (buffer-string)))))
        (seq-some (lambda (open)
                    (and (equal (plist-get open :session_id) id)
                         (let ((pid (plist-get open :pid)))
                           (and (integerp pid) (process-attributes pid)))))
                  object)))))

(defun emagent-herdr--terminal-listed-p (object name)
  "Return non-nil when the terminal list plist OBJECT holds NAME."
  (seq-some (lambda (terminal) (equal (plist-get terminal :name) name))
            (plist-get object :terminals)))

(defun emagent-herdr--watch (session)
  "Close SESSION's terminal when SESSION closes.
Subscribe once per session id.  The terminal is emagent's, so it
closes only while `emagent-herdr-close-on-detach' is non-nil."
  (let ((id (emagent-acp-session-id session)))
    (unless (gethash id emagent-herdr--watchers)
      (let ((watch nil))
        (setq watch
              (lambda (session change)
                (when (and (eq (plist-get change :type) 'state)
                           (eq (emagent-acp-session-state session) 'closed))
                  (emagent-acp-session-unsubscribe session watch)
                  (remhash id emagent-herdr--watchers)
                  (when emagent-herdr-close-on-detach
                    (emagent-herdr--close session)))))
        (puthash id watch emagent-herdr--watchers)
        (emagent-acp-session-subscribe session watch)))))

(defun emagent-herdr--run (hc name directory argv labels session)
  "Run HC to start terminal NAME in DIRECTORY with ARGV and LABELS.
SESSION owns the terminal it starts."
  (emagent-herdr--hc
   hc
   (append (list "run" "--bg" "--json" "--name" name
                 "--cwd" directory "--no-parent" "--no-notify")
           (mapcan (lambda (label) (list "--label" label)) labels)
           (list "--")
           argv)
   (lambda (status output)
     (when (and (eql status 0)
                (not (eq (emagent-acp-session-state session) 'closed)))
       (let* ((object (emagent-herdr--parse output))
              (address (and (consp object) (plist-get object :address)))
              (target (if (and (stringp address) (not (string-empty-p address)))
                          address
                        name))
              (id (emagent-acp-session-id session)))
         (puthash id target emagent-herdr--owned)
         (emagent-herdr--watch session))))))

(defun emagent-herdr--terminal-argv-matches-p (output argv)
  "Return non-nil when `hc get' OUTPUT describes a terminal running ARGV."
  (let* ((terminal (emagent-herdr--parse output))
         (actual (and (consp terminal) (plist-get terminal :argv))))
    (and actual (equal actual (vconcat argv)))))

(defun emagent-herdr--adopt-terminal (session name)
  "Make SESSION own terminal NAME and watch SESSION."
  (puthash (emagent-acp-session-id session) name emagent-herdr--owned)
  (emagent-herdr--watch session))

(defun emagent-herdr--ensure-listed (hc name directory argv session status output)
  "Start or adopt terminal NAME for SESSION after `hc ls' printed OUTPUT.
HC is the herdr-core executable, DIRECTORY the working directory, ARGV
the terminal command, and STATUS the exit status of `hc ls'."
  (when (eql status 0)
    (let ((object (emagent-herdr--parse output)))
      (cond
       ((and (consp object)
             (emagent-herdr--terminal-listed-p object name))
        (emagent-herdr--hc
         hc (list "get" name)
         (lambda (status output)
           (when (and (eql status 0)
                      (emagent-herdr--terminal-argv-matches-p output argv))
             (emagent-herdr--adopt-terminal session name)))))
       (t
        (emagent-herdr--run hc name directory argv
                            (emagent-herdr--labels session)
                            session))))))

(defun emagent-herdr--ensure (session)
  "Start a herdr-core terminal for SESSION unless one already shows it."
  (when-let* ((hc (executable-find "hc"))
              (parts (emagent-herdr--agent-parts session))
              (agent (car parts))
              (entry (cdr parts))
              (resume (plist-get entry :resume-command))
              (id (emagent-acp-session-id session))
              (directory (emagent-acp-session-cwd session)))
    (when (and resume
               (stringp directory)
               (emagent-herdr--safe-id-p id)
               (not (emagent-herdr--session-in-terminal-p session entry)))
      (let* ((name (emagent-herdr--terminal-name agent id))
             (argv (append resume (list id))))
        (emagent-herdr--hc
         hc (list "ls" "--json")
         (lambda (status output)
           (emagent-herdr--ensure-listed hc name directory argv session
                                         status output)))))))

(defun emagent-herdr--close (session)
  "Close the herdr-core terminal emagent started for SESSION, if any."
  (when-let* ((id (and session (emagent-acp-session-id session)))
              (target (gethash id emagent-herdr--owned)))
    (remhash id emagent-herdr--owned)
    (when-let* ((watch (gethash id emagent-herdr--watchers)))
      (remhash id emagent-herdr--watchers)
      (emagent-acp-session-unsubscribe session watch))
    (when-let* ((hc (executable-find "hc")))
      (emagent-herdr--hc hc (list "kill" target)
                         (lambda (_status _output) nil)))))

(defun emagent-herdr--terminal-name (agent id)
  "Return a herdr-core terminal name for AGENT's session ID.
The name holds only the characters herdr-core accepts, at most 32 of
them.  It takes the end of ID, so date-prefixed ids that share a prefix
still get different names."
  (let ((clean (lambda (text)
                 (replace-regexp-in-string
                  "[^a-z0-9._-]" ""
                  (downcase text)))))
    (let* ((a (let ((trimmed (string-trim-left (funcall clean agent) "-+")))
                (if (string-empty-p trimmed) "emagent" trimmed)))
           (i (funcall clean id))
           (room (max 0 (- 32 1 (length a))))
           (tail (substring i (max 0 (- (length i) (min 8 (length i) room))))))
      (if (string-empty-p tail)
          (substring a 0 (min 32 (length a)))
        (concat a "-" tail)))))

(defun emagent-herdr--session-created (view)
  "Show the session of VIEW in a herdr-core terminal."
  (when-let* ((session (emagent-view-session view)))
    (emagent-herdr--ensure session)))

(defun emagent-herdr--session-closed (view)
  "Close the terminal of VIEW's session when it was the last chat and idle."
  (when-let* ((session (emagent-view-session view)))
    (when (and emagent-herdr-close-on-detach
               (equal (emagent-session-views session) (list view))
               (not (emagent-session-busy-p session)))
      (emagent-herdr--close session))))

;;;###autoload
(define-minor-mode emagent-herdr-mode
  "Show emagent sessions in herdr-core terminals.
The mode adds `emagent-herdr--session-created' and
`emagent-herdr--session-closed' to the session hooks.  It needs
herdr-core's `hc' on the variable `exec-path' and an agent entry that
names `:resume-command'."
  :global t
  :group 'emagent-herdr
  (if emagent-herdr-mode
      (progn
        (add-hook 'emagent-session-created-functions
                  #'emagent-herdr--session-created)
        (add-hook 'emagent-session-closed-functions
                  #'emagent-herdr--session-closed))
    (remove-hook 'emagent-session-created-functions
                 #'emagent-herdr--session-created)
    (remove-hook 'emagent-session-closed-functions
                 #'emagent-herdr--session-closed)))

(provide 'emagent-herdr)

;;; emagent-herdr.el ends here
