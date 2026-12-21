;;; emagent-acp-terminal.el --- terminal/* provider for emagent-acp -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The client side of `terminal/create', `terminal/output',
;; `terminal/wait_for_exit', `terminal/kill' and `terminal/release'.
;;
;; Each terminal is one Emacs process.  Its output is kept in a string
;; list with a byte count; when it passes `outputByteLimit', the
;; oldest text is dropped at a character boundary.  Output is stored
;; as received; `emagent-acp-terminal-display-text' neutralizes control
;; sequences for display.
;;
;; The working directory must be inside the session roots, or the user
;; must approve it.  A released terminal keeps its output for display
;; until `emagent-acp-terminal-release-session' forgets its session.

;;; Code:

(require 'cl-lib)
(require 'emagent-acp-json)
(require 'emagent-acp-rpc)
(require 'emagent-acp-session)
(require 'emagent-acp-fs)

;; This cl-defstruct accessor is invisible to check-declare's source scan.
(declare-function emagent-acp-connection-sessions "emagent-acp" (connection) t)

(defcustom emagent-acp-terminal-default-limit (* 1024 1024)
  "Output byte limit for a terminal that does not set `outputByteLimit'."
  :type 'integer
  :group 'emagent-acp)

(defcustom emagent-acp-terminal-confirm-function #'emagent-acp-terminal-yes-or-no
  "Function that approves a command outside the session roots.
It is called with the COMMAND list and the absolute CWD.  Return
non-nil to allow."
  :type 'function
  :group 'emagent-acp)

(defun emagent-acp-terminal-yes-or-no (command cwd)
  "Ask the user to allow COMMAND in CWD."
  (yes-or-no-p (format "Agent wants to run `%s' in %s (outside the session roots).  Allow? "
                       (mapconcat #'shell-quote-argument command " ")
                       (abbreviate-file-name cwd))))

(cl-defstruct (emagent-acp-terminal
               (:constructor emagent-acp-terminal--make)
               (:copier nil))
  "One client terminal."
  (id nil) (session nil) (process nil)
  (chunks nil :documentation "Output (TEXT . BYTES) conses, newest first.")
  (bytes 0 :documentation "UTF-8 bytes in CHUNKS.")
  (limit nil :documentation "Maximum bytes to keep.")
  (truncated nil :documentation "Non-nil when output was dropped.")
  (exit nil :documentation "TerminalExitStatus plist when finished.")
  (waiters nil :documentation "Reply functions of wait_for_exit.")
  (released nil)
  (listeners nil :documentation "Functions (TERMINAL TEXT) for live views."))

(defvar emagent-acp-terminal--table (make-hash-table :test #'equal)
  "Table of terminals: terminalId -> `emagent-acp-terminal'.
Ids are unique across sessions.")

(defvar emagent-acp-terminal--counter 0
  "Counter for terminal ids.")

(defun emagent-acp-terminal-get (id)
  "Return the terminal ID, or nil."
  (gethash id emagent-acp-terminal--table))

(defun emagent-acp-terminal-output (terminal)
  "Return the retained output of TERMINAL."
  (mapconcat #'car (reverse (emagent-acp-terminal-chunks terminal)) ""))

(defsubst emagent-acp-terminal--char-bytes (char)
  "Return the number of UTF-8 bytes of CHAR."
  (cond ((< char #x80) 1) ((< char #x800) 2) ((< char #x10000) 3) (t 4)))

(defun emagent-acp-terminal--drop-front (text excess)
  "Return TEXT without its first EXCESS bytes, cut at a character boundary.
At least EXCESS bytes are dropped.  ASCII text is cut directly."
  (if (= (length text) (string-bytes text))
      (substring text (min excess (length text)))
    (let ((start 0) (dropped 0) (n (length text)))
      (while (and (< dropped excess) (< start n))
        (setq dropped (+ dropped (emagent-acp-terminal--char-bytes (aref text start)))
              start (1+ start)))
      (substring text start))))

(defun emagent-acp-terminal--trim (terminal)
  "Drop the oldest output of TERMINAL until it fits its byte limit.
Whole chunks are dropped from the old end; only the last of them
is cut, at a character boundary.  The cost is proportional to the
dropped text, not to the kept text."
  (let ((limit (emagent-acp-terminal-limit terminal)))
    (when (> (emagent-acp-terminal-bytes terminal) limit)
      ;; CHUNKS is newest first: keep the prefix of the list that fits.
      (let* ((head (emagent-acp-terminal-chunks terminal))
             (cell head) (prev nil) (bytes 0))
        (while (and cell (<= (+ bytes (cdar cell)) limit))
          (setq bytes (+ bytes (cdar cell)) prev cell cell (cdr cell)))
        (when cell
          (let* ((text (caar cell))
                 (part (emagent-acp-terminal--drop-front
                        text (- (cdar cell) (- limit bytes))))
                 (part-bytes (string-bytes part)))
            (if (string-empty-p part)
                (if prev (setcdr prev nil) (setq head nil))
              (setcar cell (cons part part-bytes))
              (setcdr cell nil)
              (setq bytes (+ bytes part-bytes)))))
        (setf (emagent-acp-terminal-chunks terminal) head
              (emagent-acp-terminal-bytes terminal) bytes
              (emagent-acp-terminal-truncated terminal) t)))))

(defun emagent-acp-terminal-subscribe (terminal listener)
  "Call LISTENER with (TERMINAL TEXT) on new output of TERMINAL.
TEXT is nil when the terminal has finished."
  (push listener (emagent-acp-terminal-listeners terminal)))

(defun emagent-acp-terminal-unsubscribe (terminal listener)
  "Stop calling LISTENER for TERMINAL."
  (setf (emagent-acp-terminal-listeners terminal)
        (delq listener (emagent-acp-terminal-listeners terminal))))

(defun emagent-acp-terminal--notify (terminal text)
  "Call the listeners of TERMINAL with TEXT, ignoring their errors."
  (dolist (listener (emagent-acp-terminal-listeners terminal))
    (condition-case-unless-debug nil
        (funcall listener terminal text)
      (error nil))))

(defun emagent-acp-terminal--append (terminal text)
  "Append TEXT to the output of TERMINAL and notify its listeners."
  (let ((bytes (string-bytes text)))
    (push (cons text bytes) (emagent-acp-terminal-chunks terminal))
    (cl-incf (emagent-acp-terminal-bytes terminal) bytes))
  (emagent-acp-terminal--trim terminal)
  (emagent-acp-terminal--notify terminal text))

(defun emagent-acp-terminal--exit-status (process)
  "Return the TerminalExitStatus plist of the finished PROCESS."
  (if (eq (process-status process) 'signal)
      (list :exitCode :null
            :signal (format "%s" (process-exit-status process)))
    (list :exitCode (process-exit-status process) :signal :null)))

(defun emagent-acp-terminal--finished (terminal)
  "Record the exit of TERMINAL and answer its waiters."
  (setf (emagent-acp-terminal-exit terminal)
        (emagent-acp-terminal--exit-status (emagent-acp-terminal-process terminal)))
  (dolist (reply (emagent-acp-terminal-waiters terminal))
    (funcall reply :result (emagent-acp-terminal-exit terminal)))
  (setf (emagent-acp-terminal-waiters terminal) nil)
  (emagent-acp-terminal--notify terminal nil))

(defun emagent-acp-terminal--env (env)
  "Return a list of \"NAME=VALUE\" strings from the EnvVariable vector ENV."
  (mapcar (lambda (var) (format "%s=%s" (plist-get var :name) (plist-get var :value)))
          (append env nil)))

(defun emagent-acp-terminal-create (session params)
  "Serve `terminal/create' PARAMS for SESSION.
Return (:result RESULT) or (:error ERROR)."
  (let* ((program (plist-get params :command))
         (args (append (emagent-acp-json-value (plist-get params :args)) nil))
         (cwd (or (emagent-acp-json-value (plist-get params :cwd))
                  (emagent-acp-session-cwd session)))
         (limit (or (emagent-acp-json-value (plist-get params :outputByteLimit))
                    emagent-acp-terminal-default-limit))
         (command (cons program args)))
    (cond
     ((not (stringp program))
      (list :error (emagent-acp-rpc-error emagent-acp-rpc-error-invalid-params "Command must be a string")))
     ((not (and (stringp cwd) (file-name-absolute-p cwd) (file-directory-p cwd)))
      (list :error (emagent-acp-rpc-error emagent-acp-rpc-error-invalid-params "cwd must be an absolute directory")))
     ((and (not (emagent-acp-fs-inside-roots-p cwd (emagent-acp-session-roots session)))
           (not (funcall emagent-acp-terminal-confirm-function command cwd)))
      (list :error (emagent-acp-rpc-error emagent-acp-rpc-error-invalid-params "cwd is outside the session roots")))
     (t
      (let* ((id (format "term-%d" (cl-incf emagent-acp-terminal--counter)))
             (terminal (emagent-acp-terminal--make
                        :id id :session session :limit limit))
             (default-directory (file-name-as-directory cwd))
             (process-environment
              (append (emagent-acp-terminal--env
                       (emagent-acp-json-value (plist-get params :env)))
                      process-environment)))
        (setf (emagent-acp-terminal-process terminal)
              (make-process
               :name (format "emagent-acp-%s" id)
               ;; A shell would parse a string command; ACP gives
               ;; argv, but agents often send a whole command line.
               :command (if args command
                          (list shell-file-name shell-command-switch program))
               :connection-type 'pipe
               :coding 'utf-8-unix
               :noquery t
               :filter (lambda (_p text) (emagent-acp-terminal--append terminal text))
               :sentinel (lambda (p _event)
                           (unless (process-live-p p)
                             (emagent-acp-terminal--finished terminal)))))
        (puthash id terminal emagent-acp-terminal--table)
        (list :result (list :terminalId id)))))))

(defun emagent-acp-terminal--live (session params)
  "Return the terminal of PARAMS that belongs to SESSION, or nil.
A released terminal is not live."
  (let ((terminal (emagent-acp-terminal-get (plist-get params :terminalId))))
    (and terminal
         (eq (emagent-acp-terminal-session terminal) session)
         (not (emagent-acp-terminal-released terminal))
         terminal)))

(defun emagent-acp-terminal--not-found (params)
  "Return the error for the unknown terminal in PARAMS."
  (list :error (emagent-acp-rpc-error emagent-acp-rpc-error-not-found "Unknown terminal"
                                      (list :terminalId (plist-get params :terminalId)))))

(defun emagent-acp-terminal--stop (terminal)
  "Kill the process of TERMINAL when it is live."
  (let ((process (emagent-acp-terminal-process terminal)))
    (when (process-live-p process)
      (with-demoted-errors "Terminal SIGTERM: %S"
        (signal-process (- (process-id process)) 'SIGTERM))
      (with-demoted-errors "Terminal kill: %S" (kill-process process)))))

(defun emagent-acp-terminal--serve (terminal method reply)
  "Serve METHOD, other than `terminal/create', on TERMINAL through REPLY."
  (pcase method
    ("terminal/output"
     (funcall reply :result
              (append (list :output (emagent-acp-terminal-output terminal)
                            :truncated (if (emagent-acp-terminal-truncated terminal)
                                           t :false))
                      (when (emagent-acp-terminal-exit terminal)
                        (list :exitStatus (emagent-acp-terminal-exit terminal))))))
    ("terminal/wait_for_exit"
     (if (emagent-acp-terminal-exit terminal)
         (funcall reply :result (emagent-acp-terminal-exit terminal))
       (push reply (emagent-acp-terminal-waiters terminal))))
    ("terminal/kill"
     (emagent-acp-terminal--stop terminal)
     (funcall reply :result nil))
    ("terminal/release"
     (emagent-acp-terminal--stop terminal)
     (setf (emagent-acp-terminal-released terminal) t)
     (funcall reply :result nil))
    (_ (funcall reply :error (emagent-acp-rpc-method-not-found method)))))

(defun emagent-acp-terminal-handle (session method params reply)
  "Serve the terminal METHOD with PARAMS for SESSION through REPLY."
  (if (equal method "terminal/create")
      (apply reply (emagent-acp-terminal-create session params))
    (if-let* ((terminal (emagent-acp-terminal--live session params)))
        (emagent-acp-terminal--serve terminal method reply)
      (apply reply (emagent-acp-terminal--not-found params)))))

(defun emagent-acp-terminal-release-session (session)
  "Stop every terminal of SESSION and forget it with its output.
Call it when no view shows SESSION any more."
  (let ((ids nil))
    (maphash (lambda (id terminal)
               (when (eq (emagent-acp-terminal-session terminal) session)
                 (emagent-acp-terminal--stop terminal)
                 (setf (emagent-acp-terminal-released terminal) t)
                 (push id ids)))
             emagent-acp-terminal--table)
    (dolist (id ids) (remhash id emagent-acp-terminal--table))))

(defconst emagent-acp-terminal--escape-sequence-regexp
  (rx (or (seq "\e[" (* (in "0-9;?<=>!")) (in "@-~"))
          (seq "\e]" (*? anychar) (or "\a" "\e\\"))
          (seq "\e" (in " -/") (in "0-~"))
          (seq "\e" (in "0-~"))))
  "Regexp matching ANSI/VT terminal escape sequences.
Covers CSI (`ESC ['), OSC (`ESC ]' terminated by BEL or ST),
nF (`ESC' intermediate final), and two-byte escape sequences.")

(defconst emagent-acp-terminal--control-char-regexp
  (rx (any "\0-\b" "\v\f\r" "\016-\037" "\177"))
  "Regexp matching C0 control characters (except TAB and LF) and DEL.")

(defun emagent-acp-terminal-display-text (text)
  "Return TEXT with terminal control sequences neutralized for display.
CSI and OSC sequences and other escapes are removed, carriage
returns before a newline are dropped, and other C0 controls except
tab and newline become visible as ^X."
  (let ((text (replace-regexp-in-string
               emagent-acp-terminal--escape-sequence-regexp "" text t t)))
    (setq text (replace-regexp-in-string "\r+\n" "\n" text t t))
    (replace-regexp-in-string
     emagent-acp-terminal--control-char-regexp
     (lambda (c) (format "^%c" (logxor (aref c 0) 64)))
     text t t)))

(defun emagent-acp-terminal-handlers ()
  "Return the request handlers plist for the terminal provider."
  (list :terminal
        (lambda (connection method params reply)
          (when-let* ((session (emagent-acp-fs--session-or-reply connection params reply)))
            (emagent-acp-terminal-handle session method params reply)))))

(provide 'emagent-acp-terminal)

;;; emagent-acp-terminal.el ends here
