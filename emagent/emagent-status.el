;;; emagent-status.el --- Connection and session diagnostics for emagent -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Show session status, the connection lifecycle, stderr, and the ACP traffic
;; recording for the agent process used by a chat.

;;; Code:

(require 'emagent)
(require 'emagent-acp-traffic)
(require 'tabulated-list)

(defvar-local emagent--status-view nil
  "Chat view shown in this status buffer.")

(defvar-keymap emagent-status-mode-map
  :parent special-mode-map
  "TAB" #'forward-button
  "<backtab>" #'backward-button)

(define-derived-mode emagent-status-mode special-mode "emagent status"
  "Show connection diagnostics and session status.
Press \\[revert-buffer] to refresh."
  :interactive nil
  (setq-local revert-buffer-function #'emagent--refresh-status))

(defun emagent-status ()
  "Show the state of this session and its connection diagnostics."
  (interactive)
  (let ((view (emagent--view))
        (buffer (get-buffer-create (format "*emagent status: %s*" (buffer-name)))))
    (with-current-buffer buffer
      (emagent-status-mode)
      (setq emagent--status-view view)
      (emagent--refresh-status))
    (display-buffer buffer)))

(defun emagent--refresh-status (&rest _)
  "Update this buffer from its chat view."
  (let* ((view emagent--status-view)
         (session (emagent--view-session view))
         (connection (emagent--view-connection view))
         (inhibit-read-only t)
         (line (line-number-at-pos)))
    (erase-buffer)
    (emagent--insert-connection-status connection)
    (when-let* ((lines (emagent-mcp-status-lines connection)))
      (insert "\n" (string-join lines "\n") "\n"))
    (when session
      (insert "\n")
      (emagent--insert-session-status session))
    (insert "\n")
    (emagent--insert-traffic-status connection)
    (insert "\nAgent stderr (connection-wide)\n")
    (let ((stderr (emagent--plist connection :emagent-stderr)))
      (if (and (buffer-live-p stderr) (with-current-buffer stderr (> (buffer-size) 0)))
          (insert-buffer-substring stderr)
        (insert "No stderr captured.\n")))
    (goto-char (point-min))
    (forward-line (1- line))))

(defun emagent--insert-connection-status (connection)
  "Insert state and process lifecycle details for CONNECTION."
  (insert (format "Agent:        %s %s\n" (emagent-acp-connection-name connection)
                  (emagent--one-line
                   (format "%s" (or (plist-get (emagent-acp-connection-agent-info connection)
                                               :version)
                                    "")))))
  (insert (format "Connection:   %s, %d protocol faults\n"
                  (emagent-acp-connection-state connection)
                  (emagent-acp-connection-violations connection)))
  (when-let* ((started (emagent--plist connection :emagent-started-at)))
    (insert (format "Started:      %s\n" (format-time-string "%F %T %Z" started))))
  (when-let* ((ready (emagent--plist connection :emagent-ready-at)))
    (insert (format "Ready:        %s\n" (format-time-string "%F %T %Z" ready))))
  (when-let* ((exit (emagent--plist connection :emagent-exit)))
    (insert (format "Exited:       %s (%s)\n" (format-time-string "%F %T %Z" (car exit))
                    (emagent--one-line (cdr exit)))))
  (when-let* ((error (emagent-acp-connection-error connection)))
    (insert (format "Error:        %s\n" (emagent--one-line (emagent--error-text error))))))

(defun emagent--format-option-details (option)
  "Return id, current value, and choices of OPTION for `:config-options'."
  (let ((id (plist-get option :id))
        (current (plist-get option :currentValue)))
    (pcase (plist-get option :type)
      ("boolean"
       (format "id: %S, current: %S, values: t, nil" id (eq current t)))
      (_
       (let ((values (mapconcat (lambda (v) (format "%S" (plist-get v :value)))
                                (emagent-acp-config-option-values option)
                                ", ")))
         (format "id: %S, current: %S%s"
                 id current
                 (if (string-empty-p values) "" (concat ", values: " values))))))))

(defun emagent--insert-session-status (session)
  "Insert the state and options of SESSION."
  (insert (format "Session:      %s (%s)\n" (emagent-acp-session-id session)
                  (emagent-acp-session-state session)))
  (insert (format "Title:        %s\n" (or (emagent-acp-session-title session) "-")))
  (insert (format "Roots:        %s\n" (string-join (emagent-acp-session-roots session) ", ")))
  (insert (format "Permissions:  %s\n" (emagent-session-policy session)))
  (let ((usage (emagent--usage-text session)))
    (insert (format "Usage:        %s\n" (if (string-empty-p usage) "-" usage))))
  (insert (format "Last stop:    %s\n" (or (emagent-acp-session-stop-reason session) "-")))
  (seq-doseq (option (emagent-acp-session-config-options session))
    (insert (format "Option:       %s = %s\n              %s\n"
                    (plist-get option :name)
                    (emagent--config-current option)
                    (emagent--format-option-details option))))
  (insert (format "Commands:     %s\n"
                  (mapconcat (lambda (c) (concat "/" (plist-get c :name)))
                             (emagent-acp-session-commands session) " "))))

(defun emagent--capture-connection ()
  "Return the ACP connection of this chat or status buffer."
  (emagent--view-connection (or emagent--status-view (emagent--view))))

(defun emagent--check-capture-start (connection)
  "Signal if ACP capture cannot start on CONNECTION."
  (unless (emagent-acp-connection-live-p connection)
    (user-error "The agent process has exited"))
  (when (emagent--plist connection :emagent-stop-traffic)
    (user-error "ACP capture is already running for this agent process")))

(defun emagent-start-acp-capture (&optional file)
  "Start capturing this agent process's ACP traffic to a new FILE.
When FILE is nil, read a destination.  Capture includes any other
sessions sharing the agent process and starts with the next message.
The recorder redacts known secrets, but the file can still contain
prompts, responses and tool data."
  (interactive)
  (let ((connection (emagent--capture-connection)))
    (emagent--check-capture-start connection)
    (unless file
      (setq file (read-file-name "Capture ACP traffic for this agent process to a new file: "
                                 temporary-file-directory nil nil
                                 (format-time-string "emagent-acp-%Y%m%d-%H%M%S.jsonl")))
      (emagent--check-capture-start connection))
    (let ((recorder (emagent-acp-traffic-open file t)))
      (emagent--attach-traffic-recorder connection recorder)
      (when emagent--status-view
        (emagent--refresh-status))
      (message "Capturing ACP traffic to %s" (emagent-acp-traffic-file recorder)))))

(defun emagent--attach-traffic-recorder (connection recorder)
  "Attach RECORDER to CONNECTION until stopped or the agent exits."
  (let* ((rpc (emagent-acp-connection-rpc connection))
         (previous (emagent-acp-rpc-log-function rpc))
         (capture (emagent-acp-traffic-function recorder))
         (log (if previous
                  (lambda (transport direction text)
                    (funcall capture transport direction text)
                    (funcall previous transport direction text))
                capture)))
    (setf (emagent-acp-rpc-log-function rpc) log)
    (emagent--plist-put connection :emagent-traffic recorder)
    (emagent--plist-put
     connection :emagent-stop-traffic
     (lambda (exiting)
       (when (eq (emagent-acp-rpc-log-function rpc) log)
         (setf (emagent-acp-rpc-log-function rpc) previous))
       (emagent--plist-put connection :emagent-stop-traffic nil)
       (if exiting
           (run-at-time 0 nil #'emagent--finish-acp-capture recorder)
         (emagent--finish-acp-capture recorder))))))

(defun emagent--finish-acp-capture (recorder)
  "Flush RECORDER and return its file if the write succeeded."
  (ignore-error file-error
    (emagent-acp-traffic-close recorder)
    (emagent-acp-traffic-file recorder)))

(defun emagent-stop-acp-capture ()
  "Stop capturing ACP traffic and flush the file."
  (interactive)
  (let* ((connection (emagent--capture-connection))
         (stop (or (emagent--plist connection :emagent-stop-traffic)
                   (user-error "No ACP capture is running for this agent process")))
         (file (funcall stop nil)))
    (when emagent--status-view
      (emagent--refresh-status))
    (if file
        (message "ACP capture saved to %s" file)
      (user-error "ACP capture failed: %s"
                  (error-message-string
                   (emagent-acp-traffic-error (emagent--plist connection :emagent-traffic)))))))

(defun emagent--insert-traffic-status (connection)
  "Insert ACP recording information and actions for CONNECTION."
  (let* ((recorder (emagent--plist connection :emagent-traffic))
         (failure (and recorder (emagent-acp-traffic-error recorder)))
         (active (emagent--plist connection :emagent-stop-traffic)))
    (insert (format "ACP capture:  %s\n"
                    (cond (failure "write failed")
                          ((and recorder (emagent-acp-traffic-full recorder)) "size limit reached")
                          (active "recording")
                          (recorder "stopped")
                          (t "off"))))
    (when failure
      (insert (format "Capture error: %s\n" (emagent--one-line (error-message-string failure)))))
    (when (emagent-acp-connection-live-p connection)
      (if active
          (insert-text-button "Stop ACP capture" 'follow-link t
                              'action (lambda (_) (emagent-stop-acp-capture)))
        (insert-text-button "Start ACP capture" 'follow-link t
                            'action (lambda (_) (emagent-start-acp-capture))))
      (insert "\n"))
    (when recorder
      (insert-text-button "Open ACP log" 'follow-link t
                          'action (lambda (_) (emagent--open-traffic-file recorder)))
      (insert "   ")
      (insert-text-button "Inspect ACP traffic" 'follow-link t
                          'action (lambda (_) (emagent--show-traffic recorder)))
      (insert (format "\nJSONL file:   %s\n" (emagent-acp-traffic-file recorder))))))

(defun emagent--open-traffic-file (recorder)
  "Visit RECORDER's JSONL file read-only."
  (ignore-error file-error (emagent-acp-traffic-flush recorder))
  (let ((file (emagent-acp-traffic-file recorder))
        (enable-local-variables nil)
        (enable-local-eval nil))
    (unless (file-regular-p file)
      (user-error "ACP capture file is unavailable: %s" file))
    (find-file-read-only file)))

(defvar-local emagent--traffic-recorder nil
  "Recorder shown in this ACP traffic buffer.")

(define-derived-mode emagent-traffic-mode tabulated-list-mode "emagent ACP traffic"
  "Inspect a connection's ACP messages.
Press \\[emagent-traffic-show-message] to inspect the JSON at point
and \\[revert-buffer] to refresh."
  :interactive nil
  (keymap-set emagent-traffic-mode-map "RET" #'emagent-traffic-show-message)
  (setq tabulated-list-format [("Seconds" 9 nil) ("From" 7 t)
                              ("ID" 10 t) ("Message" 48 t)]
        tabulated-list-entries #'emagent--traffic-rows
        tabulated-list-padding 2)
  (tabulated-list-init-header))

(defun emagent--show-traffic (recorder)
  "Display the recorded traffic of RECORDER."
  (let* ((file (emagent-acp-traffic-file recorder))
         (buffer (get-buffer-create (format "*emagent traffic: %s*" (abbreviate-file-name file)))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'emagent-traffic-mode)
        (emagent-traffic-mode))
      (setq emagent--traffic-recorder recorder)
      (tabulated-list-print t))
    (pop-to-buffer buffer)))

(defun emagent--traffic-description (entry message)
  "Return a label for the JSON-RPC MESSAGE in traffic ENTRY."
  (let* ((method (emagent-acp-json-get message :method))
         (update (and (equal method "session/update")
                      (emagent-acp-json-get message :params :update :sessionUpdate))))
    (cond
     ((stringp update) (format "%s · %s" method (emagent--one-line update)))
     ((stringp method) (emagent--one-line method))
     ((plist-get entry :truncated) "Recording size limit reached")
     ((not (consp message)) "Invalid JSON-RPC message")
     ((plist-member message :unparsed) "Malformed JSON")
     ((plist-member message :error) "Error response")
     ((plist-member message :result) "Response")
     (t "Unknown message"))))

(defun emagent--traffic-rows ()
  "Return the rows for the connection's recorded messages."
  (ignore-error file-error (emagent-acp-traffic-flush emagent--traffic-recorder))
  (mapcar
   (lambda (entry)
     (let* ((message (plist-get entry :msg))
            (id (emagent-acp-json-get message :id))
            (time (plist-get entry :t)))
       (list entry
             (vector (if time (format "%.3f" time) "")
                     (pcase (plist-get entry :dir) ("in" "Agent") ("out" "Client") (_ ""))
                     (if id (emagent--one-line (format "%s" id)) "")
                     (emagent--traffic-description entry message)))))
   (emagent-acp-traffic-read (emagent-acp-traffic-file emagent--traffic-recorder) t)))

(defun emagent-traffic-show-message ()
  "Show the recorded JSON for the ACP traffic row at point."
  (interactive)
  (let* ((entry (or (tabulated-list-get-id) (user-error "No ACP message on this line")))
         (payload (if (plist-member entry :msg) (plist-get entry :msg) entry))
         (buffer (get-buffer-create "*emagent ACP message*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (if (stringp payload)
                    (emagent-acp-json-serialize payload)
                  (emagent--json-text payload))
                "\n")
        (goto-char (point-min)))
      (special-mode))
    (display-buffer buffer)))

(provide 'emagent-status)

;;; emagent-status.el ends here
