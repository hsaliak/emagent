;;; emagent-sessions.el --- The session overview of emagent -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `emagent-list-sessions' shows every live session of every agent
;; connection in one Org buffer, in the manner of `magit-status':
;;
;;   * ~/src/project                    (a project: sessions that share a root)
;;   ** ● Agent · Fix the flaky test   run  12k/200k      (a session)
;;      - ? Permission: Run rm  [Allow] [Reject]           (what waits for you)
;;      - Tools: 3 done, 1 running · Now: Bash make test
;;   *** Changed files (2)                                 (folded)
;;
;; Org does the folding (TAB) and the outline movement.  The text comes
;; from the session models, never from the chat buffers.  The buffer
;; subscribes to each live session and refreshes from a timer, at most
;; once every `emagent-sessions-refresh-interval' seconds, and only
;; when the text changed.  A session without a chat buffer shows too.
;;
;; The changed files are the paths of `diff' tool call content: typed
;; data that the agent reported, not a guess from its text.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'text-property-search)
(require 'org)
(require 'project)
(require 'emagent)

(defcustom emagent-sessions-refresh-interval 0.5
  "Seconds to wait before the session overview refreshes after a change.
Changes that come sooner are shown together."
  :type 'number
  :group 'emagent)

(defvar-local emagent-sessions--timer nil
  "The armed refresh timer of this overview, or nil.")

(defvar-local emagent-sessions--subscriptions nil
  "Alist (SESSION . FUNCTION) of the sessions that this overview watches.")

(defvar-local emagent-sessions--folds nil
  "Hash table: item key -> non-nil when its heading is folded.")

(defvar-local emagent-sessions--roots nil
  "Hash table: working directory -> project root, as a cache.")

(defvar-local emagent-sessions--shown-params nil
  "The permission params objects that the buffer text shows, in order.
The actions in the text hold these objects, so a redraw is needed
when the set changes even if the text looks the same.")

(defvar-local emagent-sessions--idle-timer nil
  "Idle timer that looks up project roots that the last redraw lacked.")

(defvar emagent-sessions--resolve nil
  "Non-nil while a project lookup is allowed, for a user action.
A refresh from a timer never looks up a project: it could block.")

(defvar emagent-sessions--unresolved nil
  "Non-nil when the text in progress used a working directory in place of a root.")

;;;; The text

(defun emagent-sessions--project (session)
  "Return the project root of SESSION, or its working directory.
Roots are cached.  The lookup runs only for a user action
\(`emagent-sessions--resolve'), or from an idle timer; a refresh from
a timer shows the working directory until then and never blocks."
  (let* ((cwd (emagent-acp-session-cwd session))
         (cache (or emagent-sessions--roots
                    (setq emagent-sessions--roots (make-hash-table :test #'equal)))))
    (cond ((null cwd) "?")
          ((file-remote-p cwd) cwd)
          ((gethash cwd cache))
          (emagent-sessions--resolve
           (puthash cwd
                    (file-name-as-directory
                     (or (when-let* ((project (let ((non-essential t))
                                                (ignore-error file-error (project-current nil cwd)))))
                           (expand-file-name (project-root project)))
                         cwd))
                    cache))
          (t (setq emagent-sessions--unresolved t)
             (file-name-as-directory cwd)))))

(defun emagent-sessions--changed-files (session)
  "Return the paths changed by SESSION, oldest first.
A path is in a `diff' content item of a tool call that did not fail."
  (let ((paths nil))
    (maphash
     (lambda (_id tool)
       (unless (member (emagent-acp-tool-call-status tool) '("failed" "cancelled"))
         (seq-doseq (item (emagent-acp-tool-call-content tool))
           (when (and (equal (plist-get item :type) "diff")
                      (stringp (plist-get item :path)))
             (cl-pushnew (plist-get item :path) paths :test #'equal)))))
     (emagent-acp-session-tool-calls session))
    (sort paths #'string<)))

(defun emagent-sessions--tool-summary (session)
  "Return (DONE RUNNING FAILED . NOW) for SESSION tool activity.
NOW is the title of one tool call in progress, or nil."
  (let ((done 0) (running 0) (failed 0) (now nil))
    (maphash
     (lambda (_id tool)
       (pcase (emagent-acp-tool-call-status tool)
         ("completed" (cl-incf done))
         ("failed" (cl-incf failed))
         ("cancelled" nil)
         (_ (cl-incf running)
            (unless now (setq now (emagent-acp-tool-call-title tool))))))
     (emagent-acp-session-tool-calls session))
    (cons done (cons running (cons failed now)))))

(defun emagent-sessions--rank (session)
  "Return the sort rank of SESSION: asking first, then running, then the rest."
  (cond ((emagent-acp-session-pending-permissions session) 0)
        ((memq (emagent-acp-session-state session) '(prompting cancelling)) 1)
        (t 2)))

(defun emagent-sessions--line (key text &rest properties)
  "Return the line TEXT of the item KEY, with PROPERTIES."
  (apply #'propertize (concat text "\n") 'emagent-key key properties))

(defun emagent-sessions--icon (session)
  "Return the status icon of SESSION."
  (pcase (cond ((emagent-acp-session-pending-permissions session) 'ask)
               ((memq (emagent-acp-session-state session) '(prompting cancelling loading)) 'run)
               ((eq (emagent-acp-session-state session) 'closed) 'closed)
               (t 'idle))
    ('ask (emagent--icon "?" "ask"))
    ('run (emagent--icon "●" "in_progress"))
    ('closed (emagent--icon "✗" "cancelled"))
    (_ (emagent--icon "○" "pending"))))

(defun emagent-sessions--permission-lines (session)
  "Return the lines of the open permission requests of SESSION."
  (mapconcat
   (lambda (entry)
     (let ((params (plist-get entry :params)))
       (emagent-sessions--line
        (list 'permission session params)
        (concat "   - " (emagent--icon "?" "ask") " Permission: "
                (emagent--permission-title session params) "  "
                (mapconcat
                 (lambda (option)
                   (buttonize (format "[%s]" (emagent--one-line (plist-get option :name)))
                              (lambda (_) (emagent--answer session params
                                                           (plist-get option :optionId)))))
                 (plist-get params :options) " "))
        'emagent-session session
        'emagent-permission (cons session params))))
   (reverse (emagent-acp-session-pending-permissions session)) ""))

(defun emagent-sessions--heading (session key)
  "Return the heading line of SESSION, with the item KEY."
  (let ((usage (emagent--usage-text session))
        (asking (length (emagent-acp-session-pending-permissions session))))
    (emagent-sessions--line
     key (format "** %s %s · %s   %s%s%s"
                 (emagent-sessions--icon session)
                 (emagent--one-line
                  (emagent-acp-connection-name (emagent-acp-session-connection session)))
                 (emagent--one-line (or (emagent-acp-session-title session) "untitled"))
                 (pcase (emagent-acp-session-state session)
                   ('prompting "run") ('cancelling "cancel") (state (symbol-name state)))
                 (if (> asking 0) (format " · %d ask" asking) "")
                 (if (string-empty-p usage) "" (concat " · " usage)))
     'emagent-session session)))

(defun emagent-sessions--details (session key)
  "Return the details line of SESSION, with the item KEY, or \"\".
It shows the model, the mode, the chat buffer, and the directory when
it is not the project root."
  (let* ((model (emagent--category-value session "model"))
         (mode (emagent--mode-name session))
         (views (emagent--session-views session))
         (cwd (or (emagent-acp-session-cwd session) ""))
         (detail (delq nil
                       (list (and model (concat "model " (emagent--one-line model)))
                             (and mode (concat "mode " (emagent--one-line mode)))
                             (and views (emagent--one-line
                                         (buffer-name (emagent--view-buffer (car views)))))
                             (and (not (equal (file-name-as-directory cwd)
                                              (emagent-sessions--project session)))
                                  (emagent--one-line (abbreviate-file-name cwd)))))))
    (if detail
        (emagent-sessions--line key (concat "   - " (string-join detail " · "))
                                'emagent-session session)
      "")))

(defun emagent-sessions--tools (session key)
  "Return the tool call line of SESSION, with the item KEY, or \"\"."
  (pcase-let ((`(,done ,running ,failed . ,now) (emagent-sessions--tool-summary session)))
    (if (= (+ done running failed) 0)
        ""
      (emagent-sessions--line
       key (format "   - Tools: %d done%s%s%s"
                   done
                   (if (> running 0) (format ", %d running" running) "")
                   (if (> failed 0) (format ", %d failed" failed) "")
                   (if (and (> running 0) now)
                       (concat " · Now: " (emagent--one-line now))
                     ""))
       'emagent-session session))))

(defun emagent-sessions--files (session)
  "Return the changed files heading and lines of SESSION, or \"\"."
  (let ((files (emagent-sessions--changed-files session))
        (root (file-name-as-directory (or (emagent-acp-session-cwd session) ""))))
    (if (null files)
        ""
      (concat
       (emagent-sessions--line (list 'files session)
                               (format "*** Changed files (%d)" (length files))
                               'emagent-session session)
       (mapconcat
        (lambda (path)
          (emagent-sessions--line
           (list 'file session path)
           (concat "    - " (emagent--one-line
                                (if (string-prefix-p root path)
                                    (file-relative-name path root)
                                  (abbreviate-file-name path))))
           'emagent-session session
           'emagent-file (cons session path)
           'mouse-face 'highlight))
        files "")))))

(defun emagent-sessions--session-text (session)
  "Return the text of the item of SESSION: heading, details, changed files."
  (let ((key (list 'session session)))
    (concat (emagent-sessions--heading session key)
            (emagent-sessions--details session key)
            (emagent-sessions--permission-lines session)
            (emagent-sessions--tools session key)
            (emagent-sessions--files session))))

(defun emagent-sessions--text (sessions)
  "Return the text of the overview of SESSIONS.
Sessions are grouped by project, and asking sessions come first."
  (let ((groups nil))
    (dolist (session sessions)
      (let ((root (emagent-sessions--project session)))
        (if-let* ((cell (assoc root groups)))
            (setcdr cell (append (cdr cell) (list session)))
          (push (list root session) groups))))
    (setq groups (sort groups (lambda (a b) (string< (car a) (car b)))))
    (let ((running (seq-count (lambda (s) (= 1 (emagent-sessions--rank s))) sessions))
          (asking (seq-count (lambda (s) (= 0 (emagent-sessions--rank s))) sessions)))
      (concat
       (propertize (format "emagent sessions: %d live · %d running · %d asking\n"
                           (length sessions) running asking)
                   'face 'bold)
       (propertize (substitute-command-keys
                    (concat "\\<emagent-sessions-mode-map>"
                            "\\[emagent-sessions-visit] visit · \\[org-cycle] fold · "
                            "\\[emagent-sessions-next] \\[emagent-sessions-previous] move · "
                            "\\[emagent-sessions-allow] allow · \\[emagent-sessions-reject] reject · "
                            "\\[emagent-sessions-cancel] cancel · \\[emagent-sessions-close] close · "
                            "\\[emagent-sessions-refresh] refresh\n\n"))
                   'face 'shadow)
       (if (null groups)
           (propertize "No live sessions.  M-x emagent starts one.\n" 'face 'shadow)
         (mapconcat
          (lambda (group)
            (let ((members (sort (copy-sequence (cdr group))
                                 (lambda (a b) (< (emagent-sessions--rank a)
                                                  (emagent-sessions--rank b))))))
              (concat
               (emagent-sessions--line
                (list 'project (car group))
                (format "* %s  (%d)" (emagent--one-line (abbreviate-file-name (car group)))
                        (length members)))
               (mapconcat #'emagent-sessions--session-text members ""))))
          groups ""))))))

;;;; Refreshing

(defun emagent-sessions--default-folded-p (key)
  "Return non-nil when the item KEY is folded at first."
  (eq (car-safe key) 'files))

(defun emagent-sessions--heading-folded-p ()
  "Return non-nil when the heading at point has its body folded."
  (and (< (line-end-position) (point-max))
       (org-fold-folded-p (1+ (line-end-position)) 'outline)))

(defun emagent-sessions--collect-folds ()
  "Record in `emagent-sessions--folds' which headings are folded now."
  (let ((folds (or emagent-sessions--folds
                   (setq emagent-sessions--folds (make-hash-table :test #'equal)))))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^\\*+ " nil t)
        (when-let* ((key (get-text-property (point) 'emagent-key)))
          (puthash key (and (emagent-sessions--heading-folded-p) t) folds))))
    folds))

(defun emagent-sessions--prune-folds (folds)
  "Remove from FOLDS the headings that are not in the buffer."
  (let ((present (make-hash-table :test #'equal)))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^\\*+ " nil t)
        (when-let* ((key (get-text-property (point) 'emagent-key)))
          (puthash key t present))))
    (maphash (lambda (key _) (unless (gethash key present) (remhash key folds)))
             folds)))

(defun emagent-sessions--apply-folds ()
  "Fold the headings that are folded in `emagent-sessions--folds'."
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward "^\\*+ " nil t)
      (when-let* ((key (get-text-property (point) 'emagent-key)))
        (let ((state (gethash key emagent-sessions--folds 'unknown)))
          (when (if (eq state 'unknown) (emagent-sessions--default-folded-p key) state)
            (save-excursion
              (beginning-of-line)
              (let ((eol (line-end-position)))
                (org-end-of-subtree t t)
                (when (> (point) eol)
                  (org-fold-region eol (point) t 'outline))))))))))

(defun emagent-sessions--where ()
  "Return (KEY . LINES): the item at point and the lines into it."
  (let ((key (get-text-property (if (eolp) (max (point-min) (1- (point))) (point))
                                'emagent-key)))
    (when key
      (let ((lines 0))
        (save-excursion
          (while (and (not (bobp))
                      (progn (forward-line -1)
                             (equal (get-text-property (point) 'emagent-key) key)))
            (cl-incf lines)))
        (cons key lines)))))

(defun emagent-sessions--goto (where line)
  "Move point to WHERE, as `emagent-sessions--where' returned it.
Without the item, go to LINE."
  (goto-char (point-min))
  (if-let* ((key (car where))
            (match (save-excursion
                     (text-property-search-forward 'emagent-key key #'equal))))
      (progn (goto-char (prop-match-beginning match))
             (forward-line (cdr where)))
    (forward-line (1- (max 1 line)))))

(defun emagent-sessions--forget-gone ()
  "Unsubscribe from sessions that are not live any more; watch new ones."
  (let ((live (emagent--all-sessions)))
    (dolist (cell emagent-sessions--subscriptions)
      (unless (memq (car cell) live)
        (emagent-acp-session-unsubscribe (car cell) (cdr cell))
        (setq emagent-sessions--subscriptions (delq cell emagent-sessions--subscriptions))))
    (dolist (session live)
      (unless (assq session emagent-sessions--subscriptions)
        (let* ((buffer (current-buffer))
               (function (lambda (_session change)
                           (emagent-sessions--on-change buffer change))))
          (emagent-acp-session-subscribe session function)
          (push (cons session function) emagent-sessions--subscriptions))))
    live))

(defun emagent-sessions--on-change (buffer change)
  "Schedule a refresh of BUFFER for the session CHANGE.
Message text does not change the overview."
  (unless (memq (plist-get change :type) '(message-new message-append))
    (emagent-sessions--schedule buffer)))

(defun emagent-sessions--schedule (buffer &optional delay)
  "Refresh BUFFER after DELAY seconds, in one batch."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (unless emagent-sessions--timer
        (setq emagent-sessions--timer
              (run-at-time (or delay emagent-sessions-refresh-interval) nil
                           #'emagent-sessions-refresh buffer))))))

(defun emagent-sessions--sessions-changed ()
  "Refresh the overview when a chat attached or detached a session."
  (when-let* ((buffer (get-buffer "*emagent sessions*")))
    (emagent-sessions--schedule buffer 0.05)))

(defun emagent-sessions--pending-params (sessions)
  "Return the params objects of the open permission requests of SESSIONS."
  (cl-loop for session in sessions
           nconc (mapcar (lambda (entry) (plist-get entry :params))
                         (reverse (emagent-acp-session-pending-permissions session)))))

(defun emagent-sessions--resolve-roots (buffer)
  "Look up the project roots that the last redraw of BUFFER lacked."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq emagent-sessions--idle-timer nil)
      (emagent-sessions-refresh buffer t))))

(defun emagent-sessions-refresh (&optional buffer resolve)
  "Redraw the session overview BUFFER (default: the current buffer).
The buffer is left alone when the text did not change, and the
open permission requests are the same.  Interactively, and with
RESOLVE, forget the cached project roots and look them up again."
  (interactive (list nil t))
  (with-current-buffer (or buffer (current-buffer))
    (when emagent-sessions--timer
      (cancel-timer emagent-sessions--timer)
      (setq emagent-sessions--timer nil))
    (when resolve (setq emagent-sessions--roots nil))
    (let* ((sessions (emagent-sessions--forget-gone))
           (emagent-sessions--resolve resolve)
           (emagent-sessions--unresolved nil)
           (text (emagent-sessions--text sessions))
           (params (emagent-sessions--pending-params sessions)))
      (when (and emagent-sessions--unresolved (null emagent-sessions--idle-timer))
        (setq emagent-sessions--idle-timer
              (run-with-idle-timer 0.1 nil #'emagent-sessions--resolve-roots
                                   (current-buffer))))
      (unless (and (string= (substring-no-properties text)
                            (buffer-substring-no-properties (point-min) (point-max)))
                   (= (length params) (length emagent-sessions--shown-params))
                   (cl-every #'eq params emagent-sessions--shown-params))
        (setq emagent-sessions--shown-params params)
        (let ((where (emagent-sessions--where))
              (line (line-number-at-pos))
              (folds (emagent-sessions--collect-folds))
              (inhibit-read-only t)
              (windows (get-buffer-window-list (current-buffer) nil t)))
          (erase-buffer)
          (insert text)
          (emagent-sessions--prune-folds folds)
          (emagent-sessions--apply-folds)
          (emagent-sessions--goto where line)
          (dolist (window windows)
            (set-window-point window (point))))))))

(defun emagent-sessions--cleanup ()
  "Stop the timers and the subscriptions of this overview."
  (when emagent-sessions--idle-timer
    (cancel-timer emagent-sessions--idle-timer)
    (setq emagent-sessions--idle-timer nil))
  (when emagent-sessions--timer
    (cancel-timer emagent-sessions--timer)
    (setq emagent-sessions--timer nil))
  (dolist (cell emagent-sessions--subscriptions)
    (emagent-acp-session-unsubscribe (car cell) (cdr cell)))
  (setq emagent-sessions--subscriptions nil)
  (remove-hook 'emagent--sessions-changed-hook #'emagent-sessions--sessions-changed))

;;;; Commands

(defun emagent-sessions--session ()
  "Return the session of the item at point."
  (or (get-text-property (point) 'emagent-session)
      (user-error "No session here")))

(defun emagent-sessions-visit ()
  "Visit the file at point, or show the session at point in its chat."
  (interactive)
  (if-let* ((file (get-text-property (point) 'emagent-file)))
      (emagent--visit-file (car file) (cdr file))
    (pop-to-buffer (emagent-open-session (emagent-sessions--session)))))

(defun emagent-sessions-next (&optional n)
  "Move to the next visible heading, N times."
  (interactive "p")
  (org-next-visible-heading (or n 1)))

(defun emagent-sessions-previous (&optional n)
  "Move to the previous visible heading, N times."
  (interactive "p")
  (org-previous-visible-heading (or n 1)))

(defun emagent-sessions--answer (kinds)
  "Answer the permission request at point with an option of a kind in KINDS."
  (let ((cell (or (get-text-property (point) 'emagent-permission)
                  (user-error "No permission request here"))))
    (if-let* ((id (emagent--option-of-kind (cdr cell) kinds)))
        (emagent--answer (car cell) (cdr cell) id)
      (user-error "This request has no %s option" (car kinds)))))

(defun emagent-sessions-allow ()
  "Allow the permission request at point."
  (interactive)
  (emagent-sessions--answer '("allow_once" "allow_always")))

(defun emagent-sessions-reject ()
  "Reject the permission request at point."
  (interactive)
  (emagent-sessions--answer '("reject_once" "reject_always")))

(defun emagent-sessions-cancel ()
  "Cancel the running turn of the session at point."
  (interactive)
  (unless (emagent-acp-cancel (emagent-sessions--session))
    (message "Nothing to cancel")))

(defun emagent-sessions-close ()
  "Close the session at point and kill its chat buffers."
  (interactive)
  (let ((session (emagent-sessions--session)))
    (when (yes-or-no-p "Close this session? ")
      (dolist (view (emagent--session-views session))
        (let ((kill-buffer-query-functions nil))
          (kill-buffer (emagent--view-buffer view))))
      ;; Killing the last chat closed the session already; this is for
      ;; a session that no chat shows.
      (emagent-acp-session-close session)
      (emagent-sessions-refresh))))

(defun emagent-sessions--when (property command)
  "Return a key binding of COMMAND that is active where PROPERTY is set."
  `(menu-item "" ,command
              :filter ,(lambda (binding) (and (get-text-property (point) property) binding))))

(defvar-keymap emagent-sessions-mode-map
  :doc "Keymap of `emagent-sessions-mode'."
  "RET" #'emagent-sessions-visit
  "n" #'emagent-sessions-next
  "p" #'emagent-sessions-previous
  "g" #'emagent-sessions-refresh
  "c" #'emagent-sessions-cancel
  "k" #'emagent-sessions-close
  "q" #'quit-window
  "a" (emagent-sessions--when 'emagent-permission #'emagent-sessions-allow)
  "r" (emagent-sessions--when 'emagent-permission #'emagent-sessions-reject))

(define-derived-mode emagent-sessions-mode org-mode "emagent sessions"
  "Major mode of the emagent session overview.
The buffer is read-only Org text: \\[org-cycle] folds a heading, and
\\[emagent-sessions-visit] shows the session or the file at point.

\\{emagent-sessions-mode-map}"
  (setq buffer-read-only t)
  (setq-local org-startup-folded 'showall)
  (font-lock-add-keywords
   nil '((emagent--match-icon
          (0 (emagent--icon-face (get-text-property (match-beginning 0) 'emagent-icon))
             prepend)))
   'append)
  (add-hook 'emagent--sessions-changed-hook #'emagent-sessions--sessions-changed)
  (add-hook 'kill-buffer-hook #'emagent-sessions--cleanup nil t))

;;;###autoload
(defun emagent-list-sessions ()
  "Show every live session of every agent connection, by project.
The buffer refreshes when a session changes.  \\<emagent-sessions-mode-map>\
\\[emagent-sessions-visit] shows the session at point."
  (interactive)
  (let ((buffer (get-buffer-create "*emagent sessions*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'emagent-sessions-mode)
        (emagent-sessions-mode))
      (emagent-sessions-refresh nil t))
    (pop-to-buffer buffer)))

(provide 'emagent-sessions)

;;; emagent-sessions.el ends here
