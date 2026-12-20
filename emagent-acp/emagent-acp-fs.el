;;; emagent-acp-fs.el --- fs/* provider for emagent-acp -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The client side of `fs/read_text_file' and `fs/write_text_file'.
;;
;; Reads come from the buffer that visits the file when there is one,
;; so the agent sees unsaved edits.  Writes go through that buffer
;; and save it, so undo and auto-revert work; otherwise they write
;; the file.
;;
;; Every path is checked against the roots of the session (its cwd and
;; additional directories).  A path outside the roots, or a sensitive
;; path inside them, needs approval from `emagent-acp-fs-confirm-function'.
;;
;; Install with:
;;
;;   (emagent-acp-connect ... :request-handlers (emagent-acp-fs-handlers))

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emagent-acp-json)
(require 'emagent-acp-rpc)
(require 'emagent-acp-session)

(defcustom emagent-acp-fs-sensitive-regexps
  '("/\\.git/" "/\\.dir-locals\\(-2\\)?\\.el\\'" "/\\.envrc\\'" "/\\.env\\'"
    "/\\.mcp\\.json\\'" "/\\.vscode/" "/\\.idea/" "/AGENTS\\.md\\'"
    "/\\.[a-z]+/settings[^/]*\\.json\\'")
  "Regexps for paths that control execution or approval.
A write to a matching path asks for approval first, as the ACP
security notes recommend.  The match is on the absolute path."
  :type '(repeat regexp)
  :group 'emagent-acp)

(defcustom emagent-acp-fs-confirm-function #'emagent-acp-fs-yes-or-no
  "Function that approves a risky file operation.
It is called with OPERATION (`read' or `write'), the absolute PATH,
and REASON (`outside-roots' or `sensitive').  Return non-nil to
allow.  It may block; it runs from a timer, not the process filter."
  :type 'function
  :group 'emagent-acp)

(defcustom emagent-acp-fs-max-read-bytes (* 8 1024 1024)
  "Largest file in bytes that `fs/read_text_file' returns."
  :type 'integer
  :group 'emagent-acp)

(defun emagent-acp-fs-yes-or-no (operation path reason)
  "Ask the user to allow OPERATION on PATH for REASON."
  (yes-or-no-p (format "Agent wants to %s %s (%s).  Allow? "
                       operation (abbreviate-file-name path)
                       (if (eq reason 'outside-roots)
                           "outside the session roots"
                         "a file that controls execution"))))

(defun emagent-acp-fs-inside-roots-p (path roots)
  "Return non-nil when the absolute PATH is inside one of ROOTS.
Symbolic links are resolved on both sides, so a link cannot leave
the roots."
  (let ((true (file-truename path)))
    (seq-some (lambda (root)
                (let ((root (file-name-as-directory (file-truename root))))
                  (or (string-prefix-p root true)
                      (equal (file-name-as-directory true) root))))
              roots)))

(defun emagent-acp-fs-sensitive-p (path)
  "Return non-nil when PATH matches `emagent-acp-fs-sensitive-regexps'.
The match ignores case, because many file systems do, and it tests
both the expanded PATH and its true name, so neither \"..\" nor a
symbolic link can hide a sensitive target."
  (let ((case-fold-search t)
        (names (delete-dups (list path (expand-file-name path) (file-truename path)))))
    (seq-some (lambda (name)
                (seq-some (lambda (regexp) (string-match-p regexp name))
                          emagent-acp-fs-sensitive-regexps))
              names)))

(defun emagent-acp-fs-check (session operation path)
  "Check that SESSION may OPERATION the file PATH.
Return nil when allowed, or an error plist."
  (cond
   ((not (and (stringp path) (file-name-absolute-p path)))
    (emagent-acp-rpc-error emagent-acp-rpc-error-invalid-params
                           "Path must be absolute"))
   ((and (not (emagent-acp-fs-inside-roots-p
               path (emagent-acp-session-roots session)))
         (not (funcall emagent-acp-fs-confirm-function operation path
                       'outside-roots)))
    (emagent-acp-rpc-error emagent-acp-rpc-error-invalid-params
                           "Path is outside the session roots"))
   ((and (eq operation 'write)
         (emagent-acp-fs-sensitive-p path)
         (not (funcall emagent-acp-fs-confirm-function operation path
                       'sensitive)))
    (emagent-acp-rpc-error emagent-acp-rpc-error-invalid-params
                           "Write rejected by the user"))))

(defun emagent-acp-fs--lines (text line limit)
  "Return LIMIT lines of TEXT from the 1-based LINE.
A nil LINE or LIMIT means from the start or to the end."
  (if (and (null line) (null limit))
      text
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (forward-line (1- (max 1 (or line 1))))
      (let ((start (point)))
        (if limit (forward-line (max 0 limit)) (goto-char (point-max)))
        (buffer-substring-no-properties start (point))))))

(defun emagent-acp-fs-read (session params)
  "Serve `fs/read_text_file' PARAMS for SESSION.
Return (:result RESULT) or (:error ERROR)."
  (let* ((path (plist-get params :path))
         (line (emagent-acp-json-value (plist-get params :line)))
         (limit (emagent-acp-json-value (plist-get params :limit)))
         (denied (emagent-acp-fs-check session 'read path))
         (buffer (and (not denied) (find-buffer-visiting path))))
    (cond
     (denied (list :error denied))
     (buffer
      (list :result
            (list :content
                  (emagent-acp-fs--lines
                   (with-current-buffer buffer
                     (save-restriction
                       (widen)
                       (buffer-substring-no-properties (point-min) (point-max))))
                   line limit))))
     ((not (file-regular-p path))
      (list :error (emagent-acp-rpc-error emagent-acp-rpc-error-not-found
                                          "File not found" (list :path path))))
     ((> (file-attribute-size (file-attributes path)) emagent-acp-fs-max-read-bytes)
      (list :error (emagent-acp-rpc-error emagent-acp-rpc-error-invalid-params
                                          "File is too large")))
     (t
      (list :result
            (list :content
                  (emagent-acp-fs--lines
                   (with-temp-buffer
                     (let ((coding-system-for-read 'utf-8))
                       (insert-file-contents path))
                     (buffer-string))
                   line limit)))))))

(defun emagent-acp-fs-write (session params)
  "Serve `fs/write_text_file' PARAMS for SESSION.
Return (:result RESULT) or (:error ERROR)."
  (let* ((path (plist-get params :path))
         (content (plist-get params :content))
         (denied (or (emagent-acp-fs-check session 'write path)
                     (unless (stringp content)
                       (emagent-acp-rpc-error emagent-acp-rpc-error-invalid-params
                                              "Content must be a string")))))
    (if denied
        (list :error denied)
      (let ((buffer (find-buffer-visiting path)))
        (if buffer
            (with-current-buffer buffer
              (save-restriction
                (widen)
                ;; Replace in place: keeps markers, undo and point roughly.
                (let ((inhibit-read-only t))
                  (replace-region-contents (point-min) (point-max)
                                           (lambda () content)))
                (save-buffer)))
          (make-directory (file-name-directory path) t)
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region content nil path nil 'silent))))
      (list :result nil))))

(defun emagent-acp-fs--session-or-reply (connection params reply)
  "Return the session of PARAMS on CONNECTION, or answer REPLY with -32002.
Shared by the fs and terminal providers."
  (or (gethash (plist-get params :sessionId) (emagent-acp-connection-sessions connection))
      (progn (funcall reply :error
                      (emagent-acp-rpc-error emagent-acp-rpc-error-not-found
                                             "Unknown session"
                                             (list :sessionId (plist-get params :sessionId))))
             nil)))

(defun emagent-acp-fs--handler (function)
  "Return a request handler that serves FUNCTION for a session."
  (lambda (connection _method params reply)
    (let ((session (emagent-acp-fs--session-or-reply connection params reply)))
      (when session
        (let ((answer (condition-case err
                          (funcall function session params)
                        (file-error
                         (list :error (emagent-acp-rpc-error
                                       emagent-acp-rpc-error-internal
                                       (error-message-string err)))))))
          (apply reply answer))))))

;; This cl-defstruct accessor is invisible to check-declare's source scan.
(declare-function emagent-acp-connection-sessions "emagent-acp" (connection) t)

(defun emagent-acp-fs-handlers ()
  "Return the request handlers plist for the fs provider."
  (list :fs-read (emagent-acp-fs--handler #'emagent-acp-fs-read)
        :fs-write (emagent-acp-fs--handler #'emagent-acp-fs-write)))

(provide 'emagent-acp-fs)

;;; emagent-acp-fs.el ends here
