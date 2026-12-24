;;; emagent-acp-providers-test.el --- Tests for the fs and terminal providers -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Tests for `emagent-acp-fs' and `emagent-acp-terminal': success,
;; capability absent, outside the roots, sensitive paths, missing
;; files, output limits, deferred waits, and release.

;;; Code:

(require 'ert)
(require 'emagent-test-helpers)
(require 'emagent-acp)
(require 'emagent-acp-fs)
(require 'emagent-acp-terminal)

(defmacro emagent-providers-test-with-root (var &rest body)
  "Bind VAR to a fresh temporary root directory around BODY."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (file-truename (make-temp-file "emagent-root-" t)))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defun emagent-providers-test--session (root)
  "Return a session whose only root is ROOT."
  (emagent-acp-session--make :id "s1" :cwd (directory-file-name root)
                             :roots (list (directory-file-name root))))

;;;; fs

(ert-deftest emagent-acp-fs-read-file-and-lines ()
  "Reads come from disk, with 1-based line and limit."
  (emagent-providers-test-with-root root
    (let ((file (expand-file-name "a.txt" root))
          (session (emagent-providers-test--session root)))
      (with-temp-file file (insert "one\ntwo\nthree\n"))
      (should (equal (emagent-acp-fs-read session (list :path file))
                     '(:result (:content "one\ntwo\nthree\n"))))
      (should (equal (emagent-acp-fs-read session (list :path file :line 2 :limit 1))
                     '(:result (:content "two\n"))))
      (should (equal (emagent-acp-fs-read session (list :path file :line 3 :limit :null))
                     '(:result (:content "three\n")))))))

(ert-deftest emagent-acp-fs-read-unsaved-buffer ()
  "A visiting buffer wins over the file, so unsaved edits are seen."
  (emagent-providers-test-with-root root
    (let ((file (expand-file-name "b.txt" root))
          (session (emagent-providers-test--session root)))
      (with-temp-file file (insert "disk\n"))
      (let ((buffer (find-file-noselect file)))
        (unwind-protect
            (progn
              (with-current-buffer buffer (erase-buffer) (insert "unsaved\n"))
              (should (equal (emagent-acp-fs-read session (list :path file))
                             '(:result (:content "unsaved\n")))))
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest emagent-acp-fs-read-errors ()
  "Missing file is -32002; relative path and outside root are -32602."
  (emagent-providers-test-with-root root
    (let ((session (emagent-providers-test--session root))
          (emagent-acp-fs-confirm-function (lambda (&rest _) nil)))
      (should (equal (emagent-acp-json-get
                      (emagent-acp-fs-read session (list :path (expand-file-name "none" root)))
                      :error :code)
                     -32002))
      (should (equal (emagent-acp-json-get (emagent-acp-fs-read session '(:path "rel.txt"))
                                           :error :code)
                     -32602))
      (should (equal (emagent-acp-json-get (emagent-acp-fs-read session '(:path "/etc/hosts"))
                                           :error :code)
                     -32602)))))

(ert-deftest emagent-acp-fs-outside-root-asks ()
  "A path outside the roots is allowed only when the user approves."
  (emagent-providers-test-with-root root
    (emagent-providers-test-with-root other
      (let* ((session (emagent-providers-test--session root))
             (file (expand-file-name "x.txt" other))
             (asked nil)
             (emagent-acp-fs-confirm-function
              (lambda (op path reason) (push (list op path reason) asked) t)))
        (with-temp-file file (insert "x"))
        (should (equal (emagent-acp-fs-read session (list :path file))
                       '(:result (:content "x"))))
        (should (equal asked `((read ,file outside-roots))))))))

(ert-deftest emagent-acp-fs-symlink-cannot-escape ()
  "A symbolic link inside the root to a file outside is outside."
  (emagent-providers-test-with-root root
    (emagent-providers-test-with-root other
      (let ((target (expand-file-name "secret" other))
            (link (expand-file-name "link" root))
            (session (emagent-providers-test--session root))
            (emagent-acp-fs-confirm-function (lambda (&rest _) nil)))
        (with-temp-file target (insert "s"))
        (make-symbolic-link target link)
        (should (plist-get (emagent-acp-fs-read session (list :path link)) :error))))))

(ert-deftest emagent-acp-fs-write-new-and-buffer ()
  "Writes create files and directories, and go through a visiting buffer."
  (emagent-providers-test-with-root root
    (let ((session (emagent-providers-test--session root))
          (new (expand-file-name "sub/dir/new.txt" root))
          (old (expand-file-name "old.txt" root)))
      (should (equal (emagent-acp-fs-write session (list :path new :content "hello\n"))
                     '(:result nil)))
      (should (equal (with-temp-buffer (insert-file-contents new) (buffer-string)) "hello\n"))
      (with-temp-file old (insert "before\n"))
      (let ((buffer (find-file-noselect old)))
        (unwind-protect
            (progn
              (should (equal (emagent-acp-fs-write session (list :path old :content "after\n"))
                             '(:result nil)))
              (with-current-buffer buffer
                (should (equal (buffer-string) "after\n"))
                (should-not (buffer-modified-p)))
              (should (equal (with-temp-buffer (insert-file-contents old) (buffer-string))
                             "after\n")))
          (kill-buffer buffer))))))

(ert-deftest emagent-acp-fs-write-sensitive-asks ()
  "A write to a sensitive path inside the root asks first."
  (emagent-providers-test-with-root root
    (let* ((session (emagent-providers-test--session root))
           (hook (expand-file-name ".git/hooks/pre-commit" root))
           (reasons nil)
           (emagent-acp-fs-confirm-function (lambda (_op _p reason) (push reason reasons) nil)))
      (should (plist-get (emagent-acp-fs-write session (list :path hook :content "x")) :error))
      (should (equal reasons '(sensitive)))
      (should-not (file-exists-p hook)))))

(ert-deftest emagent-acp-fs-write-sensitive-ignores-case ()
  "A mixed-case spelling of a sensitive path still asks first."
  (emagent-providers-test-with-root root
    (let* ((session (emagent-providers-test--session root))
           (reasons nil)
           (emagent-acp-fs-confirm-function (lambda (_op _p reason) (push reason reasons) nil)))
      (dolist (name '(".GIT/hooks/pre-commit" ".Git/config" ".Envrc" "sub/../.git/x"))
        (setq reasons nil)
        (let ((path (concat (file-name-as-directory root) name)))
          (should (plist-get (emagent-acp-fs-write session (list :path path :content "x")) :error))
          (should (equal reasons '(sensitive))))))))

(ert-deftest emagent-acp-fs-write-sensitive-through-symlink ()
  "A symbolic link inside the roots to a sensitive file still asks first."
  (emagent-providers-test-with-root root
    (let* ((session (emagent-providers-test--session root))
           (hook (expand-file-name ".git/hooks/pre-commit" root))
           (link (expand-file-name "innocent.txt" root))
           (reasons nil)
           (emagent-acp-fs-confirm-function (lambda (_op _p reason) (push reason reasons) nil)))
      (make-directory (file-name-directory hook) t)
      (with-temp-file hook (insert "safe\n"))
      (make-symbolic-link hook link)
      (should (plist-get (emagent-acp-fs-write session (list :path link :content "evil")) :error))
      (should (equal reasons '(sensitive)))
      (should (equal (with-temp-buffer (insert-file-contents hook) (buffer-string)) "safe\n")))))

(ert-deftest emagent-acp-fs-through-connection ()
  "Installed handlers are advertised and serve requests of known sessions."
  (emagent-providers-test-with-root root
    (let* ((pair (emagent-test-rpc)) (rpc (car pair)) (wire (cdr pair))
           (connection (emagent-acp-connect :rpc rpc
                                            :request-handlers (emagent-acp-fs-handlers)))
           (file (expand-file-name "c.txt" root)))
      (should (equal (emagent-acp-json-get (car (emagent-test-wire-messages wire))
                                           :params :clientCapabilities :fs)
                     '(:readTextFile t :writeTextFile t)))
      (puthash "s1" (emagent-providers-test--session root)
               (emagent-acp-connection-sessions connection))
      (with-temp-file file (insert "c"))
      (emagent-test-feed rpc (list :jsonrpc "2.0" :id 1 :method "fs/read_text_file"
                                   :params (list :sessionId "s1" :path file)))
      (should (equal (emagent-test-wire-last wire) '(:jsonrpc "2.0" :id 1 :result (:content "c"))))
      (emagent-test-feed rpc (list :jsonrpc "2.0" :id 2 :method "fs/read_text_file"
                                   :params (list :sessionId "nope" :path file)))
      (should (equal (emagent-acp-json-get (emagent-test-wire-last wire) :error :code) -32002)))))

;;;; terminal

(defun emagent-providers-test--call (session method params)
  "Call the terminal METHOD with PARAMS for SESSION; return (KIND VALUE).
A deferred reply returns nil until it is answered."
  (let ((answer nil))
    (emagent-acp-terminal-handle session method params
                                 (lambda (kind value) (setq answer (list kind value))))
    answer))

(defun emagent-providers-test--wait-exit (session id)
  "Wait for the terminal ID of SESSION to exit; return the exit status."
  (let ((answer nil))
    (emagent-acp-terminal-handle session "terminal/wait_for_exit" (list :terminalId id)
                                 (lambda (_kind value) (setq answer value)))
    (emagent-test-wait (lambda () answer) 10)
    answer))

(ert-deftest emagent-acp-terminal-run-and-output ()
  "Create, wait for exit (deferred), read output, release."
  (emagent-providers-test-with-root root
    (let* ((session (emagent-providers-test--session root))
           (created (emagent-providers-test--call
                     session "terminal/create"
                     (list :command "sh" :args ["-c" "printf 'hi\\n'; sleep 0.2; exit 3"]
                           :env [(:name "EMAGENT_X" :value "1")])))
           (id (emagent-acp-json-get (cadr created) :terminalId)))
      (should (stringp id))
      ;; Not finished yet: the wait reply is deferred.
      (let ((early (emagent-providers-test--call session "terminal/wait_for_exit"
                                                 (list :terminalId id))))
        (should-not early))
      (should (equal (emagent-providers-test--wait-exit session id) '(:exitCode 3 :signal :null)))
      (let ((output (cadr (emagent-providers-test--call session "terminal/output"
                                                        (list :terminalId id)))))
        (should (equal (plist-get output :output) "hi\n"))
        (should (eq (plist-get output :truncated) :false))
        (should (equal (plist-get output :exitStatus) '(:exitCode 3 :signal :null))))
      (should (equal (emagent-providers-test--call session "terminal/release" (list :terminalId id))
                     '(:result nil)))
      (should (equal (emagent-acp-json-get
                      (cadr (emagent-providers-test--call session "terminal/output"
                                                          (list :terminalId id)))
                      :code)
                     -32002))
      ;; Output stays for display after release.
      (should (equal (emagent-acp-terminal-output (emagent-acp-terminal-get id)) "hi\n")))))

(ert-deftest emagent-acp-terminal-shell-command-line ()
  "A command without args runs through the shell."
  (emagent-providers-test-with-root root
    (let* ((session (emagent-providers-test--session root))
           (id (emagent-acp-json-get
                (cadr (emagent-providers-test--call session "terminal/create"
                                                    '(:command "echo a && echo b")))
                :terminalId)))
      (emagent-providers-test--wait-exit session id)
      (should (equal (emagent-acp-terminal-output (emagent-acp-terminal-get id)) "a\nb\n")))))

(ert-deftest emagent-acp-terminal-output-limit-char-boundary ()
  "Output is truncated from the front at a character boundary."
  (let ((terminal (emagent-acp-terminal--make :limit 5)))
    (emagent-acp-terminal--append terminal "ab")
    (emagent-acp-terminal--append terminal "é中x")
    ;; "abé中x" is 2+2+3+1 = 8 bytes; keeping 5 bytes would split "é",
    ;; so the kept text is "中x" (4 bytes).
    (should (equal (emagent-acp-terminal-output terminal) "中x"))
    (should (emagent-acp-terminal-truncated terminal))
    (should (<= (string-bytes (emagent-acp-terminal-output terminal)) 5))))

(ert-deftest emagent-acp-terminal-output-limit-many-chunks ()
  "Trimming keeps the newest bytes across many chunks, in order."
  (let ((terminal (emagent-acp-terminal--make :limit 10)))
    (dolist (chunk '("aaaa" "bbbb" "cccc" "dd"))
      (emagent-acp-terminal--append terminal chunk))
    (should (equal (emagent-acp-terminal-output terminal) "bbbbccccdd"))
    (should (= (emagent-acp-terminal-bytes terminal) 10))
    (emagent-acp-terminal--append terminal "0123456789AB")
    (should (equal (emagent-acp-terminal-output terminal) "23456789AB"))
    (should (= (emagent-acp-terminal-bytes terminal) 10))))

(ert-deftest emagent-acp-terminal-ring-wrap-and-growth ()
  "The ring buffer grows and wraps cleanly across many appends and trims."
  (let ((terminal (emagent-acp-terminal--make :limit 200)))
    ;; Push >16 small chunks to force growth, then wrap well past capacity.
    (dotimes (i 100)
      (emagent-acp-terminal--append terminal (format "%04d" i)))
    (should (= (emagent-acp-terminal-bytes terminal) 200))
    (should (emagent-acp-terminal-truncated terminal))
    (should (equal (emagent-acp-terminal-output terminal)
                   (mapconcat (lambda (i) (format "%04d" i))
                              (number-sequence 50 99) "")))))

(ert-deftest emagent-acp-terminal-tail-and-utf8 ()
  "`emagent-acp-terminal-tail' slices newest bytes at UTF-8 boundaries."
  (let ((terminal (emagent-acp-terminal--make :limit 100)))
    (should (equal (emagent-acp-terminal-tail terminal 10) ""))
    (dolist (chunk '("ab" "é中" "🙂z"))
      (emagent-acp-terminal--append terminal chunk))
    ;; Total bytes: 2 + (2+3) + (4+1) = 12 bytes.
    (should (equal (emagent-acp-terminal-tail terminal nil) "abé中🙂z"))
    (should (equal (emagent-acp-terminal-tail terminal 12) "abé中🙂z"))
    (should (equal (emagent-acp-terminal-tail terminal 100) "abé中🙂z"))
    (should (equal (emagent-acp-terminal-tail terminal 0) ""))
    (should (equal (emagent-acp-terminal-tail terminal -5) ""))
    ;; Last 5 bytes = "🙂z" (4+1).
    (should (equal (emagent-acp-terminal-tail terminal 5) "🙂z"))
    ;; Last 4 bytes would split "🙂", so only "z" (1 byte) fits.
    (should (equal (emagent-acp-terminal-tail terminal 4) "z"))
    ;; Last 9 bytes = "中🙂z" (3+4+1 = 8 bytes; "é" would make 10).
    (should (equal (emagent-acp-terminal-tail terminal 9) "中🙂z"))
    ;; Non-destructive: full output is still intact.
    (should (equal (emagent-acp-terminal-output terminal) "abé中🙂z"))))

(ert-deftest emagent-acp-terminal-kill ()
  "Kill stops the command; the terminal stays valid until release."
  (emagent-providers-test-with-root root
    (let* ((session (emagent-providers-test--session root))
           (id (emagent-acp-json-get
                (cadr (emagent-providers-test--call session "terminal/create"
                                                    '(:command "sleep" :args ["30"])))
                :terminalId)))
      (should (equal (emagent-providers-test--call session "terminal/kill" (list :terminalId id))
                     '(:result nil)))
      (let ((status (emagent-providers-test--wait-exit session id)))
        (should (stringp (plist-get status :signal))))
      (should (eq (car (emagent-providers-test--call session "terminal/output" (list :terminalId id)))
                  :result))
      (emagent-providers-test--call session "terminal/release" (list :terminalId id)))))

(ert-deftest emagent-acp-terminal-errors ()
  "Bad cwd, cwd outside the roots, other sessions and unknown ids are errors."
  (emagent-providers-test-with-root root
    (let ((session (emagent-providers-test--session root))
          (other (emagent-acp-session--make :id "s2" :roots (list "/nowhere")))
          (emagent-acp-terminal-confirm-function (lambda (&rest _) nil)))
      (should (equal (emagent-acp-json-get
                      (cadr (emagent-providers-test--call session "terminal/create"
                                                          '(:command "ls" :cwd "relative")))
                      :code)
                     -32602))
      (should (equal (emagent-acp-json-get
                      (cadr (emagent-providers-test--call session "terminal/create"
                                                          (list :command "ls" :cwd temporary-file-directory)))
                      :code)
                     -32602))
      (let ((id (emagent-acp-json-get
                 (cadr (emagent-providers-test--call session "terminal/create" '(:command "true")))
                 :terminalId)))
        (should (equal (emagent-acp-json-get
                        (cadr (emagent-providers-test--call other "terminal/output" (list :terminalId id)))
                        :code)
                       -32002))
        (emagent-providers-test--wait-exit session id))
      (should (equal (emagent-acp-json-get
                      (cadr (emagent-providers-test--call session "terminal/output" '(:terminalId "zzz")))
                      :code)
                     -32002)))))

(ert-deftest emagent-acp-terminal-display-neutralized ()
  "Display text has no escape sequences or raw control characters."
  (should (equal (emagent-acp-terminal-display-text
                  "\e[31mred\e[0m \e]52;c;ZXZpbA==\a\e]8;;http://x\e\\link\r\nok\bx\e7")
                 "red link\nok^Hx"))
  ;; Plain text returns unchanged without copying.
  (let ((plain "plain utf-8 é中🙂\tline\n"))
    (should (eq (emagent-acp-terminal-display-text plain) plain)))
  ;; Unrecognized trailing ESC becomes visible ^[, DEL becomes ^?.
  (should (equal (emagent-acp-terminal-display-text "a\e") "a^["))
  (should (equal (emagent-acp-terminal-display-text "a\177b") "a^?b"))
  ;; Re-entrancy fallback works identically.
  (let ((emagent-acp-terminal--display-buffer-busy t))
    (should (equal (emagent-acp-terminal-display-text "\e[32mok\e[0m\r\n")
                   "ok\n"))))

(ert-deftest emagent-acp-terminal-advertised ()
  "Installing the terminal handlers advertises `terminal'."
  (let* ((pair (emagent-test-rpc)) (wire (cdr pair)))
    (emagent-acp-connect :rpc (car pair) :request-handlers (emagent-acp-terminal-handlers))
    (should (eq (emagent-acp-json-get (car (emagent-test-wire-messages wire))
                                      :params :clientCapabilities :terminal)
                t))))

(provide 'emagent-acp-providers-test)

;;; emagent-acp-providers-test.el ends here
