;;; emagent-herdr-test.el --- Tests of the herdr-core terminal integration -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The herdr-core integration: starting a terminal for a session,
;; leaving alone a session or terminal that already shows it, closing
;; the terminal emagent started, and the async `hc' runner.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'emagent-test-helpers)
(require 'emagent-chat-test-helpers)
(require 'emagent-herdr)

(defvar emagent-herdr-test--entry
  '(:command ("x") :resume-command ("x" "--resume"))
  "A registry entry that names a resume command.")

(defvar emagent-herdr-test--calls nil
  "Arguments of the stubbed `hc' calls in the current test.")

(defun emagent-herdr-test--stub (table)
  "Return a `emagent-herdr--hc' stub answering from TABLE.
TABLE maps a subcommand to (STATUS . OUTPUT).  Calls go to
`emagent-herdr-test--calls'."
  (lambda (_hc args callback)
    (push args emagent-herdr-test--calls)
    (let ((answer (cdr (assoc (car args) table))))
      (funcall callback (car answer) (cdr answer)))))

(defmacro emagent-herdr-test--with (table &rest body)
  "Run BODY with `hc' stubbed by TABLE and fresh owned tables."
  (declare (indent 1))
  `(let ((emagent-herdr-test--calls nil)
         (emagent-herdr--owned (make-hash-table :test 'equal))
         (emagent-herdr--watchers (make-hash-table :test 'equal)))
     (cl-letf (((symbol-function 'executable-find)
                (lambda (name) (and (equal name "hc") "/usr/bin/hc")))
               ((symbol-function 'emagent-agent)
                (lambda (_name) emagent-herdr-test--entry))
               ((symbol-function 'emagent-herdr--hc)
                (emagent-herdr-test--stub ,table)))
       ,@body)))

(defun emagent-herdr-test--call (subcommand)
  "Return the arguments of the first `hc' call of SUBCOMMAND."
  (seq-find (lambda (args) (equal (car args) subcommand))
            emagent-herdr-test--calls))

(ert-deftest emagent-herdr-terminal-name-falls-back-when-agent-is-empty ()
  "A terminal name falls back to emagent and never starts with a dash."
  (should (equal (emagent-herdr--terminal-name "!!!" "abc12345")
                 "emagent-abc12345"))
  (should-not (string-prefix-p "-" (emagent-herdr--terminal-name "-" "abc12345")))
  (should-not (string-prefix-p "-" (emagent-herdr--terminal-name "---" "abc12345"))))

(ert-deftest emagent-herdr-ensure-starts-a-terminal ()
  "A session without a terminal gets one named after the agent and the id."
  (emagent-test-with-chat chat
    (emagent-herdr-test--with '(("ls" . (0 . "{\"terminals\":[]}"))
                                ("run" . (0 . "{\"address\":\"t5\"}")))
      (emagent-herdr--ensure (emagent-test-chat-session chat))
      (let ((call (emagent-herdr-test--call "run")))
        (should call)
        (should (equal (seq-take call 5)
                       '("run" "--bg" "--json" "--name" "fake-s1")))
        (should (member "--cwd" call))
        (should (member "--resume" call))
        (should (equal (car (last call)) "s1")))
      (should (equal (gethash "s1" emagent-herdr--owned) "t5")))))

(ert-deftest emagent-herdr-ensure-reuses-own-terminal ()
  "A live terminal with the same argv is adopted, not started again."
  (emagent-test-with-chat chat
    (emagent-herdr-test--with
        '(("ls" . (0 . "{\"terminals\":[{\"name\":\"fake-s1\"}]}"))
          ("get" . (0 . "{\"argv\":[\"x\",\"--resume\",\"s1\"]}")))
      (emagent-herdr--ensure (emagent-test-chat-session chat))
      (should-not (emagent-herdr-test--call "run"))
      (should (equal (gethash "s1" emagent-herdr--owned) "fake-s1")))))

(ert-deftest emagent-herdr-ensure-leaves-foreign-terminal-alone ()
  "A terminal with another argv is left alone."
  (emagent-test-with-chat chat
    (emagent-herdr-test--with
        '(("ls" . (0 . "{\"terminals\":[{\"name\":\"fake-s1\"}]}"))
          ("get" . (0 . "{\"argv\":[\"other\"]}")))
      (emagent-herdr--ensure (emagent-test-chat-session chat))
      (should-not (emagent-herdr-test--call "run"))
      (should-not (gethash "s1" emagent-herdr--owned)))))

(ert-deftest emagent-herdr-ensure-skips-a-session-already-in-a-terminal ()
  "A session a terminal process already shows is not duplicated."
  (let* ((file (make-temp-file "emagent-herdr-sessions" nil ".json"))
         (emagent-herdr-test--entry
          (list :command '("x") :resume-command '("x" "--resume")
                :open-sessions-file file)))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert (format "[{\"session_id\":\"s1\",\"pid\":%d}]" (emacs-pid))))
          (emagent-test-with-chat chat
            (emagent-herdr-test--with nil
              (emagent-herdr--ensure (emagent-test-chat-session chat))
              (should-not emagent-herdr-test--calls)
              (should-not (gethash "s1" emagent-herdr--owned)))))
      (delete-file file))))

(ert-deftest emagent-herdr-ensure-rejects-an-unsafe-session-id ()
  "A session id starting with a dash never becomes a command flag."
  (emagent-test-with-chat chat
    (let ((session (emagent-test-chat-session chat)))
      (setf (emagent-acp-session-id session) "-rf")
      (emagent-herdr-test--with nil
        (emagent-herdr--ensure session)
        (should-not emagent-herdr-test--calls)
        (should-not (gethash "-rf" emagent-herdr--owned))))))

(ert-deftest emagent-herdr-close-kills-the-reported-address ()
  "Closing a terminal uses the address `hc run' reported, if any."
  (emagent-test-with-chat chat
    (emagent-herdr-test--with '(("kill" . (0)))
      (puthash "s1" "t5" emagent-herdr--owned)
      (emagent-herdr--close (emagent-test-chat-session chat))
      (should (equal (emagent-herdr-test--call "kill") '("kill" "t5")))
      (should-not (gethash "s1" emagent-herdr--owned)))))

(ert-deftest emagent-herdr-session-closed-hook-closes-only-when-idle-and-last ()
  "The closed hook closes the terminal of the last chat when the session is idle."
  (emagent-test-with-chat chat
    (let ((view (emagent-test-chat-view chat))
          (session (emagent-test-chat-session chat)))
      (emagent-herdr-test--with '(("kill" . (0)))
        (puthash "s1" "t5" emagent-herdr--owned)
        (setf (emagent-acp-session-state session) 'prompting)
        (emagent-herdr--session-closed view)
        (should-not (emagent-herdr-test--call "kill"))
        (setf (emagent-acp-session-state session) 'idle)
        (emagent-herdr--session-closed view)
        (should (equal (emagent-herdr-test--call "kill") '("kill" "t5")))))))

(ert-deftest emagent-herdr-watcher-closes-when-the-session-closes ()
  "A terminal kept for a busy session closes when the session closes."
  (emagent-test-with-chat chat
    (let ((session (emagent-test-chat-session chat)))
      (emagent-herdr-test--with '(("kill" . (0)))
        (puthash "s1" "t5" emagent-herdr--owned)
        (emagent-herdr--watch session)
        (setf (emagent-acp-session-state session) 'closed)
        (emagent-acp--notify session (list :type 'state))
        (should (equal (emagent-herdr-test--call "kill") '("kill" "t5")))
        (should-not (gethash "s1" emagent-herdr--watchers))))))

(ert-deftest emagent-herdr-mode-toggles-its-hooks ()
  "The mode adds and removes its hooks; loading the file adds none."
  (unwind-protect
      (progn
        (when emagent-herdr-mode (emagent-herdr-mode -1))
        (should-not (memq #'emagent-herdr--session-created
                          emagent-session-created-functions))
        (emagent-herdr-mode 1)
        (should (memq #'emagent-herdr--session-created
                      emagent-session-created-functions))
        (should (memq #'emagent-herdr--session-closed
                      emagent-session-closed-functions)))
    (emagent-herdr-mode -1)
    (should-not (memq #'emagent-herdr--session-created
                      emagent-session-created-functions))
    (should-not (memq #'emagent-herdr--session-closed
                      emagent-session-closed-functions))))

(ert-deftest emagent-herdr-hc-runs-asynchronously ()
  "The hc runner starts a process and calls back on exit with its output."
  (let* ((script (make-temp-file "emagent-herdr-hc" nil ".sh"))
         (result nil))
    (unwind-protect
        (progn
          (with-temp-file script
            (insert "#!/bin/sh\nprintf '%s' '{\"terminals\":[]}'\n"))
          (set-file-modes script #o755)
          (emagent-herdr--hc script '("ls" "--json")
                             (lambda (status output)
                               (setq result (cons status output))))
          (should (emagent-test-wait (lambda () result)))
          (should (equal (car result) 0))
          (should (equal (cdr result) "{\"terminals\":[]}")))
      (when (file-exists-p script) (delete-file script)))))

(provide 'emagent-herdr-test)

;;; emagent-herdr-test.el ends here
