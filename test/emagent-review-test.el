;;; emagent-review-test.el --- Tests for emagent-review and emagent-refine -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Diff review with a temporary index and `emagent-diff-mode',
;; transcript review, side panes, export, attachments, region chat and
;; refine.

;;; Code:

(require 'ert)
(require 'emagent-test-helpers)
(require 'emagent-chat-test-helpers)
(require 'emagent-review)
(require 'emagent-refine)

(defmacro emagent-review-test-with-repo (var &rest body)
  "Bind VAR to a temporary Git repository with one commit around BODY."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (file-truename (make-temp-file "emagent-repo-" t)))))
     (unwind-protect
         (let ((default-directory ,var)
               (process-environment (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                                              "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t"
                                              "GIT_CONFIG_GLOBAL=/dev/null")
                                            process-environment)))
           (call-process "git" nil nil nil "init" "-q")
           (with-temp-file "a.txt" (insert "one\ntwo\n"))
           (call-process "git" nil nil nil "add" "a.txt")
           (call-process "git" nil nil nil "commit" "-q" "-m" "init")
           ,@body)
       (delete-directory ,var t))))

(defun emagent-review-test--text (request)
  "Return the text of the first prompt block of the session/prompt REQUEST."
  (plist-get (aref (emagent-acp-json-get request :params :prompt) 0) :text))

(defun emagent-review-test--last-text (chat)
  "Return the first prompt text of the last request of CHAT."
  (emagent-review-test--text (emagent-test-wire-last (emagent-test-chat-wire chat))))

(defun emagent-review-test--chat-in (directory)
  "Return a chat whose view directory is DIRECTORY."
  (let ((chat (emagent-test-chat)))
    (setf (emagent--view-directory (emagent-test-chat-view chat)) (directory-file-name directory))
    chat))

(defun emagent-review-test--turn (chat prompt answer)
  "Run a turn of CHAT with PROMPT and the agent ANSWER."
  (emagent-test--prompt chat prompt)
  (emagent-test--say chat answer)
  (emagent-test--end-turn chat))

(defmacro emagent-review-test-with-chat (var &rest body)
  "Bind VAR to a chat around BODY, with no side panes after turns."
  (declare (indent 1))
  `(let ((emagent-turn-end-functions nil))
     (emagent-test-with-chat ,var ,@body)))

;;;; Diff

(ert-deftest emagent-git-diff-keeps-real-index ()
  "The diff has changed and untracked files; the real index is not changed."
  (emagent-review-test-with-repo repo
    (with-temp-file "a.txt" (insert "one\nTWO\n"))
    (with-temp-file "new.txt" (insert "fresh\n"))
    (let ((before (with-temp-buffer (insert-file-contents-literally ".git/index") (buffer-string)))
          (diff (emagent-git-diff repo)))
      (should (string-search "-two\n+TWO" diff))
      (should (string-search "+++ b/new.txt" diff))
      (should (string-search "+fresh" diff))
      (should (equal before (with-temp-buffer (insert-file-contents-literally ".git/index")
                                              (buffer-string))))
      (should (equal (string-trim (shell-command-to-string "git status --porcelain"))
                     "M a.txt\n?? new.txt")))))

(ert-deftest emagent-git-diff-sees-racily-clean-change ()
  "A same-size change in the second of the last index write is in the diff.
Git finds such a change only when the index keeps its own time, so
the copy of the index must keep it too."
  (emagent-review-test-with-repo repo
    (let ((past (time-subtract (current-time) 100)))
      ;; Stage a.txt with a time in the past, then change it to text
      ;; of the same size with the same time.
      (set-file-times "a.txt" past)
      (call-process "git" nil nil nil "add" "a.txt")
      (with-temp-file "a.txt" (insert "ONE\nTWO\n"))
      (set-file-times "a.txt" past)
      (set-file-times ".git/index" past)
      (should (string-search "+ONE" (or (emagent-git-diff repo) ""))))))

(ert-deftest emagent-git-diff-outside-git ()
  "Outside a Git working tree the diff is nil."
  (let ((dir (make-temp-file "emagent-nogit-" t)))
    (unwind-protect
        (let ((process-environment (cons (concat "GIT_CEILING_DIRECTORIES="
                                                 (file-name-directory (directory-file-name dir)))
                                         process-environment)))
          (should-not (emagent-git-diff dir)))
      (delete-directory dir t))))

(ert-deftest emagent-diff-review-is-diff-mode ()
  "The diff review is an editable `diff-mode' buffer with `emagent-diff-mode'."
  (emagent-review-test-with-repo repo
    (with-temp-file "a.txt" (insert "changed\n"))
    (emagent-review-test-with-chat chat
      (setf (emagent--view-directory (emagent-test-chat-view chat)) (directory-file-name repo))
      (let ((buffer (save-window-excursion
                      (emagent-diff-review (emagent-test-chat-view chat))
                      (current-buffer))))
        (unwind-protect
            (with-current-buffer buffer
              (should (eq major-mode 'diff-mode))
              (should emagent-diff-mode)
              (should-not buffer-read-only)
              (should (eq emagent-review--view (emagent-test-chat-view chat)))
              (should (string-prefix-p "diff --git" (buffer-string)))
              (should (string-search "+changed" (buffer-string))))
          (kill-buffer buffer))))))

(ert-deftest emagent-diff-review-send-and-hunk ()
  "C-c C-c sends the commented diff; C-c C-o sends one hunk with its header."
  (emagent-review-test-with-repo repo
    (with-temp-file "a.txt" (insert "one\nTWO\n"))
    (emagent-review-test-with-chat chat
      (setf (emagent--view-directory (emagent-test-chat-view chat)) (directory-file-name repo))
      (let ((buffer (save-window-excursion
                      (emagent-diff-review (emagent-test-chat-view chat))
                      (current-buffer))))
        (unwind-protect
            (progn
              (with-current-buffer buffer
                (should (eq (key-binding (kbd "C-c C-o")) #'emagent-diff-send-hunk))
                (should-not (keymap-lookup emagent-diff-mode-map "C-c C-h"))
                (goto-char (point-min))
                (search-forward "+TWO")
                (save-window-excursion (emagent-diff-send-hunk)))
              (let ((text (emagent-review-test--last-text chat)))
                (should (string-search "# Hunk\n```\n--- a/a.txt\n+++ b/a.txt\n@@ " text))
                (should (string-search "+TWO" text))
                (should-not (string-search "# Instructions" text)))
              (emagent-test--end-turn chat)
              (with-current-buffer buffer
                (should (eq (key-binding (kbd "C-c C-c")) #'emagent-diff-send))
                (goto-char (point-max))
                (insert "Please use lower case.\n")
                (save-window-excursion (emagent-diff-send)))
              ;; The diff buffer stays, like any diff-mode buffer.
              (should (buffer-live-p buffer))
              (let ((text (emagent-review-test--last-text chat)))
                (should (string-prefix-p "# Goal\nAddress the review comments" text))
                (should (string-search "Please use lower case." text))))
          (kill-buffer buffer))))))

(ert-deftest emagent-diff-mode-in-any-diff-buffer ()
  "The minor mode sends any diff-mode buffer to the only chat."
  (emagent-review-test-with-chat chat
    (let ((emagent--connections (list (emagent-test-chat-connection chat))))
      (with-temp-buffer
        (insert "--- a/x\n+++ b/x\n@@ -1 +1 @@\n-a\n+b\n")
        (diff-mode)
        (emagent-diff-mode 1)
        (save-window-excursion (emagent-diff-send)))
      (should (string-search "+b" (emagent-review-test--last-text chat))))))

;;;; Transcript and export

(ert-deftest emagent-transcript-shows-only-latest-turn ()
  "The transcript pane shows only the latest turn.
Tool calls and thoughts are left out; Markdown is converted."
  (emagent-review-test-with-chat chat
    (emagent-review-test--turn chat "first" "old answer\n")
    (emagent-test--prompt chat "second")
    (emagent-test--say chat "hmm\n" "agent_thought_chunk")
    (emagent-test--update chat :sessionUpdate "tool_call" :toolCallId "t" :title "ls" :status "completed")
    (emagent-test--say chat "new **answer**\n")
    (emagent-test--end-turn chat)
    (let* ((message-text (symbol-function 'emagent-acp-message-text))
           (read-messages nil)
           (buffer (cl-letf (((symbol-function 'emagent-acp-message-text)
                              (lambda (message)
                                (let ((text (funcall message-text message)))
                                  (push text read-messages)
                                  text))))
                     (save-window-excursion
                       (emagent-transcript-review (emagent-test-chat-view chat))
                       (current-buffer)))))
      (unwind-protect
          (with-current-buffer buffer
            (should (equal (nreverse read-messages) '("second" "new **answer**\n")))
            (should (derived-mode-p 'emagent-transcript-review-mode))
            (should-not buffer-read-only)
            (should (string-suffix-p "* You\nsecond\n* Assistant\nnew *answer*\n" (buffer-string)))
            (should-not (string-search "old answer" (buffer-string)))
            (should-not (string-search "hmm" (buffer-string)))
            (should-not (string-search "ls" (buffer-string))))
        (kill-buffer buffer)))))

(ert-deftest emagent-transcript-review-sends-feedback ()
  "Transcript review sends the edited feedback."
  (emagent-review-test-with-chat chat
    (emagent-review-test--turn chat "question" "answer\n")
    (let ((buffer (save-window-excursion
                    (emagent-transcript-review (emagent-test-chat-view chat))
                    (current-buffer))))
      (with-current-buffer buffer
        (goto-char (point-max))
        (insert "Please adjust this.")
        (save-window-excursion (emagent-transcript-send)))
      (kill-buffer buffer)
      (should (string-search "Please adjust this."
                             (emagent-review-test--last-text chat))))))

(ert-deftest emagent-export-org-whole-conversation ()
  "Export has every turn under Conversation, headings demoted."
  (emagent-review-test-with-chat chat
    (emagent-review-test--turn chat "one" "# Title\nfirst\n")
    (emagent-review-test--turn chat "two" "second\n")
    (let ((buffer (save-window-excursion
                    (emagent-export-org (emagent-test-chat-view chat))
                    (current-buffer))))
      (unwind-protect
          (with-current-buffer buffer
            (should (derived-mode-p 'org-mode))
            (should (string-search
                     "* Conversation\n** You\none\n** Assistant\n*** Title\nfirst\n** You\ntwo\n** Assistant\nsecond\n"
                     (buffer-string))))
        (kill-buffer buffer)))))

(ert-deftest emagent-export-org-skips-echoed-prompts ()
  "Export shows the prompt once when the agent echoes it back."
  (cl-letf (((symbol-function 'emagent-agent)
             (lambda (name) (and (equal name "fake") (list :echoes-prompt t)))))
    (emagent-test-with-chat chat
      (emagent-test--prompt chat "hello")
      (emagent-test--update chat :sessionUpdate "user_message_chunk"
                            :content (list :type "text" :text "hello"))
      (emagent-test--say chat "answer\n")
      (emagent-test--end-turn chat)
      (let ((buffer (save-window-excursion
                      (emagent-export-org (emagent-test-chat-view chat))
                      (current-buffer))))
        (unwind-protect
            (with-current-buffer buffer
              (should (string-search "** You\nhello\n** Assistant\nanswer\n"
                                     (buffer-string)))
              (goto-char (point-min))
              (should (= (how-many "^\\*\\* You") 1)))
          (kill-buffer buffer))))))

;;;; Handoff

;; A handoff is a plain text block, which every agent must accept, so
;; there is no capability-absent path to test.

(defmacro emagent-review-test-with-handoff-chats (vars &rest body)
  "Bind the chats in VARS around BODY, all in one directory.
`emagent--all-views' lists them in the order of VARS, and
`emagent-agents' has the agents A and B."
  (declare (indent 1))
  (let ((form `(let ((emagent-agents '(("A" :command ("a")) ("B" :command ("b"))))
                     (emagent--connections nil))
                 (cl-letf (((symbol-function 'emagent--all-views)
                            (lambda () (list ,@(mapcar (lambda (v) `(emagent-test-chat-view ,v))
                                                       vars)))))
                   ,@body))))
    (dolist (var (reverse vars) form)
      (setq form `(emagent-review-test-with-chat ,var ,form)))))

(defun emagent-review-test--start-handoff (source label)
  "Run `emagent-handoff' for the chat SOURCE, choosing LABEL; return its buffer."
  (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) label)))
    (save-window-excursion
      (emagent-handoff (emagent-test-chat-view source))
      (current-buffer))))

(defun emagent-review-test--send-new (source target label &optional text)
  "Hand SOURCE off to the new session LABEL, with TARGET as the new chat.
`emagent-start' is stubbed to return the view of TARGET without
calling `:on-session'.  Insert TEXT as the instruction first.  Return
\(BUFFER . CALL), CALL being (AGENT DIRECTORY ON-SESSION)."
  (let ((buffer (emagent-review-test--start-handoff source label))
        (call nil))
    (cl-letf (((symbol-function 'emagent-start)
               (lambda (agent directory &rest args)
                 (setq call (list agent directory (plist-get args :on-session)))
                 (emagent-test-chat-view target))))
      (with-current-buffer buffer
        (when text (insert text))
        (save-window-excursion (emagent-handoff-send))))
    (cons buffer call)))

(defun emagent-review-test--prompt-count (chat)
  "Return how many session/prompt requests CHAT has sent."
  (seq-count (lambda (message) (equal (plist-get message :method) "session/prompt"))
             (emagent-test-wire-messages (emagent-test-chat-wire chat))))

(defun emagent-review-test--buffer-name (chat)
  "Return the buffer name of CHAT."
  (buffer-name (emagent--view-buffer (emagent-test-chat-view chat))))

(ert-deftest emagent-handoff-briefing-has-conversation-without-tools ()
  "The briefing has a preamble, an empty instruction and the messages only."
  (emagent-review-test-with-chat chat
    (emagent-test--prompt chat "question")
    (emagent-test--say chat "hmm\n" "agent_thought_chunk")
    (emagent-test--update chat :sessionUpdate "tool_call" :toolCallId "t" :title "ls"
                          :status "completed"
                          :content (vector (list :type "content"
                                                 :content (list :type "text" :text "TOOLOUTPUT"))))
    (emagent-test--say chat "# Heading\nanswer\n")
    (emagent-test--end-turn chat)
    (let ((text (emagent-handoff-briefing (emagent-test-chat-view chat))))
      (let ((directory (emagent--view-directory (emagent-test-chat-view chat))))
        (should (string-prefix-p
                 (format "#+TITLE: Handoff from fake\n\nSource agent: fake\nSource directory: %s\nTarget directory: %s\n"
                         directory directory)
                 text)))
      (should (string-search "Tool calls, tool output and thoughts are omitted" text))
      (should (string-search "The source working tree may contain changes" text))
      (should (string-search "You are working in the target directory" text))
      (should (string-search "Do not assume changes from the source are present" text))
      (should (string-suffix-p "\n\n* Instruction\n\n* Transcript\n** You\nquestion\n** Assistant\n*** Heading\nanswer\n"
                               text))
      (should-not (string-search "TOOLOUTPUT" text))
      (should-not (string-search "hmm" text)))))

(ert-deftest emagent-handoff-without-messages-fails-before-asking ()
  "A chat with no messages is an error, and nothing is asked."
  (emagent-review-test-with-chat chat
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (ert-fail "Asked for a target"))))
      (should-error (emagent-handoff (emagent-test-chat-view chat)) :type 'user-error))))

(ert-deftest emagent-handoff-offers-local-idle-chats-first ()
  "Offer local chats, other idle chats and new sessions in that order."
  (emagent-review-test-with-handoff-chats (source same busy elsewhere)
    (setf (emagent--view-directory (emagent-test-chat-view elsewhere)) "/elsewhere")
    (emagent-test--prompt busy "working")
    (should (equal (mapcar #'car (emagent-handoff--targets (emagent-test-chat-view source)))
                   (list (emagent-review-test--buffer-name same)
                         (emagent-review-test--buffer-name elsewhere)
                         "A (new session)" "B (new session)")))))

(ert-deftest emagent-handoff-without-targets-is-an-error ()
  "With no other chat and no agent there is nowhere to go."
  (emagent-review-test-with-handoff-chats (source)
    (let ((emagent-agents nil))
      (emagent-review-test--turn source "question" "answer\n")
      (should-error (emagent-handoff (emagent-test-chat-view source)) :type 'user-error))))

(ert-deftest emagent-handoff-sends-to-an-existing-chat ()
  "The edited briefing goes to the chat as one prompt; the source is unchanged."
  (emagent-review-test-with-handoff-chats (source target)
    (setf (emagent--view-directory (emagent-test-chat-view target)) "/elsewhere")
    (emagent-review-test--turn source "question" "answer\n")
    (let* ((source-request (emagent-test-wire-last (emagent-test-chat-wire source)))
           (buffer (emagent-review-test--start-handoff
                    source (emagent-review-test--buffer-name target)))
           (shown nil))
      (with-current-buffer buffer
        (should (derived-mode-p 'emagent-handoff-mode))
        (should (looking-at-p "\n\\* Transcript"))
        (insert "Please review the diff.")
        (save-window-excursion
          (emagent-handoff-send)
          (setq shown (current-buffer))))
      (should-not (buffer-live-p buffer))
      (let ((text (emagent-review-test--last-text target)))
        (should (string-search
                 (format "Source directory: %s\nTarget directory: /elsewhere\n"
                         (emagent--view-directory (emagent-test-chat-view source)))
                 text))
        (should (string-search "* Instruction\nPlease review the diff.\n* Transcript\n** You\nquestion\n" text))
        (should (string-prefix-p "#+TITLE: Handoff from fake" text)))
      (should (eq shown (emagent--view-buffer (emagent-test-chat-view target))))
      (should (equal source-request (emagent-test-wire-last (emagent-test-chat-wire source))))
      (should (eq 'idle (emagent-acp-session-state (emagent-test-chat-session source))))
      ;; Only the prompt that you typed is in the history, not a conversation.
      (should-not (seq-find (lambda (entry) (string-search "Handoff" entry)) emagent-history)))))

(ert-deftest emagent-handoff-to-a-busy-chat-keeps-the-buffer ()
  "A chat that became busy refuses the handoff, and the text stays."
  (emagent-review-test-with-handoff-chats (source target)
    (emagent-review-test--turn source "question" "answer\n")
    (let ((buffer (emagent-review-test--start-handoff
                   source (emagent-review-test--buffer-name target))))
      (unwind-protect
          (with-current-buffer buffer
            (insert "Review it.")
            (emagent-test--prompt target "now busy")
            (should-error (emagent-handoff-send) :type 'user-error)
            (should (buffer-live-p buffer))
            (should (string-search "Review it." (buffer-string))))
        (kill-buffer buffer)))))

(ert-deftest emagent-handoff-to-a-new-session-sends-when-ready ()
  "A new session gets the prompt when it is ready, in the source directory."
  (emagent-review-test-with-handoff-chats (source target)
    (emagent-review-test--turn source "question" "answer\n")
    (pcase-let* ((`(,buffer . ,call)
                  (emagent-review-test--send-new source target "B (new session)" "Continue.")))
      (should (equal "B" (nth 0 call)))
      (should (file-equal-p (emagent--view-directory (emagent-test-chat-view source))
                            (nth 1 call)))
      ;; Not sent, and the text is kept, until the session is ready.
      (should (buffer-live-p buffer))
      (should (= 0 (emagent-review-test--prompt-count target)))
      (funcall (nth 2 call) (emagent-test-chat-view target))
      (should-not (buffer-live-p buffer))
      (should (string-search "* Instruction\nContinue.\n* Transcript\n"
                             (emagent-review-test--last-text target))))))

(ert-deftest emagent-handoff-new-session-sends-late-edits-once ()
  "Edits made while the session starts are sent; a second send is refused."
  (emagent-review-test-with-handoff-chats (source target)
    (emagent-review-test--turn source "question" "answer\n")
    (pcase-let* ((`(,buffer . ,call) (emagent-review-test--send-new source target "B (new session)"))
                 (view (emagent-test-chat-view target))
                 (session (emagent--view-session view)))
      (with-current-buffer buffer
        ;; The stub chat has a session already; make it look not ready.
        (setf (emagent--view-session view) nil)
        (should-error (emagent-handoff-send) :type 'user-error)
        (setf (emagent--view-session view) session)
        (insert "Late edit."))
      (funcall (nth 2 call) view)
      (should (string-search "Late edit." (emagent-review-test--last-text target)))
      (should (= 1 (emagent-review-test--prompt-count target)))
      (should-not (buffer-live-p buffer)))))

(ert-deftest emagent-handoff-new-session-cancel-sends-nothing ()
  "Killing the handoff buffer while the session starts cancels the handoff."
  (emagent-review-test-with-handoff-chats (source target)
    (emagent-review-test--turn source "question" "answer\n")
    (pcase-let* ((`(,buffer . ,call) (emagent-review-test--send-new source target "B (new session)")))
      (with-current-buffer buffer (emagent-handoff-cancel))
      (funcall (nth 2 call) (emagent-test-chat-view target))
      (should (= 0 (emagent-review-test--prompt-count target))))))

(ert-deftest emagent-handoff-new-session-send-error-is-noted-and-kept ()
  "When the new chat cannot take the prompt, the chat says so and the text stays."
  (emagent-review-test-with-handoff-chats (source target)
    (emagent-review-test--turn source "question" "answer\n")
    (pcase-let* ((`(,buffer . ,call) (emagent-review-test--send-new source target "A (new session)")))
      (unwind-protect
          (progn
            (emagent-test--prompt target "busy")
            (funcall (nth 2 call) (emagent-test-chat-view target))
            (emagent-test--render target)
            (should (buffer-live-p buffer))
            (should (string-search "Handoff failed" (emagent-test--body target))))
        (kill-buffer buffer)))))

(ert-deftest emagent-handoff-to-a-killed-chat-keeps-the-buffer ()
  "A chat that was killed while you wrote refuses the handoff, and the text stays."
  (emagent-review-test-with-handoff-chats (source target)
    (emagent-review-test--turn source "question" "answer\n")
    (let ((buffer (emagent-review-test--start-handoff
                   source (emagent-review-test--buffer-name target))))
      (unwind-protect
          (with-current-buffer buffer
            (emagent-test--kill target)
            (should-error (emagent-handoff-send) :type 'user-error)
            (should (buffer-live-p buffer)))
        (kill-buffer buffer)))))

(ert-deftest emagent-handoff-cancel-kills-the-buffer ()
  "Cancel throws the handoff away without sending."
  (emagent-review-test-with-handoff-chats (source target)
    (emagent-review-test--turn source "question" "answer\n")
    (let ((buffer (emagent-review-test--start-handoff
                   source (emagent-review-test--buffer-name target))))
      (with-current-buffer buffer (emagent-handoff-cancel))
      (should-not (buffer-live-p buffer))
      (should (= 0 (emagent-review-test--prompt-count target))))))

;;;; Sending buffers

(ert-deftest emagent-send-buffer-preserves-accessible-text ()
  "Send narrowed text literally, without expanding file mentions."
  (emagent-review-test-with-repo repo
    (emagent-review-test-with-chat chat
      (let ((view (emagent-test-chat-view chat))
            (text "  * Notes\n  @a.txt\n\n"))
        (setf (emagent--view-directory view) (directory-file-name repo))
        (with-temp-buffer
          (insert "Before\n")
          (let ((start (point)))
            (insert (propertize text 'face 'bold))
            (let ((end (point)))
              (insert "After\n")
              (narrow-to-region start end)))
          (let ((tick (buffer-chars-modified-tick)))
            (save-window-excursion (emagent-send-buffer view))
            (should (= tick (buffer-chars-modified-tick)))
            (should (equal text (buffer-string)))))
        (let ((blocks (emagent-acp-json-get
                       (emagent-test-wire-last (emagent-test-chat-wire chat))
                       :params :prompt)))
          (should (= 1 (length blocks)))
          (should (equal text (plist-get (aref blocks 0) :text))))))))

(ert-deftest emagent-send-buffer-empty-before-selection ()
  "An empty buffer fails before asking for a destination."
  (with-temp-buffer
    (insert " \t\n")
    (cl-letf (((symbol-function 'emagent-read-view)
               (lambda (&rest _) (ert-fail "Asked for a destination"))))
      (should-error (emagent-send-buffer) :type 'user-error))))

(ert-deftest emagent-send-buffer-selects-another-chat ()
  "Sending from a chat uses the destination picker and captures source text."
  (emagent-review-test-with-chat source
    (emagent-review-test-with-chat destination
      (let* ((source-view (emagent-test-chat-view source))
             (target-view (emagent-test-chat-view destination))
             (target-buffer (emagent--view-buffer target-view))
             (target-name (buffer-name target-buffer)))
        (with-current-buffer (emagent--view-buffer source-view)
          (let ((text (buffer-substring-no-properties (point-min) (point-max))))
            (cl-letf (((symbol-function 'emagent--all-views)
                       (lambda () (list source-view target-view)))
                      ((symbol-function 'completing-read)
                       (lambda (&rest _)
                         (set-buffer target-buffer)
                         target-name)))
              (save-window-excursion (emagent-send-buffer)))
            (should (equal text (emagent-review-test--last-text destination)))))
        (should (eq 'idle (emagent-acp-session-state
                           (emagent-test-chat-session source))))))))

(ert-deftest emagent-review-prefix-hands-off-to-another-chat ()
  "With a prefix argument, diff and transcript send ask for the target chat."
  (emagent-review-test-with-repo repo
    (emagent-review-test-with-chat source
      (emagent-review-test-with-chat destination
        (let* ((source-view (emagent-test-chat-view source))
               (target-view (emagent-test-chat-view destination))
               (target-name (buffer-name (emagent--view-buffer target-view))))
          (setf (emagent--view-directory source-view) (directory-file-name repo))
          (with-temp-file (expand-file-name "a.txt" repo)
            (insert "one\nchanged\n"))
          (emagent-review-test--turn source "hi" "hello")
          (cl-letf (((symbol-function 'emagent--all-views)
                     (lambda () (list source-view target-view)))
                    ((symbol-function 'completing-read)
                     (lambda (&rest _) target-name)))
            ;; Transcript handoff with C-u
            (let ((tbuf (emagent-review--transcript-buffer source-view)))
              (unwind-protect
                  (with-current-buffer tbuf
                    (goto-char (point-max))
                    (insert "Please review this.\n")
                    (save-window-excursion (emagent-transcript-send t)))
                (kill-buffer tbuf)))
            (should (string-search "Please review this."
                                   (emagent-review-test--last-text destination)))
            (should (eq 'idle (emagent-acp-session-state
                               (emagent-test-chat-session source))))
            ;; Finish destination turn so we can test diff handoff too.
            (emagent-test--end-turn destination)
            ;; Diff handoff with C-u
            (let ((dbuf (emagent-review--diff-buffer source-view)))
              (unwind-protect
                  (with-current-buffer dbuf
                    (goto-char (point-max))
                    (insert "Check this diff.\n")
                    (save-window-excursion (emagent-diff-send t)))
                (kill-buffer dbuf)))
            (should (string-search "Check this diff."
                                   (emagent-review-test--last-text destination)))
            (should (eq 'idle (emagent-acp-session-state
                               (emagent-test-chat-session source))))))))))

;;;; Side panes

(defun emagent-review-test--panes (chat)
  "Show the side panes of CHAT; return the windows by pane kind.
`vc-dir' is replaced by a stub buffer."
  (delete-other-windows)
  (switch-to-buffer (emagent--view-buffer (emagent-test-chat-view chat)))
  (cl-letf (((symbol-function 'emagent-review--vc-buffer)
             (lambda (_view) (get-buffer-create " *emagent-test-vc*"))))
    (emagent-show-side-panes (emagent-test-chat-view chat)))
  (let ((windows nil))
    (dolist (window (window-list))
      (let ((name (buffer-name (window-buffer window))))
        (push (cons (cond ((string-prefix-p "*emagent-diff" name) 'diff)
                          ((string-prefix-p "*emagent-transcript" name) 'transcript)
                          ((equal " *emagent-test-vc*" name) 'vc)
                          ((string-prefix-p "*emagent: " name) 'chat)
                          (t name))
                    window)
              windows)))
    windows))

(defun emagent-review-test--cleanup ()
  "Kill the side pane buffers and restore one window."
  (dolist (window (window-list))
    (when (window-parameter window 'window-side) (delete-window window)))
  (delete-other-windows)
  (dolist (buffer (buffer-list))
    (when (string-match-p "\\`\\(\\*emagent-\\(diff\\|transcript\\)\\| \\*emagent-test-vc\\)"
                          (buffer-name buffer))
      (kill-buffer buffer))))

(ert-deftest emagent-side-panes-option-selects-panes ()
  "Only the panes in `emagent-side-panes' are built."
  (let ((emagent-side-panes '(transcript)))
    (emagent-test-with-chat chat
      (cl-letf (((symbol-function 'emagent-review--diff-buffer)
                 (lambda (_view) (error "Diff pane built")))
                ((symbol-function 'emagent-review--vc-buffer)
                 (lambda (_view) (error "Vc pane built")))
                ((symbol-function 'emagent-review--transcript-buffer)
                 (lambda (_view) (current-buffer))))
        (should (equal (mapcar #'car (emagent-review--panes (emagent-test-chat-view chat)))
                       '(transcript)))))))

(ert-deftest emagent-side-panes-use-side-windows ()
  "The panes are side windows; the chat stays selected in the main window."
  (emagent-review-test-with-repo repo
    (with-temp-file "a.txt" (insert "changed\n"))
    (emagent-review-test-with-chat chat
      (setf (emagent--view-directory (emagent-test-chat-view chat)) (directory-file-name repo))
      (emagent-review-test--turn chat "question" "answer\n")
      (unwind-protect
          (let ((windows (emagent-review-test--panes chat)))
            (should (eq (window-buffer (selected-window))
                        (emagent--view-buffer (emagent-test-chat-view chat))))
            (should-not (window-parameter (alist-get 'chat windows) 'window-side))
            (should (eq (window-parameter (alist-get 'diff windows) 'window-side) 'bottom))
            (should (eq (window-parameter (alist-get 'transcript windows) 'window-side) 'right))
            (should (eq (window-parameter (alist-get 'vc windows) 'window-side) 'right)))
        (emagent-review-test--cleanup)))))

(ert-deftest emagent-side-panes-follow-display-buffer-alist ()
  "A rule in `display-buffer-alist' places a pane."
  (emagent-review-test-with-repo repo
    (emagent-review-test-with-chat chat
      (setf (emagent--view-directory (emagent-test-chat-view chat)) (directory-file-name repo))
      (emagent-review-test--turn chat "question" "answer\n")
      (unwind-protect
          (let* ((display-buffer-alist '(("\\`\\*emagent-transcript" display-buffer-in-side-window
                                          (side . left))))
                 (windows (emagent-review-test--panes chat)))
            (should-not (alist-get 'diff windows))
            (should (eq (window-parameter (alist-get 'transcript windows) 'window-side) 'left)))
        (emagent-review-test--cleanup)))))

(ert-deftest emagent-after-turn-updates-panes-in-background ()
  "After a turn the pane buffers update, and no window changes."
  (emagent-review-test-with-repo repo
    (with-temp-file "a.txt" (insert "changed\n"))
    (emagent-review-test-with-chat chat
      (let ((view (emagent-test-chat-view chat)))
        (setf (emagent--view-directory view) (directory-file-name repo))
        (emagent-review-test--turn chat "question" "answer\n")
        (unwind-protect
            (save-window-excursion
              (delete-other-windows)
              (switch-to-buffer (emagent--view-buffer view))
              (let ((before (window-list)))
                (emagent-review-after-turn view "end_turn")
                (should (equal (window-list) before)))
              (should (get-buffer (emagent-review--name "diff" view)))
              (should (get-buffer (emagent-review--name "transcript" view))))
          (emagent-review-test--cleanup))))))

(ert-deftest emagent-turn-end-hook-runs-from-timer ()
  "The turn-end functions run after the render, with the stop reason."
  (let* ((seen nil)
         (emagent-turn-end-functions (list (lambda (view reason) (push (cons view reason) seen)))))
    (emagent-test-with-chat chat
      (emagent-test--prompt chat "x")
      (emagent-test--end-turn chat "max_tokens")
      (should-not seen)
      (emagent-test-wait (lambda () seen) 2)
      (should (equal seen (list (cons (emagent-test-chat-view chat) "max_tokens")))))))

;;;; Attachments

(ert-deftest emagent-attach-region-fallback-chain ()
  "A region is an embedded resource, or a fenced text block without one."
  (emagent-review-test-with-chat chat
    (let ((view (emagent-test-chat-view chat)))
      (with-temp-buffer
        (insert "a\n```\nb\n")
        (emagent-attach-region (point-min) (point-max) view))
      (let ((block (aref (emagent-acp-json-get (emagent-test--prompt chat "see") :params :prompt) 1)))
        (should (equal (plist-get block :type) "resource"))
        (should (equal (emagent-acp-json-get block :resource :text) "a\n```\nb\n"))
        (should (string-prefix-p "emacs-buffer:" (emagent-acp-json-get block :resource :uri))))
      (emagent-test--end-turn chat)
      ;; Without embeddedContext: a text block with a longer fence.
      (setf (emagent-acp-connection-agent-capabilities (emagent-test-chat-connection chat)) nil)
      (with-temp-buffer
        (insert "a\n```\nb\n")
        (emagent-attach-region (point-min) (point-max) view))
      (let ((block (aref (emagent-acp-json-get (emagent-test--prompt chat "see") :params :prompt) 1)))
        (should (equal (plist-get block :type) "text"))
        (should (string-match-p "\\`.*:1-3:\n````\na\n```\nb\n````\\'" (plist-get block :text)))))))

(ert-deftest emagent-attach-from-other-buffer-picks-chat ()
  "Attach from a file buffer goes to the only chat without asking."
  (emagent-review-test-with-chat chat
    (let ((emagent--connections (list (emagent-test-chat-connection chat)))
          (file (make-temp-file "emagent-src" nil ".el" "(foo)\n")))
      (unwind-protect
          (with-temp-buffer
            (emagent-attach-file file)
            (should (equal (emagent--view-attachments (emagent-test-chat-view chat))
                           (list (list :file file)))))
        (delete-file file)))))

(ert-deftest emagent-attach-buffer-full-and-region ()
  "`emagent-attach-buffer' attaches the active region or the whole buffer."
  (emagent-review-test-with-chat chat
    (let ((view (emagent-test-chat-view chat))
          (emagent--connections (list (emagent-test-chat-connection chat))))
      ;; Full buffer when no region is active.
      (with-temp-buffer
        (insert "line1\nline2\nline3\n")
        (emagent-attach-buffer nil view)
        (let ((item (car (emagent--view-attachments view))))
          (should (equal (plist-get item :text) "line1\nline2\nline3\n"))
          (should (string-prefix-p "emacs-buffer:" (plist-get item :uri)))
          (should (string-match-p ":1-3\\'" (plist-get item :label)))))
      ;; Active region only when region is active.
      (with-temp-buffer
        (let ((transient-mark-mode t))
          (insert "line1\nline2\nline3\n")
          (goto-char (point-min))
          (forward-line 1)
          (set-mark (point))
          (forward-line 1)
          (activate-mark)
          (emagent-attach-buffer nil view)
          (let ((item (car (emagent--view-attachments view))))
            (should (equal (plist-get item :text) "line2\n"))
            (should (string-match-p ":2-2\\'" (plist-get item :label))))))
      ;; Interactive call from an `emagent-mode' chat buffer prompts via `read-buffer'.
      (let ((src (generate-new-buffer " *emagent-attach-src*"))
            (prompted nil))
        (unwind-protect
            (progn
              (with-current-buffer src (insert "from-chat-prompt\n"))
              (with-current-buffer (emagent--view-buffer view)
                (cl-letf (((symbol-function 'read-buffer)
                           (lambda (&rest _)
                             (setq prompted t)
                             (buffer-name src))))
                  (call-interactively #'emagent-attach-buffer)))
              (should prompted)
              (should (equal (plist-get (car (emagent--view-attachments view)) :text)
                             "from-chat-prompt\n")))
          (kill-buffer src))))))

(ert-deftest emagent-remove-and-clear-attachments ()
  "`emagent-remove-attachment' and `emagent-clear-attachments' update the view."
  (emagent-review-test-with-chat chat
    (let ((view (emagent-test-chat-view chat)))
      (should-error (emagent-remove-attachment view) :type 'user-error)
      (emagent-attach-file "/tmp/emagent-a.txt" view)
      (with-temp-buffer
        (insert "hello\n")
        (emagent-attach-buffer nil view))
      (should (= (length (emagent--view-attachments view)) 2))
      ;; Remove the first attachment (the file).
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (car (all-completions "" table)))))
        (emagent-remove-attachment view))
      (should (= (length (emagent--view-attachments view)) 1))
      (should (equal (plist-get (car (emagent--view-attachments view)) :text) "hello\n"))
      ;; Clear remaining attachments and verify mode-line/header-line drop the indicator.
      (emagent-clear-attachments view)
      (should-not (emagent--view-attachments view))
      (with-current-buffer (emagent--view-buffer view)
        (should-not (string-match-p "\\+[0-9]+ attached" (emagent--header-line)))
        (should-not (string-match-p " \\+[0-9]+\\]" (emagent--mode-line)))))))

;;;; Refine

(ert-deftest emagent-refine-close-during-config-releases-job ()
  "Closing a refine chat during setup releases its job before any reply."
  (emagent-test-with-chat chat
    (with-temp-buffer
      (insert "original")
      (let* ((emagent-agents '(("fake" :command ("fake")
                                      :config-options (("fast" . t)))))
             (wire (emagent-test-chat-wire chat))
             (job (emagent-refine--job-make
                   :buffer (current-buffer) :start (copy-marker (point-min))
                   :end (copy-marker (point-max)) :original "original")))
        (unwind-protect
            (progn
              (emagent-refine--track job)
              (emagent-refine--run (emagent-test-chat-connection chat)
                                   temporary-file-directory (lambda (_) "rewrite") job)
              (emagent-test--reply
               chat '(:sessionId "r1" :configOptions
                      [(:id "fast" :name "Fast" :type "boolean" :currentValue :false)]))
              (let ((request (emagent-test-wire-last wire)))
                (should (equal (plist-get request :method) "session/set_config_option"))
                (kill-buffer (emagent--view-buffer (emagent-refine--job-view job)))
                (should-not emagent-refine--jobs)
                (should-not (emagent-refine--job-overlay job))
                (should-not (marker-buffer (emagent-refine--job-start job)))
                (should-not (marker-buffer (emagent-refine--job-end job)))
                (should-not (emagent-refine--mode-line-string))
                ;; A late success must not restart the cancelled job.
                (let ((before (length (emagent-test-wire-lines wire))))
                  (emagent-test-feed
                   (emagent-acp-connection-rpc (emagent-test-chat-connection chat))
                   (list :jsonrpc "2.0" :id (plist-get request :id)
                         :result '(:configOptions [])))
                  (should (= before (length (emagent-test-wire-lines wire)))))
                (should (equal (buffer-string) "original"))))
          (when-let* ((view (emagent-refine--job-view job)))
            (when (buffer-live-p (emagent--view-buffer view))
              (kill-buffer (emagent--view-buffer view))))
          (emagent-refine--release job))))))

(ert-deftest emagent-refine-placement-from-capabilities ()
  "Override, append or preamble, from the advertised capabilities only."
  (let ((connection (emagent-acp-connection--make)))
    (setf (emagent-acp-connection-agent-capabilities connection)
          '(:sessionCapabilities (:systemPrompt (:mode (:override nil)))))
    (should (eq (emagent-refine-placement connection) 'override))
    (setf (emagent-acp-connection-agent-capabilities connection)
          '(:sessionCapabilities (:systemPrompt nil)))
    (should (eq (emagent-refine-placement connection) 'append))
    (setf (emagent-acp-connection-agent-capabilities connection) '(:sessionCapabilities nil))
    (should (eq (emagent-refine-placement connection) 'preamble))
    (should (equal (emagent-refine--session-options 'override)
                   (list :system-prompt (list :mode "override"
                                              :content (vector (emagent-acp-text-block
                                                                emagent-refine-system-prompt))))))
    (should-not (emagent-refine--session-options 'preamble))
    (with-temp-buffer
      (should (string-prefix-p emagent-refine-system-prompt
                               (emagent-refine--prompt "x" "t" (current-buffer) 'preamble)))
      (should-not (string-search emagent-refine-system-prompt
                                 (emagent-refine--prompt "x" "t" (current-buffer) 'append))))))

(defun emagent-review-test--refine (caps answer &optional edit)
  "Refine \"hello world\" with CAPS; the agent ANSWERs.
EDIT, when non-nil, is called in the target buffer while the agent
works.  Return (BUFFER WIRE-MESSAGES PREVIEW)."
  (let* ((pair (emagent-test-rpc)) (rpc (car pair)) (wire (cdr pair))
         (connection (emagent-acp-connect :rpc rpc :name "fake"
                                          :permission-handler #'emagent--permission-handler))
         (emagent--connections (list connection))
         (target (generate-new-buffer " *refine-target*"))
         (preview nil) (job nil))
    (emagent-test-feed rpc (list :jsonrpc "2.0" :id 0
                                 :result (list :protocolVersion 1 :agentCapabilities caps)))
    (with-current-buffer target
      (insert "hello world\n")
      (buffer-enable-undo)
      (undo-boundary)
      (cl-letf (((symbol-function 'pop-to-buffer) (lambda (buffer &rest _) (setq preview buffer))))
        (setq job (emagent-refine "Capitalize" "fake"))
        (emagent-test-feed rpc (list :jsonrpc "2.0" :id 1 :result '(:sessionId "r1")))
        (when edit (funcall edit))
        (emagent-test-feed rpc
                           (list :jsonrpc "2.0" :method "session/update"
                                 :params (list :sessionId "r1"
                                               :update (list :sessionUpdate "agent_message_chunk"
                                                             :content (list :type "text" :text answer))))
                           (list :jsonrpc "2.0" :id 2 :result '(:stopReason "end_turn")))
        (emagent-test-wait (lambda () (or preview
                                          (not (marker-position (emagent-refine--job-start job)))))
                           2)
        ;; The chat view of the refine must not outlive the test.
        (when (emagent-refine--job-view job)
          (let ((chat (emagent--view-buffer (emagent-refine--job-view job))))
            (should (buffer-live-p chat))
            (should (string-prefix-p "*emagent-refine: " (buffer-name chat)))
            (kill-buffer chat)))))
    (list target (emagent-test-wire-messages wire) preview)))

(ert-deftest emagent-refine-applies-as-one-undo ()
  "By default the result replaces the text at once, and undo reverts it."
  (pcase-let ((`(,target ,_messages ,preview)
               (emagent-review-test--refine '(:sessionCapabilities (:systemPrompt nil)) "Hello World")))
    (unwind-protect
        (with-current-buffer target
          (should-not preview)
          (should (equal (buffer-string) "Hello World\n"))
          (let ((last-command nil)) (undo))
          (should (equal (buffer-string) "hello world\n")))
      (kill-buffer target))))

(ert-deftest emagent-refine-override-preview-accept ()
  "Refine in override mode keeps the markers until the preview is accepted."
  (let ((emagent-refine-preview t))
    (pcase-let ((`(,target ,messages ,preview)
                 (emagent-review-test--refine
                  '(:sessionCapabilities (:systemPrompt (:mode (:override nil)) :close nil))
                  "Hello World")))
      (unwind-protect
          (let ((new (seq-find (lambda (m) (equal (plist-get m :method) "session/new")) messages))
                (prompt (seq-find (lambda (m) (equal (plist-get m :method) "session/prompt")) messages)))
            (should (equal (emagent-acp-json-get new :params :systemPrompt :mode) "override"))
            (should-not (string-search "precise text refinement"
                                       (emagent-review-test--text prompt)))
            (should (seq-find (lambda (m) (equal (plist-get m :method) "session/close")) messages))
            (should (buffer-live-p preview))
            (with-current-buffer preview
              (should (derived-mode-p 'emagent-refine-preview-mode))
              (should (string-search "-hello world\n+Hello World" (buffer-string)))
              (let ((job emagent-refine--preview-job))
                (should (marker-position (emagent-refine--job-start job)))
                (emagent-refine-accept)
                (should-not (marker-position (emagent-refine--job-start job)))))
            ;; The final newline of the original is kept.
            (with-current-buffer target (should (equal (buffer-string) "Hello World\n"))))
        (kill-buffer target)))))

(ert-deftest emagent-refine-preamble-and-reject ()
  "Without systemPrompt the instructions are a preamble; reject keeps the text."
  (let ((emagent-refine-preview t))
    (pcase-let ((`(,target ,messages ,preview) (emagent-review-test--refine nil "HELLO WORLD")))
      (unwind-protect
          (let ((new (seq-find (lambda (m) (equal (plist-get m :method) "session/new")) messages))
                (prompt (seq-find (lambda (m) (equal (plist-get m :method) "session/prompt")) messages)))
            (should-not (plist-member (plist-get new :params) :systemPrompt))
            (should (string-prefix-p emagent-refine-system-prompt
                                     (emagent-review-test--text prompt)))
            (should-not (seq-find (lambda (m) (equal (plist-get m :method) "session/close")) messages))
            (with-current-buffer preview (emagent-refine-reject))
            (should-not (buffer-live-p preview))
            (with-current-buffer target (should (equal (buffer-string) "hello world\n"))))
        (kill-buffer target)))))

(ert-deftest emagent-refine-text-changed-is-not-replaced ()
  "An edit while the agent works means the result goes to a buffer."
  (let ((emagent-refine-preview t))
    (pcase-let ((`(,target ,_messages ,preview)
                 (emagent-review-test--refine
                  '(:sessionCapabilities (:systemPrompt nil)) "Hello World"
                  (lambda () (goto-char (point-min)) (insert "x")))))
      (unwind-protect
          (progn
            (with-current-buffer preview (emagent-refine-accept))
            (with-current-buffer target (should (equal (buffer-string) "xhello world\n")))
            (with-current-buffer "*emagent-refine-result*"
              (should (string-search "Hello World" (buffer-string)))))
        (kill-buffer target)
        (when (get-buffer "*emagent-refine-result*") (kill-buffer "*emagent-refine-result*"))))))

(ert-deftest emagent-refine-shows-it-runs ()
  "A running refine shows an overlay and a mode line entry, then removes them."
  (let (seen)
    (pcase-let ((`(,target ,_m ,_p)
                 (emagent-review-test--refine
                  '(:sessionCapabilities (:systemPrompt nil)) "Hello World"
                  (lambda ()
                    (setq seen (list (length emagent-refine--jobs)
                                     (emagent-refine--mode-line-string)
                                     (cl-some (lambda (o) (eq (overlay-get o 'face)
                                                              'emagent-refine-pending))
                                              (overlays-in (point-min) (point-max)))
                                     (memq 'emagent-refine--mode-line mode-line-misc-info)))))))
      (unwind-protect
          (progn
            (should (= (nth 0 seen) 1))
            (should (string-search "Refine" (nth 1 seen)))
            (should (nth 2 seen))
            (should (nth 3 seen))
            (with-current-buffer target
              (should-not emagent-refine--jobs)
              (should-not (memq 'emagent-refine--mode-line mode-line-misc-info))
              (should-not (cl-some (lambda (o) (and (overlay-buffer o)
                                                    (eq (overlay-get o 'face) 'emagent-refine-pending)))
                                 (overlays-in (point-min) (point-max))))))
        (kill-buffer target)))))

(ert-deftest emagent-refine-applies-while-narrowed ()
  "Narrowing the buffer while the agent works does not break the apply."
  (pcase-let ((`(,target ,_m ,_p)
               (emagent-review-test--refine
                '(:sessionCapabilities (:systemPrompt nil)) "Hello World"
                (lambda () (narrow-to-region 3 5)))))
    (unwind-protect
        (with-current-buffer target
          (widen)
          (should (equal (buffer-string) "Hello World\n"))
          (should-not emagent-refine--jobs))
      (kill-buffer target))))

(ert-deftest emagent-refine-read-only-falls-back-to-result-buffer ()
  "A buffer that became read-only gets the result in a buffer, not an error."
  (pcase-let ((`(,target ,_m ,_p)
               (emagent-review-test--refine
                '(:sessionCapabilities (:systemPrompt nil)) "Hello World"
                (lambda () (setq buffer-read-only t)))))
    (unwind-protect
        (progn
          (with-current-buffer target
            (should (equal (buffer-string) "hello world\n"))
            (should-not emagent-refine--jobs))
          (with-current-buffer "*emagent-refine-result*"
            (should (string-search "Hello World" (buffer-string)))))
      (kill-buffer target)
      (when (get-buffer "*emagent-refine-result*") (kill-buffer "*emagent-refine-result*")))))

;;;; Region chat

(ert-deftest emagent-region-short-lived-session ()
  "Region chat opens its own session, sends the region and instruction."
  (let* ((pair (emagent-test-rpc)) (rpc (car pair)) (wire (cdr pair))
         (connection (emagent-acp-connect :rpc rpc :name "fake"))
         (emagent--connections (list connection))
         (emagent-history-file (make-temp-file "emagent-history"))
         (emagent-turn-end-functions nil)
         view)
    (emagent-test-feed rpc (list :jsonrpc "2.0" :id 0
                                 :result (list :protocolVersion 1
                                               :agentCapabilities '(:promptCapabilities (:embeddedContext t)))))
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert "(defun f ())\n")
            (cl-letf (((symbol-function 'display-buffer) #'ignore))
              (setq view (emagent-region (point-min) (point-max) "Explain" "fake"))))
          (emagent-test-feed rpc (list :jsonrpc "2.0" :id 1 :result '(:sessionId "g1")))
          (let ((prompt (emagent-test-wire-last wire)))
            (should (equal (plist-get prompt :method) "session/prompt"))
            (should (equal (emagent-review-test--text prompt) "Explain"))
            (should (equal (emagent-acp-json-get (aref (emagent-acp-json-get prompt :params :prompt) 1)
                                                 :resource :text)
                           "(defun f ())\n")))
          (should (equal (buffer-name (emagent--view-buffer view)) "*emagent-region*")))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (when view (kill-buffer (emagent--view-buffer view))))
      (delete-file emagent-history-file))))

(provide 'emagent-review-test)

;;; emagent-review-test.el ends here
