;;; emagent-test.el --- Tests for the emagent chat UI -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Tests for `emagent': rendering of messages, thoughts, tool calls,
;; plans and permission requests in the Org chat buffer; in-place
;; patches; line buffering; prompts and commands; many views and
;; sessions at once.  The agent is the fake transport.

;;; Code:

(require 'ert)
(require 'emagent-test-helpers)
(require 'emagent-chat-test-helpers)
(require 'emagent-status)

;;;; Agent registry

(ert-deftest emagent-rovo-command ()
  "Start Rovo CLI in ACP mode without extra command-line options."
  (should (equal (plist-get (emagent-agent "Rovo") :command)
                 '("rovo" "acp"))))

;;;; Messages

(ert-deftest emagent-turn-renders-org ()
  "A turn renders You and Assistant headings with converted Markdown."
  (emagent-test-with-chat chat
    (let ((request (emagent-test--prompt chat "Hello")))
      (should (equal (plist-get request :method) "session/prompt"))
      (should (equal (emagent-acp-json-get request :params :prompt)
                     [(:type "text" :text "Hello")])))
    (emagent-test--say chat "# Title\nSome **bold**")
    (emagent-test--say chat " text.\n```sh\nls\n```\n")
    (emagent-test--end-turn chat)
    (should (equal (emagent-test--body chat)
                   "* You\nHello\n* Assistant\n** Title\nSome *bold* text.\n#+begin_src sh\nls\n#+end_src\n"))
    (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
      (goto-char (point-min))
      (search-forward "Some")
      (should (eq (get-text-property (point) 'emagent-role) 'agent)))))

(ert-deftest emagent-echo-of-prompt-is-dropped ()
  "An agent that echoes our prompt back does not add a second You block."
  (cl-letf (((symbol-function 'emagent-agent)
             (lambda (name) (and (equal name "fake") (list :echoes-prompt t)))))
    (emagent-test-with-chat chat
      (emagent-test--prompt chat "hi there")
      (emagent-test--update chat :sessionUpdate "user_message_chunk"
                            :content (list :type "text" :text "hi "))
      (emagent-test--update chat :sessionUpdate "user_message_chunk"
                            :content (list :type "text" :text "there"))
      (emagent-test--render chat)
      (should (equal (emagent-test--body chat) "* You\nhi there\n")))))

(ert-deftest emagent-echo-filter-shows-another-clients-message ()
  "A different user message during the turn is shown, with held chunks."
  (cl-letf (((symbol-function 'emagent-agent)
             (lambda (name) (and (equal name "fake") (list :echoes-prompt t)))))
    (emagent-test-with-chat chat
      (emagent-test--prompt chat "hi there")
      (emagent-test--update chat :sessionUpdate "user_message_chunk"
                            :content (list :type "text" :text "hi "))
      (emagent-test--update chat :sessionUpdate "user_message_chunk"
                            :content (list :type "text" :text "from another client"))
      (emagent-test--render chat)
      (should (string-search "* You\nhi from another client"
                             (emagent-test--body chat))))))

(ert-deftest emagent-echo-filter-shows-a-message-after-the-turn ()
  "A user message after the turn is shown even if it matches the prompt."
  (cl-letf (((symbol-function 'emagent-agent)
             (lambda (name) (and (equal name "fake") (list :echoes-prompt t)))))
    (emagent-test-with-chat chat
      (emagent-test--prompt chat "hi there")
      (emagent-test--end-turn chat)
      (emagent-test--update chat :sessionUpdate "user_message_chunk"
                            :content (list :type "text" :text "hi there"))
      (emagent-test--render chat)
      (should (string-suffix-p "* You\nhi there" (emagent-test--body chat)))
      (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
        (goto-char (point-min))
        (should (= (how-many "^\\* You") 2))))))

(ert-deftest emagent-echo-filter-is-off-by-default ()
  "Without `:echoes-prompt', the same user chunk is shown."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "hi there")
    (emagent-test--update chat :sessionUpdate "user_message_chunk"
                          :content (list :type "text" :text "hi there"))
    (emagent-test--render chat)
    (should (equal (emagent-test--body chat) "* You\nhi there\n* You\nhi there"))))

(ert-deftest emagent-echo-filter-second-chat-shows-the-prompt-once ()
  "A second chat on the session does not show the echoed prompt again."
  (cl-letf (((symbol-function 'emagent-agent)
             (lambda (name) (and (equal name "fake") (list :echoes-prompt t)))))
    (emagent-test-with-chat chat
      (emagent-test--prompt chat "hi there")
      (emagent-test--update chat :sessionUpdate "user_message_chunk"
                            :content (list :type "text" :text "hi there"))
      (emagent-test--render chat)
      (let* ((connection (emagent-test-chat-connection chat))
             (session (emagent-test-chat-session chat))
             (view (emagent--make-view connection temporary-file-directory)))
        (unwind-protect
            (progn
              (emagent--attach view session)
              (emagent--render view t)
              (with-current-buffer (emagent--view-buffer view)
                (goto-char (point-min))
                (should (= (how-many "^\\* You") 1))
                (should (string-search "hi there" (emagent-test--text)))))
          (when (buffer-live-p (emagent--view-buffer view))
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
              (kill-buffer (emagent--view-buffer view)))))))))

(ert-deftest emagent-echo-filter-keeps-a-message-with-id ()
  "A chunk with a `messageId' is not held, even while the prompt runs."
  (cl-letf (((symbol-function 'emagent-agent)
             (lambda (name) (and (equal name "fake") (list :echoes-prompt t)))))
    (emagent-test-with-chat chat
      (emagent-test--prompt chat "hi there")
      (emagent-test--update chat :sessionUpdate "user_message_chunk"
                            :messageId "m2"
                            :content (list :type "text" :text "hi there"))
      (emagent-test--render chat)
      (should (equal (emagent-test--body chat) "* You\nhi there\n* You\nhi there")))))

(ert-deftest emagent-text-is-line-buffered ()
  "An incomplete line is not shown until its newline or the flush delay."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-test--say chat "par")
    (emagent--render (emagent-test-chat-view chat))
    (should-not (string-search "par" (emagent-test--body chat)))
    (emagent-test--say chat "tial\nnext")
    (emagent--render (emagent-test-chat-view chat))
    (should (string-search "partial\n" (emagent-test--body chat)))
    (should-not (string-search "next" (emagent-test--body chat)))
    ;; After the flush delay the incomplete line shows, and its end
    ;; continues it without a line break.
    (let ((emagent-flush-delay 0))
      (emagent--render (emagent-test-chat-view chat)))
    (should (string-suffix-p "next" (emagent-test--body chat)))
    (emagent-test--say chat " line **b**\n")
    (emagent-test--end-turn chat)
    (should (string-suffix-p "partial\nnext line *b*\n" (emagent-test--body chat)))))

(ert-deftest emagent-blank-lines-survive-chunk-boundaries ()
  "Preserve empty lines and Unicode text across arbitrary transport chunks."
  (let ((text "\n\n猫 **bold**\n\n```text\n\nλ\n\n```\n\nend\n\n"))
    (dolist (size '(1 4 4096))
      (emagent-test-with-chat chat
        (emagent-test--prompt chat "x")
        (let ((start 0) (emagent-flush-delay 3600))
          (while (< start (length text))
            (emagent-test--say chat (substring text start (min (length text) (+ start size))))
            (emagent--render (emagent-test-chat-view chat))
            (setq start (+ start size))))
        (emagent-test--end-turn chat)
        (should (equal (emagent-test--body chat)
                       (concat "* You\nx\n* Assistant\n\n\n猫 *bold*\n\n"
                               "#+begin_src text\n\nλ\n\n#+end_src\n\nend\n\n")))))))

(ert-deftest emagent-structure-waits-for-newline ()
  "A partial line that may start a fence or heading is never flushed early."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-test--say chat "```")
    (let ((emagent-flush-delay 0))
      (emagent--render (emagent-test-chat-view chat)))
    (should-not (string-search "```" (emagent-test--body chat)))
    (emagent-test--say chat "py\nx\n```\n")
    (emagent-test--end-turn chat)
    (should (string-suffix-p "#+begin_src py\nx\n#+end_src\n" (emagent-test--body chat)))))

(ert-deftest emagent-unclosed-fence-closed-at-turn-end ()
  "A message that ends inside a fence gets its end line."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-test--say chat "```\ncode")
    (emagent-test--end-turn chat)
    (should (string-suffix-p "#+begin_src\ncode\n#+end_src\n" (emagent-test--body chat)))))

(ert-deftest emagent-thought-folded-subsection ()
  "Thoughts are a folded Thinking subsection of the Assistant heading."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-test--say chat "pondering\n" "agent_thought_chunk")
    (emagent-test--say chat "answer\n")
    (emagent-test--end-turn chat)
    (should (string-suffix-p "* Assistant\n** Thinking\npondering\n* Assistant\nanswer\n"
                             (emagent-test--body chat)))
    (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
      (goto-char (point-min))
      (search-forward "ponder")
      (should (invisible-p (point))))))

(ert-deftest emagent-control-sequences-neutralized ()
  "Escape sequences in agent text do not reach the buffer."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-test--say chat "\e[31mred\e[0m\e]0;title\a\n")
    (emagent-test--end-turn chat)
    (should (string-suffix-p "* Assistant\nred\n" (emagent-test--body chat)))))

;;;; Tool calls

(ert-deftest emagent-tool-call-patched-in-place ()
  "A tool call is a folded section, patched in place by its updates."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-test--say chat "Let me look.\n")
    (emagent-test--update chat :sessionUpdate "tool_call" :toolCallId "t1"
                          :title "Read file" :kind "read" :status "pending"
                          :locations (vector (list :path (expand-file-name "a.txt" temporary-file-directory)
                                                   :line 3)))
    (emagent-test--update chat :sessionUpdate "tool_call" :toolCallId "t2"
                          :title "Second" :status "pending")
    (emagent-test--render chat)
    (should (string-search "** ▸ Read file\n" (emagent-test--body chat)))
    (emagent-test--update chat :sessionUpdate "tool_call_update" :toolCallId "t1"
                          :status "completed"
                          :content [(:type "content" :content (:type "text" :text "line1\n* star"))])
    (emagent-test--say chat "Done.\n")
    (emagent-test--end-turn chat)
    (let ((body (emagent-test--body chat)))
      (should (string-search
               (format "** ✓ Read file\n- [[file:%s::3][a.txt:3]]\n#+begin_example\nline1\n,* star\n#+end_example\n** ▸ Second\n* Assistant\nDone.\n"
                       (expand-file-name "a.txt" temporary-file-directory))
               body))
      (should (= 1 (cl-count-if (lambda (l) (string-search "Read file" l))
                                (split-string body "\n")))))
    (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
      (goto-char (point-min))
      (search-forward "line1")
      (should (invisible-p (point))))))

(ert-deftest emagent-chat-toggle-tool-calls ()
  "The chat toggles all tool bodies and inherits Org's open binding."
  (let ((emagent-fold-tool-calls t))
    (emagent-test-with-chat chat
      (emagent-test--prompt chat "x")
      (dolist (id '("First" "Second"))
        (emagent-test--update
         chat :sessionUpdate "tool_call" :toolCallId id :title id
         :content (vector (list :type "content"
                                :content (list :type "text"
                                               :text (concat id " output"))))))
      (emagent-test--update chat :sessionUpdate "tool_call"
                            :toolCallId "empty" :title "Empty")
      (emagent-test--end-turn chat)
      (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
        (should (eq (key-binding (kbd "C-c C-o")) #'org-open-at-point))
        (let ((toggle (key-binding (kbd "C-c C-z")))
              (first (progn (goto-char (point-min))
                            (search-forward "First output")
                            (line-beginning-position)))
              (second (progn (search-forward "Second output")
                             (line-beginning-position))))
          (should (eq toggle #'emagent-toggle-tool-calls))
          (should (invisible-p first))
          (should (invisible-p second))
          (call-interactively toggle)
          (should-not (invisible-p first))
          (should-not (invisible-p second))
          (call-interactively toggle)
          (should (invisible-p first))
          (should (invisible-p second))
          (goto-char (car (gethash '(tool "First")
                                   (emagent--view-regions (emagent--view)))))
          (org-fold-show-subtree)
          (should-not (invisible-p first))
          (should (invisible-p second))
          (call-interactively toggle)
          (should-not (invisible-p first))
          (should-not (invisible-p second)))))))

(ert-deftest emagent-tool-output-order ()
  "Content wins over raw output; raw output shows only without content."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-test--update chat :sessionUpdate "tool_call" :toolCallId "a" :title "A"
                          :rawInput '(:command "ls") :rawOutput "RAW-A"
                          :content [(:type "content" :content (:type "text" :text "CONTENT-A"))])
    (emagent-test--update chat :sessionUpdate "tool_call" :toolCallId "b" :title "B"
                          :rawOutput '(:files ["x"]))
    (emagent-test--update chat :sessionUpdate "tool_call" :toolCallId "c" :title "C"
                          :content [(:type "terminal" :terminalId "not-ours")])
    (emagent-test--end-turn chat)
    (let ((body (emagent-test--body chat)))
      (should (string-search "CONTENT-A" body))
      (should-not (string-search "RAW-A" body))
      (should (string-search "#+begin_src json\n{\n  \"command\": \"ls\"\n}\n#+end_src" body))
      (should (string-search "\"files\"" body))
      (should (string-search "** ▸ C\n* Assistant" (concat body "* Assistant"))))))

(ert-deftest emagent-tool-diff-content ()
  "Diff content renders as a diff source block."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-test--update chat :sessionUpdate "tool_call" :toolCallId "d" :title "Edit"
                          :kind "edit" :status "completed"
                          :content [(:type "diff" :path "/p/f.el" :oldText "a\nb\nc" :newText "a\nB\nc")])
    (emagent-test--end-turn chat)
    (should (string-search "#+begin_src diff\n--- /p/f.el\n+++ /p/f.el\n@@ -2,1 +2,1 @@\n-b\n+B\n#+end_src"
                           (emagent-test--body chat)))))

(ert-deftest emagent-tool-diff-new-file-and-true-name ()
  "A new file diff has no false empty line; resolved paths are relative."
  (let* ((root (make-temp-file "emagent-link-" t))
         (link (concat root "-link")))
    (make-symbolic-link root link)
    (unwind-protect
        (let ((view (emagent--view-make :directory link)))
          (should (equal (emagent--relative view (expand-file-name "a/b.txt" (file-truename root)))
                         "a/b.txt"))
          (should (equal (emagent--relative view "/elsewhere/x") "/elsewhere/x"))
          (should (equal (emagent--diff-text "f" nil "hi\n")
                         "--- /dev/null\n+++ f\n@@ -1,0 +1,1 @@\n+hi\n")))
      (delete-file link)
      (delete-directory root t))))

(ert-deftest emagent-tool-output-truncated-with-button ()
  "Long output is cut, and the button shows all of it."
  (emagent-test-with-chat chat
    (let ((emagent-tool-output-lines 3))
      (emagent-test--prompt chat "x")
      (emagent-test--update chat :sessionUpdate "tool_call" :toolCallId "t" :title "T"
                            :content [(:type "content"
                                       :content (:type "text" :text "1\n2\n3\n4\n5"))])
      (emagent-test--end-turn chat)
      (should (string-search "1\n2\n3\n#+end_example\n[show all]" (emagent-test--body chat)))
      (emagent--expand (emagent-test-chat-view chat) "t")
      (emagent-test--render chat)
      (should (string-search "1\n2\n3\n4\n5\n#+end_example\n" (emagent-test--body chat)))
      (should-not (string-search "[show all]" (emagent-test--body chat))))))

(ert-deftest emagent-tool-output-long-line-has-button ()
  "Output cut by the character limit, in few lines, also gets the button."
  (emagent-test-with-chat chat
    (let ((emagent-tool-output-lines 3))
      (emagent-test--prompt chat "x")
      (emagent-test--update chat :sessionUpdate "tool_call" :toolCallId "t" :title "T"
                            :content `[(:type "content"
                                        :content (:type "text" :text ,(make-string 5000 ?a)))])
      (emagent-test--end-turn chat)
      (should (string-search "#+end_example\n[show all]" (emagent-test--body chat))))))

(ert-deftest emagent-client-terminal-output-shown ()
  "A terminal that this client created shows its live output."
  (emagent-test-with-chat chat
    (let* ((session (emagent-test-chat-session chat))
           (created (emagent-acp-terminal-create session (list :command "printf" :args ["out\\n"])))
           (id (emagent-acp-json-get (cadr created) :terminalId)))
      (emagent-test--prompt chat "x")
      (emagent-test--update chat :sessionUpdate "tool_call" :toolCallId "t" :title "Run"
                            :content (vector (list :type "terminal" :terminalId id)))
      (emagent-test--render chat)
      (emagent-test-wait (lambda () (emagent-acp-terminal-exit (emagent-acp-terminal-get id))))
      (emagent-test--end-turn chat)
      (should (string-search "#+begin_example\nout\n#+end_example\n: exit 0\n"
                             (emagent-test--body chat))))))

;;;; Plans and permissions

(ert-deftest emagent-plan-updated-in-place ()
  "A plan is one section per turn, replaced by each plan update."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-test--update chat :sessionUpdate "plan"
                          :entries [(:content "one" :priority "high" :status "pending")])
    (emagent-test--render chat)
    (emagent-test--update chat :sessionUpdate "plan"
                          :entries [(:content "one" :priority "high" :status "completed")
                                    (:content "two" :priority "low" :status "in_progress")])
    (emagent-test--end-turn chat)
    (let ((body (emagent-test--body chat)))
      (should (string-search "** Plan\n- [X] one\n- [-] two\n" body))
      (should (= 1 (cl-count-if (lambda (l) (equal l "** Plan")) (split-string body "\n")))))))

(defconst emagent-test--permission
  '(:sessionId "s1"
    :toolCall (:toolCallId "t9" :title "Run rm" :status "pending")
    :options [(:optionId "ok" :name "Allow" :kind "allow_once")
              (:optionId "no" :name "Deny" :kind "reject_once")])
  "A permission request.")

(defun emagent-test--request-permission (chat id)
  "Feed the permission request with JSON-RPC ID to CHAT."
  (emagent-test-feed (emagent-acp-connection-rpc (emagent-test-chat-connection chat))
                     (list :jsonrpc "2.0" :id id :method "session/request_permission"
                           :params emagent-test--permission)))

(ert-deftest emagent-permission-ask-buttons ()
  "The ask policy shows buttons; pressing one answers with its optionId."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-test--request-permission chat 77)
    (emagent-test--render chat)
    (should (string-search "** ? Permission: Run rm\n[Allow] [Deny]\n" (emagent-test--body chat)))
    (should (equal (emagent--state-text (emagent-test-chat-view chat)) "ASK"))
    (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
      (goto-char (point-min))
      (search-forward "[Deny")
      (push-button (1- (point))))
    (should (equal (emagent-test-wire-last (emagent-test-chat-wire chat))
                   '(:jsonrpc "2.0" :id 77 :result (:outcome (:outcome "selected" :optionId "no")))))
    (emagent-test--render chat)
    (should (string-search "** ✗ Permission: Run rm → Deny\n" (emagent-test--body chat)))
    (should-not (string-search "[Allow]" (emagent-test--body chat)))))

(ert-deftest emagent-permission-policy-by-kind ()
  "The allow and reject policies choose an option by its kind."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent--plist-put (emagent-test-chat-session chat) :emagent-policy 'allow)
    (emagent-test--request-permission chat 5)
    (should (equal (emagent-acp-json-get (emagent-test-wire-last (emagent-test-chat-wire chat))
                                         :result :outcome :optionId)
                   "ok"))
    (emagent--plist-put (emagent-test-chat-session chat) :emagent-policy 'reject)
    (emagent-test--request-permission chat 6)
    (should (equal (emagent-acp-json-get (emagent-test-wire-last (emagent-test-chat-wire chat))
                                         :result :outcome :optionId)
                   "no"))
    (emagent-test--render chat)
    (should (string-search "** ✓ Permission: Run rm → Allow" (emagent-test--body chat)))))

(ert-deftest emagent-permission-cancelled-on-cancel ()
  "Cancel answers open requests with cancelled and the section says so."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-test--request-permission chat 8)
    (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
      (emagent-cancel))
    (should (member '(:jsonrpc "2.0" :id 8 :result (:outcome (:outcome "cancelled")))
                    (emagent-test-wire-messages (emagent-test-chat-wire chat))))
    (emagent-test--end-turn chat "cancelled")
    (let ((body (emagent-test--body chat)))
      (should (string-search "Permission: Run rm → cancelled" body))
      (should (string-search ": Stopped: cancelled" body)))))

;;;; Prompts, commands, config

(ert-deftest emagent-interrupt-and-send-prefix ()
  "A prefix cancels once and waits for the old prompt to resolve."
  (dolist (reason '("cancelled" "end_turn"))
    (emagent-test-with-chat chat
      (let ((view (emagent-test-chat-view chat))
            (wire (emagent-test-chat-wire chat)))
        (emagent-test--prompt chat "first")
        (with-current-buffer (emagent--view-buffer view)
          (should-error (emagent-interrupt-and-send) :type 'user-error)
          (emagent--set-input view "second")
          (let ((current-prefix-arg '(4)))
            (call-interactively (key-binding (kbd "C-c C-k"))))
          (should-error (emagent-interrupt-and-send) :type 'user-error))
        (should (equal (plist-get (emagent-test-wire-last wire) :method) "session/cancel"))
        (emagent-test--end-turn chat reason)
        (should (emagent-test-wait (lambda () (string-empty-p (emagent--input view))) 1))
        (let ((blocks (emagent-acp-json-get (emagent-test-wire-last wire) :params :prompt)))
          (should (equal (plist-get (aref blocks 0) :text) "second")))
        (emagent-test--end-turn chat)))))

(ert-deftest emagent-interrupt-and-send-idle ()
  "The named command sends immediately when idle."
  (emagent-test-with-chat chat
    (let ((view (emagent-test-chat-view chat)))
      (with-current-buffer (emagent--view-buffer view)
        (emagent--set-input view "hello")
        (call-interactively #'emagent-interrupt-and-send))
      (should (eq (emagent-acp-session-state (emagent-test-chat-session chat)) 'prompting))
      (should (string-empty-p (emagent--input view))))))

(ert-deftest emagent-interrupt-preserves-edits ()
  "Do not send changes made while cancellation is pending."
  (emagent-test-with-chat chat
    (let ((view (emagent-test-chat-view chat)))
      (emagent-test--prompt chat "first")
      (with-current-buffer (emagent--view-buffer view)
        (emagent--set-input view "second")
        (emagent-interrupt-and-send)
        (emagent--set-input view "edited"))
      (emagent-test--end-turn chat "cancelled")
      (should (emagent-test-wait
               (lambda () (string-search "Draft changed" (emagent-test--body chat))) 1))
      (should (equal (emagent--input view) "edited"))
      (should (eq (emagent-acp-session-state (emagent-test-chat-session chat)) 'idle)))))

(ert-deftest emagent-interrupt-preserves-draft-on-error ()
  "An error ending the old prompt leaves the follow-up unsent."
  (emagent-test-with-chat chat
    (let ((view (emagent-test-chat-view chat))
          (request (emagent-test--prompt chat "first")))
      (with-current-buffer (emagent--view-buffer view)
        (emagent--set-input view "second")
        (emagent-interrupt-and-send))
      (emagent-test-feed (emagent-acp-connection-rpc (emagent-test-chat-connection chat))
                         (list :jsonrpc "2.0" :id (plist-get request :id)
                               :error '(:code -32603 :message "failed")))
      (emagent-test--render chat)
      (should (string-search "Follow-up not sent" (emagent-test--body chat)))
      (should (equal (emagent--input view) "second")))))

(ert-deftest emagent-attachments-become-blocks ()
  "Attached files go with the next prompt as resources, then clear."
  (emagent-test-with-chat chat
    (let ((file (make-temp-file "emagent-att" nil ".txt" "data\n")))
      (unwind-protect
          (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
            (emagent-attach-file file)
            (let ((prompt (emagent-acp-json-get (emagent-test--prompt chat "see") :params :prompt)))
              (should (= (length prompt) 2))
              (should (equal (emagent-acp-json-get (aref prompt 1) :resource :text) "data\n")))
            (should-not (emagent--view-attachments (emagent-test-chat-view chat))))
        (delete-file file)))))

(ert-deftest emagent-binary-attachment-sends-only-link ()
  "A binary file without a recognizable extension travels as a link."
  (emagent-test-with-chat chat
    (let ((file (make-temp-file "emagent-binary" nil nil "GIF89a\0payload")))
      (unwind-protect
          (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
            (emagent-attach-file file)
            (cl-letf (((symbol-function 'emagent--file-text)
                       (lambda (_) (ert-fail "Tried to embed a binary file"))))
              (let ((blocks (emagent-acp-json-get (emagent-test--prompt chat "inspect")
                                                  :params :prompt)))
                (should (equal (aref blocks 1)
                               (emagent-acp-resource-link-block
                                (concat "file://" file) (file-name-nondirectory file)))))))
        (delete-file file)))))

(ert-deftest emagent-busy-session-refuses-prompt ()
  "A prompt while a turn runs is a user error, and nothing is sent."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "one")
    (let ((count (length (emagent-test-wire-lines (emagent-test-chat-wire chat)))))
      (should-error (emagent-send-text (emagent-test-chat-view chat) "two") :type 'user-error)
      (should (= count (length (emagent-test-wire-lines (emagent-test-chat-wire chat))))))))

(ert-deftest emagent-yank-and-resend ()
  "Yank copies the last agent text; resend sends the last prompt again."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "question")
    (emagent-test--say chat "**answer**\n")
    (emagent-test--end-turn chat)
    (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
      (emagent-yank-last-response)
      (should (equal (current-kill 0) "**answer**\n"))
      (emagent-resend-last))
    (should (equal (emagent-acp-json-get (emagent-test-wire-last (emagent-test-chat-wire chat))
                                         :params :prompt)
                   [(:type "text" :text "question")]))
    (should (equal emagent-history '("question")))))

(ert-deftest emagent-history-persists ()
  "The prompt history is saved and read back."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "remember me")
    (let ((emagent-history nil) (emagent--history-loaded nil))
      (emagent--history-load)
      (should (equal emagent-history '("remember me"))))))

(ert-deftest emagent-mode-line-model-and-usage ()
  "The mode line shows state, the model option value and usage."
  (emagent-test-with-chat chat
    (emagent-test--update chat :sessionUpdate "config_option_update"
                          :configOptions [(:id "m" :name "Model" :category "model" :type "select"
                                           :currentValue "big"
                                           :options [(:value "big" :name "Big One")])])
    (emagent-test--update chat :sessionUpdate "usage_update" :used 12000 :size 200000
                          :cost '(:amount 0.5 :currency "USD"))
    (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
      (should (equal (emagent--mode-line) " [idle Big One 12k/200k 0.50 USD]")))))

(ert-deftest emagent-config-sets-select-option ()
  "The config menu sets a select option from the advertised values."
  (emagent-test-with-chat chat
    (emagent-test--update chat :sessionUpdate "config_option_update"
                          :configOptions [(:id "effort" :name "Effort" :type "select"
                                           :currentValue "low"
                                           :options [(:value "low" :name "Low")
                                                     (:value "high" :name "High")])])
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt &rest _) (if (string-prefix-p "Option" prompt) "Effort: Low" "High"))))
      (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
        (emagent-config)))
    (should (equal (plist-get (emagent-test-wire-last (emagent-test-chat-wire chat)) :params)
                   '(:sessionId "s1" :configId "effort" :value "high")))))

(ert-deftest emagent-send-command-from-advertised ()
  "Commands come from available_commands_update and send as /name input."
  (emagent-test-with-chat chat
    (emagent-test--update chat :sessionUpdate "available_commands_update"
                          :availableCommands [(:name "review" :description "Review"
                                               :input (:hint "focus"))])
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "review"))
              ((symbol-function 'read-string) (lambda (&rest _) "tests")))
      (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
        (emagent-send-command)))
    (should (equal (emagent-acp-json-get (emagent-test-wire-last (emagent-test-chat-wire chat))
                                         :params :prompt)
                   [(:type "text" :text "/review tests")]))))

;;;; Many views and sessions

(defun emagent-test--feed-list (chat sessions)
  "Answer the last request on CHAT with the session/list result SESSIONS."
  (emagent-test--reply chat (list :sessions (vconcat sessions))))

(ert-deftest emagent-session-choice-labels ()
  "The choice label leads with the title, else only the id names it."
  (let ((label (lambda (info) (car (emagent--session-choice info)))))
    ;; The agent gave a title.
    (should (equal (funcall label '(:sessionId "s1" :cwd "/tmp/p"
                                    :title "Fix the bug" :updatedAt "2025-01-02T03:04:05Z"))
                   "Fix the bug  2025-01-02T03:04:05Z  (s1)"))
    ;; No title: the id alone identifies the choice.
    (should (equal (funcall label '(:sessionId "s2" :cwd "/tmp/proj"))
                   "(s2)"))
    ;; A blank or null title is no title.
    (should (equal (funcall label '(:sessionId "s3" :cwd "/tmp/x" :title ""))
                   "(s3)"))
    (should (equal (funcall label '(:sessionId "s4" :cwd "/tmp/x" :title :null))
                   "(s4)"))
    ;; One-line only: a multiline title never breaks the heading.
    (should (equal (funcall label '(:sessionId "s5" :cwd "/tmp/p"
                                    :title "one\ntwo\n* three"))
                   "one two * three  (s5)"))))

(ert-deftest emagent-header-truncates-long-title ()
  "The header line cuts a long title to `emagent-title-width'."
  (let ((emagent-title-width 48)
        (long (concat (make-string 48 ?x) "and much more")))
    (should (equal (emagent--truncate-title long)
                   (concat (make-string 48 ?x) "…")))
    (should (equal (emagent--truncate-title (make-string 48 ?x))
                   (make-string 48 ?x)))
    (let ((emagent-title-width nil))
      (should (equal (emagent--truncate-title long) long)))))

(ert-deftest emagent-switch-session-keeps-source-and-loads-target ()
  "The keep-source shortcut opens the target for either default."
  (dolist (emagent-switch-replace-buffer '(t nil))
    (emagent-test-with-chat chat
      (let (shown)
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt table &rest _)
                     (car (all-completions "" table))))
                  ((symbol-function 'pop-to-buffer)
                   (lambda (buffer &rest _) (setq shown buffer))))
          (emagent-test--with-timer-queue
            (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
              (let ((current-prefix-arg (and emagent-switch-replace-buffer '(4))))
                (call-interactively #'emagent-switch-session)))
            (should (equal (plist-get (emagent-test-wire-last (emagent-test-chat-wire chat))
                                      :method)
                           "session/list"))
            ;; The rpi agent sends no titles: the label is the directory.
            (let ((dir (directory-file-name (expand-file-name temporary-file-directory))))
              (emagent-test--feed-list
               chat (list (list :sessionId "old" :cwd dir)
                          '(:sessionId "named" :cwd "/tmp/p" :title "Named session")))
              ;; completing-read picked the first choice, then the picker loads it.
              (let ((params (plist-get (emagent-test-wire-last (emagent-test-chat-wire chat))
                                       :params)))
                (should (equal (plist-get params :sessionId) "old"))
                (should (equal (plist-get params :cwd) dir)))
              (should (bufferp shown))
              (emagent-test--reply chat nil)
              (should (buffer-live-p (emagent--view-buffer (emagent-test-chat-view chat))))
              (should (equal (emagent-acp-session-title
                              (gethash "old" (emagent-acp-connection-sessions
                                               (emagent-test-chat-connection chat))))
                             nil)))))))))

(ert-deftest emagent-switch-session-replaces-after-load ()
  "The replace shortcut closes the source after load for either default."
  (dolist (emagent-switch-replace-buffer '(t nil))
    (emagent-test-with-chat chat
      (let* ((view (emagent-test-chat-view chat))
             (source (emagent--view-buffer view))
             (connection (emagent-test-chat-connection chat))
             target)
        (save-window-excursion
          (switch-to-buffer source)
          (unwind-protect
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt table &rest _)
                           (car (all-completions "" table)))))
                (emagent-test--with-timer-queue
                  (let ((current-prefix-arg (unless emagent-switch-replace-buffer '(4))))
                    (call-interactively #'emagent-switch-session))
                  (emagent-test--feed-list chat (list '(:sessionId "saved")))
                  (let ((session (gethash "saved" (emagent-acp-connection-sessions connection))))
                    (setq target (emagent-open-session session)))
                  (should (buffer-live-p source))
                  (emagent-test--reply chat nil)
                  (should-not (buffer-live-p source))
                  (should (eq (window-buffer (selected-window)) target))))
            (when (buffer-live-p target)
              (kill-buffer target))))))))

(ert-deftest emagent-switch-session-load-failure-keeps-the-source ()
  "A failed load in the replace shortcut keeps the source chat.
The new chat was never shown, so it is killed and the reason is echoed."
  (let ((emagent-switch-replace-buffer t))
    (emagent-test-with-chat chat
      (let* ((source (emagent--view-buffer (emagent-test-chat-view chat)))
             (chats (lambda () (seq-filter (lambda (b) (eq (buffer-local-value 'major-mode b)
                                                           'emagent-mode))
                                           (buffer-list))))
             (before (funcall chats))
             (messages nil))
        (save-window-excursion
          (switch-to-buffer source)
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt table &rest _) (car (all-completions "" table))))
                    ((symbol-function 'message)
                     (lambda (format &rest args) (push (apply #'format format args) messages))))
            (emagent-test--with-timer-queue
              (call-interactively #'emagent-switch-session)
              (emagent-test--feed-list chat (list '(:sessionId "saved")))
              (let ((load (emagent-test-wire-last (emagent-test-chat-wire chat))))
                (should (equal (plist-get load :method) "session/load"))
                (emagent-test-feed (emagent-acp-connection-rpc (emagent-test-chat-connection chat))
                                   (list :jsonrpc "2.0" :id (plist-get load :id)
                                         :error '(:code -32603 :message "gone")))))))
        (should (buffer-live-p source))
        (should (seq-set-equal-p (funcall chats) before))
        (should (seq-some (lambda (m) (string-prefix-p "Load failed: gone" m)) messages))))))

(ert-deftest emagent-switch-session-preserves-draft-on-resume ()
  "Resuming a session with a plain switch preserves the source draft."
  (let ((emagent-test--caps '(:sessionCapabilities (:list t :resume t))))
    (emagent-test-with-chat chat
      (let* ((view (emagent-test-chat-view chat))
             (source (emagent--view-buffer view))
             target)
        (save-window-excursion
          (switch-to-buffer source)
          (emagent--set-input view "Unsent draft")
          (unwind-protect
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt table &rest _)
                           (car (all-completions "" table)))))
                (emagent-test--with-timer-queue
                  (emagent-switch-session)
                  (emagent-test--feed-list chat (list '(:sessionId "saved")))
                  (should (equal (plist-get (emagent-test-wire-last
                                             (emagent-test-chat-wire chat)) :method)
                                 "session/resume"))
                  (emagent-test--reply chat nil)
                  (setq target (window-buffer (selected-window)))
                  (should-not (eq target source))
                  (should (equal (emagent--input view) "Unsent draft"))))
            (when (and (buffer-live-p target) (not (eq source target)))
              (kill-buffer target))))))))

(ert-deftest emagent-two-sessions-one-connection ()
  "Two sessions on one connection render into their own buffers."
  (emagent-test-with-chat one
    (let ((two (emagent-test-chat :id "s2" :connection (emagent-test-chat-connection one)
                                  :wire (emagent-test-chat-wire one))))
      (unwind-protect
          (progn
            (emagent-test--prompt one "first")
            (emagent-test--prompt two "second")
            (emagent-test--say one "to one\n")
            (emagent-test--say two "to two\n")
            (emagent-test--render one)
            (emagent-test--render two)
            (should (string-search "to one" (emagent-test--body one)))
            (should-not (string-search "to two" (emagent-test--body one)))
            (should (string-search "to two" (emagent-test--body two)))
            (should (= 2 (length (emagent--all-sessions-of (emagent-test-chat-connection one))))))
        (emagent-test--kill two)))))

(defun emagent--all-sessions-of (connection)
  "Return the live sessions of CONNECTION."
  (emagent-acp-connection-session-list connection))

(ert-deftest emagent-second-view-replays-transcript ()
  "A new view of a session shows the transcript so far."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "q")
    (emagent-test--say chat "a\n")
    (emagent-test--update chat :sessionUpdate "tool_call" :toolCallId "t" :title "Tool"
                          :status "completed")
    (emagent-test--end-turn chat)
    (let ((view (emagent--make-view (emagent-test-chat-connection chat) temporary-file-directory)))
      (unwind-protect
          (progn
            (emagent--attach view (emagent-test-chat-session chat))
            (emagent--render view t)
            (with-current-buffer (emagent--view-buffer view)
              (should (string-search "* You\nq\n* Assistant\na\n** ✓ Tool\n"
                                     (buffer-substring-no-properties
                                      (point-min) (point-max))))))
        (let ((kill-buffer-query-functions nil))
          (kill-buffer (emagent--view-buffer view)))))
    ;; The first view still works.
    (should (emagent--session-views (emagent-test-chat-session chat)))))

(ert-deftest emagent-kill-last-view-closes-session ()
  "Killing the last view of a session closes it."
  (let* ((chat (emagent-test-chat))
         (session (emagent-test-chat-session chat)))
    (let ((kill-buffer-query-functions nil))
      (kill-buffer (emagent--view-buffer (emagent-test-chat-view chat))))
    (should (eq (emagent-acp-session-state session) 'closed))
    (should-not (emagent-acp-connection-live-p (emagent-test-chat-connection chat)))))

(ert-deftest emagent-session-after-killed-view-is-closed ()
  "A session that arrives after its chat buffer was killed is closed."
  (emagent-test-with-chat chat
    (let* ((view (emagent--make-view (emagent-test-chat-connection chat) temporary-file-directory))
           (kill-buffer-query-functions nil))
      (emagent--new-session view)
      (kill-buffer (emagent--view-buffer view))
      (emagent-test--reply chat (list :sessionId "late"))
      (should-not (emagent--view-session view))
      (should-not (gethash "late" (emagent-acp-connection-sessions
                                   (emagent-test-chat-connection chat))))
      ;; The other chat keeps the connection.
      (should (emagent-acp-connection-live-p (emagent-test-chat-connection chat))))))

(defun emagent-test--text ()
  "Return the text of the chat buffer, without the prompt."
  (let ((view emagent--buffer-view))
    (concat (buffer-substring-no-properties (point-min) (emagent--view-output view))
            (buffer-substring-no-properties (emagent--view-input view) (point-max)))))

(defun emagent-test--type (chat text)
  "Type TEXT at the end of the buffer of CHAT, as a user would."
  (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
    (goto-char (point-max))
    (insert text)
    (undo-boundary)))

(ert-deftest emagent-input-area-sends-and-clears ()
  "The prompt typed at the end is sent with C-c C-c, and the input clears."
  (emagent-test-with-chat chat
    (let ((buffer (emagent--view-buffer (emagent-test-chat-view chat))))
      (should (eq (keymap-lookup emagent-mode-map "C-c C-c") #'emagent-send))
      (emagent-test--type chat "  fix the bug\nplease  ")
      (with-current-buffer buffer (emagent-send))
      (should (equal (emagent-acp-json-get (emagent-test-wire-last (emagent-test-chat-wire chat))
                                           :params :prompt)
                     [(:type "text" :text "fix the bug\nplease")]))
      (emagent-test--say chat "ok\n")
      (emagent-test--end-turn chat)
      (with-current-buffer buffer
        (should (equal (emagent-test--text) "* You\nfix the bug\nplease\n* Assistant\nok\n"))
        (should (= (emagent--view-input (emagent-test-chat-view chat)) (point-max)))))))

(ert-deftest emagent-transcript-is-read-only ()
  "Only the input area can change; the transcript refuses edits."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "q")
    (emagent-test--end-turn chat)
    (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
      (goto-char (point-min))
      (should-error (insert "x") :type 'text-read-only)
      (should-error (delete-region (point-min) (point-max)) :type 'text-read-only)
      (goto-char (point-max))
      (insert "next")
      (should (string-suffix-p "next" (emagent-test--text))))))

(ert-deftest emagent-shift-undo-moves-every-entry-kind ()
  "Each kind of `buffer-undo-list' entry at or after POSITION moves."
  (with-temp-buffer
    (let* ((marker (copy-marker 1))
           (buffer-undo-list
            (list nil 12 3 (cons 12 15) (cons 3 5) (cons "abc" 12) (cons "abc" -12)
                  (cons "abc" 3) (cl-list* nil 'face nil 12 15) (cl-list* nil 'face nil 3 5)
                  (cons t 0) (cons marker 2) (list 'apply 'ignore))))
      (emagent--shift-undo 5 10)
      (should (equal buffer-undo-list
                     (list nil 17 3 (cons 17 20) (cons 3 5) (cons "abc" 17) (cons "abc" -17)
                           (cons "abc" 3) (cl-list* nil 'face nil 17 20) (cl-list* nil 'face nil 3 5)
                           (cons t 0) (cons marker 2) (list 'apply 'ignore)))))))

(ert-deftest emagent-input-survives-streaming-and-undo ()
  "Text that arrives while the user types goes above the input; undo works."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "q")
    (let ((buffer (emagent--view-buffer (emagent-test-chat-view chat))))
      (with-current-buffer buffer (buffer-enable-undo))
      (emagent-test--type chat "draft")
      (emagent-test--type chat " two")
      (emagent-test--say chat "streamed line\n")
      (emagent-test--render chat)
      (with-current-buffer buffer
        (should (equal (emagent-test--text) "* You\nq\n* Assistant\nstreamed line\ndraft two"))
        (should (equal (emagent--input (emagent-test-chat-view chat)) "draft two"))
        ;; Point stayed in the input.
        (should (= (point) (point-max)))
        (let ((last-command nil)) (undo))
        (should (equal (emagent--input (emagent-test-chat-view chat)) "draft"))
        (should (string-prefix-p "* You\nq\n* Assistant\nstreamed line\n" (emagent-test--text)))))))

(ert-deftest emagent-input-history ()
  "M-p and M-n in the input area walk the prompt history."
  (emagent-test-with-chat chat
    (setq emagent-history '("newest" "older"))
    (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
      (goto-char (point-max))
      (emagent-previous-prompt 1)
      (should (equal (emagent--input (emagent-test-chat-view chat)) "newest"))
      (emagent-previous-prompt 1)
      (should (equal (emagent--input (emagent-test-chat-view chat)) "older"))
      (emagent-next-prompt 1)
      (should (equal (emagent--input (emagent-test-chat-view chat)) "newest"))
      (emagent-next-prompt 1)
      (should (equal (emagent--input (emagent-test-chat-view chat)) "")))))

(ert-deftest emagent-reuses-project-chat ()
  "`emagent' returns to the chat of the agent and directory; a prefix makes a new one."
  (emagent-test-with-chat chat
    (let* ((view (emagent-test-chat-view chat))
           (emagent--connections (list (emagent-test-chat-connection chat)))
           (dir (emagent--view-directory view))
           (started nil))
      (cl-letf (((symbol-function 'emagent-start) (lambda (&rest args) (setq started args) view)))
        (save-window-excursion
          (should (eq (emagent "fake" dir) view))
          (should-not started)
          (emagent "fake" dir t)
          (should (equal started (list "fake" dir :new-process nil)))
          (emagent "fake" dir 'process)
          (should (equal started (list "fake" dir :new-process t))))))))

(ert-deftest emagent-buffer-name-is-project-and-agent ()
  "A chat buffer is named after its directory and its agent."
  (emagent-test-with-chat chat
    (should (string-match-p "\\`\\*emagent: [^<]+<fake>\\*\\'"
                            (buffer-name (emagent--view-buffer (emagent-test-chat-view chat)))))))

(ert-deftest emagent-permission-minibuffer-only-when-chat-selected ()
  "A permission request is asked in the minibuffer only from the selected chat."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (let* ((view (emagent-test-chat-view chat))
           (session (emagent-test-chat-session chat))
           (asked 0))
      (emagent-test--request-permission chat 9)
      (let ((params (plist-get (car (emagent-acp-session-pending-permissions session)) :params)))
        (cl-letf (((symbol-function 'read-multiple-choice)
                   (lambda (_prompt choices &rest _)
                     (setq asked (1+ asked))
                     (seq-find (lambda (c) (equal (nth 1 c) "Allow")) choices))))
          (save-window-excursion
            (switch-to-buffer (get-buffer-create " *other*"))
            (emagent--prompt-permission session params)
            (should (= asked 0))
            (switch-to-buffer (emagent--view-buffer view))
            (emagent--prompt-permission session params)
            (should (= asked 1))))
        (kill-buffer " *other*")
        (should (equal (emagent-acp-json-get (emagent-test-wire-last (emagent-test-chat-wire chat))
                                             :result :outcome :optionId)
                       "ok"))))))

(ert-deftest emagent-global-mode-line-counts ()
  "`emagent-mode-line-mode' shows running and asking sessions."
  (emagent-test-with-chat chat
    (let ((emagent--connections (list (emagent-test-chat-connection chat)))
          (global-mode-string nil))
      (unwind-protect
          (progn
            (emagent-mode-line-mode 1)
            (should (equal emagent--global-text ""))
            (emagent-test--prompt chat "x")
            (should (equal emagent--global-text " ACP[1 run]"))
            (emagent-test--request-permission chat 4)
            (should (equal (substring-no-properties emagent--global-text) " ACP[1 ask]"))
            (emagent-test--end-turn chat)
            ;; The request came while no window showed the chat.
            (should (equal emagent--global-text " ACP[1 new]"))
            (cl-letf (((symbol-function 'emagent--view-visible-p) (lambda (_) t)))
              (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
                (emagent--window-change)))
            (should (equal emagent--global-text "")))
        (emagent-mode-line-mode -1))
      (should-not (member '(:eval emagent--global-text) global-mode-string)))))

(ert-deftest emagent-turn-end-message-when-hidden ()
  "A turn that ends in a hidden chat says so in the echo area."
  (let ((emagent-turn-end-functions nil) (said nil))
    (emagent-test-with-chat chat
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args) (push (apply #'format format args) said))))
        (emagent--run-turn-end (emagent-test-chat-view chat) "end_turn"))
      (should (seq-find (lambda (m) (string-match-p "finished (end_turn)" m)) said)))))

(ert-deftest emagent-turn-end-message-can-be-silenced ()
  "`emagent-notify-when-hidden' nil keeps the echo area quiet."
  (let ((emagent-turn-end-functions nil) (emagent-notify-when-hidden nil) (said nil))
    (emagent-test-with-chat chat
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args) (push (apply #'format format args) said))))
        (emagent--run-turn-end (emagent-test-chat-view chat) "end_turn"))
      (should-not said)
      (should (emagent--view-unseen (emagent-test-chat-view chat))))))

(ert-deftest emagent-project-mode-binds-project-map ()
  "`emagent-project-mode' adds a key and a switch command, and removes them."
  (require 'project)
  (let ((project-switch-commands (copy-tree project-switch-commands))
        (project-prefix-map (copy-keymap project-prefix-map)))
    (emagent-project-mode 1)
    (unwind-protect
        (progn
          (should (eq (keymap-lookup project-prefix-map "a") #'emagent-project))
          (should (assq 'emagent-project project-switch-commands)))
      (emagent-project-mode -1))
    (should-not (keymap-lookup project-prefix-map "a"))
    (should-not (assq 'emagent-project project-switch-commands))))

(ert-deftest emagent-pipe-full-turn ()
  "Over real pipes, with real timers: the emagent command and a whole turn."
  (let* ((emagent-history-file (make-temp-file "emagent-history"))
         (emagent--history-loaded t) (emagent-history nil)
         (emagent-agents `(("fake" :command ,(emagent-test-fake-agent-command "client-turn"))))
         (emagent-permission-policy 'allow)
         (view (save-window-excursion (emagent "fake" temporary-file-directory))))
    (unwind-protect
        (progn
          (should (emagent-test-wait (lambda () (emagent--view-session view))))
          (emagent-send-text view "list files")
          (should (emagent-test-wait
                   (lambda () (eq (emagent-acp-session-state (emagent--view-session view)) 'idle))))
          (should (emagent-test-wait
                   (lambda () (with-current-buffer (emagent--view-buffer view)
                                (string-search "Done." (emagent-test--text))))))
          (with-current-buffer (emagent--view-buffer view)
            (should (string-search "* You\nlist files\n* Assistant\nLet me check.\n** ✓ ls\n"
                                   (buffer-substring-no-properties
                                    (point-min) (point-max))))
            (should (equal (emagent--mode-line) " [idle M1 allow]"))))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (kill-buffer (emagent--view-buffer view)))
      (delete-file emagent-history-file))))

(defun emagent-test--probe-updates (file)
  "Return the session/update params of the probe FILE, in order."
  (with-temp-buffer
    (insert-file-contents (expand-file-name (concat "../docs/probes/" file) emagent-test-dir))
    (let ((updates nil))
      (goto-char (point-min))
      (while (not (eobp))
        (let ((message (emagent-acp-json-parse (buffer-substring (point) (line-end-position)))))
          (when (equal (plist-get message :method) "session/update")
            (push (emagent-acp-json-get message :params :update) updates)))
        (forward-line 1))
      (nreverse updates))))

(ert-deftest emagent-probe-replays-render ()
  "Every recorded turn renders to well-formed Org with its tool section."
  (dolist (probe '("claude-prompt-turn.jsonl" "codex-prompt-turn.jsonl"
                   "codex-exec-turn.jsonl" "agy-prompt-turn.jsonl"
                   "agy-exec-turn.jsonl"))
    (emagent-test-with-chat chat
      (emagent-test--prompt chat "probe")
      (dolist (update (emagent-test--probe-updates probe))
        (apply #'emagent-test--update chat update))
      (emagent-test--end-turn chat)
      (let ((body (emagent-test--body chat))
            (tool (car (seq-filter #'emagent-acp-tool-call-p
                                   (emagent-acp-session-transcript (emagent-test-chat-session chat))))))
        (ert-info (probe :prefix "Probe: ")
          (should (string-prefix-p "* You\nprobe\n* Assistant\n" body))
          (should (emagent-test--org-well-formed-p body))
          (should (string-search (concat "** " (emagent--tool-icon (emagent-acp-tool-call-status tool)) " ")
                                 body))
          (should-not (string-search "\e" body))
          ;; Each tool call has exactly one section.
          (should (= (length (seq-filter (lambda (l) (string-match-p "\\`\\*\\* [▸✓✗⊘] " l))
                                         (split-string body "\n")))
                     1)))))))

;;;; Session teardown

(defun emagent-test--teardown-methods (chat)
  "Return the session/close and session/delete requests CHAT sent, oldest first."
  (seq-filter (lambda (method) (member method '("session/close" "session/delete")))
              (mapcar (lambda (m) (plist-get m :method))
                      (emagent-test-wire-messages (emagent-test-chat-wire chat)))))

(ert-deftest emagent-keep-busy-session-nil-asks-then-closes ()
  "By default killing the last busy chat asks, then closes the session."
  (let ((asked nil))
    (emagent-test-with-chat chat
      (let ((session (emagent-test-chat-session chat))
            (connection (emagent-test-chat-connection chat)))
        (setf (emagent-acp-session-state session) 'prompting)
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (&rest _) (setq asked t) t)))
          (kill-buffer (emagent--view-buffer (emagent-test-chat-view chat))))
        (should asked)
        (should (eq (emagent-acp-session-state session) 'closed))
        (should-not (emagent-acp-connection-live-p connection))))))

(ert-deftest emagent-keep-busy-session-lets-a-turn-finish ()
  "With `emagent-keep-busy-session', the session stays until the work ends."
  (let ((emagent-keep-busy-session t))
    (emagent-test-with-chat chat
      (let ((session (emagent-test-chat-session chat))
            (connection (emagent-test-chat-connection chat)))
        (setf (emagent-acp-session-state session) 'prompting)
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (kill-buffer (emagent--view-buffer (emagent-test-chat-view chat))))
        (should (eq (emagent-acp-session-state session) 'prompting))
        (should (emagent-acp-connection-live-p connection))
        (should-not (emagent-session-views session))
        (emagent-acp--notify session (list :type 'turn-end :stop-reason "end_turn"))
        (should (eq (emagent-acp-session-state session) 'closed))
        (should-not (emagent-acp-connection-live-p connection))))))

(ert-deftest emagent-keep-busy-session-waits-for-loading ()
  "A loading session is kept until it settles when the last chat dies."
  (let ((emagent-keep-busy-session t))
    (emagent-test-with-chat chat
      (let ((session (emagent-test-chat-session chat))
            (connection (emagent-test-chat-connection chat)))
        (setf (emagent-acp-session-state session) 'loading)
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (kill-buffer (emagent--view-buffer (emagent-test-chat-view chat))))
        (should (eq (emagent-acp-session-state session) 'loading))
        (should (emagent-acp-connection-live-p connection))
        (setf (emagent-acp-session-state session) 'idle)
        (emagent-acp--notify session (list :type 'state))
        (should (eq (emagent-acp-session-state session) 'closed))
        (should-not (emagent-acp-connection-live-p connection))))))

(ert-deftest emagent-keep-busy-session-permission-request-without-chat ()
  "A permission request stays pending when no chat shows the kept session."
  (let ((emagent-keep-busy-session t)
        (emagent-permission-prompt t)
        (messages nil))
    (emagent-test-with-chat chat
      (let ((session (emagent-test-chat-session chat))
            (connection (emagent-test-chat-connection chat)))
        (setf (emagent-acp-session-state session) 'prompting)
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'message)
                   (lambda (format &rest args)
                     (push (apply #'format format args) messages))))
          (kill-buffer (emagent--view-buffer (emagent-test-chat-view chat)))
          (emagent-test--request-permission chat 77)
          (should-not (emagent-session-views session))
          (should (emagent-acp-session-pending-permissions session))
          (should (seq-some (lambda (text)
                              (string-search "permission request" text))
                            messages))
          (should (emagent-acp-connection-live-p connection)))))))

(ert-deftest emagent-kill-last-buffer-sends-one-teardown ()
  "The last chat sends at most one teardown: delete when empty, else close.
A prompt that failed still counts as use."
  (pcase-dolist (`(,option ,caps ,use ,expected)
                 '((t (:close nil :delete nil) nil ("session/delete"))
                   (t (:close nil) nil ("session/close"))
                   (t (:close nil :delete nil) ended ("session/close"))
                   (t (:delete nil) failed nil)
                   (nil (:close nil :delete nil) nil ("session/close"))))
    (let ((emagent-delete-empty-session option)
          (emagent-test--caps (list :sessionCapabilities caps)))
      (emagent-test-with-chat chat
        (pcase use
          ('ended (emagent-test--prompt chat "hello")
                  (emagent-test--end-turn chat))
          ('failed
           (let ((prompt (emagent-test--prompt chat "hello")))
             (emagent-test-feed (emagent-acp-connection-rpc (emagent-test-chat-connection chat))
                                (list :jsonrpc "2.0" :id (plist-get prompt :id)
                                      :error '(:code -32603 :message "boom"))))
           (should (eq (emagent-acp-session-state (emagent-test-chat-session chat)) 'idle))))
        (emagent-test--kill chat)
        (ert-info ((format "%S" (list option caps use)))
          (should (equal (emagent-test--teardown-methods chat) expected))
          (should (eq (emagent-acp-session-state (emagent-test-chat-session chat)) 'closed))
          (should-not (emagent-acp-connection-live-p (emagent-test-chat-connection chat))))))))

(ert-deftest emagent-kill-unused-buffer-releases-its-terminals ()
  "Deleting an empty session also releases its terminals, as a close does."
  (let ((emagent-delete-empty-session t)
        (emagent-test--caps '(:sessionCapabilities (:delete nil)))
        released)
    (emagent-test-with-chat chat
      (cl-letf (((symbol-function 'emagent-acp-terminal-release-session)
                 (lambda (session) (push session released))))
        (emagent-test--kill chat))
      (should (equal released (list (emagent-test-chat-session chat)))))))

(ert-deftest emagent-kill-loaded-buffer-before-replay-keeps-the-session ()
  "Closing a loading chat preserves the existing remote session."
  (let ((emagent-delete-empty-session t)
        (emagent-test--caps '(:loadSession t :sessionCapabilities (:delete nil))))
    (emagent-test-with-chat chat
      (let* ((connection (emagent-test-chat-connection chat))
             (view (emagent--make-view connection temporary-file-directory))
             (kill-buffer-query-functions nil))
        (emagent-acp-session-load
         connection "saved-session" temporary-file-directory
         :on-subscribe (lambda (session) (emagent--attach view session)))
        (should (eq (emagent-acp-session-state (emagent--view-session view)) 'loading))
        (kill-buffer (emagent--view-buffer view))
        (should-not (emagent-test--teardown-methods chat))))))

(ert-deftest emagent-new-session-does-nothing-when-the-buffer-is-dead ()
  "A connection that becomes ready after its chat died sends no session/new."
  (emagent-test-with-chat chat
    (let ((view (emagent-test-chat-view chat))
          (wire (emagent-test-chat-wire chat)))
      (kill-buffer (emagent--view-buffer view))
      (let ((before (length (emagent-test-wire-lines wire))))
        (emagent--new-session view)
        (should (= before (length (emagent-test-wire-lines wire))))))))

(ert-deftest emagent-kill-loading-buffer-does-not-ask-by-default ()
  "With `emagent-keep-busy-session' nil, killing a loading chat does not ask."
  (let ((emagent-keep-busy-session nil)
        (emagent-delete-empty-session t)
        (emagent-test--caps '(:loadSession t :sessionCapabilities (:delete nil)))
        (asked nil))
    (emagent-test-with-chat chat
      (let ((connection (emagent-test-chat-connection chat))
            (view (emagent--make-view (emagent-test-chat-connection chat)
                                      temporary-file-directory)))
        (emagent-acp-session-load
         connection "saved-session" temporary-file-directory
         :on-subscribe (lambda (session) (emagent--attach view session)))
        (should (eq (emagent-acp-session-state (emagent--view-session view)) 'loading))
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (&rest _) (setq asked t) t)))
          (kill-buffer (emagent--view-buffer view)))
        (should-not asked)
        (should-not (emagent-test--teardown-methods chat))))))

(ert-deftest emagent-kill-one-of-two-views-keeps-the-empty-session ()
  "Only the last view of an empty session deletes it."
  (let ((emagent-delete-empty-session t)
        (emagent-test--caps '(:sessionCapabilities (:delete nil))))
    (emagent-test-with-chat chat
      (let* ((session (emagent-test-chat-session chat))
             (view (emagent--make-view (emagent-test-chat-connection chat)
                                       temporary-file-directory))
             (kill-buffer-query-functions nil))
        (emagent--attach view session)
        (kill-buffer (emagent--view-buffer view))
        (should-not (emagent-test--teardown-methods chat))
        (should (eq (emagent-acp-session-state session) 'idle))
        (emagent-test--kill chat)
        (should (equal (emagent-test--teardown-methods chat) '("session/delete")))))))

(ert-deftest emagent-kill-resumed-buffer-keeps-the-session ()
  "A resumed session starts with no transcript, and is still kept."
  (let ((emagent-delete-empty-session t)
        (emagent-test--caps '(:sessionCapabilities (:resume nil :delete nil))))
    (emagent-test-with-chat chat
      (let* ((connection (emagent-test-chat-connection chat))
             (view (emagent--make-view connection temporary-file-directory))
             (kill-buffer-query-functions nil))
        (emagent-acp-session-resume connection "saved" temporary-file-directory
                                    :on-success (lambda (s) (emagent--attach view s)))
        (emagent-test--reply chat nil)
        (let ((session (emagent--view-session view)))
          (should (eq (emagent-acp-session-state session) 'idle))
          (should-not (emagent-acp-session-transcript session)))
        (kill-buffer (emagent--view-buffer view))
        (should-not (emagent-test--teardown-methods chat))))))

(ert-deftest emagent-sessions-close-sends-one-teardown ()
  "`k' in the sessions buffer deletes an empty session or closes a used one, once."
  (require 'emagent-sessions)
  (let ((emagent-delete-empty-session t)
        (emagent-test--caps '(:sessionCapabilities (:close nil :delete nil))))
    (dolist (used '(nil t))
      (emagent-test-with-chat chat
        (when used
          (emagent-test--prompt chat "hello")
          (emagent-test--end-turn chat))
        (cl-letf (((symbol-function 'emagent-sessions--session)
                   (lambda () (emagent-test-chat-session chat)))
                  ((symbol-function 'emagent-sessions-refresh) #'ignore)
                  ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (emagent-sessions-close))
        (ert-info ((format "used: %s" used))
          (should (equal (emagent-test--teardown-methods chat)
                         (if used '("session/close") '("session/delete"))))
          (should-not (buffer-live-p (emagent--view-buffer (emagent-test-chat-view chat)))))))))

(ert-deftest emagent-kill-last-view-forgets-the-connection ()
  "The last chat on a connection stops it, and the connection list drops it."
  (let* ((chat (emagent-test-chat :on-exit #'emagent--exited))
         (connection (emagent-test-chat-connection chat))
         (emagent--connections (list connection)))
    (emagent-test--kill chat)
    (should-not (emagent-acp-connection-live-p connection))
    (should-not (memq connection emagent--connections))))

(ert-deftest emagent-agent-exit-forgets-the-connection ()
  "An agent that exits leaves the connection list.
Its terminals are still released when the last chat goes, though
the session is closed by then."
  (let* ((chat (emagent-test-chat :on-exit #'emagent--exited))
         (connection (emagent-test-chat-connection chat))
         (emagent--connections (list connection))
         released)
    (emagent-acp-rpc--closed (emagent-acp-connection-rpc connection) "killed")
    (should-not (memq connection emagent--connections))
    (should (eq (emagent-acp-session-state (emagent-test-chat-session chat)) 'closed))
    (cl-letf (((symbol-function 'emagent-acp-terminal-release-session)
               (lambda (session) (push session released))))
      (emagent-test--kill chat))
    (should (equal released (list (emagent-test-chat-session chat))))))

;;;; Startup failures

(ert-deftest emagent-failed-start-is-not-reported-as-an-exit ()
  "The chat shows what the agent said, and not the shutdown after it.
The two callbacks are the ones `emagent--connect' and `emagent-start'
install, on a connection that fails its `initialize'."
  (let* ((pair (emagent-test-rpc))
         (connection (emagent-acp-connect
                      :rpc (car pair) :name "fake"
                      :on-error (lambda (connection err)
                                  (emagent--run-waiting connection err))
                      :on-exit #'emagent--exited))
         (view (emagent--make-view connection temporary-file-directory)))
    (unwind-protect
        (progn
          (emagent--when-ready
           connection
           (lambda () (emagent--new-session view))
           (lambda (err)
             (emagent--note view (format "Agent failed: %s"
                                         (emagent--error-text err)))))
          (emagent-test-feed (car pair)
                             '(:jsonrpc "2.0" :id 0
                               :error (:code -32600 :message "no login")))
          (emagent--render view t)
          (let ((text (with-current-buffer (emagent--view-buffer view)
                        (buffer-string))))
            (should (string-match-p "Agent failed: no login (-32600)" text))
            (should-not (string-match-p "shutdown" text)))
          (with-temp-buffer
            (emagent-status-mode)
            (setq emagent--status-view view)
            (revert-buffer)
            (should (string-search "Error:        no login (-32600)" (buffer-string)))
            (should (string-search "(shutdown)" (buffer-string)))))
      (kill-buffer (emagent--view-buffer view))
      (emagent-acp-disconnect connection))))

;;;; Diagnostics

(ert-deftest emagent-status-navigation ()
  "Keep button navigation and inherited special mode bindings."
  (with-temp-buffer
    (emagent-status-mode)
    (should (eq (key-binding (kbd "TAB")) #'forward-button))
    (should (eq (key-binding (kbd "<backtab>")) #'backward-button))
    (should (eq (key-binding (kbd "q")) #'quit-window))))

(ert-deftest emagent-status-and-traffic-over-pipes ()
  "Status and the traffic viewer expose diagnostics for the chat's process."
  (let* ((emagent-agents
          (list (list "fake" :command (emagent-test-fake-agent-command "diagnostics"))))
         (emagent--connections nil)
         (temporary-file-directory
          (file-name-as-directory (make-temp-file "emagent-diagnostics-" t)))
         (file (expand-file-name "chosen.jsonl" temporary-file-directory))
         (emagent-history-file (make-temp-file "emagent-history"))
         (emagent--history-loaded t)
         (emagent-history nil)
         (view (emagent-start "fake" temporary-file-directory))
         (chat (emagent--view-buffer view))
         (connection (emagent--view-connection view))
         (stderr (emagent--plist connection :emagent-stderr))
         status traffic details raw)
    (unwind-protect
        (save-window-excursion
          (should (emagent-test-wait (lambda () (emagent--view-session view))))
          (setq status (with-current-buffer chat (window-buffer (emagent-status))))
          (with-current-buffer status
            (should (string-search "Started:" (buffer-string)))
            (should (string-search "Ready:" (buffer-string)))
            (should (string-search "agent starting" (buffer-string)))
            (should (string-search "ACP capture:  off" (buffer-string))))
          (with-current-buffer chat
            (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) file)))
              (call-interactively #'emagent-start-acp-capture)))
          (with-current-buffer status
            (revert-buffer)
            (should (string-search "ACP capture:  recording" (buffer-string))))
          (emagent-send-text view "Go")
          (should (emagent-test-wait
                   (lambda ()
                     (and (emagent--plist connection :emagent-exit)
                          (with-current-buffer stderr
                            (string-search "agent shutting down" (buffer-string)))))
                   2))
          (with-current-buffer status
            (revert-buffer)
            (should (string-search "Exited:" (buffer-string)))
            (should (string-search "agent shutting down" (buffer-string)))
            (should (string-search "Last stop:    end_turn" (buffer-string)))
            (should (string-search "ACP capture:  stopped" (buffer-string)))
            (goto-char (point-min))
            (search-forward "Open ACP log")
            (button-activate (button-at (1- (point))))
            (setq raw (current-buffer)))
          (with-current-buffer raw
            (should buffer-read-only)
            (should (file-equal-p buffer-file-name file))
            (should (string-search "\"method\":\"session/prompt\"" (buffer-string)))
            (should-not (string-search "\"method\":\"initialize\"" (buffer-string)))
            (should-not (string-search "capture-test-secret" (buffer-string))))
          (with-current-buffer status
            (goto-char (point-min))
            (search-forward "Inspect ACP traffic")
            (button-activate (button-at (1- (point))))
            (setq traffic (current-buffer)))
          (with-current-buffer traffic
            (goto-char (point-min))
            (should (looking-at-p ".*Client.*session/prompt"))
            (should (search-forward "agent_message_chunk" nil t))
            (should (search-forward "Response" nil t))
            (setq details (window-buffer (emagent-traffic-show-message)))
            (with-current-buffer details
              (should (string-search "\"stopReason\"" (buffer-string)))
              (should (string-search "<redacted>" (buffer-string)))
              (should-not (string-search "capture-test-secret" (buffer-string)))))
          (should (= (logand (file-modes file) #o077) 0)))
      (emagent-acp-disconnect connection)
      (mapc #'kill-buffer (delq nil (list status traffic details raw chat stderr)))
      (delete-file emagent-history-file)
      (delete-directory temporary-file-directory t))))

(ert-deftest emagent-status-without-a-traffic-recording ()
  "Status offers to start a capture for a live connection."
  (emagent-test-with-chat chat
    (save-window-excursion
      (let ((status (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
                      (window-buffer (emagent-status)))))
        (unwind-protect
            (with-current-buffer status
              (should (string-search "ACP capture:  off" (buffer-string)))
              (should (string-search "Start ACP capture" (buffer-string))))
          (kill-buffer status))))))

(ert-deftest emagent-stop-acp-capture-restores-the-connection-logger ()
  "Stop flushes promptly, and capture leaves existing files and loggers alone."
  (emagent-test-with-chat chat
    (let* ((directory (make-temp-file "emagent-capture-" t))
           (file (expand-file-name "capture.jsonl" directory))
           (existing (expand-file-name "existing.jsonl" directory))
           (rpc (emagent-acp-connection-rpc (emagent-test-chat-connection chat)))
           (seen nil)
           (previous (lambda (_rpc _direction text) (push text seen))))
      (unwind-protect
          (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
            (setf (emagent-acp-rpc-log-function rpc) previous)
            (write-region "Keep me" nil existing nil 'silent)
            (should-error (emagent-start-acp-capture existing) :type 'file-already-exists)
            (should (equal (with-temp-buffer (insert-file-contents existing) (buffer-string))
                           "Keep me"))
            (emagent-start-acp-capture file)
            (should-error (emagent-start-acp-capture existing) :type 'user-error)
            (emagent-test--prompt chat "Within capture")
            (emagent-test--end-turn chat)
            (emagent-stop-acp-capture)
            (should (eq (emagent-acp-rpc-log-function rpc) previous))
            (emagent-test--prompt chat "After capture")
            (emagent-test--end-turn chat)
            (should (= (length seen) 2))
            (let ((messages (emagent-acp-traffic-read file)))
              (should (= (length messages) 1))
              (should (equal (emagent-acp-json-get (cdar messages) :method) "session/prompt"))
              (should (equal (plist-get (aref (emagent-acp-json-get (cdar messages) :params :prompt)
                                             0)
                                        :text)
                             "Within capture"))))
        (delete-directory directory t)))))

(ert-deftest emagent-stop-acp-capture-reports-background-write-failure ()
  "Status and stop report an earlier write failure even if writes work again."
  (emagent-test-with-chat chat
    (let* ((directory (make-temp-file "emagent-capture-" t))
           (file (expand-file-name "capture.jsonl" directory))
           (connection (emagent-test-chat-connection chat))
           (view (emagent-test-chat-view chat)))
      (unwind-protect
          (with-current-buffer (emagent--view-buffer view)
            (emagent-start-acp-capture file)
            (emagent-test--prompt chat "Capture this")
            (emagent-test--end-turn chat)
            (cl-letf (((symbol-function 'write-region)
                       (lambda (&rest _) (signal 'file-error '("Test write failure")))))
              (emagent-acp-traffic--flush-on-timer (emagent--plist connection :emagent-traffic)))
            (with-temp-buffer
              (emagent-status-mode)
              (setq emagent--status-view view)
              (revert-buffer)
              (should (string-search "ACP capture:  write failed" (buffer-string)))
              (should (string-search "Test write failure" (buffer-string))))
            (should-error (emagent-stop-acp-capture) :type 'user-error)
            (should-not (emagent--plist connection :emagent-stop-traffic)))
        (delete-directory directory t)))))

;;;; Lifecycle hooks

(defvar emagent-test--queue nil
  "Timer calls captured by `emagent-test--with-timer-queue', newest first.")

(defun emagent-test--flush ()
  "Run and clear the captured timer calls, oldest first."
  (let ((queue (reverse emagent-test--queue)))
    (setq emagent-test--queue nil)
    (dolist (call queue) (apply (car call) (cdr call)))))

(defmacro emagent-test--with-timer-queue (&rest body)
  "Run BODY with the hook timers queued for `emagent-test--flush'.
Other timers (the drain of the transport, rendering) run at once,
except the spinner, which never runs."
  `(let ((emagent-test--queue nil))
     (cl-letf (((symbol-function 'run-at-time)
                (lambda (_time _repeat function &rest args)
                  (cond ((memq function '(emagent--notify-created emagent--notify-permission))
                         (push (cons function args) emagent-test--queue))
                        ;; A repeating timer must not run at once.
                        ((eq function 'emagent--spin))
                        (t (apply function args)))
                  (timer-create))))
       ,@body)))

(ert-deftest emagent-turn-start-functions ()
  "The turn start hook runs at once, in the chat, before the turn can end."
  ;; Exercise the hook's normal error handling even when ERT enables debugging.
  (let* ((debug-on-error nil)
         (calls nil)
         (emagent-turn-start-functions
          (list (lambda (_view _text) (error "Boom"))
                (lambda (view text) (push (list (current-buffer) view text) calls)))))
    (emagent-test-with-chat chat
      (let ((view (emagent-test-chat-view chat)))
        (emagent-test--with-timer-queue (emagent-test--prompt chat "hi"))
        (should (equal calls (list (list (emagent--view-buffer view) view "hi"))))))))

(ert-deftest emagent-turn-start-functions-local-and-empty ()
  "A buffer-local value works with `t'; an empty hook is fine."
  (let ((calls nil) (emagent-turn-start-functions nil))
    (emagent-test-with-chat chat
      (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
        (add-hook 'emagent-turn-start-functions (lambda (_v text) (push (list 'local text) calls)) nil t)
        (add-hook 'emagent-turn-start-functions (lambda (_v text) (push (list 'global text) calls))))
      (emagent-test--prompt chat "hi")
      (should (equal (sort (mapcar #'symbol-name (mapcar #'car calls)) #'string<)
                     '("global" "local")))
      (should (eq (emagent-acp-session-state (emagent-test-chat-session chat)) 'prompting)))))

(ert-deftest emagent-permission-request-functions ()
  "A request under the policy `ask' calls the hook from a timer; it only observes."
  (let* ((calls nil)
         (emagent-permission-prompt nil)
         (emagent-permission-request-functions
          (list (lambda (view params) (push (cons view params) calls)))))
    (emagent-test-with-chat chat
      (emagent-test--with-timer-queue
       (emagent-test--request-permission chat 9)
       (should-not calls)
       (emagent-test--flush))
      (should (= (length calls) 1))
      (should (eq (car (car calls)) (emagent-test-chat-view chat)))
      (should (plist-get (cdr (car calls)) :options))
      (should (emagent-acp-session-pending-permissions (emagent-test-chat-session chat))))))

(ert-deftest emagent-permission-request-functions-skip-closed ()
  "A request that is closed before the timer runs does not call the hook."
  (let* ((calls nil)
         (emagent-permission-prompt nil)
         (emagent-permission-request-functions (list (lambda (_v _p) (push t calls)))))
    (emagent-test-with-chat chat
      (emagent-test--prompt chat "go")
      (emagent-test--with-timer-queue
       (emagent-test--request-permission chat 9)
       (emagent-acp-cancel (emagent-test-chat-session chat))
       (emagent-test--flush))
      (should-not calls))))

(ert-deftest emagent-session-created-functions ()
  "Attaching a session calls the hook from a timer, with the view."
  (let* ((calls nil)
         (emagent-session-created-functions (list (lambda (view) (push view calls)))))
    (emagent-test--with-timer-queue
     (emagent-test-with-chat chat
       (should-not calls)
       (emagent-test--flush)
       (should (equal calls (list (emagent-test-chat-view chat))))))))

(ert-deftest emagent-session-created-functions-skip-detached ()
  "A chat that is killed before the timer runs gets no created call."
  (let* ((created nil) (closed nil)
         (emagent-session-created-functions (list (lambda (view) (push view created))))
         (emagent-session-closed-functions (list (lambda (view) (push view closed)))))
    (emagent-test--with-timer-queue
     (emagent-test-with-chat chat
       (let ((kill-buffer-query-functions nil))
         (kill-buffer (emagent--view-buffer (emagent-test-chat-view chat))))
       (emagent-test--flush)
       (should-not created)
       (should (= (length closed) 1))))))

(ert-deftest emagent-session-closed-functions ()
  "Killing the chat buffer calls the hook once, before the buffer is gone."
  (let* ((calls nil)
         (emagent-session-closed-functions
          (list (lambda (view) (push (cons view (buffer-live-p (current-buffer))) calls)))))
    (emagent-test-with-chat chat
      (let ((view (emagent-test-chat-view chat))
            (kill-buffer-query-functions nil))
        (kill-buffer (emagent--view-buffer view))
        (emagent--detach view)
        (should (equal calls (list (cons view t))))))))

(ert-deftest emagent-public-session-accessors ()
  "The public accessors expose the view's session, its views and busy states."
  (emagent-test-with-chat chat
    (let ((view (emagent-test-chat-view chat))
          (session (emagent-test-chat-session chat)))
      (should (eq (emagent-view-session view) session))
      (should (equal (emagent-session-views session) (list view)))
      (dolist (state '(prompting cancelling loading))
        (setf (emagent-acp-session-state session) state)
        (should (emagent-session-busy-p session)))
      (setf (emagent-acp-session-state session) 'idle)
      (should-not (emagent-session-busy-p session))
      (should-not (emagent-view-session nil)))))

(ert-deftest emagent-closed-hook-sees-the-last-view-with-one-argument ()
  "A (VIEW) closed hook still works and can see whether it is the last chat."
  (let* ((hook-calls nil)
         (emagent-session-closed-functions
         (list (lambda (view)
                 (push (list (equal (emagent-session-views (emagent-view-session view))
                                    (list view))
                             (buffer-live-p (current-buffer)))
                       hook-calls)))))
    (emagent-test-with-chat chat
      (let ((kill-buffer-query-functions nil))
        (kill-buffer (emagent--view-buffer (emagent-test-chat-view chat)))
        (should (equal hook-calls '((t t))))))))

(ert-deftest emagent-mode-hook-runs ()
  "`emagent-mode-hook' runs in the chat buffer."
  (let* ((seen nil)
         (function (lambda () (push major-mode seen)))
         (emagent-mode-hook (list function)))
    (emagent-test-with-chat _chat
      (should (equal seen '(emagent-mode))))))

(ert-deftest emagent-config-options-applied-on-new-session ()
  "`:config-options' are applied sequentially on new sessions before prompting."
  (let* ((emagent-agents
          '(("fake" :command ("fake")
                    :config-options (("model" . "m2")
                                     ("fast" . nil)
                                     ("mode" . "auto")))))
         (emagent-history-file (make-temp-file "emagent-history"))
         (emagent--history-loaded t)
         (emagent-history nil)
         (pair (emagent-test-rpc))
         (rpc (car pair))
         (wire (cdr pair))
         (connection (emagent-acp-connect :rpc rpc :name "fake"
                                          :permission-handler #'emagent--permission-handler))
         view)
    (unwind-protect
        (progn
          (emagent-test-feed rpc (list :jsonrpc "2.0" :id 0
                                       :result (list :protocolVersion 1
                                                     :agentCapabilities emagent-test--caps)))
          (setq view (emagent--make-view connection temporary-file-directory))
          (with-current-buffer (emagent--view-buffer view)
            (setq emagent--pending-prompt (list "hi" t)))
          (emagent--new-session view)
          (let ((new-id (plist-get (emagent-test-wire-last wire) :id)))
            (emagent-test-feed
             rpc
             (list :jsonrpc "2.0" :id new-id
                   :result
                   (list :sessionId "s1"
                         :configOptions
                         (vector
                          (list :id "model" :name "Model" :type "select"
                                :currentValue "m1"
                                :options (vector (list :value "m1" :name "M1")
                                                 (list :value "m2" :name "M2")))
                          (list :id "fast" :name "Fast" :type "boolean"
                                :currentValue t)
                          (list :id "mode" :name "Mode" :type "select"
                                :currentValue "auto"
                                :options (vector (list :value "ask" :name "Ask")
                                                 (list :value "auto" :name "Auto"))))))))
          ;; First option: model -> m2; pending prompt waits.
          (let ((req (emagent-test-wire-last wire)))
            (with-current-buffer (emagent--view-buffer view)
              (emagent--set-input view "second prompt")
              (should-error (emagent-send) :type 'user-error)
              (should (equal (emagent--input view) "second prompt"))
              (should (equal emagent--pending-prompt '("hi" t))))
            (should (equal req (emagent-test-wire-last wire)))
            (should (equal (plist-get req :method) "session/set_config_option"))
            (should (equal (plist-get (plist-get req :params) :configId) "model"))
            (should (equal (plist-get (plist-get req :params) :value) "m2"))
            (emagent-test-feed rpc (list :jsonrpc "2.0" :id (plist-get req :id)
                                         :result (list :configOptions
                                                       (vector
                                                        (list :id "model" :name "Model" :type "select"
                                                              :currentValue "m2"
                                                              :options (vector (list :value "m1" :name "M1")
                                                                               (list :value "m2" :name "M2")))
                                                        (list :id "fast" :name "Fast" :type "boolean"
                                                              :currentValue t)
                                                        (list :id "mode" :name "Mode" :type "select"
                                                              :currentValue "auto"
                                                              :options (vector (list :value "ask" :name "Ask")
                                                                               (list :value "auto" :name "Auto"))))))))
          ;; Second option: fast -> :false (boolean).
          (let ((req (emagent-test-wire-last wire)))
            (should-error (emagent-send-text view "still too early") :type 'user-error)
            (should (equal req (emagent-test-wire-last wire)))
            (should (equal (plist-get req :method) "session/set_config_option"))
            (should (equal (plist-get (plist-get req :params) :configId) "fast"))
            (should (equal (plist-get (plist-get req :params) :type) "boolean"))
            (should (eq (plist-get (plist-get req :params) :value) :false))
            (emagent-test-feed rpc (list :jsonrpc "2.0" :id (plist-get req :id)
                                         :result (list))))
          ;; Third option ("mode") was already "auto", so pending prompt goes next.
          (let ((req (emagent-test-wire-last wire)))
            (should (equal (plist-get req :method) "session/prompt"))
            (should (equal (emagent-acp-json-get req :params :prompt)
                           [(:type "text" :text "hi")]))))
      (when (and view (buffer-live-p (emagent--view-buffer view)))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (kill-buffer (emagent--view-buffer view))))
      (delete-file emagent-history-file))))

(ert-deftest emagent-config-options-skip-unknown-and-errors ()
  "Unknown, invalid, or failing `:config-options' are noted and do not block."
  (let* ((emagent-agents
          '(("fake" :command ("fake")
                    :config-options (("missing" . "x")
                                     ("model" . "bad")
                                     ("fast" . "false")
                                     ("fast" . 0)
                                     ("fast" . t)))))
         (emagent-history-file (make-temp-file "emagent-history"))
         (emagent--history-loaded t)
         (emagent-history nil)
         (pair (emagent-test-rpc))
         (rpc (car pair))
         (wire (cdr pair))
         (connection (emagent-acp-connect :rpc rpc :name "fake"
                                          :permission-handler #'emagent--permission-handler))
         (called nil)
         view)
    (unwind-protect
        (progn
          (emagent-test-feed rpc (list :jsonrpc "2.0" :id 0
                                       :result (list :protocolVersion 1
                                                     :agentCapabilities emagent-test--caps)))
          (setq view (emagent--make-view connection temporary-file-directory))
          (with-current-buffer (emagent--view-buffer view)
            (setq emagent--on-session (lambda (_v) (setq called t))))
          (emagent--new-session view)
          (let ((new-id (plist-get (emagent-test-wire-last wire) :id)))
            (emagent-test-feed
             rpc
             (list :jsonrpc "2.0" :id new-id
                   :result
                   (list :sessionId "s1"
                         :configOptions
                         (vector
                          (list :id "model" :name "Model" :type "select"
                                :currentValue "m1"
                                :options (vector (list :value "m1" :name "M1")))
                          (list :id "fast" :name "Fast" :type "boolean"
                                :currentValue :false))))))
          ;; Only "fast" is sent; answer with an RPC error.
          (let ((req (emagent-test-wire-last wire)))
            (should (equal (plist-get req :method) "session/set_config_option"))
            (should (equal (plist-get (plist-get req :params) :configId) "fast"))
            (emagent-test-feed rpc (list :jsonrpc "2.0" :id (plist-get req :id)
                                         :error (list :code -32602 :message "nope"))))
          (should called)
          (emagent--render view t)
          (let ((text (with-current-buffer (emagent--view-buffer view) (buffer-string))))
            (should (string-search "Config option not advertised: missing" text))
            (should (string-search "Invalid value for model: \"bad\"" text))
            (should (string-search "Invalid value for fast: \"false\"" text))
            (should (string-search "Invalid value for fast: 0" text))
            (should (string-search "Config option fast failed: nope (-32602)" text))))
      (when (and view (buffer-live-p (emagent--view-buffer view)))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (kill-buffer (emagent--view-buffer view))))
      (delete-file emagent-history-file))))

(ert-deftest emagent-config-options-gate-all-views-of-only-the-starting-session ()
  "Setup blocks every view of its session, without blocking other sessions."
  (emagent-test-with-chat chat
    (let* ((emagent-agents '(("fake" :command ("fake")
                                    :config-options (("fast" . t)))))
           (connection (emagent-test-chat-connection chat))
           (wire (emagent-test-chat-wire chat))
           (view (emagent--make-view connection temporary-file-directory))
           (other-view (emagent--make-view connection temporary-file-directory)))
      (unwind-protect
          (progn
            (emagent--new-session view)
            (emagent-test--reply
             chat '(:sessionId "s2" :configOptions
                    [(:id "fast" :name "Fast" :type "boolean" :currentValue :false)]))
            (let ((request (emagent-test-wire-last wire)))
              (emagent--attach other-view (emagent--view-session view))
              (should-error (emagent-send-text other-view "too early") :type 'user-error)
              (should (equal request (emagent-test-wire-last wire)))
              (emagent-send-text (emagent-test-chat-view chat) "independent" t)
              (should (equal (emagent-acp-json-get (emagent-test-wire-last wire)
                                                  :params :sessionId)
                             "s1"))
              ;; An RPC error also releases the gate, as defaults are best effort.
              (emagent-test-feed
               (emagent-acp-connection-rpc connection)
               (list :jsonrpc "2.0" :id (plist-get request :id)
                     :error '(:code -32602 :message "unavailable")))
              (emagent-send-text other-view "ready" t)
              (should (equal (emagent-acp-json-get (emagent-test-wire-last wire)
                                                  :params :prompt)
                             [(:type "text" :text "ready")]))))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (kill-buffer (emagent--view-buffer other-view))
          (kill-buffer (emagent--view-buffer view)))))))

(ert-deftest emagent-status-shows-config-option-ids-and-values ()
  "`emagent-status' lists raw option ids, current values, and choices."
  (emagent-test-with-chat chat
    (let ((session (emagent-test-chat-session chat)))
      (setf (emagent-acp-session-config-options session)
            (vector
             (list :id "thought_level" :name "Thinking Level" :type "select"
                   :currentValue "low"
                   :options (vector (list :value "low" :name "Low")
                                    (list :value "high" :name "High")))
             (list :id "fast" :name "Fast mode" :type "boolean"
                   :currentValue :false))))
    (save-window-excursion
      (let ((status (with-current-buffer (emagent--view-buffer (emagent-test-chat-view chat))
                      (window-buffer (emagent-status)))))
        (unwind-protect
            (with-current-buffer status
              (let ((text (buffer-string)))
                (should (string-search "Option:       Thinking Level = Low" text))
                (should (string-search
                         "id: \"thought_level\", current: \"low\", values: \"low\", \"high\""
                         text))
                (should (string-search "Option:       Fast mode = off" text))
                (should (string-search
                         "id: \"fast\", current: nil, values: t, nil"
                         text))))
          (kill-buffer status))))))

(ert-deftest emagent-json-text-formats-and-caches-raw-input ()
  "Pure-Elisp `emagent--json-text' formats ACP values and caches tool inputs."
  (should (equal (emagent--json-text "raw") "raw"))
  (should (equal (emagent--json-text nil) "{}"))
  (should (equal (emagent--json-text []) "[]"))
  (should (equal (emagent--json-text
                  (list :cmd "a\"b\nc" :args ["x" 1] :empty []
                        :obj nil :no :false :yes t :nilv :null
                        :nested (list :k 2)))
                 (concat "{\n"
                         "  \"cmd\": \"a\\\"b\\nc\",\n"
                         "  \"args\": [\n"
                         "    \"x\",\n"
                         "    1\n"
                         "  ],\n"
                         "  \"empty\": [],\n"
                         "  \"obj\": {},\n"
                         "  \"no\": false,\n"
                         "  \"yes\": true,\n"
                         "  \"nilv\": null,\n"
                         "  \"nested\": {\n"
                         "    \"k\": 2\n"
                         "  }\n"
                         "}")))
  (should (equal (emagent--json-text (list :msg "é中🙂" :café "naïve"))
                 "{\n  \"msg\": \"é中🙂\",\n  \"café\": \"naïve\"\n}"))
  (should (equal (concat "** ✓ " (emagent--json-text (list :msg "é中🙂")))
                 "** ✓ {\n  \"msg\": \"é中🙂\"\n}"))
  ;; Raw-input cache reuses formatted output across unchanged tool patches.
  (emagent-test-with-chat chat
    (let* ((view (emagent-test-chat-view chat))
           (calls 0)
           (orig (symbol-function 'emagent--json-text)))
      (cl-letf (((symbol-function 'emagent--json-text)
                 (lambda (obj) (cl-incf calls) (funcall orig obj))))
        (emagent-test--prompt chat "x")
        (emagent-test--update chat :sessionUpdate "tool_call" :toolCallId "t1"
                              :title "Run" :status "pending"
                              :rawInput '(:command "ls"))
        (emagent-test--render chat)
        (should (= calls 1))
        (emagent-test--update chat :sessionUpdate "tool_call_update" :toolCallId "t1"
                              :status "in_progress")
        (emagent-test--render chat)
        (should (= calls 1))
        (emagent-test--update chat :sessionUpdate "tool_call_update" :toolCallId "t1"
                              :status "completed" :rawInput '(:command "pwd"))
        (emagent-test--render chat)
        (should (= calls 2))))))

(ert-deftest emagent-diff-text-handles-deletions-and-identical-inputs ()
  "`emagent--diff-text' formats deletions, trailing blank lines, and no-op hunks."
  (should (equal (emagent--diff-text "f" "a\nb\nc\n" "a\n")
                 "--- f\n+++ f\n@@ -2,2 +2,0 @@\n-b\n-c\n"))
  (should (equal (emagent--diff-text "f" "a\nb\n" "a\nb\n")
                 "--- f\n+++ f\n@@ -3,0 +3,0 @@\n"))
  (should (equal (emagent--diff-lines "\n\n") '("" "")))
  (should (equal (emagent--diff-text "f" "a\n" "a\n\n")
                 "--- f\n+++ f\n@@ -2,0 +2,1 @@\n+\n")))

(ert-deftest emagent-render-budget-defers-reopen-ops ()
  "Non-forced `emagent--render' respects `emagent-render-budget' and resumes."
  (emagent-test-with-chat chat
    (let* ((session (emagent-test-chat-session chat))
           (conn (emagent-test-chat-connection chat)))
      (emagent-test--prompt chat "x")
      (dotimes (i 8)
        (emagent-test--update chat :sessionUpdate "tool_call"
                              :toolCallId (format "b%d" i)
                              :title (format "Tool %d" i)
                              :status "completed"
                              :rawInput (list :n i)))
      (emagent-test--end-turn chat)
      (let ((view2 (emagent--make-view conn temporary-file-directory))
            (emagent-render-budget 0.0))
        (unwind-protect
            (progn
              (emagent--attach view2 session)
              ;; First budgeted pass renders at least one op, defers the rest.
              (emagent--render view2)
              (should (emagent--view-ops view2))
              (should (emagent--view-timer view2))
              ;; Forced render drains all remaining ops in order and folds tools.
              (emagent--render view2 t)
              (should-not (emagent--view-ops view2))
              (with-current-buffer (emagent--view-buffer view2)
                (should (= 8 (how-many "^\\*\\* ✓ Tool " (point-min) (point-max))))
                (goto-char (point-min))
                (re-search-forward "^\\*\\* ✓ Tool 0")
                (should (emagent--folded-p (line-beginning-position)))))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
            (kill-buffer (emagent--view-buffer view2))))))))

(ert-deftest emagent-font-lock-native-src-skips-element-reparse ()
  "Native src fontification in `emagent-mode' keeps faces without O(N) reparse."
  (emagent-test-with-chat chat
    (let ((buf (emagent--view-buffer (emagent-test-chat-view chat)))
          (parsed 0))
      (with-current-buffer buf
        (font-lock-mode 1))
      (emagent-test--prompt chat "x")
      (emagent-test--update chat :sessionUpdate "agent_message_chunk"
                            :content '(:type "text"
                                       :text "```elisp\n(defun foo (x) x)\n```\n"))
      (emagent-test--end-turn chat)
      (with-current-buffer buf
        (cl-letf (((symbol-function 'org-element-at-point)
                   (lambda (&rest _) (cl-incf parsed) nil)))
          (font-lock-ensure (point-min) (point-max)))
        (should (= parsed 0))
        (goto-char (point-min))
        (re-search-forward "(defun ")
        (let ((face (get-text-property (1+ (match-beginning 0)) 'face)))
          (should (or (eq face 'font-lock-keyword-face)
                      (and (listp face) (memq 'font-lock-keyword-face face)))))))
    ;; Plain org-mode buffers are unaffected by the scoped advice.
    (with-temp-buffer
      (let ((org-inhibit-startup t)) (org-mode))
      (let ((org-src-preserve-indentation t))
        (should-not (emagent--org-src-preserve-indentation-p nil))))))

(ert-deftest emagent-render-skips-mode-line-on-text-only-chunks ()
  "Pure `message-append' renders skip redundant `emagent--update-mode-line'."
  (emagent-test-with-chat chat
    (let* ((view (emagent-test-chat-view chat))
           (updates 0)
           (orig (symbol-function 'emagent--update-mode-line)))
      (cl-letf (((symbol-function 'emagent--update-mode-line)
                 (lambda (v) (cl-incf updates) (funcall orig v))))
        (emagent-test--prompt chat "x")
        (emagent-test--update chat :sessionUpdate "agent_message_chunk"
                              :content '(:type "text" :text "first\n"))
        (emagent--render view)
        (let ((after-new updates))
          (should (> after-new 0))
          ;; Subsequent pure text chunks do not trigger mode-line updates.
          (emagent-test--update chat :sessionUpdate "agent_message_chunk"
                                :content '(:type "text" :text "second\n"))
          (emagent--render view)
          (should (= updates after-new))
          ;; Forced render and tool updates do update mode-line.
          (emagent--render view t)
          (should (= updates (1+ after-new))))
        (should (string-search "first\nsecond\n" (emagent-test--body chat)))))))

(ert-deftest emagent-terminal-tool-uses-bounded-tail-until-expanded ()
  "Unexpanded terminal tools read only a bounded tail; expanding shows all."
  (let ((emagent-acp-terminal--table (make-hash-table :test #'equal))
        (emagent-tool-output-lines 3))
    (emagent-test-with-chat chat
      (let* ((view (emagent-test-chat-view chat))
             (term (emagent-acp-terminal--make
                    :id "term-tail" :session (emagent-test-chat-session chat)
                    :limit (* 1024 1024)))
             (tail-calls 0)
             (output-calls 0)
             (orig-tail (symbol-function 'emagent-acp-terminal-tail))
             (orig-output (symbol-function 'emagent-acp-terminal-output)))
        (puthash "term-tail" term emagent-acp-terminal--table)
        (emagent-acp-terminal--append
         term (concat "EARLY-PREFIX-" (make-string 2000 ?x) "-TAIL-END\n"))
        (cl-letf (((symbol-function 'emagent-acp-terminal-tail)
                   (lambda (tm max-bytes)
                     (cl-incf tail-calls)
                     (funcall orig-tail tm max-bytes)))
                  ((symbol-function 'emagent-acp-terminal-output)
                   (lambda (tm)
                     (cl-incf output-calls)
                     (funcall orig-output tm))))
          (emagent-test--prompt chat "x")
          (emagent-test--update chat :sessionUpdate "tool_call" :toolCallId "t1"
                                :title "Run" :status "in_progress"
                                :content [(:type "terminal" :terminalId "term-tail")])
          (emagent-test--render chat)
          (should (> tail-calls 0))
          (should (= output-calls 0))
          ;; Single >1200-byte line is truncated to tail and still shows [show all].
          (let ((body (emagent-test--body chat)))
            (should-not (string-search "EARLY-PREFIX-" body))
            (should (string-search "-TAIL-END" body))
            (should (string-search "[show all]" body)))
          ;; Expanding reads full output and drops the [show all] button.
          (emagent--expand view "t1")
          (emagent-test--render chat)
          (should (> output-calls 0))
          (let ((body (emagent-test--body chat)))
            (should (string-search "EARLY-PREFIX-" body))
            (should (string-search "-TAIL-END" body))
            (should-not (string-search "[show all]" body))))))))

(provide 'emagent-test)

;;; emagent-test.el ends here
