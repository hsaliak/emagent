;;; emagent-bench.el --- Benchmarks for emagent -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `make bench' (or `make bench-interactive-gc' to inspect
;; interactive GC pressure at `gc-cons-percentage' 0.1).
;;
;; Every benchmark is checked against a four-part gate:
;;   1. Hard per-phase work-time ceiling (excluding GC).
;;   2. Per-phase wall-time pause ceiling (including GC), plus a check
;;      that no GC fired outside timed phases.
;;   3. Deterministic allocation ceilings (`memory-use-counts' deltas
;;      for conses, strings, and string characters).
;;   4. Total wall-time target (including GC).
;;
;; All limits live in `emagent-bench-limits'.  These batch replays do
;; not measure interactive redisplay.

;;; Code:

(require 'cl-lib)
(require 'benchmark)
(require 'emagent-acp-rpc)
(require 'emagent-acp)
(require 'emagent-acp-terminal)
(require 'emagent-acp-traffic)
(require 'emagent)
(require 'emagent-sessions)

(defconst emagent-bench--dir
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Directory containing `emagent-bench.el'.")

(defconst emagent-bench-pause-limit 0.025
  "Default longest call, in seconds, allowed in any phase of a benchmark.
GC time counts, and Emacs cannot interrupt a collection.  In batch,
one GC inside a run takes 14-24 ms, so the earlier 15 ms limit failed
on GC alone while the work in the same call took about 0.1 ms.  See
docs/benchmarks.org.")

(defconst emagent-bench-work-limits
  '((filter . 0.005)
    (dispatch . 0.012)
    (render . 0.005)
    (append . 0.005)
    (font-lock . 0.005)
    (refresh . 0.010))
  "Default per-phase work-time ceilings in seconds, excluding GC.
`dispatch' allows the 10 ms `emagent-acp-drain-budget' plus 2 ms of
headroom.  Individual workloads may override phases via `:work-limits'
in `emagent-bench-limits'.")

(defconst emagent-bench--phases
  '(filter dispatch render append font-lock refresh)
  "Ordered list of timed phases tracked by `emagent-bench--measure'.")

(defconst emagent-bench-limits
  '(;; --- Existing core benchmarks ---
    (filter-10k
     :label "filter: parse+queue 10k messages"
     :total 0.050 :pause 0.025
     :alloc (:conses 230000 :strings 72000 :chars 690000))
    (dispatch-10k
     :label "dispatch: route 10k messages"
     :total 0.050 :pause 0.025
     :alloc (:conses 36000 :strings 100 :chars 1000))
    (stream-1mb
     :label "stream: 1 MB as 4-char chunks (262144 msgs)"
     :total 1.200 :pause 0.025
     :alloc (:conses 7000000 :strings 1900000 :chars 15000000))
    (tool-calls-500
     :label "client: 500 tool calls, 3 updates each"
     :total 0.050 :pause 0.025
     :alloc (:conses 61000 :strings 17500 :chars 120000))
    (sessions-8
     :label "client: 8 sessions x 5000 chunks"
     :total 0.300 :pause 0.025
     :alloc (:conses 1270000 :strings 290000 :chars 2450000))
    (terminal-10mb
     :label "terminal: 10 MB output, 1 MB limit"
     :total 0.100 :pause 0.025
     :alloc (:conses 3500 :strings 100 :chars 1000))
    (ui-stream-1mb
     :label "ui: 1 MB Markdown, 4 KB chunks, Org buffer"
     :total 0.250 :pause 0.025
     :alloc (:conses 57000 :strings 32000 :chars 4600000))
    (ui-tool-calls-500
     :label "ui: 500 tool calls, 3 notifications each"
     :total 0.100 :pause 0.025
     :alloc (:conses 220000 :strings 35000 :chars 510000))
    (ui-sessions-8-c1
     :label "ui: 8 chats, 1 × 4 KB per render cycle"
     :total 0.500 :pause 0.025
     :alloc (:conses 1100000 :strings 72000 :chars 2320000))
    (ui-sessions-8-c4
     :label "ui: 8 chats, 4 × 4 KB per render cycle"
     :total 0.300 :pause 0.025
     :alloc (:conses 410000 :strings 63000 :chars 3310000))
    (ui-visible-window
     :label "ui: 1 MB into a visible window (input in view)"
     :total 0.250 :pause 0.025
     :alloc (:conses 56000 :strings 32000 :chars 4600000))
    (ui-long-run
     :label "ui: 8 MB into a chat capped at 500 KB"
     :total 1.200 :pause 0.025
     :alloc (:conses 475000 :strings 255000 :chars 36700000))
    ;; --- Representative real-world benchmarks ---
    (probes-replay
     :label "probes: replay live fixtures"
     :total 0.050 :pause 0.025
     :alloc (:conses 57000 :strings 7200 :chars 420000))
    (filter-large-json
     :label "filter: 1 MB single JSON line in 4 KB reads"
     :total 0.025 :pause 0.025
     :alloc (:conses 500 :strings 50 :chars 1260000))
    (ui-rich-markdown
     :label "ui: 1 MB rich Markdown + undo-list"
     :total 0.250 :pause 0.025
     :alloc (:conses 65000 :strings 33000 :chars 4600000))
    ;; Reopen uses `emagent-render-budget' (10 ms) + 2 ms headroom per pass.
    (ui-diff-tools
     :label "ui: 50 diff/large tool calls + view reopen"
     :total 0.200 :pause 0.025
     :work-limits ((render . 0.012))
     :alloc (:conses 345000 :strings 170000 :chars 24600000))
    (ui-live-terminal
     :label "ui: live ANSI terminal tool (512 KB, 128 renders)"
     :total 0.150 :pause 0.025
     :alloc (:conses 110000 :strings 35000 :chars 4000000))
    (ui-turns-thoughts-plans
     :label "ui: 40 turns thoughts + plans + usage"
     :total 0.100 :pause 0.025
     :alloc (:conses 135000 :strings 27500 :chars 450000))
    (sessions-refresh
     :label "sessions: 16 sessions x 50 tools (10 refreshes)"
     :total 0.200 :pause 0.025
     :alloc (:conses 555000 :strings 71000 :chars 2310000))
    (ui-font-lock
     :label "ui: incremental font-lock (128 KB Org stream)"
     :total 0.350 :pause 0.025
     :alloc (:conses 980000 :strings 60000 :chars 1420000)))
  "Declarative performance ceilings for every benchmark workload.
Each entry is (ID . PLIST) with:
  `:label'       display name;
  `:total'       total wall-time limit in seconds (including GC);
  `:pause'       per-phase wall-time ceiling in seconds (including GC);
  `:work-limits' optional alist of (PHASE . SECONDS) overriding
                 `emagent-bench-work-limits';
  `:alloc'       plist of `:conses', `:strings', `:chars' ceilings.")

(defvar emagent-bench--results nil
  "Pass or fail booleans recorded for each benchmark.")

(defvar emagent-bench--peaks nil
  "Alist of phase names and timing records for the current workload.")

;;;; Accounting and four-part gate

(cl-defstruct (emagent-bench--phase (:constructor emagent-bench--phase-create))
  "Timing and collection statistics for one benchmark phase."
  (wall 0.0) (peak-gc 0.0) (work 0.0) (gc 0.0) (gcs 0))

(defun emagent-bench--record (phase elapsed gc-seconds collections)
  "Record PHASE's ELAPSED time, GC-SECONDS and COLLECTIONS."
  (let ((record (cdr (assq phase emagent-bench--peaks)))
        (work (if (zerop collections) elapsed (- elapsed gc-seconds))))
    (when (> elapsed (emagent-bench--phase-wall record))
      (setf (emagent-bench--phase-wall record) elapsed
            (emagent-bench--phase-peak-gc record) gc-seconds))
    (when (> work (emagent-bench--phase-work record))
      (setf (emagent-bench--phase-work record) work))
    (unless (zerop collections)
      (cl-incf (emagent-bench--phase-gc record) gc-seconds)
      (cl-incf (emagent-bench--phase-gcs record) collections))))

(defmacro emagent-bench--time (phase &rest body)
  "Time one invocation of BODY in PHASE."
  (declare (indent 1))
  (let ((before (make-symbol "before"))
        (gc-before (make-symbol "gc-before"))
        (start (make-symbol "start"))
        (elapsed (make-symbol "elapsed"))
        (collections (make-symbol "collections")))
    `(let ((,before gcs-done)
           (,gc-before gc-elapsed)
           (,start (float-time)))
       ,@body
       (let* ((,elapsed (- (float-time) ,start))
              (,collections (- gcs-done ,before)))
         (emagent-bench--record
          ,phase ,elapsed
          (if (zerop ,collections) 0.0 (- gc-elapsed ,gc-before))
          ,collections)))))

(defmacro emagent-bench--measure (&rest body)
  "Run BODY after a GC and return timings, phase peaks and allocation counts."
  (declare (indent 0))
  (let ((before (make-symbol "before"))
        (result (make-symbol "result")))
    `(let ((emagent-bench--peaks
            (mapcar (lambda (phase) (cons phase (emagent-bench--phase-create)))
                    emagent-bench--phases)))
       (garbage-collect)
       (let* ((,before (memory-use-counts))
              (,result (benchmark-run 1 ,@body)))
         (list ,result emagent-bench--peaks
               (cl-mapcar #'- (memory-use-counts) ,before))))))

(defun emagent-bench--work-limit (phase overrides)
  "Return the work-time ceiling for PHASE, checking OVERRIDES first."
  (or (cdr (assq phase overrides))
      (cdr (assq phase emagent-bench-work-limits))))

(defun emagent-bench--phase-failures (peaks pause-limit work-limits)
  "Return gate failure strings for PEAKS under PAUSE-LIMIT and WORK-LIMITS."
  (let ((failures nil))
    (dolist (peak peaks)
      (let* ((phase (car peak))
             (record (cdr peak))
             (wall (emagent-bench--phase-wall record))
             (work (emagent-bench--phase-work record))
             (work-limit (emagent-bench--work-limit phase work-limits)))
        (when (> wall 0)
          (when (and pause-limit (> wall pause-limit))
            (push (format "%s wall %.2f > %.2f ms"
                          phase (* 1000 wall) (* 1000 pause-limit))
                  failures))
          (when (and work-limit (> work work-limit))
            (push (format "%s work %.2f > %.2f ms"
                          phase (* 1000 work) (* 1000 work-limit))
                  failures)))))
    (nreverse failures)))

(defun emagent-bench--uncaptured-gc-failure (gcs gc-time peaks)
  "Return a failure string when GCS exceed collections captured in PEAKS.
GC-TIME is total workload GC seconds."
  (let ((captured 0) (captured-time 0.0))
    (dolist (peak peaks)
      (cl-incf captured (emagent-bench--phase-gcs (cdr peak)))
      (cl-incf captured-time (emagent-bench--phase-gc (cdr peak))))
    (when (> gcs captured)
      (format "uncaptured GC: %d (%.2f ms) outside timed phases"
              (- gcs captured) (* 1000 (max 0.0 (- gc-time captured-time)))))))

(defun emagent-bench--alloc-failures (allocations limits)
  "Return failure strings for ALLOCATIONS exceeding LIMITS plist."
  (let ((failures nil)
        (checks (list (list :conses "conses" (nth 0 allocations))
                      (list :strings "strings" (nth 6 allocations))
                      (list :chars "string chars" (nth 4 allocations)))))
    (dolist (check checks)
      (let ((limit (plist-get limits (nth 0 check)))
            (actual (nth 2 check)))
        (when (and limit (> actual limit))
          (push (format "allocated %s %d > %d" (nth 1 check) actual limit)
                failures))))
    (nreverse failures)))

(defun emagent-bench--failures (result target pause-target work-limits alloc-limits)
  "Evaluate all four gates on RESULT and return a list of failure strings.
TARGET is total wall-time seconds, PAUSE-TARGET is per-phase wall-time
seconds, WORK-LIMITS is an alist of per-phase work ceilings, and
ALLOC-LIMITS is a plist of allocation ceilings."
  (pcase-let* ((`((,seconds ,gcs ,gc-time) ,peaks ,allocations) result)
               (failures nil))
    (when (> seconds target)
      (push (format "total %.1f > %.0f ms" (* 1000 seconds) (* 1000 target))
            failures))
    (setq failures (nconc (nreverse failures)
                          (emagent-bench--phase-failures
                           peaks pause-target work-limits)))
    (when-let* ((escaped (emagent-bench--uncaptured-gc-failure gcs gc-time peaks)))
      (setq failures (nconc failures (list escaped))))
    (when alloc-limits
      (setq failures (nconc failures
                            (emagent-bench--alloc-failures
                             allocations alloc-limits))))
    failures))

(defun emagent-bench--report-phase (phase record pause-target work-limits)
  "Print one formatted phase line for PHASE and RECORD.
PAUSE-TARGET and WORK-LIMITS supply the displayed limits."
  (let ((work-limit (emagent-bench--work-limit phase work-limits)))
    (message (concat "    %s: peak %.2f ms (GC %.2f); max work %.2f ms; "
                     "GC total %.2f ms / %d%s%s")
             phase (* 1000 (emagent-bench--phase-wall record))
             (* 1000 (emagent-bench--phase-peak-gc record))
             (* 1000 (emagent-bench--phase-work record))
             (* 1000 (emagent-bench--phase-gc record))
             (emagent-bench--phase-gcs record)
             (if pause-target (format "; wall<=%.0f ms" (* 1000 pause-target)) "")
             (if work-limit (format "; work<=%.0f ms" (* 1000 work-limit)) ""))))

(defun emagent-bench--report (name result target &optional pause-target
                                   work-limits alloc-limits)
  "Print NAME and RESULT and enforce all four performance gates.
TARGET is total seconds, PAUSE-TARGET is per-phase wall seconds,
WORK-LIMITS overrides `emagent-bench-work-limits', and ALLOC-LIMITS
sets allocation ceilings."
  (pcase-let* ((`((,seconds ,gcs ,gc-time) ,peaks ,allocations) result)
               (failures (emagent-bench--failures
                          result target pause-target work-limits alloc-limits))
               (ok (null failures)))
    (push ok emagent-bench--results)
    (message "%s   %.1f / %.0f ms   GC %d (%.1f ms)   %s"
             name (* 1000 seconds) (* 1000 target) gcs (* 1000 gc-time)
             (if ok "ok" "MISSED"))
    (dolist (peak peaks)
      (when (> (emagent-bench--phase-wall (cdr peak)) 0)
        (emagent-bench--report-phase (car peak) (cdr peak)
                                     pause-target work-limits)))
    (message "    allocated: %d conses, %d strings, %d string chars, %d vector cells"
             (nth 0 allocations) (nth 6 allocations)
             (nth 4 allocations) (nth 2 allocations))
    (dolist (reason failures)
      (message "    FAIL: %s" reason))))

(defun emagent-bench--report-id (id result)
  "Report RESULT using the declarative limits of ID in `emagent-bench-limits'."
  (let ((spec (or (cdr (assq id emagent-bench-limits))
                  (error "Unknown benchmark id: %S" id))))
    (emagent-bench--report
     (plist-get spec :label)
     result
     (plist-get spec :total)
     (or (plist-get spec :pause) emagent-bench-pause-limit)
     (plist-get spec :work-limits)
     (plist-get spec :alloc))))

;;;; Shared transport and fixture helpers

(defun emagent-bench--timed-drains (rpc)
  "Time each budgeted dispatch of RPC separately."
  (while (emagent-acp-rpc-queue-head rpc)
    (when (emagent-acp-rpc-timer rpc)
      (cancel-timer (emagent-acp-rpc-timer rpc))
      (setf (emagent-acp-rpc-timer rpc) nil))
    (emagent-bench--time 'dispatch (emagent-acp-rpc--drain rpc))))

(defun emagent-bench--receive (rpc read)
  "Measure a single filter call for READ on RPC."
  (emagent-bench--time 'filter (emagent-acp-rpc-receive rpc read)))

(defun emagent-bench--rpc-update (session update)
  "Return one serialized `session/update' JSONL line for SESSION and UPDATE."
  (concat (emagent-acp-json-serialize
           (list :jsonrpc "2.0" :method "session/update"
                 :params (list :sessionId session :update update)))
          "\n"))

(defun emagent-bench--update-line (session text)
  "Return one `agent_message_chunk' line for SESSION with chunk TEXT."
  (emagent-bench--rpc-update
   session (list :sessionUpdate "agent_message_chunk"
                 :content (list :type "text" :text text))))

(defun emagent-bench--chunked (text size)
  "Split TEXT into a list of strings of SIZE characters."
  (let ((chunks nil) (i 0) (n (length text)))
    (while (< i n)
      (push (substring text i (min n (+ i size))) chunks)
      (setq i (+ i size)))
    (nreverse chunks)))

(defun emagent-bench--repeat-to-size (piece size)
  "Repeat PIECE until the result has at least SIZE characters."
  (let ((parts nil) (n 0) (len (length piece)))
    (while (< n size)
      (push piece parts)
      (setq n (+ n len)))
    (apply #'concat parts)))

(defun emagent-bench--isolated (function)
  "Run workload FUNCTION and cancel its outstanding timers afterward.
Batch replays dispatch and render explicitly, without running the event
loop.  Unrun session-created callbacks must not retain previous fixtures.
Preserve all timers and buffers that existed before the workload."
  (let ((timers (append timer-list timer-idle-list nil))
        (buffers (buffer-list)))
    (unwind-protect
        (funcall function)
      (dolist (buffer (buffer-list))
        (when (and (not (memq buffer buffers))
                   (or (buffer-local-value 'emagent--buffer-view buffer)
                       (eq (buffer-local-value 'major-mode buffer)
                           'emagent-sessions-mode)))
          (with-current-buffer buffer
            (let ((kill-buffer-query-functions nil)) (kill-buffer buffer)))))
      (dolist (timer (append timer-list timer-idle-list nil))
        (unless (memq timer timers) (cancel-timer timer))))))

(defun emagent-bench--chat (rpc connection id)
  "Return a chat view on CONNECTION (transport RPC) with session ID."
  (let ((view (emagent--make-view connection temporary-file-directory)))
    (emagent--new-session view)
    (emagent-acp-rpc-receive
     rpc (concat (emagent-acp-json-serialize
                  (list :jsonrpc "2.0" :id (1- (emagent-acp-rpc-next-id rpc))
                        :result (list :sessionId id)))
                 "\n"))
    (emagent-acp-rpc-drain-now rpc)
    (emagent--render view t)
    view))

(defun emagent-bench--connection ()
  "Return (RPC . CONNECTION), ready, on a fake transport."
  (let* ((rpc (emagent-acp-rpc-make :send-function #'ignore))
         (connection (emagent-acp-connect :rpc rpc :name "bench")))
    (emagent-acp-rpc-receive
     rpc (concat (emagent-acp-json-serialize
                  (list :jsonrpc "2.0" :id 0
                        :result (list :protocolVersion 1 :agentCapabilities nil)))
                 "\n"))
    (emagent-acp-rpc-drain-now rpc)
    (cons rpc connection)))

(defun emagent-bench--run-ui (rpc views reads &optional reads-per-render)
  "Replay traffic through RPC and render VIEWS.
Feed READS one at a time and render after each group of READS-PER-RENDER.
The default is one, a stress case that forces frequent Org edits."
  (let ((count 0)
        (cadence (or reads-per-render 1)))
    (dolist (read reads)
      (emagent-bench--receive rpc read)
      (emagent-bench--timed-drains rpc)
      (when (= (cl-incf count) cadence)
        (setq count 0)
        (dolist (view views)
          (when (emagent--view-timer view)
            (emagent-bench--time 'render (emagent--render view)))))))
  (dolist (view views)
    (emagent-bench--time 'render (emagent--render view t))))

(defun emagent-bench--timed-reopen (view session)
  "Attach VIEW to SESSION and time each render slice until complete."
  (emagent-bench--time 'render
    (emagent--attach view session)
    (emagent--render view))
  (while (or (emagent--view-ops view) (emagent--view-dirty view))
    (emagent-bench--time 'render (emagent--render view)))
  (emagent-bench--time 'render (emagent--render view t)))

(defun emagent-bench--kill (views)
  "Kill the buffers of VIEWS."
  (dolist (view views)
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
      (kill-buffer (emagent--view-buffer view)))))

(defun emagent-bench--markdown (size)
  "Return about SIZE characters of Markdown with prose, code and lists."
  (emagent-bench--repeat-to-size
   (concat "Some **bold** text with `code` and a [link](https://example.org).\n"
           "- a list item with more words in it\n"
           "```elisp\n(defun f (x) (* x 2))\n```\n\n")
   size))

(defun emagent-bench--rich-markdown (size)
  "Return about SIZE characters of Markdown exercising every converter rule."
  (let* ((block
          (concat "## Heading with **bold** and **more** `code` and [src](/tmp/foo.el:42)\n"
                  "### Subheading with [ref](https://example.org) and [line](/tmp/b.el:99)\n"
                  "Text with `a`, `b~c`, **k1**, **k2**, and [doc](/tmp/doc.org:12).\n"
                  "#+TITLE: pretend keyword\n"
                  ":PROPERTIES:\n"
                  "* star bullet at column zero\n"
                  "| col1 | **col2** | `col3` |\n"
                  "|------|----------|--------|\n"
                  "| v1   | v2       | v3     |\n"
                  "```elisp\n* not a heading\n#+not_keyword\n(defun g (x) (+ x 1))\n```\n\n"))
         (long-line
          (concat (emagent-bench--repeat-to-size "a*b[c]d`e " 8192) "\n")))
    (concat (emagent-bench--repeat-to-size block size) long-line)))

(defun emagent-bench--stream-reads-of (text &optional chunk-size)
  "Split TEXT into CHUNK-SIZE agent chunks on session s as 4 KB pieces."
  (emagent-bench--chunked
   (mapconcat (lambda (c) (emagent-bench--update-line "s" c))
              (emagent-bench--chunked text (or chunk-size 4096)) "")
   4096))

(defun emagent-bench--stream-reads (size)
  "Split a stream of about SIZE Markdown characters for session s into 4 KB pieces."
  (emagent-bench--stream-reads-of (emagent-bench--markdown size)))

;;;; Core benchmarks

(defun emagent-bench-filter-10k ()
  "Parse and queue 10k small messages, as the process filter does."
  (let* ((rpc (emagent-acp-rpc-make :send-function #'ignore))
         (stream (apply #'concat
                        (cl-loop for i below 10000
                                 collect (emagent-bench--update-line
                                          "sess_1" (format "chunk %d " i)))))
         ;; Real reads are at most `read-process-output-max' bytes.
         (reads (emagent-bench--chunked stream read-process-output-max)))
    (setq stream nil)
    (emagent-bench--report-id
     'filter-10k
     (emagent-bench--measure
       (dolist (read reads) (emagent-bench--receive rpc read))))
    (when (emagent-acp-rpc-timer rpc) (cancel-timer (emagent-acp-rpc-timer rpc)))))

(defun emagent-bench-dispatch-10k ()
  "Route 10k queued notifications with the real drain and its budget."
  (let* ((count 0)
         (rpc (emagent-acp-rpc-make
               :send-function #'ignore
               :notification-handler (lambda (&rest _) (cl-incf count)))))
    (dotimes (i 10000)
      (emagent-acp-rpc-receive rpc (emagent-bench--update-line "s" (number-to-string i))))
    (emagent-bench--report-id
     'dispatch-10k
     (emagent-bench--measure (emagent-bench--timed-drains rpc)))
    (cl-assert (= count 10000))))

(defun emagent-bench-stream-1mb ()
  "Feed 1 MB of agent text in 4-character chunks, reading 4 KB at a time."
  (let* ((rpc (emagent-acp-rpc-make :send-function #'ignore
                                    :notification-handler #'ignore))
         ;; 4096 identical messages make a whole number of 4096-byte reads.
         ;; Replay that cycle 64 times: exactly 262144 messages, without
         ;; retaining a 40+ MB JSON fixture throughout garbage collection.
         (line (emagent-bench--update-line "s" "aaaa"))
         (stream (apply #'concat (make-list 4096 line)))
         (reads (emagent-bench--chunked stream 4096)))
    (setq stream nil)
    (emagent-bench--report-id
     'stream-1mb
     (emagent-bench--measure
       (dotimes (_ 64)
         (dolist (read reads)
           (emagent-bench--receive rpc read)
           (when (emagent-acp-rpc-timer rpc)
             (emagent-bench--timed-drains rpc))))))))

(defun emagent-bench-tool-calls-500 ()
  "Exercise the client reducer with 500 tools.
Send a tool call and three updates per tool."
  (let* ((rpc (emagent-acp-rpc-make :send-function #'ignore))
         (connection (emagent-acp-connect :rpc rpc))
         (session (emagent-acp-session--make :id "s" :connection connection))
         (lines nil))
    (puthash "s" session (emagent-acp-connection-sessions connection))
    (dotimes (i 500)
      (let ((id (format "t%d" i)))
        (dolist (update (list (list :sessionUpdate "tool_call" :toolCallId id
                                    :title "cmd" :kind "execute" :status "pending")
                              (list :sessionUpdate "tool_call_update" :toolCallId id
                                    :status "in_progress")
                              (list :sessionUpdate "tool_call_update" :toolCallId id
                                    :rawInput (list :command "ls"))
                              (list :sessionUpdate "tool_call_update" :toolCallId id
                                    :status "completed"
                                    :content (vector (list :type "content"
                                                           :content (list :type "text"
                                                                          :text "out"))))))
          (push (emagent-bench--rpc-update "s" update) lines))))
    (setq lines (nreverse lines))
    (emagent-bench--report-id
     'tool-calls-500
     (emagent-bench--measure
       (dolist (line lines) (emagent-bench--receive rpc line))
       (emagent-bench--timed-drains rpc)))
    (cl-assert (= (hash-table-count (emagent-acp-session-tool-calls session)) 500))))

(defun emagent-bench-sessions-8 ()
  "Stream 8 sessions at the same time on one connection."
  (let* ((rpc (emagent-acp-rpc-make :send-function #'ignore))
         (connection (emagent-acp-connect :rpc rpc))
         (ids (cl-loop for i below 8 collect (format "s%d" i)))
         (lines nil))
    (dolist (id ids)
      (puthash id (emagent-acp-session--make :id id :connection connection)
               (emagent-acp-connection-sessions connection)))
    (dotimes (i 5000)
      (dolist (id ids)
        (push (emagent-bench--update-line id (format "w%d " i)) lines)))
    (setq lines (nreverse lines))
    (let ((reads (emagent-bench--chunked (apply #'concat lines) 4096)))
      (setq lines nil)
      (emagent-bench--report-id
       'sessions-8
       (emagent-bench--measure
         (dolist (read reads)
           (emagent-bench--receive rpc read)
           (when (emagent-acp-rpc-timer rpc)
             (emagent-bench--timed-drains rpc))))))))

(defun emagent-bench-terminal-10mb ()
  "Append 10 MB of terminal output 4 KB at a time with a 1 MB limit."
  (let* ((terminal (emagent-acp-terminal--make :limit (* 1024 1024)))
         (read (make-string 4096 ?o)))
    (emagent-bench--report-id
     'terminal-10mb
     (emagent-bench--measure
       (dotimes (_ 2560)
         (emagent-bench--time 'append (emagent-acp-terminal--append terminal read)))))
    (cl-assert (<= (emagent-acp-terminal-bytes terminal) (* 1024 1024)))))

(defun emagent-bench-ui-stream-1mb ()
  "Stream 1 MB of Markdown in 4 KB chunks into an Org chat buffer."
  (pcase-let* ((`(,rpc . ,connection) (emagent-bench--connection))
               (view (emagent-bench--chat rpc connection "s"))
               (reads (emagent-bench--stream-reads (* 1024 1024))))
    (emagent-bench--report-id
     'ui-stream-1mb
     (emagent-bench--measure
       (emagent-bench--run-ui rpc (list view) reads)))
    (with-current-buffer (emagent--view-buffer view)
      (cl-assert (> (buffer-size) (* 1000 1000))))
    (emagent-bench--kill (list view))))

(defun emagent-bench-ui-tool-calls-500 ()
  "Render 500 tools in an Org chat buffer.
Send a tool call and two updates per tool."
  (pcase-let* ((`(,rpc . ,connection) (emagent-bench--connection))
               (view (emagent-bench--chat rpc connection "s"))
               (lines nil))
    (dotimes (i 500)
      (let ((id (format "t%d" i)))
        (dolist (update (list (list :sessionUpdate "tool_call" :toolCallId id
                                    :title (format "Run command %d" i) :kind "execute"
                                    :status "pending" :rawInput (list :command "ls -la"))
                              (list :sessionUpdate "tool_call_update" :toolCallId id
                                    :status "in_progress")
                              (list :sessionUpdate "tool_call_update" :toolCallId id
                                    :status "completed"
                                    :content (vector (list :type "content"
                                                           :content (list :type "text"
                                                                          :text "total 0\nfile-a\nfile-b\n"))))))
          (push (emagent-bench--rpc-update "s" update) lines))))
    (let ((reads (emagent-bench--chunked (apply #'concat (nreverse lines)) 4096)))
      (setq lines nil)
      (emagent-bench--report-id
       'ui-tool-calls-500
       (emagent-bench--measure
         (emagent-bench--run-ui rpc (list view) reads))))
    (with-current-buffer (emagent--view-buffer view)
      (cl-assert (= 500 (how-many "^\\*\\* ✓ Run command" (point-min) (point-max)))))
    (emagent-bench--kill (list view))))

(defun emagent-bench-ui-sessions-8 (&optional cadence)
  "Stream eight sessions into separate Org buffers.
Render after every CADENCE transport reads, defaulting to one."
  (pcase-let* ((`(,rpc . ,connection) (emagent-bench--connection))
               (ids (cl-loop for i below 8 collect (format "s%d" i)))
               (views (mapcar (lambda (id) (emagent-bench--chat rpc connection id)) ids))
               (reads-per-render (or cadence 1))
               (bench-id (if (= reads-per-render 4) 'ui-sessions-8-c4 'ui-sessions-8-c1))
               (line (emagent-bench--markdown 200))
               (lines nil))
    (dotimes (seq 500)
      (dolist (id ids)
        (push (emagent-bench--update-line id (format "%s/%03d %s" id seq line))
              lines)))
    (let ((reads (emagent-bench--chunked (apply #'concat (nreverse lines)) 4096)))
      (setq lines nil)
      (emagent-bench--report-id
       bench-id
       (emagent-bench--measure
         (emagent-bench--run-ui rpc views reads reads-per-render))))
    (let ((org (emagent-org-convert-string (emagent-org-converter-make) line)))
      (cl-mapc
       (lambda (id view)
         (with-current-buffer (emagent--view-buffer view)
           (let ((expected (concat "* Assistant\n"
                                   (mapconcat (lambda (seq) (format "%s/%03d %s" id seq org))
                                              (number-sequence 0 499) "")))
                 (actual (buffer-substring-no-properties
                          (point-min) (emagent--view-output view))))
             (cl-assert (equal expected actual) nil "Unexpected transcript for %s" id))))
       ids views))
    (emagent-bench--kill views)))

(defun emagent-bench-ui-visible-window ()
  "Stream 1 MB into a visible chat window with point in the input."
  (pcase-let* ((`(,rpc . ,connection) (emagent-bench--connection))
               (view (emagent-bench--chat rpc connection "s"))
               (window (selected-window))
               (old (window-buffer window))
               (reads (emagent-bench--stream-reads (* 1024 1024))))
    (unwind-protect
        (progn
          (set-window-buffer window (emagent--view-buffer view))
          (with-current-buffer (emagent--view-buffer view)
            (goto-char (point-max))
            (set-window-point window (point-max)))
          (emagent-bench--report-id
           'ui-visible-window
           (emagent-bench--measure
             (emagent-bench--run-ui rpc (list view) reads))))
      (set-window-buffer window old)
      (emagent-bench--kill (list view)))))

(defun emagent-bench-ui-long-run ()
  "Stream 8 MB into one chat whose transcript is capped; the buffer stays bounded."
  (pcase-let* ((`(,rpc . ,connection) (emagent-bench--connection))
               (view (emagent-bench--chat rpc connection "s"))
               (emagent-transcript-max-size 500000)
               (reads (emagent-bench--stream-reads (* 1024 1024))))
    (emagent-bench--report-id
     'ui-long-run
     (emagent-bench--measure
       (dotimes (_ 8)
         (emagent-bench--run-ui rpc (list view) reads))))
    (with-current-buffer (emagent--view-buffer view)
      (cl-assert (< (buffer-size) 560000))
      (cl-assert (> (emagent--view-trimmed view) (* 7 1024 1024))))
    (emagent-bench--kill (list view))))

;;;; Representative real-world benchmarks

(defun emagent-bench--probe-stream (file)
  "Return (SESSION-IDS . CHUNKS) of incoming `session/update' lines in FILE."
  (let ((lines nil) (sessions nil))
    (dolist (entry (emagent-acp-traffic-read file))
      (when (and (eq (car entry) 'in)
                 (equal (plist-get (cdr entry) :method) "session/update"))
        (let* ((msg (cdr entry))
               (sid (emagent-acp-json-get msg :params :sessionId)))
          (when (stringp sid)
            (cl-pushnew sid sessions :test #'equal))
          (push (concat (emagent-acp-json-serialize msg) "\n") lines))))
    (when lines
      (cons (nreverse sessions)
            (emagent-bench--chunked (apply #'concat (nreverse lines)) 4096)))))

(defun emagent-bench--probe-fixtures ()
  "Build pre-connected (RPC VIEWS CHUNKS) entries for every live probe file."
  (let* ((dir (expand-file-name "../docs/probes/live" emagent-bench--dir))
         (files (seq-remove (lambda (f) (string-suffix-p "-results.jsonl" f))
                            (directory-files dir t "\\.jsonl\\'")))
         (fixtures nil))
    (dolist (file files)
      (when-let* ((stream (emagent-bench--probe-stream file)))
        (pcase-let* ((`(,rpc . ,conn) (emagent-bench--connection))
                     (views (mapcar (lambda (sid) (emagent-bench--chat rpc conn sid))
                                    (car stream))))
          (push (list rpc views (cdr stream)) fixtures))))
    (nreverse fixtures)))

(defun emagent-bench-probes-replay ()
  "Replay all recorded live probe traffic offline through RPC and Org UI."
  (let ((fixtures (emagent-bench--probe-fixtures)))
    (cl-assert (>= (length fixtures) 20))
    (unwind-protect
        (emagent-bench--report-id
         'probes-replay
         (emagent-bench--measure
           (dolist (fixture fixtures)
             (emagent-bench--run-ui (nth 0 fixture) (nth 1 fixture)
                                    (nth 2 fixture)))))
      (dolist (fixture fixtures)
        (emagent-bench--kill (nth 1 fixture))))))

(defun emagent-bench-filter-large-json ()
  "Feed a single 1 MB JSON-RPC message arriving across 4 KB pieces."
  (let* ((received 0) (chars 0)
         (rpc (emagent-acp-rpc-make
               :send-function #'ignore
               :notification-handler
               (lambda (_rpc _method params)
                 (cl-incf received)
                 (cl-incf chars (length (emagent-acp-json-get
                                         params :update :content :text))))))
         (line (emagent-bench--update-line "s" (make-string (* 1024 1024) ?x)))
         (reads (emagent-bench--chunked line 4096)))
    (setq line nil)
    (emagent-bench--report-id
     'filter-large-json
     (emagent-bench--measure
       (dolist (read reads) (emagent-bench--receive rpc read))
       (emagent-bench--timed-drains rpc)))
    (cl-assert (= received 1))
    (cl-assert (= chars (* 1024 1024)))))

(defun emagent-bench--seed-input-undo (view entries)
  "Populate ENTRIES undo records in the input area of VIEW."
  (with-current-buffer (emagent--view-buffer view)
    (setq buffer-undo-list nil)
    (goto-char (point-max))
    (dotimes (_ entries)
      (insert "a")
      (undo-boundary))))

(defun emagent-bench-ui-rich-markdown ()
  "Stream 1 MB of rich Markdown into a chat with 500 input undo entries."
  (pcase-let* ((`(,rpc . ,connection) (emagent-bench--connection))
               (view (emagent-bench--chat rpc connection "s"))
               (reads (emagent-bench--stream-reads-of
                       (emagent-bench--rich-markdown (* 1024 1024)))))
    (emagent-bench--seed-input-undo view 500)
    (emagent-bench--report-id
     'ui-rich-markdown
     (emagent-bench--measure
       (emagent-bench--run-ui rpc (list view) reads)))
    (with-current-buffer (emagent--view-buffer view)
      (cl-assert (> (buffer-size) (* 1000 1000)))
      (cl-assert (consp buffer-undo-list)))
    (emagent-bench--kill (list view))))

(defun emagent-bench--diff-tool-reads (count)
  "Return 4 KB chunks for COUNT realistic diff and large-output tools."
  (let* ((old (mapconcat (lambda (i) (format "(defun fn-%d (x) (+ x %d))" i i))
                         (number-sequence 1 500) "\n"))
         (new (string-replace "fn-250" "fn-250-updated" old))
         (big-out (emagent-bench--repeat-to-size "output line 0123456789abcdef\n"
                                                 28000))
         (lines nil))
    (dotimes (i count)
      (let ((id (format "d%d" i))
            (file (format "/tmp/f%d.el" i)))
        (push (emagent-bench--rpc-update
               "s" (list :sessionUpdate "tool_call" :toolCallId id
                         :title (format "Edit %d" i) :kind "edit"
                         :status "in_progress"
                         :rawInput (list :file file :old old)))
              lines)
        (push (emagent-bench--rpc-update
               "s" (list :sessionUpdate "tool_call_update" :toolCallId id
                         :status "completed"
                         :content (vector
                                   (list :type "diff" :path file
                                         :oldText old :newText new)
                                   (list :type "content"
                                         :content (list :type "text"
                                                        :text big-out)))))
              lines)))
    (emagent-bench--chunked (apply #'concat (nreverse lines)) 4096)))

(defun emagent-bench-ui-diff-tools ()
  "Render 50 diff and large tools, then time reopening the session view."
  (pcase-let* ((`(,rpc . ,connection) (emagent-bench--connection))
               (view (emagent-bench--chat rpc connection "s"))
               (reopen (emagent--make-view connection temporary-file-directory))
               (session (emagent--view-session view))
               (reads (emagent-bench--diff-tool-reads 50)))
    (unwind-protect
        (progn
          (emagent-bench--report-id
           'ui-diff-tools
           (emagent-bench--measure
             (emagent-bench--run-ui rpc (list view) reads)
             (emagent-bench--timed-reopen reopen session)))
          (dolist (v (list view reopen))
            (with-current-buffer (emagent--view-buffer v)
              (cl-assert (= 50 (how-many "^\\*\\* ✓ Edit " (point-min) (point-max))))
              (cl-assert (save-excursion
                           (goto-char (point-min))
                           (search-forward "[show all]" nil t))))))
      (emagent-bench--kill (list view reopen)))))

(defun emagent-bench-ui-live-terminal ()
  "Stream 512 KB of ANSI output into a live terminal tool call across 128 renders."
  (let ((emagent-acp-terminal--table (make-hash-table :test #'equal)))
    (pcase-let* ((`(,rpc . ,connection) (emagent-bench--connection))
                 (view (emagent-bench--chat rpc connection "s"))
                 (term (emagent-acp-terminal--make
                        :id "term-bench" :session (emagent--view-session view)
                        :limit (* 1024 1024)))
                 (chunk (emagent-bench--repeat-to-size
                         "\e[32mPASS\e[0m \e[1;34mtest/foo.el\e[0m: ok\r\n" 4096)))
      (puthash "term-bench" term emagent-acp-terminal--table)
      (emagent-acp-rpc-receive
       rpc (emagent-bench--rpc-update
            "s" (list :sessionUpdate "tool_call" :toolCallId "term1"
                      :title "Run tests" :kind "execute" :status "in_progress"
                      :content (vector (list :type "terminal"
                                             :terminalId "term-bench")))))
      (emagent-acp-rpc-drain-now rpc)
      (emagent--render view t)
      (emagent-bench--report-id
       'ui-live-terminal
       (emagent-bench--measure
         (dotimes (_ 128)
           (emagent-bench--time 'append (emagent-acp-terminal--append term chunk))
           (emagent-bench--time 'render (emagent--render view)))))
      (with-current-buffer (emagent--view-buffer view)
        (let ((body (buffer-substring-no-properties (point-min) (point-max))))
          (cl-assert (not (string-search "\e" body)))
          (cl-assert (string-search "[show all]" body))))
      (cl-assert (>= (emagent-acp-terminal-bytes term) (* 512 1024)))
      (emagent-bench--kill (list view)))))

(defun emagent-bench--turn-updates (turn)
  "Return serialized JSONL update lines for one multi-feature TURN."
  (let ((lines nil))
    (push (emagent-bench--rpc-update
           "s" (list :sessionUpdate "user_message_chunk"
                     :content (list :type "text"
                                    :text (format "Prompt for turn %d\n" turn))))
          lines)
    (dotimes (j 10)
      (push (emagent-bench--rpc-update
             "s" (list :sessionUpdate "agent_thought_chunk"
                       :content (list :type "text"
                                      :text (format "Step %d.%d **reason** `sym`\n"
                                                    turn j))))
            lines))
    (dotimes (p 5)
      (push (emagent-bench--rpc-update
             "s" (list :sessionUpdate "plan"
                       :entries
                       (vconcat
                        (cl-loop for k below 15 collect
                                 (list :content (format "Task %d.%d" turn k)
                                       :status (if (< k (* p 3))
                                                   "completed" "in_progress"))))))
            lines))
    (dotimes (j 20)
      (push (emagent-bench--update-line
             "s" (format "Turn %d line %d with **bold** and `code`.\n" turn j))
            lines)
      (push (emagent-bench--rpc-update
             "s" (list :sessionUpdate "usage_update"
                       :used (* (+ (* turn 20) j) 100) :size 200000))
            lines))
    (nreverse lines)))

(defun emagent-bench-ui-turns-thoughts-plans ()
  "Stream 40 rounds combining thoughts, plan patches, text, and usage."
  (pcase-let* ((`(,rpc . ,connection) (emagent-bench--connection))
               (view (emagent-bench--chat rpc connection "s"))
               (lines (cl-loop for turn below 40
                               nconc (emagent-bench--turn-updates turn)))
               (reads (emagent-bench--chunked (apply #'concat lines) 4096)))
    (setq lines nil)
    (emagent-bench--report-id
     'ui-turns-thoughts-plans
     (emagent-bench--measure
       (emagent-bench--run-ui rpc (list view) reads)))
    (with-current-buffer (emagent--view-buffer view)
      (cl-assert (= 40 (how-many "^\\*\\* Thinking$" (point-min) (point-max))))
      (cl-assert (>= (how-many "^\\*\\* Plan$" (point-min) (point-max)) 1)))
    (emagent-bench--kill (list view))))

(defun emagent-bench--populate-sessions (connection count tools-per-session)
  "Create COUNT sessions on CONNECTION, each with TOOLS-PER-SESSION diffs."
  (let ((sessions nil))
    (dotimes (s count)
      (let ((session (emagent-acp-session--make
                      :id (format "s%d" s) :connection connection
                      :cwd temporary-file-directory
                      :title (format "Session %d" s)
                      :state (if (< s 4) 'prompting 'idle))))
        (puthash (emagent-acp-session-id session) session
                 (emagent-acp-connection-sessions connection))
        (dotimes (i tools-per-session)
          (emagent-acp-session-apply
           session
           (list :sessionUpdate "tool_call" :toolCallId (format "t%d" i)
                 :title (format "Edit %d" i) :kind "edit" :status "completed"
                 :content (vector (list :type "diff"
                                        :path (format "%sfile-%d.el"
                                                      temporary-file-directory
                                                      (mod i 15))
                                        :oldText "a\n" :newText "b\n")))))
        (push session sessions)))
    (nreverse sessions)))

(defun emagent-bench-sessions-refresh ()
  "Redraw the session overview 10 times across 16 sessions x 50 diff tools."
  (pcase-let* ((`(,_rpc . ,connection) (emagent-bench--connection))
               (emagent--connections (list connection))
               (sessions (emagent-bench--populate-sessions connection 16 50))
               (buffer (generate-new-buffer "*emagent-bench-sessions*")))
    (unwind-protect
        (with-current-buffer buffer
          (emagent-sessions-mode)
          (setq emagent-sessions--roots (make-hash-table :test #'equal))
          (puthash temporary-file-directory temporary-file-directory
                   emagent-sessions--roots)
          (emagent-sessions-refresh buffer)
          (emagent-bench--report-id
           'sessions-refresh
           (emagent-bench--measure
             (dotimes (k 10)
               (setf (emagent-acp-session-title (car sessions))
                     (format "Session 0 rev %d" k))
               (emagent-bench--time 'refresh (emagent-sessions-refresh buffer)))))
          (cl-assert (string-search "emagent sessions: 16 live"
                                    (buffer-substring-no-properties
                                     (point-min) (point-max)))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(defun emagent-bench--render-and-fontify (view &optional force)
  "Render VIEW (forcing when FORCE is non-nil) and fontify newly added output."
  (let* ((buffer (emagent--view-buffer view))
         (pos (with-current-buffer buffer
                (marker-position (emagent--view-output view)))))
    (emagent-bench--time 'render (emagent--render view force))
    (with-current-buffer buffer
      (let ((end (marker-position (emagent--view-output view))))
        (when (> end pos)
          (emagent-bench--time 'font-lock (font-lock-ensure pos end)))))))

(defun emagent-bench--run-ui-font-lock (rpc view chunks)
  "Replay CHUNKS over RPC into VIEW, running `font-lock-ensure' per slice."
  (dolist (chunk chunks)
    (emagent-bench--receive rpc chunk)
    (emagent-bench--timed-drains rpc)
    (when (emagent--view-timer view)
      (emagent-bench--render-and-fontify view)))
  (emagent-bench--render-and-fontify view t))

(defun emagent-bench-ui-font-lock ()
  "Stream 128 KB of Org Markdown with incremental `font-lock-ensure'."
  (pcase-let* ((`(,rpc . ,connection) (emagent-bench--connection))
               (view (emagent-bench--chat rpc connection "s"))
               (reads (emagent-bench--stream-reads (* 128 1024))))
    (with-current-buffer (emagent--view-buffer view)
      (font-lock-mode 1))
    (emagent-bench--report-id
     'ui-font-lock
     (emagent-bench--measure
       (emagent-bench--run-ui-font-lock rpc view reads)))
    (with-current-buffer (emagent--view-buffer view)
      (goto-char (point-min))
      (cl-assert (search-forward "defun" nil t))
      (cl-assert (get-text-property (match-beginning 0) 'face)))
    (emagent-bench--kill (list view))))

;;;; Batch entry point

(defun emagent-bench-batch ()
  "Run all benchmarks, print the results, and exit."
  (message "emagent benchmarks (Emacs %s, batch GC threshold %d bytes, percentage %s)"
           emacs-version gc-cons-threshold gc-cons-percentage)
  (setq emagent-bench--results nil)
  (message (concat "Four-part gate: total wall, per-phase wall (incl. GC), "
                   "per-phase work (excl. GC), and allocations."))
  ;; The other benchmarks measure rendering, not trimming.
  (setq emagent-transcript-max-size nil)
  (dolist (workload '(emagent-bench-filter-10k
                      emagent-bench-dispatch-10k
                      emagent-bench-stream-1mb
                      emagent-bench-tool-calls-500
                      emagent-bench-sessions-8
                      emagent-bench-terminal-10mb
                      emagent-bench-ui-stream-1mb
                      emagent-bench-ui-tool-calls-500
                      emagent-bench-ui-sessions-8
                      (lambda () (emagent-bench-ui-sessions-8 4))
                      emagent-bench-ui-visible-window
                      emagent-bench-ui-long-run
                      emagent-bench-probes-replay
                      emagent-bench-filter-large-json
                      emagent-bench-ui-rich-markdown
                      emagent-bench-ui-diff-tools
                      emagent-bench-ui-live-terminal
                      emagent-bench-ui-turns-thoughts-plans
                      emagent-bench-sessions-refresh
                      emagent-bench-ui-font-lock))
    (emagent-bench--isolated workload))
  (kill-emacs (if (cl-every #'identity emagent-bench--results) 0 1)))

(provide 'emagent-bench)

;;; emagent-bench.el ends here
