;;; emagent-bench-test.el --- Benchmark accounting tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Deterministic accounting, four-part gate, and fixture isolation tests,
;; without timing gates.

;;; Code:

(require 'ert)
(require 'emagent-bench)

(ert-deftest emagent-bench-gc-and-work-peaks ()
  "A collection-heavy peak must not hide a slower call excluding GC."
  (let* ((record (emagent-bench--phase-create))
         (emagent-bench--peaks (list (cons 'render record))))
    (emagent-bench--record 'render 0.020 0.019 1)
    (emagent-bench--record 'render 0.010 0.002 1)
    (should (= (emagent-bench--phase-wall record) 0.020))
    (should (= (emagent-bench--phase-peak-gc record) 0.019))
    (should (< (abs (- (emagent-bench--phase-work record) 0.008)) 1e-9))
    (should (< (abs (- (emagent-bench--phase-gc record) 0.021)) 1e-9))
    (should (= (emagent-bench--phase-gcs record) 2))))

(ert-deftest emagent-bench-pause-limits-include-filter-and-gc ()
  "Every phase fails for an excessive wall pause, even with little work."
  (dolist (phase emagent-bench--phases)
    (let ((emagent-bench--results nil)
          (record (emagent-bench--phase-create :wall 0.020 :peak-gc 0.019
                                               :work 0.001 :gc 0.019 :gcs 1)))
      (cl-letf (((symbol-function 'message) #'ignore))
        (emagent-bench--report
         "pause" (list '(0.050 1 0.019) (list (cons phase record))
                       '(0 0 0 0 0 0 0))
         1.0 0.015))
      (should (equal emagent-bench--results '(nil))))))

(ert-deftest emagent-bench-work-ceiling-gate ()
  "A slow pure-work call fails even when wall time fits the GC pause limit."
  (dolist (case '((filter 0.006 nil)
                  (filter 0.005 t)
                  (dispatch 0.013 nil)
                  (dispatch 0.012 t)
                  (render 0.006 nil)
                  (font-lock 0.006 nil)
                  (refresh 0.011 nil)))
    (pcase-let* ((`(,phase ,work ,expected) case)
                 (emagent-bench--results nil)
                 (record (emagent-bench--phase-create :wall work :work work)))
      (cl-letf (((symbol-function 'message) #'ignore))
        (emagent-bench--report
         "work" (list '(0.050 0 0.0) (list (cons phase record))
                      '(0 0 0 0 0 0 0))
         1.0 0.025))
      (should (equal emagent-bench--results (list expected))))))

(ert-deftest emagent-bench-work-limit-override ()
  "Per-workload work-limit overrides take precedence over defaults."
  (let* ((record (emagent-bench--phase-create :wall 0.009 :work 0.009))
         (result (list '(0.050 0 0.0) (list (cons 'render record))
                       '(0 0 0 0 0 0 0))))
    (should (emagent-bench--failures result 1.0 0.025 nil nil))
    (should-not (emagent-bench--failures result 1.0 0.025 '((render . 0.010)) nil))))

(ert-deftest emagent-bench-uncaptured-gc-gate ()
  "A collection occurring outside timed phases fails the gate."
  (let* ((record (emagent-bench--phase-create :wall 0.012 :peak-gc 0.011
                                              :work 0.001 :gc 0.011 :gcs 1))
         (escaped (list '(0.050 2 0.025) (list (cons 'render record))
                        '(0 0 0 0 0 0 0)))
         (captured (list '(0.050 1 0.011) (list (cons 'render record))
                         '(0 0 0 0 0 0 0))))
    (let ((failures (emagent-bench--failures escaped 1.0 0.025 nil nil)))
      (should (= (length failures) 1))
      (should (string-search "uncaptured GC: 1" (car failures))))
    (should-not (emagent-bench--failures captured 1.0 0.025 nil nil))))

(ert-deftest emagent-bench-allocation-gate ()
  "Exceeding cons, string, or string-char ceilings fails deterministically."
  (let ((limits '(:conses 1000 :strings 200 :chars 5000))
        (record (emagent-bench--phase-create :wall 0.002 :work 0.002)))
    (dolist (case '(((1000 0 0 0 5000 0 200) t)
                    ((1001 0 0 0 5000 0 200) nil)
                    ((1000 0 0 0 5000 0 201) nil)
                    ((1000 0 0 0 5001 0 200) nil)))
      (let ((emagent-bench--results nil))
        (cl-letf (((symbol-function 'message) #'ignore))
          (emagent-bench--report
           "alloc" (list '(0.050 0 0.0) (list (cons 'render record)) (car case))
           1.0 0.025 nil limits))
        (should (equal emagent-bench--results (list (cadr case))))))))

(ert-deftest emagent-bench-total-and-pause-gates ()
  "Passing pauses cannot override total time, and limits are inclusive."
  (dolist (case '((0.050 0.005 t) (1.001 0.001 nil)))
    (let ((emagent-bench--results nil)
          (record (emagent-bench--phase-create :wall (nth 1 case)
                                               :work (nth 1 case))))
      (cl-letf (((symbol-function 'message) #'ignore))
        (emagent-bench--report
         "total" (list (list (car case) 0 0.0) (list (cons 'render record))
                       '(0 0 0 0 0 0 0))
         1.0 0.015))
      (should (equal emagent-bench--results (list (nth 2 case)))))))

(ert-deftest emagent-bench-declarative-limits-complete ()
  "Every entry in `emagent-bench-limits' has label, total, pause, and alloc."
  (should (>= (length emagent-bench-limits) 20))
  (dolist (entry emagent-bench-limits)
    (let ((spec (cdr entry)))
      (should (stringp (plist-get spec :label)))
      (should (numberp (plist-get spec :total)))
      (should (numberp (plist-get spec :pause)))
      (let ((alloc (plist-get spec :alloc)))
        (should (integerp (plist-get alloc :conses)))
        (should (integerp (plist-get alloc :strings)))
        (should (integerp (plist-get alloc :chars)))))))

(ert-deftest emagent-bench-timer-isolation ()
  "Cancel workload timers on success or error, preserving existing timers."
  (let ((existing (run-at-time 3600 nil #'ignore))
        (existing-idle (run-with-idle-timer 3600 nil #'ignore)))
    (unwind-protect
        (dolist (fail '(nil t))
          (let (timer idle)
            (condition-case nil
                (emagent-bench--isolated
                 (lambda ()
                   (setq timer (run-at-time 3600 nil #'ignore)
                         idle (run-with-idle-timer 3600 nil #'ignore))
                   (when fail (error "Workload failed"))))
              (error (should fail)))
            (should-not (memq timer timer-list))
            (should-not (memq idle timer-idle-list))
            (should (memq existing timer-list))
            (should (memq existing-idle timer-idle-list))))
      (cancel-timer existing)
      (cancel-timer existing-idle))))

(ert-deftest emagent-bench-chat-isolation-on-error ()
  "A failed replay releases its chat buffer and session callback timers."
  (let ((timers (append timer-list timer-idle-list nil)) buffer)
    (should-error
     (emagent-bench--isolated
      (lambda ()
        (pcase-let* ((`(,rpc . ,connection) (emagent-bench--connection))
                     (view (emagent-bench--chat rpc connection "s")))
          (setq buffer (emagent--view-buffer view))
          (should (seq-some (lambda (timer) (not (memq timer timers))) timer-list))
          (error "Replay failed")))))
    (should-not (buffer-live-p buffer))
    (should (equal timers (append timer-list timer-idle-list)))))

(ert-deftest emagent-bench-repeated-fixture-preserves-traffic ()
  "The bounded fixture still delivers exactly 1 MB in four-character chunks."
  (let ((messages 0) (chars 0))
    ;; Count at the real router boundary; framing and parsing still run.
    (cl-letf (((symbol-function 'emagent-acp-rpc--route)
               (lambda (_rpc message)
                 (let ((text (emagent-acp-json-get message :params :update :content :text)))
                   (should (equal text "aaaa"))
                   (cl-incf messages)
                   (cl-incf chars (length text)))))
              ((symbol-function 'emagent-bench--report) #'ignore))
      (emagent-bench--isolated #'emagent-bench-stream-1mb))
    (should (= messages 262144))
    (should (= chars (* 1024 1024)))))

(ert-deftest emagent-bench-rich-markdown-exercises-rules ()
  "The rich Markdown fixture covers headings, links, escapes, tables, and code."
  (let* ((md (emagent-bench--rich-markdown 1000))
         (org (emagent-org-convert md 2)))
    (should (string-search "*** Heading" org))
    (should (string-search "[[file:/tmp/foo.el::42][src]]" org))
    (should (string-search ",#+TITLE:" org))
    (should (string-search ",:PROPERTIES:" org))
    (should (string-search ",* star bullet" org))
    (should (string-search "#+begin_src elisp" org))
    (should (string-search "| col1 |" org))))

(provide 'emagent-bench-test)

;;; emagent-bench-test.el ends here
