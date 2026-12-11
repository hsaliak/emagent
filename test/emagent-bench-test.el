;;; emagent-bench-test.el --- Benchmark accounting tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Deterministic accounting and fixture isolation tests, without timing gates.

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
  (dolist (phase '(filter dispatch render append))
    (let ((emagent-bench--results nil)
          (record (emagent-bench--phase-create :wall 0.020 :peak-gc 0.019
                                              :work 0.001 :gc 0.019 :gcs 1)))
      (cl-letf (((symbol-function 'message) #'ignore))
        (emagent-bench--report
         "pause" (list '(0.050 1 0.019) (list (cons phase record))
                       '(0 0 0 0 0 0 0))
         1.0 0.015))
      (should (equal emagent-bench--results '(nil))))))

(ert-deftest emagent-bench-total-and-pause-gates ()
  "Passing pauses cannot override total time, and limits are inclusive."
  (dolist (case '((0.050 0.015 t) (1.001 0.001 nil)))
    (let ((emagent-bench--results nil)
          (record (emagent-bench--phase-create :wall (nth 1 case))))
      (cl-letf (((symbol-function 'message) #'ignore))
        (emagent-bench--report
         "total" (list (list (car case) 0 0.0) (list (cons 'render record))
                       '(0 0 0 0 0 0 0))
         1.0 0.015))
      (should (equal emagent-bench--results (list (nth 2 case)))))))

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

(provide 'emagent-bench-test)

;;; emagent-bench-test.el ends here
