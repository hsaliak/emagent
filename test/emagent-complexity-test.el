;;; emagent-complexity-test.el --- Tests for tools/emagent-complexity.el -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The complexity counts of small definitions, and the file reader.

;;; Code:

(require 'ert)
(require 'emagent-complexity
         (expand-file-name "../tools/emagent-complexity"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defun emagent-complexity-test--measure (body)
  "Return (CYCLOMATIC . COGNITIVE) of a function with BODY."
  (emagent-complexity-measure `(defun f () ,body)))

(ert-deftest emagent-complexity-straight-code-is-one-and-zero ()
  "A body without branches has cyclomatic 1 and cognitive 0."
  (should (equal (emagent-complexity-test--measure '(progn (a) (b))) '(1 . 0))))

(ert-deftest emagent-complexity-counts-branches-and-nesting ()
  "Nesting raises the cognitive cost; an else costs 1."
  (should (equal (emagent-complexity-test--measure '(if a b c)) '(2 . 2)))
  (should (equal (emagent-complexity-test--measure '(when a (when b (when c x))))
                 '(4 . 6)))
  ;; A lambda adds a level and nothing else.
  (should (equal (emagent-complexity-test--measure '(mapcar (lambda (x) (when x x)) l))
                 '(2 . 2))))

(ert-deftest emagent-complexity-counts-wrapped-lambdas ()
  "Function wrappers preserve decisions and nesting in the lambda body."
  (dolist (wrapper '(function cl-function))
    (should (equal (emagent-complexity-test--measure
                    `(,wrapper (lambda (x) (when x (work)))))
                   '(2 . 2)))))

(ert-deftest emagent-complexity-counts-switches-once ()
  "A `cond' costs once for cognition, and once per clause for paths.
A catch-all clause is not a decision."
  (should (equal (emagent-complexity-test--measure '(cond (a 1) (b 2) (t 3))) '(3 . 1)))
  (should (equal (emagent-complexity-test--measure '(pcase x ('a 1) ('b 2) (_ 3))) '(3 . 1))))

(ert-deftest emagent-complexity-counts-boolean-runs ()
  "Each extra operand is a path; a run of one operator costs 1."
  (should (equal (emagent-complexity-test--measure '(and a b c)) '(3 . 1)))
  (should (equal (emagent-complexity-test--measure '(and a (and b c))) '(3 . 1)))
  (should (equal (emagent-complexity-test--measure '(and a (or b c))) '(3 . 2))))

(ert-deftest emagent-complexity-ignores-quoted-data ()
  "Quoted and backquoted forms are data, not code."
  (should (equal (emagent-complexity-test--measure ''(if a b c)) '(1 . 0)))
  (should (equal (emagent-complexity-test--measure '`(when ,a b)) '(1 . 0))))

(ert-deftest emagent-complexity-counts-loops-and-handlers ()
  "Loops and `condition-case' handlers are decisions."
  (should (equal (emagent-complexity-test--measure '(dolist (x l) (when x y))) '(3 . 3)))
  (should (equal (emagent-complexity-test--measure
                  '(condition-case nil (a) (error 1) (quit 2)))
                 '(3 . 2))))

(ert-deftest emagent-complexity-counts-handlers-unless-debug ()
  "Count each handler and nest its body below the handler."
  (should (equal (emagent-complexity-test--measure
                  '(condition-case-unless-debug nil
                       (when ready (work))
                     (error (when retry (recover)))
                     (quit (stop))))
                 '(5 . 5))))

(ert-deftest emagent-complexity-file-finds-nested-definitions ()
  "The file reader reports the line and name of each definition."
  (let ((file (make-temp-file "emagent-complexity" nil ".el"
                              "(defun a () 1)\n\n(with-eval-after-load 'x\n  (defun b (x) (if x 1 2)))\n")))
    (unwind-protect
        (should (equal (emagent-complexity-file file)
                       '((1 a 1 0) (3 b 2 2))))
      (delete-file file))))

(provide 'emagent-complexity-test)
;;; emagent-complexity-test.el ends here
