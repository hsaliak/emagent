;;; emagent-complexity.el --- Cyclomatic and cognitive complexity of Elisp -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Measure every function, macro and method that a file defines, and
;; fail when one passes a threshold.  The forms are read with the Lisp
;; reader, so comments, strings and quoted data never count.
;;
;; Run `make complexity', or load this file in batch Emacs and call
;; `emagent-complexity-batch' with the arguments
;;
;;   [--max-cyclomatic N] [--max-cognitive N] [--report] FILE...
;;
;; --report lists every definition, most complex first.
;;
;; Cyclomatic complexity (McCabe) is 1 plus one per decision point:
;; each `if', `when', `unless' and their `-let' forms, each loop, each
;; `cond' or `pcase' clause other than a catch-all, each handler in
;; `condition-case' or `condition-case-unless-debug', and each extra
;; operand of `and' and `or'.
;;
;; Cognitive complexity follows G. Ann Campbell's 2017 definition,
;; translated to Lisp:
;; - A branch or loop costs 1 plus its nesting depth.
;; - The else of an `if' costs 1.
;; - A `cond', `pcase' or `cl-case' costs once, like a switch, and its
;;   clauses are one level deeper.
;; - A run of `and' or `or' costs 1, and so does each change of operator.
;; - A lambda adds a nesting level and costs nothing itself.

;;; Code:

(require 'cl-lib)

(defvar emagent-complexity-max-cyclomatic 15
  "Highest cyclomatic complexity a definition may have.")

(defvar emagent-complexity-max-cognitive 20
  "Highest cognitive complexity a definition may have.")

(defconst emagent-complexity--definers
  '(defun defmacro defsubst cl-defun cl-defmacro cl-defsubst cl-defmethod
    cl-defgeneric define-inline)
  "Forms whose body is measured.")

(defconst emagent-complexity--conditionals
  '(if if-let if-let* when when-let when-let* unless and-let*)
  "Branch forms whose first argument is a test or a binding list.")

(defconst emagent-complexity--loops
  '(while while-let dolist dotimes cl-dolist cl-dotimes cl-loop
    dolist-with-progress-reporter)
  "Loop forms.")

(defconst emagent-complexity--switches
  '(pcase pcase-exhaustive cl-case cl-ecase cl-typecase cl-etypecase)
  "Switch forms: a value, then clauses of a pattern and a body.")

(defconst emagent-complexity--catch-all '(t _ otherwise)
  "Patterns that match anything and are not a decision.")

(defconst emagent-complexity--cl-loop-branches
  '(if when unless while until)
  "`cl-loop' keywords that are a decision.")

;;;; Measuring

(defvar emagent-complexity--cyclomatic 0
  "Cyclomatic count of the definition being measured.")

(defvar emagent-complexity--cognitive 0
  "Cognitive count of the definition being measured.")

(defun emagent-complexity--branch (nesting)
  "Count a decision at NESTING depth."
  (cl-incf emagent-complexity--cyclomatic)
  (cl-incf emagent-complexity--cognitive (+ 1 nesting)))

(defun emagent-complexity--walk-list (forms nesting)
  "Walk each form of the list FORMS at NESTING depth."
  (while (consp forms)
    (emagent-complexity--walk (car forms) nesting)
    (setq forms (cdr forms))))

(defun emagent-complexity--walk-clauses (clauses nesting skip-pattern)
  "Walk the `cond' or switch CLAUSES at NESTING depth.
With SKIP-PATTERN, the head of each clause is a pattern, not code.
Count one decision per clause that is not a catch-all."
  (dolist (clause clauses)
    (when (consp clause)
      (unless (memq (car clause) emagent-complexity--catch-all)
        (cl-incf emagent-complexity--cyclomatic))
      (emagent-complexity--walk-list (if skip-pattern (cdr clause) clause)
                                     nesting))))

(defun emagent-complexity--walk-boolean (form nesting parent)
  "Walk the `and' or `or' FORM at NESTING depth.
PARENT is the operator of the enclosing boolean form, if any: a run
of one operator costs 1 in all."
  (let ((operator (car form)))
    (cl-incf emagent-complexity--cyclomatic (max 0 (1- (length (cdr form)))))
    (unless (eq operator parent)
      (cl-incf emagent-complexity--cognitive))
    (dolist (operand (cdr form))
      (if (and (consp operand) (memq (car operand) '(and or)))
          (emagent-complexity--walk-boolean operand nesting operator)
        (emagent-complexity--walk operand nesting)))))

(defun emagent-complexity--walk-loop (form nesting)
  "Walk the loop FORM at NESTING depth."
  (emagent-complexity--branch nesting)
  (if (eq (car form) 'cl-loop)
      (dolist (part (cdr form))
        (if (memq part emagent-complexity--cl-loop-branches)
            (emagent-complexity--branch nesting)
          (emagent-complexity--walk part (1+ nesting))))
    (emagent-complexity--walk-list (cdr form) (1+ nesting))))

(defun emagent-complexity--walk-conditional (form nesting)
  "Walk the `if', `when' or `unless' FORM at NESTING depth."
  (emagent-complexity--branch nesting)
  (emagent-complexity--walk (nth 1 form) nesting)
  (emagent-complexity--walk (nth 2 form) (1+ nesting))
  (when (and (memq (car form) '(if if-let if-let*)) (nthcdr 3 form))
    ;; The else branch.
    (cl-incf emagent-complexity--cognitive))
  (emagent-complexity--walk-list (nthcdr 3 form) (1+ nesting)))

(defun emagent-complexity--walk (form nesting)
  "Count FORM, code at NESTING depth, into the current definition."
  (when (consp form)
    (let ((head (car form)))
      (cond
       ((memq head '(quote \`)) nil)
       ((eq head 'function)
        (when (eq (car-safe (nth 1 form)) 'lambda)
          (emagent-complexity--walk (nth 1 form) nesting)))
       ((memq head '(lambda cl-function))
        (emagent-complexity--walk-list (cddr form) (1+ nesting)))
       ((memq head emagent-complexity--conditionals)
        (emagent-complexity--walk-conditional form nesting))
       ((memq head emagent-complexity--loops)
        (emagent-complexity--walk-loop form nesting))
       ((eq head 'cond)
        (cl-incf emagent-complexity--cognitive (+ 1 nesting))
        (emagent-complexity--walk-clauses (cdr form) (1+ nesting) nil))
       ((memq head emagent-complexity--switches)
        (cl-incf emagent-complexity--cognitive (+ 1 nesting))
        (emagent-complexity--walk (nth 1 form) nesting)
        (emagent-complexity--walk-clauses (nthcdr 2 form) (1+ nesting) t))
       ((memq head '(condition-case condition-case-unless-debug))
        (emagent-complexity--walk (nth 2 form) nesting)
        (dolist (handler (nthcdr 3 form))
          (emagent-complexity--branch nesting)
          (emagent-complexity--walk-list (cdr-safe handler) (1+ nesting))))
       ((memq head '(and or))
        (emagent-complexity--walk-boolean form nesting nil))
       (t (emagent-complexity--walk-list form nesting))))))

(defun emagent-complexity-measure (form)
  "Return (CYCLOMATIC . COGNITIVE) for the body of the definition FORM."
  (let ((emagent-complexity--cyclomatic 1)
        (emagent-complexity--cognitive 0))
    ;; Skip the definer, the name, and the argument list.
    (emagent-complexity--walk-list (nthcdr 3 form) 0)
    (cons emagent-complexity--cyclomatic emagent-complexity--cognitive)))

;;;; Files

(defun emagent-complexity--definitions (form)
  "Return the definition forms in the top-level FORM, at any depth."
  (cond
   ((not (consp form)) nil)
   ((memq (car form) '(quote \`)) nil)
   ((memq (car form) emagent-complexity--definers) (list form))
   (t (let ((found nil))
        (while (consp form)
          (setq found (nconc found (emagent-complexity--definitions (car form)))
                form (cdr form)))
        found))))

(defun emagent-complexity-file (file)
  "Return the measures of FILE: a list of (LINE NAME CYCLOMATIC COGNITIVE)."
  (with-temp-buffer
    (insert-file-contents file)
    (emacs-lisp-mode)
    (goto-char (point-min))
    (let ((results nil))
      (condition-case nil
          (while t
            (let* ((form (read (current-buffer)))
                   (end (point)))
              (backward-sexp)
              (let ((line (line-number-at-pos)))
                (dolist (definition (emagent-complexity--definitions form))
                  (let ((measure (emagent-complexity-measure definition)))
                    (push (list line (nth 1 definition) (car measure) (cdr measure))
                          results))))
              (goto-char end)))
        (end-of-file nil))
      (nreverse results))))

(defun emagent-complexity--over-p (cyclomatic cognitive)
  "Return non-nil when CYCLOMATIC or COGNITIVE passes its threshold."
  (or (> cyclomatic emagent-complexity-max-cyclomatic)
      (> cognitive emagent-complexity-max-cognitive)))

(defun emagent-complexity--parse-args (args)
  "Set the thresholds from ARGS and return (REPORT . FILES)."
  (let ((report nil) (files nil))
    (while args
      (pcase (pop args)
        ("--max-cyclomatic"
         (setq emagent-complexity-max-cyclomatic (string-to-number (pop args))))
        ("--max-cognitive"
         (setq emagent-complexity-max-cognitive (string-to-number (pop args))))
        ("--report" (setq report t))
        (file (push file files))))
    (cons report (nreverse files))))

(defun emagent-complexity-batch ()
  "Measure the files on the command line; exit 1 when one is too complex.
With --report, print every definition, most complex first."
  (let* ((parsed (emagent-complexity--parse-args command-line-args-left))
         (rows nil))
    (setq command-line-args-left nil)
    (dolist (file (cdr parsed))
      (dolist (row (emagent-complexity-file file))
        (push (cons file row) rows)))
    (setq rows (sort rows (lambda (a b) (> (nth 4 a) (nth 4 b)))))
    (let ((over (seq-filter (lambda (row) (emagent-complexity--over-p (nth 3 row) (nth 4 row)))
                            rows)))
      (dolist (row (if (car parsed) rows over))
        (princ (format "%s:%d: %s cyclomatic %d, cognitive %d%s\n"
                       (nth 0 row) (nth 1 row) (nth 2 row) (nth 3 row) (nth 4 row)
                       (if (memq row over) "  (too complex)" ""))))
      (princ (format "%d definitions, %d over the limits (cyclomatic %d, cognitive %d)\n"
                     (length rows) (length over)
                     emagent-complexity-max-cyclomatic emagent-complexity-max-cognitive))
      (kill-emacs (if over 1 0)))))

(provide 'emagent-complexity)
;;; emagent-complexity.el ends here
