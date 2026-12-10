;;; emagent-paste-test.el --- Tests for emagent-paste -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Tests for the long paste as a file.  They stub the attachment and
;; the chat, so no agent runs.

;;; Code:

(require 'ert)
(require 'emagent-paste)

(defvar emagent--buffer-view)

(defmacro emagent-paste-test--with (threshold &rest body)
  "Run BODY with THRESHOLD, a temporary directory, and the attachments recorded.
BODY sees `attached', the list of attached files, and `yanked'."
  (declare (indent 1))
  `(let* ((emagent-paste-file-threshold ,threshold)
          (emagent-paste-directory (make-temp-file "emagent-paste" t))
          (attached nil) (yanked nil))
     (unwind-protect
         (cl-letf (((symbol-function 'emagent-attach-file)
                    (lambda (file &optional _view) (push file attached)))
                   ((symbol-function 'emagent--in-input-p) (lambda () t))
                   ((symbol-function 'yank) (lambda (&optional _arg) (push t yanked)))
                   ((symbol-function 'xterm-paste) (lambda (_event) (push t yanked))))
           ,@body)
       (delete-directory emagent-paste-directory t))))

(ert-deftest emagent-paste-off-by-default ()
  "With the option nil no paste is long, and a paste is a normal paste."
  (should-not (default-value 'emagent-paste-file-threshold))
  (emagent-paste-test--with nil
    (let ((kill-ring (list (make-string 100000 ?x))))
      (emagent-yank)
      (emagent-xterm-paste (list 'xterm-paste (make-string 100000 ?x))))
    (should (equal yanked '(t t)))
    (should-not attached)))

(ert-deftest emagent-paste-threshold-counts-characters-and-lines ()
  "A paste is long above the characters or above the lines, not at the limit."
  (let ((emagent-paste-file-threshold '(10 . 2)))
    (should-not (emagent-paste-long-p "0123456789"))
    (should (emagent-paste-long-p "01234567890"))
    (should-not (emagent-paste-long-p "a\nb\nc"))
    (should (emagent-paste-long-p "a\nb\nc\nd"))))

(ert-deftest emagent-paste-long-yank-attaches-the-exact-text ()
  "A long yank in the input saves the text unchanged and attaches the file."
  (emagent-paste-test--with '(10 . 100)
    (let* ((text "línea ñ\n\tTraceback: \"x\"\n   fin   ")
           (kill-ring (list text)))
      (emagent-yank)
      (should-not yanked)
      (should (= (length attached) 1))
      (should (string-prefix-p (file-name-as-directory emagent-paste-directory)
                               (car attached)))
      (should (string-suffix-p ".txt" (car attached)))
      (should (equal (with-temp-buffer
                       (insert-file-contents (car attached))
                       (buffer-string))
                     text)))))

(ert-deftest emagent-paste-short-paste-and-outside-input-stay-normal ()
  "A short paste, or a paste outside the input, is inserted as usual."
  (emagent-paste-test--with '(100 . 100)
    (let ((kill-ring (list "short")))
      (emagent-yank)
      (emagent-xterm-paste (list 'xterm-paste "short"))
      (should (equal yanked '(t t)))
      (should-not attached)))
  (emagent-paste-test--with '(1 . 1)
    (cl-letf (((symbol-function 'emagent--in-input-p) (lambda () nil)))
      (let ((kill-ring (list "a long text\nwith lines")))
        (emagent-yank)
        (emagent-xterm-paste (list 'xterm-paste "a long text\nwith lines"))
        (should (equal yanked '(t t)))
        (should-not attached)))))

(ert-deftest emagent-paste-terminal-paste-attaches-a-long-text ()
  "A long bracketed paste becomes a file and is not inserted."
  (emagent-paste-test--with '(5 . 100)
    (emagent-xterm-paste (list 'xterm-paste "a long enough paste"))
    (should-not yanked)
    (should (= (length attached) 1))))

(ert-deftest emagent-paste-prefix-argument-yanks-normally ()
  "A prefix argument keeps the normal meaning of yank."
  (emagent-paste-test--with '(1 . 1)
    (let ((kill-ring (list "a long text\nwith lines")))
      (emagent-yank '(4))
      (should (equal yanked '(t)))
      (should-not attached))))

(provide 'emagent-paste-test)

;;; emagent-paste-test.el ends here
