;;; emagent-paste.el --- Attach a long paste as a file -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A long paste fills the prompt and hides what you type.  With
;; `emagent-paste-file-threshold' set, a paste above the threshold is
;; saved to a text file and attached to the next prompt, like
;; \\[emagent-attach-file], and the prompt stays short.  The agent gets
;; the text as embedded context when it supports that, and as a file
;; link otherwise.
;;
;; The options are defined in emagent.el.  The threshold is nil by
;; default: pasting then works as in any Org buffer.  \\[yank] and a
;; terminal paste (bracketed paste, which Emacs reports as
;; `xterm-paste') use it, and only in the input of a chat.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar emagent-paste-file-threshold)
(defvar emagent-paste-directory)

(declare-function emagent-attach-file "emagent")
(declare-function emagent--in-input-p "emagent")
(declare-function xterm-paste "term/xterm")

(defun emagent-paste-long-p (text)
  "Return non-nil when TEXT is above `emagent-paste-file-threshold'."
  (and emagent-paste-file-threshold
       (or (> (length text) (car emagent-paste-file-threshold))
           (> (cl-count ?\n text) (cdr emagent-paste-file-threshold)))))

(defun emagent-paste-save (text)
  "Save TEXT in `emagent-paste-directory' and return the file name."
  (make-directory emagent-paste-directory t)
  (let ((file (expand-file-name
               (format-time-string "%Y%m%d-%H%M%S%3N.txt") emagent-paste-directory))
        (coding-system-for-write 'utf-8-unix))
    (write-region text nil file nil 'silent)
    file))

;;;###autoload
(defun emagent-paste-as-file (text &optional view)
  "Attach TEXT to the next prompt of VIEW as a text file."
  (emagent-attach-file (emagent-paste-save text) view))

;;;###autoload
(defun emagent-yank (&optional arg)
  "Yank, or attach the text as a file when it is a long paste in the input.
See `emagent-paste-file-threshold'.  ARG is as for `yank'."
  (interactive "*P")
  (let ((text (and (null arg) kill-ring (emagent--in-input-p) (current-kill 0 t))))
    (if (and (stringp text) (emagent-paste-long-p text))
        (emagent-paste-as-file text)
      (yank arg))))

;;;###autoload
(defun emagent-xterm-paste (event)
  "Handle the terminal paste EVENT, attaching a long paste as a file.
See `emagent-paste-file-threshold'."
  (interactive "e")
  (let ((text (nth 1 event)))
    (if (and (stringp text) (emagent--in-input-p) (emagent-paste-long-p text))
        (emagent-paste-as-file text)
      (xterm-paste event))))

(provide 'emagent-paste)

;;; emagent-paste.el ends here
