;;; emagent-clipboard.el --- Paste clipboard images into an emagent chat -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `emagent-paste-image' saves the image on the clipboard to a file and
;; attaches it to the next prompt, like `emagent-attach-file'.  When
;; the agent accepts images, the file goes out as an image block.
;;
;; Emacs has no portable way to read a clipboard image, so the reader
;; tries these backends in order, until one returns an image:
;;
;;   - `wl-paste', when `WAYLAND_DISPLAY' is set (Wayland);
;;   - `xclip', when `DISPLAY' is set (X11, or XWayland);
;;   - the selection of a graphical Emacs.
;;
;; The first two also work in a terminal Emacs.  The same image types
;; as `emagent-acp-image-types' are read, and `yank-media' pastes
;; through the third backend in a graphical Emacs.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emagent-acp)

(defcustom emagent-image-directory (locate-user-emacs-file "emagent/images/")
  "Directory where pasted clipboard images are saved."
  :type 'directory
  :group 'emagent)

(defcustom emagent-clipboard-backends
  '(emagent-clipboard--wl-paste emagent-clipboard--xclip emagent-clipboard--gui)
  "Functions that read an image from the clipboard, tried in order.
Each takes no argument and returns (MIME-TYPE . DATA), with DATA a
unibyte string, or nil when the clipboard holds no image."
  :type '(repeat function)
  :group 'emagent)

(defun emagent-clipboard--pick-type (targets)
  "Return the image type of TARGETS (a list of strings) to read, or nil.
Only the types of `emagent-acp-image-types' count.  PNG comes first."
  (let ((known (mapcar #'cdr emagent-acp-image-types)))
    (or (car (member "image/png" targets))
        (seq-find (lambda (target) (member target known)) targets))))

(defun emagent-clipboard--call (program &rest args)
  "Return the output of PROGRAM with ARGS as a unibyte string, or nil on failure."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'no-conversion))
      (when (eq 0 (ignore-error file-error (apply #'call-process program nil '(t nil) nil args)))
        (buffer-string)))))

(defun emagent-clipboard--from-tool (program list-args read-args)
  "Read an image with PROGRAM: LIST-ARGS prints the types, READ-ARGS the data.
READ-ARGS is a function of the type that returns the arguments."
  (when (executable-find program)
    (when-let* ((listing (apply #'emagent-clipboard--call program list-args))
                (type (emagent-clipboard--pick-type (split-string listing "[\n\r]+" t)))
                (data (apply #'emagent-clipboard--call program (funcall read-args type))))
      (unless (string-empty-p data)
        (cons type data)))))

(defun emagent-clipboard--wl-paste ()
  "Read a clipboard image with `wl-paste' on Wayland."
  (when (getenv "WAYLAND_DISPLAY")
    (emagent-clipboard--from-tool "wl-paste" '("--list-types")
                                  (lambda (type) (list "--type" type)))))

(defun emagent-clipboard--xclip ()
  "Read a clipboard image with `xclip' on X11."
  (when (getenv "DISPLAY")
    (emagent-clipboard--from-tool
     "xclip" '("-selection" "clipboard" "-t" "TARGETS" "-o")
     (lambda (type) (list "-selection" "clipboard" "-t" type "-o")))))

(defun emagent-clipboard--selection (type)
  "Request TYPE, returning nil if the selection owner refuses conversion.
The GUI backend can signal a generic error for unavailable data."
  (condition-case nil
      (gui-get-selection 'CLIPBOARD type)
    (error nil)))

(defun emagent-clipboard--gui ()
  "Read a clipboard image from the selection of a graphical Emacs."
  (when (display-graphic-p)
    (when-let* ((targets (emagent-clipboard--selection 'TARGETS))
                (type (emagent-clipboard--pick-type
                       (mapcar #'symbol-name (cl-remove-if-not #'symbolp (append targets nil)))))
                (data (emagent-clipboard--selection (intern type))))
      (cons type (if (multibyte-string-p data) (string-to-unibyte data) data)))))

(defun emagent-clipboard-image ()
  "Return (MIME-TYPE . DATA) for the image on the clipboard, or nil."
  (seq-some #'funcall emagent-clipboard-backends))

(defun emagent-clipboard-save (mime-type data)
  "Save the image DATA of MIME-TYPE in `emagent-image-directory'; return the file."
  (let ((extension (car (rassoc mime-type emagent-acp-image-types)))
        (file nil))
    (unless extension (user-error "Unsupported image type %s" mime-type))
    (make-directory emagent-image-directory t)
    (setq file (expand-file-name
                (format "%s.%s" (format-time-string "%Y%m%d-%H%M%S%3N") extension)
                emagent-image-directory))
    (let ((coding-system-for-write 'no-conversion))
      (with-temp-file file
        (set-buffer-multibyte nil)
        (insert data)))
    file))

(declare-function emagent-attach-file "emagent")

;;;###autoload
(defun emagent-paste-image (&optional view)
  "Attach the clipboard image to the next prompt of VIEW.
In a chat buffer VIEW is that chat.  See `emagent-clipboard-backends'."
  (interactive)
  (pcase (emagent-clipboard-image)
    (`(,type . ,data)
     (emagent-attach-file (emagent-clipboard-save type data) view))
    (_ (user-error "No image on the clipboard (needs wl-paste, xclip or a graphical Emacs)"))))

(defun emagent-clipboard-yank-media (type data)
  "Attach the image DATA of MIME TYPE, as a `yank-media' handler."
  (emagent-attach-file (emagent-clipboard-save (format "%s" type) data)))

(provide 'emagent-clipboard)

;;; emagent-clipboard.el ends here
