;;; emagent-clipboard-test.el --- Tests for emagent-clipboard -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Tests for the clipboard image reader and the image blocks of attached
;; files.  No test touches the real clipboard.

;;; Code:

(require 'ert)
(require 'emagent-clipboard)

(ert-deftest emagent-clipboard-picks-png-first ()
  "PNG wins over other image types, and non-image targets are ignored."
  (should (equal (emagent-clipboard--pick-type '("text/plain" "image/jpeg" "image/png"))
                 "image/png"))
  (should (equal (emagent-clipboard--pick-type '("UTF8_STRING" "image/webp"))
                 "image/webp"))
  (should-not (emagent-clipboard--pick-type '("text/plain" "image/bmp"))))

(ert-deftest emagent-clipboard-image-uses-first-backend-with-an-image ()
  "The reader skips a backend without an image and stops at the first hit."
  (let* ((calls nil)
         (emagent-clipboard-backends
          (list (lambda () (push 'none calls) nil)
                (lambda () (push 'hit calls) '("image/png" . "PNGDATA"))
                (lambda () (push 'late calls) '("image/png" . "OTHER")))))
    (should (equal (emagent-clipboard-image) '("image/png" . "PNGDATA")))
    (should (equal (nreverse calls) '(none hit)))))

(ert-deftest emagent-clipboard-save-writes-the-bytes-unchanged ()
  "Saved bytes equal the clipboard bytes, including NUL and high bytes."
  (let* ((emagent-image-directory (make-temp-file "emagent-img" t))
         (data (unibyte-string 137 80 78 71 13 10 26 10 0 255 200))
         (file (emagent-clipboard-save "image/png" data)))
    (unwind-protect
        (progn
          (should (string-suffix-p ".png" file))
          (should (string-prefix-p (file-name-as-directory emagent-image-directory) file))
          (should (equal (with-temp-buffer
                           (set-buffer-multibyte nil)
                           (insert-file-contents-literally file)
                           (buffer-string))
                         data)))
      (delete-directory emagent-image-directory t))))

(ert-deftest emagent-clipboard-save-rejects-unknown-types ()
  "A type outside `emagent-acp-image-types' never becomes a file name."
  (let ((emagent-image-directory (make-temp-file "emagent-img" t)))
    (unwind-protect
        (progn
          (should-error (emagent-clipboard-save "image/../../x" "d") :type 'user-error)
          (should (null (directory-files emagent-image-directory nil "\\`[^.]"))))
      (delete-directory emagent-image-directory t))))

(provide 'emagent-clipboard-test)

;;; emagent-clipboard-test.el ends here
