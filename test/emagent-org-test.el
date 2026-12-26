;;; emagent-org-test.el --- Tests for emagent-org -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Tests for the streaming Markdown to Org converter.

;;; Code:

(require 'ert)
(require 'emagent-org)

(ert-deftest emagent-org-fences ()
  "Fences become source blocks; the inside is escaped, not converted."
  (should (equal (emagent-org-convert "Text:\n```elisp\n(message \"**x**\")\n* not heading\n#+TITLE\n```\nafter")
                 "Text:\n#+begin_src elisp\n(message \"**x**\")\n,* not heading\n,#+TITLE\n#+end_src\nafter"))
  (should (equal (emagent-org-convert "~~~\nplain\n~~~")
                 "#+begin_src\nplain\n#+end_src"))
  (should (equal (emagent-org-convert "````md\n```\ninner\n```\n````")
                 "#+begin_src md\n```\ninner\n```\n#+end_src")))

(ert-deftest emagent-org-unclosed-fence ()
  "A message that ends inside a fence is closed."
  (should (equal (emagent-org-convert "```py\nx = 1") "#+begin_src py\nx = 1\n#+end_src")))

(ert-deftest emagent-org-headings-are-demoted ()
  "Markdown headings go below the turn level."
  (should (equal (emagent-org-convert "# Top\n## Sub ##\n###### Deep" 3)
                 "*** Top\n**** Sub\n******** Deep"))
  (should (equal (emagent-org-convert "#hashtag") "#hashtag")))

(ert-deftest emagent-org-structure-is-escaped ()
  "Lines that would be Org structure are escaped."
  (should (equal (emagent-org-convert "* item\n#+begin_src\n:PROPERTIES:\n  * indented")
                 ",* item\n,#+begin_src\n,:PROPERTIES:\n  * indented"))
  ;; Org reads indented keywords and drawers too.
  (should (equal (emagent-org-convert "  #+SETUPFILE: /tmp/x.org\n #+STARTUP: showall\n  :PROPERTIES:")
                 ",  #+SETUPFILE: /tmp/x.org\n, #+STARTUP: showall\n,  :PROPERTIES:"))
  (with-temp-buffer
    (insert (emagent-org-convert "  #+STARTUP: showeverything\n\t#+TITLE: x"))
    (let ((org-inhibit-startup t)) (org-mode))
    (should-not (org-collect-keywords '("STARTUP" "TITLE")))))

(ert-deftest emagent-org-inline ()
  "Bold, code and links convert; code contents stay literal."
  (should (equal (emagent-org-convert "Use **bold** and `a **b**` and [docs](https://x.y/z).")
                 "Use *bold* and =a **b**= and [[https://x.y/z][docs]]."))
  (should (equal (emagent-org-convert "`a=b`") "~a=b~"))
  (should (equal (emagent-org-convert "`a~b`") "=a~b="))
  (should (equal (emagent-org-convert
                  "**A** and **B**, [one](https://x.y) and [two](https://y.z)")
                 "*A* and *B*, [[https://x.y][one]] and [[https://y.z][two]]")))

(ert-deftest emagent-org-inline-mixed-delimiters ()
  "A backup suffix before a space must not end the code span early."
  (with-temp-buffer
    (org-mode)
    (insert (emagent-org-convert "`cp file~ backup && x=y`"))
    (goto-char (1+ (point-min)))
    (should (equal (org-element-property :value (org-element-context))
                   "cp file~ backup && x=y"))))

(ert-deftest emagent-org-inline-file-at-point ()
  "Keep inline file names recognizable by ffap."
  (require 'ffap)
  (let ((file (make-temp-file "emagent-ffap-" nil ".md")))
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (insert (emagent-org-convert (format "See `%s`." file)))
          (goto-char (point-min))
          (search-forward "emagent-ffap")
          (should (equal (ffap-file-at-point) file)))
      (delete-file file))))

(ert-deftest emagent-org-inline-file-line-links ()
  "Convert local file locations while preserving other links and code."
  (should
   (equal (emagent-org-convert
           (concat "See [source](/work/src/main.el:42) and [tests](/test.el:8).\n"
                   "[web](https://example.org/file:42) [network](//host/file:42)\n"
                   "[remote](/ssh:host:/file:42) [Org](file:/file::42)\n"
                   "[relative](src/main.el:42) [file](/file) [zero](/file:0)\n"
                   "`[example](/file:42)` and /file:42\n"
                   "```\n[example](/file:42)\n```"))
          (concat "See [[file:/work/src/main.el::42][source]] and [[file:/test.el::8][tests]].\n"
                  "[[https://example.org/file:42][web]] [[//host/file:42][network]]\n"
                  "[[/ssh:host:/file:42][remote]] [[file:/file::42][Org]]\n"
                  "[[src/main.el:42][relative]] [[/file][file]] [[/file:0][zero]]\n"
                  "=[example](/file:42)= and /file:42\n"
                  "#+begin_src\n[example](/file:42)\n#+end_src"))))

(ert-deftest emagent-org-streaming-equals-whole ()
  "Line-by-line conversion equals whole-text conversion."
  (let* ((text "# H\nsome `code`\n```sh\nls\n```\n- a **b**\n")
         (converter (emagent-org-converter-make :level 2))
         (lines (butlast (split-string text "\n"))))
    (should (equal (mapconcat (lambda (l) (emagent-org-convert-line converter l)) lines "\n")
                   (emagent-org-convert text)))))

(ert-deftest emagent-org-insert-converted-and-edge-cases ()
  "Single-engine `emagent-org-insert-converted' matches string conversion."
  (let* ((sample (concat "# **Title** and `code`\n\n"
                         "***triple*** **é** `a~b` ``c` `unclosed **bold**\n"
                         "****\n"
                         "**a*b**\n"
                         "[a](https://x)[b](/src/a.el:9) [c](https://z)\n"
                         "  ```elisp\n"
                         "  * starred\n\n"
                         "  #+KEY\n"
                         "  ```\n"
                         "after\n"))
         (c1 (emagent-org-converter-make :level 2))
         (c2 (emagent-org-converter-make :level 2))
         (expected (emagent-org-convert-string c1 sample))
         (inserted (with-temp-buffer
                     (emagent-org-insert-converted c2 sample)
                     (buffer-string))))
    (should (equal inserted expected))
    (should (string-search "** *Title* and =code=\n\n" inserted))
    (should (string-search "**triple** *é* =a~b= `=c= `unclosed *bold*\n" inserted))
    (should (string-search "****\n**a*b**\n" inserted))
    (should (string-search "[[https://x][a]][[file:/src/a.el::9][b]] [[https://z][c]]" inserted))
    (should (string-search "  #+begin_src elisp\n,  * starred\n\n,  #+KEY\n  #+end_src\nafter\n"
                           inserted)))
  ;; Continuation mid-line converts inline markup without treating line as structure.
  (let* ((conv (emagent-org-converter-make :level 2))
         (out (with-temp-buffer
                (emagent-org-insert-converted conv "# **bold**\n# Heading\n" t)
                (buffer-string))))
    (should (equal out "# *bold*\n** Heading\n")))
  ;; Continuation inside an open fence stays literal; indent-0 close reuses constant.
  (let* ((c1 (emagent-org-converter-make :level 2 :fence "```"))
         (c2 (emagent-org-converter-make :level 2 :fence "```"))
         (out (with-temp-buffer
                (emagent-org-insert-converted c1 "```\n* item\n" t)
                (buffer-string)))
         (close1 (emagent-org-converter-close c1))
         (close2 (emagent-org-converter-close c2)))
    (should (equal out "```\n,* item\n"))
    (should (equal close1 "#+end_src"))
    (should (eq close1 close2))))

(ert-deftest emagent-org-work-buffer-reentrancy-and-cleanup ()
  "Work buffer is widened and erased after use and supports re-entrancy."
  (let ((conv (emagent-org-converter-make :level 2)))
    (should (equal (emagent-org-convert-string conv "**hello**\n") "*hello*\n"))
    (with-current-buffer (emagent-org--work-buffer)
      (should (= (buffer-size) 0))
      (should-not (buffer-narrowed-p)))
    ;; Re-entrant conversion falls back cleanly when the shared buffer is busy.
    (let ((emagent-org--work-buffer-busy t))
      (should (equal (with-temp-buffer
                       (emagent-org-insert-converted conv "**nested** `x`\n")
                       (buffer-string))
                     "*nested* =x=\n")))
    ;; Non-local exit inside inline conversion still widens and clears the work buffer.
    (cl-letf (((symbol-function 'emagent-org--replace-links)
               (lambda () (error "Simulated abort"))))
      (should-error (emagent-org-convert-string conv "line\n")))
    (with-current-buffer (emagent-org--work-buffer)
      (should (= (buffer-size) 0))
      (should-not (buffer-narrowed-p)))
    (should (equal (emagent-org-convert-string conv "# After\n") "** After\n"))))

(provide 'emagent-org-test)

;;; emagent-org-test.el ends here
