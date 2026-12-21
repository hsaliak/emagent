;;; emagent-org.el --- Streaming Markdown to Org conversion -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; ACP message text is Markdown.  The chat buffer is Org.  This file
;; converts Markdown to Org one complete line at a time, so the chat
;; never rewrites text that is already in the buffer.
;;
;; A converter is a small state: whether we are inside a code fence,
;; the fence marker, and the heading depth of the turn.  Feed it lines
;; with `emagent-org-convert-line'; it returns the Org text for the
;; line.  The state is independent of the agent (docs/CONFORMANCE.org).
;;
;; Converted:
;;   ```lang ... ```       -> #+begin_src lang ... #+end_src
;;   ~~~ ... ~~~           -> the same
;;   # Heading             -> a heading below the turn level
;;   lines that Org would read as structure (#+, :PROPERTIES:, * at
;;   column 0 that are not Markdown headings) are escaped with a comma,
;;   like Org itself does inside blocks.
;;   **bold**, `code`, [text](url) inline markup -> *bold*, ~code~,
;;   [[url][text]].  A target like /path/file:42 becomes file:/path/file::42.
;; Inside a source block, lines are escaped the Org way: a line that
;; starts with "*" or "#+" gets a leading comma.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(cl-defstruct (emagent-org-converter
               (:constructor emagent-org-converter-make)
               (:copier nil))
  "The state of a streaming Markdown to Org conversion."
  (level 2 :documentation "Org level of a Markdown level-1 heading.")
  (fence nil :documentation "The open fence string, or nil.")
  (fence-indent 0 :documentation "Indent of the open fence."))

(defconst emagent-org--fence-regexp
  (rx bos
      (group (* (any " \t")))
      (group (or (>= 3 ?`)
                 (>= 3 ?~)))
      (* (any " \t"))
      (group (* (not (any ?` space))))
      (* (not ?`))
      eos)
  "Regexp matching a Markdown fenced code block delimiter line.
Group 1 is the leading indentation, group 2 is the fence marker
\(three or more backticks or tildes), and group 3 is the optional
info-string language.")

(defconst emagent-org--link-regexp
  (rx "[" (group (+ (not (any "]" "\n")))) "]("
      (group (or (seq (group "/" (not (any "/:) \t\n")) (* (not (any ":) \t\n"))))
                      ":"
                      (group (in "1-9") (* (in "0-9"))))
                 (+ (not (any ") \n")))))
      ")")
  "Regexp matching a Markdown inline link `[LABEL](TARGET)'.
Group 1 is the link label.  Group 2 is the full target.  When the
target is an absolute path with a line number (`/PATH:LINE'),
group 3 is the path and group 4 is the 1-based line number.")

(defconst emagent-org--block-escape-regexp
  (rx bos (* (any " \t")) (or "*" "#+" ",*" ",#+"))
  "Regexp matching a line inside an Org block that needs comma escaping.
Matches optional leading horizontal whitespace followed by `*',
`#+', `,*', or `,#+'.")

(defconst emagent-org--bold-regexp
  (rx "**" (group (+? (not (any "*" "\n")))) "**")
  "Regexp matching a Markdown `**bold**' span on a single line.
Group 1 is the bold text.")

(defconst emagent-org--heading-regexp
  (rx bos
      (group (repeat 1 6 ?#))
      (+ (any " \t"))
      (group (*? nonl))
      (* (any " \t#"))
      eos)
  "Regexp matching a Markdown ATX heading line.
Group 1 is the leading `#' markers (1 to 6) and group 2 is the
heading text with trailing whitespace and `#' characters stripped.")

(defconst emagent-org--org-structure-regexp
  (rx bos (or (seq (+ "*") " ")
              (seq (* (any " \t")) "#+")
              (seq (* (any " \t")) ":" (+ (any "A-Za-z_")) ":" (* (any " \t")) eos)))
  "Regexp matching a line that Org would interpret as structure.
Matches an Org heading (`* '), an Org keyword (`#+'), or a drawer
delimiter (`:NAME:').")

(defun emagent-org-escape-block-line (line)
  "Return LINE escaped for the inside of an Org block."
  (if (and (not (string-empty-p line))
           (memq (aref line 0) '(?* ?# ?, ?\s ?\t))
           (string-match-p emagent-org--block-escape-regexp line))
      (concat "," line)
    line))

(defun emagent-org--code (code)
  "Return the Org markup of the Markdown code span CODE."
  (if (string-search "~" code)
      (concat "=" code "=")
    (concat "~" code "~")))

(defun emagent-org--inline-pieces (line open)
  "Return the converted pieces of LINE, newest first, or nil.
OPEN is the first backquote in LINE.  Nonempty code spans are
converted with `emagent-org--code', the text between them with
`emagent-org--inline-text'.  Return nil when LINE has no code span."
  (let ((pieces nil) (start 0) close)
    (while (and open (setq close (string-search "`" line (1+ open))))
      (if (= close (1+ open))
          (setq open close)
        (when (< start open)
          (push (emagent-org--inline-text (substring line start open)) pieces))
        (push (emagent-org--code (substring line (1+ open) close)) pieces)
        (setq start (1+ close)
              open (string-search "`" line start))))
    (when (and pieces (< start (length line)))
      (push (emagent-org--inline-text (substring line start)) pieces))
    pieces))

(defun emagent-org--inline (line)
  "Convert the Markdown inline markup of LINE to Org.
Code spans are converted first and protected, so their contents
are not touched by the other rules."
  (let* ((open (string-search "`" line))
         (pieces (and open (emagent-org--inline-pieces line open))))
    (if pieces
        (apply #'concat (nreverse pieces))
      (emagent-org--inline-text line))))

(defun emagent-org--link (match)
  "Convert the matched Markdown link MATCH to Org."
  (let ((path (match-string 3 match))
        (label (match-string 1 match)))
    (if path
        (concat "[[file:" path "::" (match-string 4 match) "][" label "]]")
      (concat "[[" (match-string 2 match) "][" label "]]"))))

(defun emagent-org--replace-inline (regexp replacement text)
  "Replace matches of REGEXP in TEXT with the template REPLACEMENT.
REGEXP must match nonempty text."
  (save-match-data
    (cond
     ((not (string-match regexp text)) text)
     ((string-match-p regexp text (match-end 0))
      (replace-regexp-in-string regexp replacement text t))
     ;; Replacing a single match directly saves the temporary match string
     ;; and the list of output pieces made by the general replacement loop.
     (t (replace-match replacement t nil text)))))

(defun emagent-org--inline-text (text)
  "Convert bold and links in TEXT, which has no code spans."
  (when (string-search "**" text)
    (setq text (emagent-org--replace-inline
                emagent-org--bold-regexp "*\\1*" text)))
  (if (not (string-search "](" text))
      text
    (if (string-search "](/" text)
        (replace-regexp-in-string emagent-org--link-regexp
                                  #'emagent-org--link text t t)
      (emagent-org--replace-inline emagent-org--link-regexp
                                   "[[\\2][\\1]]" text))))

(defun emagent-org-convert-line (converter line)
  "Convert one complete Markdown LINE (without newline) with CONVERTER.
Return the Org text for LINE, without a newline."
  (let ((fence (emagent-org-converter-fence converter)))
    (cond
     ;; Inside a fence: a matching close ends it.
     (fence
      (if (and (string-match emagent-org--fence-regexp line)
               (string-prefix-p fence (match-string 2 line))
               (string-empty-p (match-string 3 line)))
          (emagent-org-converter-close converter)
        (emagent-org-escape-block-line line)))
     ;; Fast path: plain prose cannot be a fence, heading, or Org structure.
     ((or (string-empty-p line)
          (not (memq (aref line 0) '(?` ?~ ?# ?* ?: ?\s ?\t))))
      (if (string-empty-p line) line (emagent-org--inline line)))
     ;; A fence opens a source block.
     ((string-match emagent-org--fence-regexp line)
      (let ((indent (length (match-string 1 line)))
            (lang (match-string 3 line)))
        (setf (emagent-org-converter-fence converter) (match-string 2 line)
              (emagent-org-converter-fence-indent converter) indent)
        (concat (make-string indent ?\s) "#+begin_src"
                (if (string-empty-p lang) "" (concat " " lang)))))
     ;; A Markdown heading becomes an Org heading below the turn.
     ((string-match emagent-org--heading-regexp line)
      (concat (make-string (+ (emagent-org-converter-level converter)
                              (1- (length (match-string 1 line))))
                           ?*)
              " " (emagent-org--inline (match-string 2 line))))
     ;; Lines that Org would read as structure are escaped.
     ;; Org also reads indented keywords and drawers, so allow indentation.
     ((string-match-p emagent-org--org-structure-regexp line)
      (concat "," (emagent-org--inline line)))
     ;; A Markdown list item "* x" at column 0 is a heading in Org.
     ;; It was handled above; indented ones are fine.
     (t (emagent-org--inline line)))))

(defun emagent-org-convert-string (converter text)
  "Convert the complete lines of the Markdown TEXT with CONVERTER.
TEXT must end at a line boundary, or its last line is converted as
if it were complete.  Return the Org text."
  (mapconcat (lambda (line) (emagent-org-convert-line converter line))
             (split-string text "\n") "\n"))

(defun emagent-org-converter-close (converter)
  "Return the text that closes an open block of CONVERTER, or nil.
Call it when a message ends inside a fence."
  (when (emagent-org-converter-fence converter)
    (setf (emagent-org-converter-fence converter) nil)
    (concat (make-string (emagent-org-converter-fence-indent converter) ?\s)
            "#+end_src")))

(defun emagent-org-convert (text &optional level)
  "Convert the whole Markdown TEXT to Org, with headings at LEVEL.
A convenience for one-shot conversion, for example of a transcript."
  (let* ((converter (emagent-org-converter-make :level (or level 2)))
         (body (emagent-org-convert-string converter (string-trim-right text "\n+")))
         (close (emagent-org-converter-close converter)))
    (if close (concat body "\n" close) body)))

(provide 'emagent-org)

;;; emagent-org.el ends here
