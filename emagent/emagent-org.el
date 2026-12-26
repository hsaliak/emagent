;;; emagent-org.el --- Streaming Markdown to Org conversion -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; ACP message text is Markdown.  The chat buffer is Org.  This file
;; converts Markdown to Org one complete line at a time, so the chat
;; never rewrites text that is already in the buffer.
;;
;; A converter is a small state: whether we are inside a code fence,
;; the fence marker, and the heading depth of the turn.  Feed it chunks
;; with `emagent-org-insert-converted' (streaming into a buffer) or
;; `emagent-org-convert-string' / `emagent-org-convert-line'.  All entry
;; points share one canonical buffer-based conversion engine.  The state
;; is independent of the agent (docs/CONFORMANCE.org).
;;
;; Converted:
;;   ```lang ... ```       -> #+begin_src lang ... #+end_src
;;   ~~~ ... ~~~           -> the same
;;   # Heading             -> a heading below the turn level
;;   lines that Org would read as structure (#+, :PROPERTIES:, * at
;;   column 0 that are not Markdown headings) are escaped with a comma,
;;   like Org itself does inside blocks.
;;   **bold**, `code`, [text](url) inline markup -> *bold*, =code=,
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
  (rx bol
      (group (* (in " \t")))
      (group (or (>= 3 ?`)
                 (>= 3 ?~)))
      (* (in " \t"))
      (group (* (not (in ?` space "\n"))))
      (* (not (in ?` "\n")))
      eol)
  "Regexp matching a Markdown fenced code block delimiter line.
Group 1 is the leading indentation, group 2 is the fence marker
\(three or more backticks or tildes), and group 3 is the optional
info-string language.")

(defconst emagent-org--link-regexp
  (rx "[" (group (+ (not (in "]" "\n")))) "]("
      (group (or (seq (group "/" (not (in "/:) \t\n")) (* (not (in ":) \t\n"))))
                      ":"
                      (group (in "1-9") (* (in "0-9"))))
                 (+ (not (in ") \n")))))
      ")")
  "Regexp matching a Markdown inline link `[LABEL](TARGET)'.
Group 1 is the link label.  Group 2 is the full target.  When the
target is an absolute path with a line number (`/PATH:LINE'),
group 3 is the path and group 4 is the 1-based line number.")

(defconst emagent-org--block-escape-regexp
  (rx bol (* (in " \t")) (or "*" "#+" ",*" ",#+"))
  "Regexp matching a line inside an Org block that needs comma escaping.
Matches optional leading horizontal whitespace followed by `*',
`#+', `,*', or `,#+'.")

(defconst emagent-org--heading-regexp
  (rx bol
      (group (repeat 1 6 ?#))
      (+ (in " \t"))
      (group (*? nonl))
      (* (in " \t#"))
      eol)
  "Regexp matching a Markdown ATX heading line.
Group 1 is the leading `#' markers (1 to 6) and group 2 is the
heading text with trailing whitespace and `#' characters stripped.")

(defconst emagent-org--org-structure-regexp
  (rx bol (or (seq (+ "*") " ")
              (seq (* (in " \t")) "#+")
              (seq (* (in " \t")) ":" (+ (in "A-Za-z_")) ":" (* (in " \t")) eol)))
  "Regexp matching a line that Org would interpret as structure.
Matches an Org heading (`* '), an Org keyword (`#+'), or a drawer
delimiter (`:NAME:').")

(defvar emagent-org--work-buffer nil
  "Reusable hidden scratch buffer for Markdown to Org conversion.")

(defvar emagent-org--work-buffer-busy nil
  "Non-nil while `emagent-org--work-buffer' is in use.")

(defun emagent-org--work-buffer ()
  "Return the reusable scratch buffer for Markdown to Org conversion."
  (if (buffer-live-p emagent-org--work-buffer)
      emagent-org--work-buffer
    (setq emagent-org--work-buffer (get-buffer-create " *emagent-org-work*"))
    (with-current-buffer emagent-org--work-buffer
      (setq buffer-undo-list t))
    emagent-org--work-buffer))

;;;; Inline conversion (operates on the work buffer)

(defun emagent-org--replace-bold ()
  "Convert Markdown `**bold**' spans to Org `*bold*' in the narrowed buffer."
  (goto-char (point-min))
  (while (search-forward "**" nil t)
    (let ((open (- (point) 2)))
      (cond
       ((or (eobp) (eq (char-after) ?*))
        (goto-char (1+ open)))
       ((not (search-forward "*" nil t))
        (goto-char (point-max)))
       ((and (not (eobp)) (eq (char-after) ?*))
        (delete-char 1)
        (let ((resume (1- (point))))
          (goto-char open)
          (delete-char 1)
          (goto-char resume)))
       (t
        (goto-char (1+ open)))))))

(defun emagent-org--replace-links ()
  "Convert Markdown `[label](target)' links to Org links in the narrowed buffer."
  (goto-char (point-min))
  (when (search-forward "](" nil t)
    (goto-char (point-min))
    (while (re-search-forward emagent-org--link-regexp nil t)
      (let* ((mb (match-beginning 0))
             (lb (match-beginning 1))
             (le (match-end 1))
             (me (match-end 0))
             (path (and (match-beginning 3)
                        (buffer-substring-no-properties
                         (match-beginning 3) (match-end 3))))
             (line (and path
                        (buffer-substring-no-properties
                         (match-beginning 4) (match-end 4))))
             (target (unless path
                       (buffer-substring-no-properties
                        (match-beginning 2) (match-end 2)))))
        ;; Rewrite around the label in place so the label stays in the buffer.
        (delete-region le me)
        (goto-char le)
        (insert "]]")
        (goto-char mb)
        (delete-char 1)
        (if path
            (insert "[[file:" path "::" line "][")
          (insert "[[" target "]["))
        (goto-char (+ (point) (- le lb) 2))))))

(defun emagent-org--convert-inline-text (start end)
  "Convert bold and links in the current buffer between START and END.
Return the new end position after conversion.  Called only inside
`emagent-org--with-converted', whose `unwind-protect' widens and
erases the scratch buffer on non-local exit."
  (narrow-to-region start end)
  (emagent-org--replace-bold)
  (emagent-org--replace-links)
  (prog1 (point-max)
    (widen)))

(defun emagent-org--convert-code-span (open close)
  "Convert the Markdown code span from backtick OPEN to CLOSE in place.
Return the position immediately after the closing delimiter."
  ;; Keep the original verbatim rendering for spans containing both markers.
  (goto-char (1+ open))
  (let ((delim (if (and (search-forward "=" close t)
                        (progn (goto-char (1+ open)) (not (search-forward "~" close t))))
                   ?~ ?=)))
    (goto-char open)
    (delete-char 1)
    (insert-char delim 1)
    (goto-char close)
    (delete-char 1)
    (insert-char delim 1)
    (point)))

(defun emagent-org--convert-code-at (seg-start open close)
  "Convert prose SEG-START..OPEN and code span OPEN..CLOSE in place.
Return the new segment start after the converted code span."
  (let ((code-len (- close (1+ open))))
    (when (< seg-start open)
      (setq open (emagent-org--convert-inline-text seg-start open)))
    (emagent-org--convert-code-span open (+ open 1 code-len))))

(defun emagent-org--convert-inline-line (bol eol)
  "Convert Markdown inline markup on the line between BOL and EOL.
Code spans are converted first and protected from bold and link rules."
  (goto-char bol)
  (let ((first-bt (search-forward "`" eol t)))
    (if (not first-bt)
        (emagent-org--convert-inline-text bol eol)
      (let ((tail-offset (- (point-max) eol))
            (seg-start bol))
        (goto-char (1- first-bt))
        (while (search-forward "`" (- (point-max) tail-offset) t)
          (let ((open (1- (point)))
                (limit (- (point-max) tail-offset)))
            (cond
             ((not (search-forward "`" limit t))
              (goto-char limit))
             ((= (1- (point)) (1+ open))
              (goto-char (1- (point))))
             (t
              (setq seg-start
                    (emagent-org--convert-code-at seg-start open (1- (point))))))))
        (let ((limit (- (point-max) tail-offset)))
          (when (< seg-start limit)
            (emagent-org--convert-inline-text seg-start limit)))))))

;;;; Line conversion (operates on the work buffer)

(defun emagent-org--fence-close-p (fence)
  "Return non-nil when the line at point closes FENCE."
  (and (looking-at emagent-org--fence-regexp)
       (= (match-beginning 3) (match-end 3))
       (>= (- (match-end 2) (match-beginning 2)) (length fence))
       (eq (char-after (match-beginning 2)) (aref fence 0))))

(defun emagent-org--convert-fence-line (converter bol eol)
  "Convert line BOL..EOL while CONVERTER is inside an open fence."
  (let ((first (char-after bol))
        (fence (emagent-org-converter-fence converter)))
    (cond
     ((and first (memq first '(?` ?~ ?\s ?\t))
           (emagent-org--fence-close-p fence))
      (delete-region bol eol)
      (insert (emagent-org-converter-close converter)))
     ((and first (memq first '(?* ?# ?, ?\s ?\t))
           (looking-at-p emagent-org--block-escape-regexp))
      (insert ",")))))

(defun emagent-org--open-fence (converter bol eol)
  "Open a source block on line BOL..EOL for CONVERTER from current match data."
  (let ((indent (- (match-end 1) (match-beginning 1)))
        (lang-beg (match-beginning 3))
        (lang-end (match-end 3)))
    (setf (emagent-org-converter-fence converter)
          (buffer-substring-no-properties (match-beginning 2) (match-end 2))
          (emagent-org-converter-fence-indent converter) indent)
    (let ((lang (when (< lang-beg lang-end)
                  (buffer-substring-no-properties lang-beg lang-end))))
      (delete-region bol eol)
      (when (> indent 0) (insert-char ?\s indent))
      (insert "#+begin_src")
      (when lang (insert " " lang)))))

(defun emagent-org--convert-heading (converter bol eol)
  "Convert the matched ATX heading on line BOL..EOL for CONVERTER."
  (let ((stars (+ (emagent-org-converter-level converter)
                  (1- (- (match-end 1) (match-beginning 1)))))
        (hbeg (match-beginning 2))
        (hend (match-end 2)))
    (delete-region hend eol)
    (delete-region bol hbeg)
    (goto-char bol)
    (insert-char ?* stars)
    (insert " ")
    (emagent-org--convert-inline-line (point) (line-end-position))))

(defun emagent-org--convert-buffer-line (converter bol eol)
  "Convert one complete line BOL..EOL at column 0 with CONVERTER."
  (cond
   ((emagent-org-converter-fence converter)
    (emagent-org--convert-fence-line converter bol eol))
   ((= bol eol) nil)
   ((not (memq (char-after bol) '(?` ?~ ?# ?* ?: ?\s ?\t)))
    (emagent-org--convert-inline-line bol eol))
   ((looking-at emagent-org--fence-regexp)
    (emagent-org--open-fence converter bol eol))
   ((looking-at emagent-org--heading-regexp)
    (emagent-org--convert-heading converter bol eol))
   ((looking-at-p emagent-org--org-structure-regexp)
    (insert ",")
    (emagent-org--convert-inline-line (1+ bol) (line-end-position)))
   (t
    (emagent-org--convert-inline-line bol eol))))

(defun emagent-org--convert-buffer (converter continuation)
  "Convert every line in the current work buffer with CONVERTER.
When CONTINUATION is non-nil, the first line continues an already-started
line, so only inline markup applies to it (and not inside a fence)."
  (let ((at-bol (not continuation)))
    (goto-char (point-min))
    (while (not (eobp))
      (let ((bol (point))
            (eol (line-end-position)))
        (if at-bol
            (emagent-org--convert-buffer-line converter bol eol)
          (setq at-bol t)
          (unless (emagent-org-converter-fence converter)
            (emagent-org--convert-inline-line bol eol)))
        (forward-line 1)))))

(defun emagent-org--convert-and-consume (converter text continuation consumer)
  "Convert TEXT with CONVERTER in the current buffer and call CONSUMER."
  (let ((inhibit-modification-hooks t))
    (widen)
    (erase-buffer)
    (insert text)
    (emagent-org--convert-buffer converter continuation))
  (funcall consumer))

(defun emagent-org--with-converted (converter text continuation consumer)
  "Convert Markdown TEXT with CONVERTER and call CONSUMER in the result buffer.
CONTINUATION is as in `emagent-org--convert-buffer'.  Uses the
reusable scratch buffer with a re-entrancy fallback and always
widens and erases the scratch buffer afterward."
  (if emagent-org--work-buffer-busy
      (with-temp-buffer
        (setq buffer-undo-list t)
        (emagent-org--convert-and-consume converter text continuation consumer))
    (let ((emagent-org--work-buffer-busy t)
          (work (emagent-org--work-buffer)))
      (with-current-buffer work
        (unwind-protect
            (emagent-org--convert-and-consume converter text continuation consumer)
          (let ((inhibit-modification-hooks t))
            (widen)
            (erase-buffer)))))))

;;;; Public API

(defun emagent-org-escape-block-line (line)
  "Return LINE escaped for the inside of an Org block."
  (if (and (not (string-empty-p line))
           (memq (aref line 0) '(?* ?# ?, ?\s ?\t))
           (string-match-p emagent-org--block-escape-regexp line))
      (concat "," line)
    line))

(defun emagent-org-insert-converted (converter text &optional continuation)
  "Convert Markdown TEXT with CONVERTER and insert the Org text at point.
When CONTINUATION is non-nil, the first line continues an already-started
line, so only inline markup applies to it (unless inside a fence)."
  (unless (string-empty-p text)
    (let ((target (current-buffer)))
      (emagent-org--with-converted
       converter text continuation
       (lambda ()
         (let ((work (current-buffer)))
           (with-current-buffer target
             (insert-buffer-substring work))))))))

(defun emagent-org-convert-line (converter line)
  "Convert one complete Markdown LINE (without newline) with CONVERTER.
Return the Org text for LINE, without a newline."
  (if (string-empty-p line)
      line
    (emagent-org--with-converted converter line nil #'buffer-string)))

(defun emagent-org-convert-string (converter text)
  "Convert the complete lines of the Markdown TEXT with CONVERTER.
TEXT must end at a line boundary, or its last line is converted as
if it were complete.  Return the Org text."
  (if (string-empty-p text)
      text
    (emagent-org--with-converted converter text nil #'buffer-string)))

(defun emagent-org-converter-close (converter)
  "Return the text that closes an open block of CONVERTER, or nil.
Call it when a message ends inside a fence."
  (when (emagent-org-converter-fence converter)
    (let ((indent (emagent-org-converter-fence-indent converter)))
      (setf (emagent-org-converter-fence converter) nil)
      (if (= indent 0)
          "#+end_src"
        (concat (make-string indent ?\s) "#+end_src")))))

(defun emagent-org-convert (text &optional level)
  "Convert the whole Markdown TEXT to Org, with headings at LEVEL.
A convenience for one-shot conversion, for example of a transcript."
  (let* ((converter (emagent-org-converter-make :level (or level 2)))
         (body (emagent-org-convert-string converter (string-trim-right text "\n+")))
         (close (emagent-org-converter-close converter)))
    (if close (concat body "\n" close) body)))

(provide 'emagent-org)

;;; emagent-org.el ends here
