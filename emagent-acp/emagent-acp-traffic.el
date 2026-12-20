;;; emagent-acp-traffic.el --- Opt-in, redacted ACP traffic log -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A recorder writes the JSON-RPC traffic of one connection to a JSONL
;; file.  Each line is an envelope:
;;
;;   {"t": 1.234, "dir": "out", "msg": {...}}
;;
;; `t' is seconds since the recorder opened, `dir' is "out" (client to
;; agent) or "in" (agent to client), and `msg' is the message.
;;
;; The log is off unless you open a recorder.  Its function is the
;; `:log-function' of `emagent-acp-connect'.  In the process filter it
;; only queues the text; a timer splits lines, redacts, and writes.
;; Redaction keeps only `id', `name' and `type' of `authMethods', and
;; replaces the values of `env' and `headers' entries.  The home
;; directory becomes "~", the temporary directory "$TMPDIR" and the
;; login name "$USER".  Writing stops at `emagent-acp-traffic-max-bytes'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emagent-acp-json)

(defcustom emagent-acp-traffic-max-bytes (* 10 1024 1024)
  "Bytes after which a traffic log stops writing."
  :type 'integer
  :group 'emagent-acp)

(defcustom emagent-acp-traffic-flush-delay 0.5
  "Seconds between the arrival of traffic and its write to the log."
  :type 'number
  :group 'emagent-acp)

(defconst emagent-acp-traffic-redacted "<redacted>"
  "The text that replaces a redacted value.")

(defcustom emagent-acp-traffic-secret-keys
  '(:email :apiKey :api_key :token :accessToken :access_token :refreshToken
    :refresh_token :idToken :password :secret :authorization :cookie
    :organization :plan)
  "JSON keys whose values a traffic log replaces, at any depth.
Agents may send account data in notifications that are not part of
ACP; the log keeps the shape of such data but not these values."
  :type '(repeat symbol)
  :group 'emagent-acp)

(defcustom emagent-acp-traffic-private-keys
  '(:account :accounts :authStatus :tier)
  "JSON keys whose whole value a traffic log replaces, at any depth.
They hold account data that agents send outside ACP; no ACP type
uses them."
  :type '(repeat symbol)
  :group 'emagent-acp)

(cl-defstruct (emagent-acp-traffic
               (:constructor emagent-acp-traffic--make)
               (:copier nil))
  "One traffic recorder."
  (file nil) (start 0.0)
  (file-id nil :documentation "Identity of the file created for an exclusive capture.")
  (pending nil :documentation "Queued (DIRECTION TIME TEXT), newest first.")
  (partial "" :documentation "Incoming text after the last newline.")
  (written 0 :documentation "Bytes written so far.")
  (full nil :documentation "Non-nil when the size limit was reached.")
  (error nil :documentation "File error that stopped the recorder, or nil.")
  (timer nil))

(defun emagent-acp-traffic-open (file &optional exclusive)
  "Return a recorder that writes to FILE.
With EXCLUSIVE, create FILE privately and signal if it already exists.
Otherwise empty an existing FILE."
  (let ((file (expand-file-name file)))
    (make-directory (file-name-directory file) t)
    (if exclusive
        (with-file-modes #o600
          (write-region "" nil file nil 'silent nil 'excl))
      (write-region "" nil file nil 'silent))
    (emagent-acp-traffic--make :file file :start (float-time)
                              :file-id (and exclusive (emagent-acp-traffic--file-id file)))))

(defun emagent-acp-traffic-function (recorder)
  "Return the `:log-function' for `emagent-acp-connect' that feeds RECORDER."
  (lambda (_rpc direction text)
    (when (and (memq direction '(in out))
               (not (emagent-acp-traffic-full recorder))
               (not (emagent-acp-traffic-error recorder)))
      (push (list direction (float-time) text) (emagent-acp-traffic-pending recorder))
      (unless (emagent-acp-traffic-timer recorder)
        (setf (emagent-acp-traffic-timer recorder)
              (run-at-time emagent-acp-traffic-flush-delay nil
                           #'emagent-acp-traffic--flush-on-timer recorder))))))

;;;; Redaction

(defvar emagent-acp-traffic--paths nil
  "The (DIRECTORY . NAME) pairs to replace in strings, bound during a flush.")

(defun emagent-acp-traffic--local-paths ()
  "Return the per-user directories to replace in a log, longest first.
They are the home directory and the temporary directory, each also
by its true name, and the login name."
  (let ((pairs nil))
    (dolist (pair (list (cons temporary-file-directory "$TMPDIR")
                        (cons "~" "~")))
      (let ((dir (directory-file-name (expand-file-name (car pair)))))
        (dolist (name (list dir (directory-file-name (file-truename dir))))
          (unless (or (member name '("" "/")) (assoc name pairs))
            (push (cons name (cdr pair)) pairs)))))
    (when (> (length (user-login-name)) 2)
      (push (cons (user-login-name) "$USER") pairs))
    (sort pairs (lambda (a b) (> (length (car a)) (length (car b)))))))

(defun emagent-acp-traffic--redact-pairs (items)
  "Return the vector ITEMS of name/value plists with each value redacted."
  (vconcat (mapcar (lambda (item)
                     (if (and (consp item) (plist-member item :value))
                         (plist-put (copy-sequence item) :value emagent-acp-traffic-redacted)
                       item))
                   items)))

(defun emagent-acp-traffic--redact-map (object)
  "Return the JSON object plist OBJECT with every value redacted."
  (cl-loop for (key _value) on object by #'cddr
           append (list key emagent-acp-traffic-redacted)))

(defun emagent-acp-traffic--redact-auth-methods (methods)
  "Return the vector METHODS of auth methods with only id, name and type kept.
Anything that is not a vector is redacted whole."
  (if (not (vectorp methods))
      emagent-acp-traffic-redacted
    (vconcat (mapcar (lambda (method)
                       (if (consp method)
                           (cl-loop for k in '(:id :name :type)
                                    when (plist-member method k)
                                    append (list k (plist-get method k)))
                         method))
                     methods))))

(defun emagent-acp-traffic--redact-value (key item)
  "Return ITEM, the value of KEY in a JSON object, redacted for the log."
  (cond
   ((eq key :authMethods) (emagent-acp-traffic--redact-auth-methods item))
   ((memq key emagent-acp-traffic-private-keys) emagent-acp-traffic-redacted)
   ((memq key emagent-acp-traffic-secret-keys)
    (if (or (stringp item) (numberp item))
        emagent-acp-traffic-redacted
      (emagent-acp-traffic-redact item)))
   ((not (memq key '(:env :headers))) (emagent-acp-traffic-redact item))
   ((vectorp item) (emagent-acp-traffic--redact-pairs item))
   ((consp item) (emagent-acp-traffic--redact-map item))
   (t item)))

(defun emagent-acp-traffic--redact-paths (text)
  "Return TEXT with the paths of `emagent-acp-traffic--paths' replaced."
  (dolist (pair emagent-acp-traffic--paths text)
    (when (string-search (car pair) text)
      (setq text (string-replace (car pair) (cdr pair) text)))))

(defun emagent-acp-traffic-redact (value)
  "Return a copy of the parsed JSON VALUE that is safe to log."
  (cond
   ((stringp value) (emagent-acp-traffic--redact-paths value))
   ((vectorp value) (vconcat (mapcar #'emagent-acp-traffic-redact value)))
   ((and (consp value) (keywordp (car value)))
    (cl-loop for (key item) on value by #'cddr
             append (list key (emagent-acp-traffic--redact-value key item))))
   (t value)))

;;;; Writing

(defun emagent-acp-traffic--envelope (recorder direction time line)
  "Return the log line of LINE with DIRECTION and TIME for RECORDER."
  (let ((message (condition-case nil
                     (emagent-acp-traffic-redact (emagent-acp-json-parse line))
                   ((json-parse-error json-end-of-file)
                    (list :unparsed (length line))))))
    (concat (emagent-acp-json-serialize
             (list :t (/ (round (* 1000 (- time (emagent-acp-traffic-start recorder)))) 1000.0)
                   :dir (symbol-name direction)
                   :msg message))
            "\n")))

(defun emagent-acp-traffic--lines (recorder)
  "Return the queued traffic of RECORDER as (DIRECTION TIME LINE), oldest first."
  (let ((lines nil))
    (dolist (entry (nreverse (emagent-acp-traffic-pending recorder)))
      (pcase-let ((`(,direction ,time ,text) entry))
        (if (eq direction 'out)
            (push (list 'out time text) lines)
          (let* ((data (concat (emagent-acp-traffic-partial recorder) text))
                 (parts (split-string data "\n")))
            (setf (emagent-acp-traffic-partial recorder) (car (last parts)))
            (dolist (line (butlast parts))
              (unless (string-empty-p line)
                (push (list 'in time line) lines)))))))
    (setf (emagent-acp-traffic-pending recorder) nil)
    (nreverse lines)))

(defun emagent-acp-traffic--file-id (file)
  "Return the identity of regular FILE, or nil if unavailable."
  (when-let* ((attributes (file-attributes file))
              ((null (file-attribute-type attributes))))
    (file-attribute-file-identifier attributes)))

(defun emagent-acp-traffic--flush-on-timer (recorder)
  "Flush RECORDER, leaving any file error on it for the caller to inspect."
  (ignore-error file-error (emagent-acp-traffic-flush recorder)))

(defun emagent-acp-traffic-flush (recorder)
  "Write the queued traffic of RECORDER to its file.
Signal a file error if writing has failed."
  (when-let* ((err (emagent-acp-traffic-error recorder)))
    (signal (car err) (cdr err)))
  (when-let* ((timer (emagent-acp-traffic-timer recorder)))
    (cancel-timer timer)
    (setf (emagent-acp-traffic-timer recorder) nil))
  (condition-case err
      (let ((file (emagent-acp-traffic-file recorder))
            (file-id (emagent-acp-traffic-file-id recorder)))
        (when (and file-id (not (equal file-id (emagent-acp-traffic--file-id file))))
          (signal 'file-error (list "ACP capture file was removed or replaced" file)))
        (emagent-acp-traffic--write-pending recorder))
    (file-error
     (setf (emagent-acp-traffic-error recorder) err
           (emagent-acp-traffic-pending recorder) nil
           (emagent-acp-traffic-partial recorder) "")
     (signal (car err) (cdr err)))))

(defun emagent-acp-traffic--write-pending (recorder)
  "Redact the queued traffic of RECORDER and append it within the size cap."
  (let ((lines (emagent-acp-traffic--lines recorder)))
    (when (and lines (not (emagent-acp-traffic-full recorder)))
      (let ((emagent-acp-traffic--paths (emagent-acp-traffic--local-paths))
            (text nil) full (bytes (emagent-acp-traffic-written recorder)))
        (catch 'full
          (dolist (line lines)
            (let ((out (apply #'emagent-acp-traffic--envelope recorder line)))
              (when (> (+ bytes (string-bytes out)) emagent-acp-traffic-max-bytes)
                (setq full t)
                (push (concat (emagent-acp-json-serialize '(:truncated t)) "\n") text)
                (throw 'full nil))
              (setq bytes (+ bytes (string-bytes out)))
              (push out text))))
        (let ((coding-system-for-write 'utf-8-unix))
          (with-file-modes (if (emagent-acp-traffic-file-id recorder) #o600 (default-file-modes))
            (write-region (apply #'concat (nreverse text)) nil
                          (emagent-acp-traffic-file recorder) t 'silent)))
        (setf (emagent-acp-traffic-written recorder) bytes
              (emagent-acp-traffic-full recorder) full)))))

(defun emagent-acp-traffic-close (recorder)
  "Write the rest of RECORDER, including an incomplete last line."
  (emagent-acp-traffic-flush recorder)
  (let ((partial (emagent-acp-traffic-partial recorder)))
    (unless (string-empty-p partial)
      (setf (emagent-acp-traffic-partial recorder) "")
      (push (list 'in (float-time) (concat partial "\n")) (emagent-acp-traffic-pending recorder))
      (emagent-acp-traffic-flush recorder))))

;;;; Reading

(defun emagent-acp-traffic-redact-file (file)
  "Redact the traffic log FILE again, in place, with the current rules.
Use it when the rules gain a key after a log was recorded.  A line
that is a raw message, without the log envelope, is redacted whole."
  (let ((emagent-acp-traffic--paths (emagent-acp-traffic--local-paths))
        (lines nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (while (not (eobp))
        (let* ((line (buffer-substring-no-properties (point) (line-end-position)))
               (object (ignore-error (json-parse-error json-end-of-file)
                         (emagent-acp-json-parse line))))
          (push (cond ((not (consp object)) line)
                      ((plist-member object :msg)
                       (emagent-acp-json-serialize
                        (plist-put (copy-sequence object) :msg
                                   (emagent-acp-traffic-redact (plist-get object :msg)))))
                      (t (emagent-acp-json-serialize (emagent-acp-traffic-redact object))))
                lines))
        (forward-line 1)))
    (let ((coding-system-for-write 'utf-8-unix))
      (write-region (mapconcat (lambda (l) (concat l "\n")) (nreverse lines) "")
                    nil file nil 'silent))))

(defun emagent-acp-traffic-read (file &optional envelopes)
  "Return the messages of the JSONL FILE as (DIRECTION . MESSAGE), in order.
FILE is a traffic log or a raw probe of messages.  DIRECTION is `in',
`out', or nil when the file does not say.  Lines that are not JSON
objects are skipped.  With ENVELOPES non-nil, return the JSON objects
as written, including timestamps and any truncation marker."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let ((messages nil))
      (while (not (eobp))
        (let* ((line (buffer-substring-no-properties (point) (line-end-position)))
               (object (ignore-error (json-parse-error json-end-of-file)
                         (emagent-acp-json-parse line))))
          (when (consp object)
            (cond
             (envelopes (push object messages))
             ((plist-member object :dir)
              (when (consp (plist-get object :msg))
                (push (cons (intern (plist-get object :dir)) (plist-get object :msg)) messages)))
             (t (push (cons nil object) messages)))))
        (forward-line 1))
      (nreverse messages))))

(provide 'emagent-acp-traffic)

;;; emagent-acp-traffic.el ends here
