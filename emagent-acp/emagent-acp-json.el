;;; emagent-acp-json.el --- JSON helpers for emagent-acp -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; One place for the JSON representation used by the ACP client.
;;
;; Parsed messages are plists.  JSON false is `:false', JSON null is
;; `:null', arrays are vectors.  Objects keep the keys as keywords,
;; for example `:sessionId'.  Parsed objects are never converted again.
;;
;; To serialize, build the same representation.  The traps are:
;;
;;   - nil serializes as {}, so use `emagent-acp-json-empty-array'
;;     (an empty vector) for [] and `:false' for false;
;;   - lists are objects (plists), vectors are arrays.

;;; Code:

(defconst emagent-acp-json-empty-array []
  "The JSON empty array.")

(defsubst emagent-acp-json-parse (string)
  "Parse the JSON text STRING into the ACP plist representation.
Signal `json-parse-error' or `json-end-of-file' for bad input."
  (json-parse-string string
                     :object-type 'plist
                     :array-type 'array
                     :null-object :null
                     :false-object :false))

(defsubst emagent-acp-json-parse-buffer ()
  "Parse the JSON text at point in the current buffer as ACP plists.
Signal `json-parse-error' or `json-end-of-file' for bad input."
  (json-parse-buffer :object-type 'plist
                     :array-type 'array
                     :null-object :null
                     :false-object :false))

(defsubst emagent-acp-json-serialize (object)
  "Return OBJECT as one line of JSON text, without a newline.
OBJECT uses the ACP plist representation.  `json-serialize' never
writes a raw newline, because it escapes newlines in strings."
  (json-serialize object :null-object :null :false-object :false))

(defsubst emagent-acp-json-true-p (value)
  "Return non-nil when VALUE is JSON true.
JSON false is `:false' and a missing key is nil, so both are false."
  (eq value t))

(defsubst emagent-acp-json-value (value)
  "Return VALUE, or nil when VALUE is JSON null or absent."
  (if (eq value :null) nil value))

(defun emagent-acp-json-get (object &rest keys)
  "Follow KEYS through the nested plists that start at OBJECT.
Return nil when a key is absent or a value on the way is not an
object.  JSON null is returned as nil."
  (while (and keys (consp object))
    (setq object (plist-get object (pop keys))))
  (if (or keys (eq object :null)) nil object))

(provide 'emagent-acp-json)

;;; emagent-acp-json.el ends here
