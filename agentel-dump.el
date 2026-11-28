;;; agentel-dump.el --- Dump the ACP traffic of agentel to files  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Shinnosuke Sawada-Dazai
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; With `agentel-dump-directory' set, every message between agentel and
;; an agent is appended to a file of that agent process in the
;; directory, one JSON object per line:
;;
;;   {"time": 1792226135.899, "direction": "client", "message": {...}}
;;
;; The direction is "client" for what agentel sent and "agent" for
;; what it received, and the message is the JSON as it went over the
;; pipe.  The files keep what the session buffer may no longer show,
;; for comparing the agent with the mock of the tests.

;;; Code:

(require 'acp)
(require 'map)

(defcustom agentel-dump-directory nil
  "Directory the ACP traffic of each agent is written to, or nil.
Each agent process gets a file of its own there, with one line per
message.  The messages are everything said, prompts and file contents
included, so the files may hold secrets."
  :type '(choice (const :tag "Do not dump" nil) directory)
  :group 'agentel)

(defvar agentel-dump--files (make-hash-table :test 'eq :weakness 'key)
  "File of each acp.el client whose traffic is dumped.")

(defun agentel-dump--file (client)
  "Return the file the traffic of CLIENT is written to."
  (or (gethash client agentel-dump--files)
      (puthash client
               (expand-file-name
                (format "%s-%s-%s.jsonl"
                        (format-time-string "%Y%m%dT%H%M%S")
                        (file-name-nondirectory (map-elt client :command))
                        (map-elt client :instance-count))
                agentel-dump-directory)
               agentel-dump--files)))

(defun agentel-dump--record (client direction _kind message)
  "Append MESSAGE of CLIENT that went in DIRECTION to its dump file."
  (when-let* ((agentel-dump-directory)
              (json (map-elt message :json)))
    (let ((line (concat (format "{\"time\": %s, \"direction\": \"%s\", \"message\": "
                                (float-time)
                                (if (eq direction 'outgoing) "client" "agent"))
                        (string-trim-right
                         ;; What acp.el serialized itself is unibyte UTF-8.
                         (if (multibyte-string-p json)
                             json
                           (decode-coding-string json 'utf-8)))
                        "}\n"))
          (coding-system-for-write 'utf-8-unix))
      (make-directory agentel-dump-directory t)
      (write-region line nil (agentel-dump--file client) t 'silent))))

;; acp.el passes every message through this function, also with
;; `acp-logging-enabled' off, and offers no hook with the JSON as it
;; went; its own traffic buffer is killed with the agent.
(advice-add 'acp--log-traffic :before #'agentel-dump--record)

(provide 'agentel-dump)
;;; agentel-dump.el ends here
