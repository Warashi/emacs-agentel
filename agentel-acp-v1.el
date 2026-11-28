;;; agentel-acp-v1.el --- ACP version 1 for agentel  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Shinnosuke Sawada-Dazai
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The features of agentel speak ACP version 2.  This file translates
;; between them and an agent of version 1, as the translator of
;; `agentel-connection-translators'; nothing else knows version 1.
;;
;; What agentel sends is turned into version 1: initialize names its
;; info and capabilities `clientInfo' and `clientCapabilities',
;; `session/resume' becomes `session/load', which always replays the
;; history, and the value of a config option goes without its type.
;;
;; What comes from the agent is turned into version 2: config options
;; are named by `configId', a tool call starts with `tool_call_update'
;; and tells a file change as a patch, made by `diff-command' from the
;; old and the new text, a plan is the one plan of `plan_update', and a
;; permission request
;; names its tool call as its subject.  The answer to a prompt ends its
;; turn, which is told as the `state_update' of version 2 that makes the
;; session idle.

;;; Code:

(require 'map)
(require 'agentel-connection)
(require 'agentel-diff)
;; Features of version 1 alone, which go with it.  Copilot CLI speaks
;; version 1 only.
(require 'agentel-unprompted)
(require 'agentel-async-task)
(require 'agentel-copilot-subagent)

(defun agentel-acp-v1--request (_connection method params)
  "Return (METHOD . PARAMS) of version 2 as version 1 sends them."
  (pcase method
    ("initialize"
     (cons method (mapcar (lambda (entry)
                            (pcase (car entry)
                              ('info (cons 'clientInfo (cdr entry)))
                              ('capabilities (cons 'clientCapabilities (cdr entry)))
                              (_ entry)))
                          params)))
    ("session/resume" (cons "session/load" (map-delete (copy-alist params) 'replayFrom)))
    ("session/set_config_option" (cons method (map-delete (copy-alist params) 'type)))
    (_ (cons method params))))

(defun agentel-acp-v1--config-options (options)
  "Return the config OPTIONS of version 1 with the ids of version 2."
  (vconcat (mapcar (lambda (option)
                     (cons (cons 'configId (alist-get 'id option))
                           (map-delete (copy-alist option) 'id)))
                   options)))

(defun agentel-acp-v1--result (connection method params result)
  "Return RESULT of the request METHOD with PARAMS as version 2 gives it.
The answer to a prompt ends the turn, which CONNECTION then tells as
version 2 does, by the session becoming idle."
  (when (equal method "session/prompt")
    (agentel-connection-deliver
     connection
     `((sessionId . ,(alist-get 'sessionId params))
       ;; An idle state without a stop reason would not end the turn,
       ;; which the answer does.
       (update . ((sessionUpdate . "state_update") (state . "idle")
                  (stopReason . ,(or (alist-get 'stopReason result) "end_turn")))))))
  (if-let* ((options (and (listp result) (alist-get 'configOptions result))))
      (cons (cons 'configOptions (agentel-acp-v1--config-options options))
            (map-delete (copy-alist result) 'configOptions))
    result))

(defun agentel-acp-v1--content-item (item)
  "Return the tool call content ITEM of version 1 as version 2 has it.
A file change of the old and the new text is a patch."
  (if (and (equal (alist-get 'type item) "diff") (assq 'newText item))
      (let-alist item
        `((type . "diff") (path . ,.path)
          ,@(when-let* ((diff (agentel-diff-unified .path .oldText .newText)))
              `((patch . ((text . ,diff)))))))
    item))

(defun agentel-acp-v1--tool-call (tool)
  "Return the fields of the tool call TOOL of version 1 as version 2 has them."
  (if-let* ((content (alist-get 'content tool)))
      (cons (cons 'content (vconcat (mapcar #'agentel-acp-v1--content-item content)))
            (map-delete (copy-alist tool) 'content))
    tool))

(defun agentel-acp-v1--session-update (update)
  "Return the `session/update' UPDATE of version 1 as version 2 tells it."
  (pcase (alist-get 'sessionUpdate update)
    ;; Version 2 starts a tool call with its first update.
    ((or "tool_call" "tool_call_update")
     (cons '(sessionUpdate . "tool_call_update")
           (agentel-acp-v1--tool-call (map-delete (copy-alist update) 'sessionUpdate))))
    ;; A plan replaces the previous one, as one plan of version 2 does.
    ("plan" `((sessionUpdate . "plan_update")
              (plan . ((planId . "plan") (type . "items")
                       (entries . ,(alist-get 'entries update))))))
    ("config_option_update"
     `((sessionUpdate . "config_option_update")
       (configOptions . ,(agentel-acp-v1--config-options
                          (alist-get 'configOptions update)))))
    (_ update)))

(defun agentel-acp-v1--update (_connection params)
  "Return the list of `session/update' PARAMS of version 2 for PARAMS."
  (let ((update (alist-get 'update params)))
    ;; The turns are told by the answers to the prompts, so a state the
    ;; agent told as well would end a turn twice.
    (unless (equal (alist-get 'sessionUpdate update) "state_update")
      (list (cons (cons 'update (agentel-acp-v1--session-update update))
                  (map-delete (copy-alist params) 'update))))))

(defun agentel-acp-v1--agent-request (_connection method params)
  "Return the PARAMS of the request METHOD of the agent as version 2 has them."
  (if-let* (((equal method "session/request_permission"))
            (tool (alist-get 'toolCall params)))
      (cons `(subject . ((type . "tool_call")
                         (toolCall . ,(agentel-acp-v1--tool-call tool))))
            (map-delete (copy-alist params) 'toolCall))
    params))

(setf (alist-get 1 agentel-connection-translators)
      (list :request #'agentel-acp-v1--request
            :result #'agentel-acp-v1--result
            :update #'agentel-acp-v1--update
            :agent-request #'agentel-acp-v1--agent-request))

(provide 'agentel-acp-v1)
;;; agentel-acp-v1.el ends here
