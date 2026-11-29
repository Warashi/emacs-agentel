;;; agentel-copilot-subagent.el --- Copilot subagents in their own buffers  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Shinnosuke Sawada-Dazai
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Copilot CLI runs a subagent as a task tool call of the session and
;; streams what the subagent does into the same session.  Its tool
;; calls, thoughts and reply carry `_meta."github.com/copilot".agentId',
;; which the updates of the session itself lack, in the foreground and
;; in the background alike.
;;
;; This file announces each agentId to the parent as a subagent of
;; `agentel-subagent' and hands the updates carrying it to that child,
;; so the subagent gets a buffer of its own and stays out of the parent.
;; The parent's task tool call still holds the reply of a subagent it
;; waited for.
;;
;; Nothing tells that a subagent ended, so a child runs from any update
;; it sends.  It is idle once the task tool call of the foreground
;; ends, or once a read_agent tool call of the session tells it is,
;; which Copilot CLI 1.0.117 was seen to make even when the model did
;; not, right after a background subagent ended.  The
;; foreground task does not name its agentId, so its end makes every
;; child idle; a background child at work runs again with its next
;; update.

;;; Code:

(require 'agentel-session)
(require 'agentel-subagent)

(defun agentel-copilot-subagent--agent-id (update)
  "Return the Copilot subagent that sent UPDATE, or nil."
  (alist-get 'agentId (alist-get 'github.com/copilot (alist-get '_meta update))))

(defun agentel-copilot-subagent--update-calls (message data)
  "Return the DATA of the tool calls that end subagents changed by MESSAGE.
DATA has the `calls' as (TOOL-CALL-ID . AGENT), where AGENT is the
agentId read_agent reads, or t for a task of the foreground.  MESSAGE
is (watch TOOL-CALL-ID AGENT) or (forget TOOL-CALL-ID)."
  (let ((calls (alist-get 'calls data)))
    `((calls
       . ,(pcase message
            (`(watch ,id ,agent) (cons (cons id agent) (assoc-delete-all id calls)))
            (`(forget ,id) (assoc-delete-all id calls))
            (_ (agentel-store-reject message)))))))

(agentel-store-define 'agentel-copilot-subagent-calls
  #'agentel-copilot-subagent--update-calls)

(defun agentel-copilot-subagent--tell (session id state)
  "Announce to SESSION that its subagent ID is in STATE, a string."
  (run-hook-with-args 'agentel-session-update-functions session
                      `((sessionUpdate . "subagent_update") (sessionId . ,id)
                        (state . ((state . ,state))))))

(defun agentel-copilot-subagent--text (update)
  "Return the text of the content of the tool call UPDATE."
  (mapconcat (lambda (item) (or (alist-get 'text (alist-get 'content item)) ""))
             (alist-get 'content update) "\n"))

(defun agentel-copilot-subagent--end (session update)
  "Make the subagents of SESSION idle whose end the tool call UPDATE tells."
  (let* ((store (agentel-session-store session))
         (id (alist-get 'toolCallId update))
         (input (alist-get 'rawInput update))
         (agent (cond ((alist-get 'agent_type input)
                       (not (equal (alist-get 'mode input) "background")))
                      ((equal (alist-get 'title update) "read_agent")
                       (alist-get 'agent_id input)))))
    (when agent
      (agentel-store-dispatch store 'copilot-subagent-calls
                              'agentel-copilot-subagent-calls `(watch ,id ,agent)))
    (when-let* (((member (alist-get 'status update) '("completed" "failed" "cancelled")))
                (model (agentel-store-find store 'copilot-subagent-calls))
                (watched (assoc id (agentel-store-get model 'calls))))
      (agentel-store-update store model `(forget ,id))
      (if (eq (cdr watched) t)
          (dolist (child (agentel-session-children session))
            (when (agentel-session-running-p child)
              (agentel-copilot-subagent--tell session (agentel-session-id child) "idle")))
        (when (and (equal (alist-get 'status update) "completed")
                   (string-match-p "\\bstatus: idle\\b"
                                   (agentel-copilot-subagent--text update))
                   (agentel-session-get (cdr watched) (agentel-session-connection session)))
          (agentel-copilot-subagent--tell session (cdr watched) "idle"))))))

(defun agentel-copilot-subagent--withhold-p (session update)
  "Hand UPDATE of SESSION to its Copilot subagent, if it comes from one.
Return non-nil when it did, so the parent leaves UPDATE out.  The
updates handed to a child carry the agentId too, so a child keeps them."
  (when-let* (((not (agentel-session-parent session)))
              (id (agentel-copilot-subagent--agent-id update))
              (connection (agentel-session-connection session)))
    (let ((child (agentel-session-get id connection)))
      (unless (and child (agentel-session-running-p child))
        (agentel-copilot-subagent--tell session id "running")))
    (agentel-session-dispatch `((sessionId . ,id) (update . ,update)) connection)
    t))

(defun agentel-copilot-subagent--on-update (session update)
  "Make the subagents of SESSION idle whose end UPDATE tells."
  (when (and (not (agentel-session-parent session))
             (equal (alist-get 'sessionUpdate update) "tool_call_update"))
    (agentel-copilot-subagent--end session update)))

(add-hook 'agentel-session-withhold-functions #'agentel-copilot-subagent--withhold-p)
(add-hook 'agentel-session-update-functions #'agentel-copilot-subagent--on-update)

(provide 'agentel-copilot-subagent)
;;; agentel-copilot-subagent.el ends here
