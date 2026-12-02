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
;; not, right after a background subagent ended.
;;
;; A foreground task does not name its agentId, but ends with the last
;; message of its subagent, as 1.0.117 and 1.0.118 were seen to do even
;; with several tasks at once, which start their subagents in no fixed
;; order.  The child whose last message the task's reply is gets the
;; description of the task as its name and is idle.  When no single
;; child has it, as when the task fails, every child is idle; a child at
;; work runs again with its next update.
;;
;; The turn of the session lasts until its background subagents end,
;; even when the model does not wait for them, and cancelling it stops
;; them, as 1.0.118 was seen to do with one subagent, so every child is
;; idle once the turn ends.  Cancelling the agentId stops
;; nothing.
;;
;; A background task ends at once, its text naming the agentId of the
;; subagent it started, so the child gets the description of the task
;; as its name and runs from then.  The agentId shows nowhere else
;; before the subagent sends an update.

;;; Code:

(require 'agentel-session)
(require 'agentel-subagent)

(defun agentel-copilot-subagent--agent-id (update)
  "Return the Copilot subagent that sent UPDATE, or nil."
  (alist-get 'agentId (alist-get 'github.com/copilot (alist-get '_meta update))))

(defun agentel-copilot-subagent--update-calls (message data)
  "Return the DATA of the Copilot subagents of a session changed by MESSAGE.
DATA has the `calls' that end subagents as (TOOL-CALL-ID . AGENT), where
AGENT is the agentId read_agent reads, (wait DESCRIPTION) for a task of
the foreground, or (start DESCRIPTION) for a task that starts a
subagent in the background, and the `agents' announced.  MESSAGE is
\\=(watch TOOL-CALL-ID AGENT), (forget TOOL-CALL-ID) or (meet AGENT)."
  (let ((calls (alist-get 'calls data))
        (agents (alist-get 'agents data)))
    (pcase message
      (`(watch ,id ,agent)
       (setq calls (cons (cons id agent) (assoc-delete-all id calls))))
      (`(forget ,id) (setq calls (assoc-delete-all id calls)))
      (`(meet ,agent) (unless (member agent agents) (push agent agents)))
      (_ (agentel-store-reject message)))
    `((calls . ,calls) (agents . ,agents))))

(agentel-store-define 'agentel-copilot-subagent-calls
  #'agentel-copilot-subagent--update-calls)

(defun agentel-copilot-subagent--tell (session id state &optional description)
  "Announce to SESSION that its subagent ID is in STATE, a string.
DESCRIPTION, if any, names the subagent."
  (agentel-store-dispatch (agentel-session-store session) 'copilot-subagent-calls
                          'agentel-copilot-subagent-calls `(meet ,id))
  (run-hook-with-args 'agentel-session-update-functions session
                      `((sessionUpdate . "subagent_update") (sessionId . ,id)
                        ,@(when description `((description . ,description)))
                        (state . ((state . ,state))))))

(defun agentel-copilot-subagent--text (update)
  "Return the text of the content of the tool call UPDATE."
  (mapconcat (lambda (item) (or (alist-get 'text (alist-get 'content item)) ""))
             (alist-get 'content update) "\n"))

(defun agentel-copilot-subagent--idle-all (session)
  "Make every running Copilot subagent of SESSION idle."
  (when-let* ((model (agentel-store-find (agentel-session-store session)
                                         'copilot-subagent-calls)))
    (dolist (child (agentel-session-children session))
      (when (and (member (agentel-session-id child) (agentel-store-get model 'agents))
                 (agentel-session-running-p child))
        (agentel-copilot-subagent--tell session (agentel-session-id child) "idle")))))

(defun agentel-copilot-subagent--replied (session text)
  "Return the subagents of SESSION whose last message is TEXT.
A task of the foreground names no agentId, but ends with the last
message of its subagent."
  (let ((text (string-trim text)))
    (unless (string-empty-p text)
      (seq-filter
       (lambda (child)
         (when-let* ((item (seq-find
                            (lambda (item) (eq (agentel-store-model-type item) 'agent))
                            (reverse (agentel-conversation-items child)))))
           (equal (string-trim (or (agentel-store-get item 'text) "")) text)))
       (agentel-session-children session)))))

(defun agentel-copilot-subagent--end (session update)
  "Make the subagents of SESSION idle whose end the tool call UPDATE tells."
  (let* ((store (agentel-session-store session))
         (id (alist-get 'toolCallId update))
         (input (alist-get 'rawInput update))
         (agent (cond ((and (alist-get 'agent_type input)
                            (equal (alist-get 'mode input) "background"))
                       (when-let* ((description (alist-get 'description input)))
                         `(start ,description)))
                      ((alist-get 'agent_type input)
                       `(wait ,(alist-get 'description input)))
                      ((equal (alist-get 'title update) "read_agent")
                       (alist-get 'agent_id input)))))
    (when agent
      (agentel-store-dispatch store 'copilot-subagent-calls
                              'agentel-copilot-subagent-calls `(watch ,id ,agent)))
    (when-let* (((member (alist-get 'status update) '("completed" "failed" "cancelled")))
                (model (agentel-store-find store 'copilot-subagent-calls))
                (watched (assoc id (agentel-store-get model 'calls))))
      (agentel-store-update store model `(forget ,id))
      (pcase (cdr watched)
        (`(wait ,description)
         (let ((matched (and (equal (alist-get 'status update) "completed")
                             (agentel-copilot-subagent--replied
                              session (agentel-copilot-subagent--text update)))))
           (if (= (length matched) 1)
               (agentel-copilot-subagent--tell
                session (agentel-session-id (car matched)) "idle" description)
             (agentel-copilot-subagent--idle-all session))))
        (`(start ,description)
         (let ((text (agentel-copilot-subagent--text update)))
           (when (and (equal (alist-get 'status update) "completed")
                      (string-match
                       "\\`Agent started in background with agent_id: \\([^.[:space:]]+\\)"
                       text))
             (agentel-copilot-subagent--tell
              session (match-string 1 text) "running" description))))
        (agent
         (when (and (equal (alist-get 'status update) "completed")
                    (string-match-p "\\bstatus: idle\\b"
                                    (agentel-copilot-subagent--text update))
                    (agentel-session-get agent (agentel-session-connection session)))
           (agentel-copilot-subagent--tell session agent "idle")))))))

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
  (unless (agentel-session-parent session)
    (pcase (alist-get 'sessionUpdate update)
      ("tool_call_update" (agentel-copilot-subagent--end session update))
      ("state_update"
       (when (and (equal (alist-get 'state update) "idle")
                  (alist-get 'stopReason update))
         (agentel-copilot-subagent--idle-all session))))))

(add-hook 'agentel-session-withhold-functions #'agentel-copilot-subagent--withhold-p)
(add-hook 'agentel-session-update-functions #'agentel-copilot-subagent--on-update)

(provide 'agentel-copilot-subagent)
;;; agentel-copilot-subagent.el ends here
