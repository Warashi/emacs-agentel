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

;;; Code:

(require 'agentel-session)
(require 'agentel-subagent)

(defun agentel-copilot-subagent--agent-id (update)
  "Return the Copilot subagent that sent UPDATE, or nil."
  (alist-get 'agentId (alist-get 'github.com/copilot (alist-get '_meta update))))

(defun agentel-copilot-subagent--withhold-p (session update)
  "Hand UPDATE of SESSION to its Copilot subagent, if it comes from one.
Return non-nil when it did, so the parent leaves UPDATE out.  The
updates handed to a child carry the agentId too, so a child keeps them."
  (when-let* (((not (agentel-session-parent session)))
              (id (agentel-copilot-subagent--agent-id update))
              (connection (agentel-session-connection session)))
    (unless (agentel-session-get id connection)
      (run-hook-with-args 'agentel-session-update-functions session
                          `((sessionUpdate . "subagent_update") (sessionId . ,id))))
    (agentel-session-dispatch `((sessionId . ,id) (update . ,update)) connection)
    t))

(add-hook 'agentel-session-withhold-functions #'agentel-copilot-subagent--withhold-p)

(provide 'agentel-copilot-subagent)
;;; agentel-copilot-subagent.el ends here
