;;; agentel-copilot-subagent-test.el --- Tests for agentel-copilot-subagent  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Shinnosuke Sawada-Dazai
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'agentel-copilot-subagent)
(require 'agentel-test-helper)

(defmacro agentel-copilot-subagent-test-with-copilot (var &rest body)
  "Start a session on the mock of Copilot, bind it to VAR, run BODY."
  (declare (indent 1))
  `(let ((agentel-agents (list (cons 'copilot (agentel-test-mock-command 'copilot)))))
     (agentel-test-with-started ,var '(:agent copilot) ,@body)))

(defun agentel-copilot-subagent-test-run (session prompt)
  "Send PROMPT and return the transcript of SESSION after the turn."
  (agentel-test-send prompt)
  (agentel-test-wait-until (lambda () (eq (agentel-session-state session) 'idle)))
  (buffer-substring-no-properties (point-min) (point-max)))

(defun agentel-copilot-subagent-test-tool-calls (session)
  "Return the number of tool calls in the conversation of SESSION."
  (cl-count 'tool (agentel-conversation-items session) :key #'agentel-store-model-type))

(ert-deftest agentel-copilot-subagent-tool-calls-stay-out-of-the-parent ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-run session "subagent please")
    (should (= (agentel-copilot-subagent-test-tool-calls session) 1))))

(ert-deftest agentel-copilot-subagent-background-tool-calls-stay-out-of-the-parent ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-run session "background subagent please")
    ;; The task and the read_agent that tells its subagent is idle.
    (should (= (agentel-copilot-subagent-test-tool-calls session) 2))))

(ert-deftest agentel-copilot-subagent-background-reply-and-thoughts-stay-out-of-the-parent ()
  (agentel-copilot-subagent-test-with-copilot session
    (let ((text (agentel-copilot-subagent-test-run
                 session "background subagent please")))
      (should (string-match-p "The subagent reported a README\\." text))
      (should-not (string-match-p "The repository has a README\\." text))
      (should-not (string-match-p "Summarizing the files" text)))))

(defun agentel-copilot-subagent-test-child-text (session)
  "Return the transcript of the only subagent of SESSION."
  (let ((children (agentel-session-children session)))
    (should (= (length children) 1))
    (with-current-buffer (agentel-session-buffer (car children))
      (buffer-substring-no-properties (point-min) (point-max)))))

(ert-deftest agentel-copilot-subagent-shows-in-a-buffer-of-its-own ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-run session "subagent please")
    (let ((text (agentel-copilot-subagent-test-child-text session)))
      (should (string-match-p "Viewing /tmp/README\\.org" text))
      (should (string-match-p "Summarizing the files" text))
      (should (string-match-p "The repository has a README\\." text)))))

(ert-deftest agentel-copilot-subagent-in-the-background-shows-in-a-buffer-of-its-own ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-run session "background subagent please")
    (let ((text (agentel-copilot-subagent-test-child-text session)))
      (should (string-match-p "Viewing /tmp/README\\.org" text))
      (should (string-match-p "Summarizing the files" text))
      (should (string-match-p "The repository has a README\\." text)))))

(ert-deftest agentel-copilot-subagent-reply-stays-out-of-the-parent ()
  (agentel-copilot-subagent-test-with-copilot session
    (let ((text (agentel-copilot-subagent-test-run session "subagent please")))
      (should (string-match-p "Delegating to a subagent\\." text))
      (should (string-match-p "The subagent reported a README\\." text))
      (should-not (string-match-p "The repository has a README\\." text)))))

(ert-deftest agentel-copilot-subagent-thoughts-stay-out-of-the-parent ()
  (agentel-copilot-subagent-test-with-copilot session
    (let ((text (agentel-copilot-subagent-test-run session "subagent please")))
      (should (string-match-p "Thinking about it\\." text))
      (should-not (string-match-p "Summarizing the files" text)))))

(ert-deftest agentel-copilot-subagent-reply-is-in-the-task-tool-call ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-run session "subagent please")
    (goto-char (point-min))
    (search-forward "Explore the repository")
    (goto-char (match-beginning 0))
    (agentel-chat-toggle)
    (agentel-test-wait-for-text "The repository has a README\\.")))

(ert-deftest agentel-copilot-subagent-parent-speaks-while-a-background-task-runs ()
  (agentel-copilot-subagent-test-with-copilot session
    (let ((text (agentel-copilot-subagent-test-run
                 session "background subagent please")))
      (should (string-match-p "Waiting for it\\." text)))))

(defun agentel-copilot-subagent-test-dispatch (session &rest updates)
  "Deliver UPDATES to SESSION as Copilot CLI sends them."
  (dolist (update updates)
    (agentel-session-dispatch `((sessionId . ,(agentel-session-id session))
                                (update . ,update))
                              (agentel-session-connection session))))

(defun agentel-copilot-subagent-test-said (id &optional text)
  "Return an update of the reply of the subagent ID, TEXT or \"Working.\"."
  `((sessionUpdate . "agent_message_chunk")
    (content . ((type . "text") (text . ,(or text "Working."))))
    (_meta . ((github.com/copilot . ((agentId . ,id)))))))

(defun agentel-copilot-subagent-test-call (id title input)
  "Return the update that starts the tool call ID with TITLE and INPUT."
  `((sessionUpdate . "tool_call_update") (toolCallId . ,id)
    (title . ,title) (status . "pending") (rawInput . ,input)))

(defun agentel-copilot-subagent-test-done (id &optional text)
  "Return the update that completes the tool call ID with TEXT."
  `((sessionUpdate . "tool_call_update") (toolCallId . ,id) (status . "completed")
    ,@(when text
        `((content . [((type . "content")
                       (content . ((type . "text") (text . ,text))))])))))

(defun agentel-copilot-subagent-test-state (session id)
  "Return the state of the subagent ID of SESSION."
  (agentel-session-state
   (agentel-session-get id (agentel-session-connection session))))

(defconst agentel-copilot-subagent-test-idle
  "Agent is idle (waiting for messages). agent_id: agent-9, agent_type: explore, status: idle, description: Explore, elapsed: 2s, total_turns: 1\n\n[Turn 0]\nDone."
  "What read_agent tells of the subagent agent-9 once it is idle.")

(ert-deftest agentel-copilot-subagent-runs-once-it-sends-an-update ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-dispatch
     session (agentel-copilot-subagent-test-said "agent-9"))
    (should (eq (agentel-copilot-subagent-test-state session "agent-9") 'running))))

(ert-deftest agentel-copilot-subagent-in-the-foreground-is-idle-once-its-task-completes ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-dispatch
     session
     (agentel-copilot-subagent-test-call
      "task-1" "Explore" '((agent_type . "explore") (description . "Explore")))
     (agentel-copilot-subagent-test-said "agent-9")
     (agentel-copilot-subagent-test-done "task-1" "Done."))
    (should (eq (agentel-copilot-subagent-test-state session "agent-9") 'idle))))

(ert-deftest agentel-copilot-subagent-in-the-background-runs-after-its-task-completes ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-dispatch
     session
     (agentel-copilot-subagent-test-call
      "task-1" "Explore" '((agent_type . "explore") (mode . "background")))
     (agentel-copilot-subagent-test-done "task-1" "Agent started in background with agent_id: agent-9.")
     (agentel-copilot-subagent-test-said "agent-9"))
    (should (eq (agentel-copilot-subagent-test-state session "agent-9") 'running))))

(defun agentel-copilot-subagent-test-name (session id)
  "Return the name of the subagent ID of SESSION."
  (agentel-session-name
   (agentel-session-get id (agentel-session-connection session))))

(ert-deftest agentel-copilot-subagent-in-the-background-is-named-after-its-task ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-dispatch
     session
     (agentel-copilot-subagent-test-call
      "task-1" "Explore" '((agent_type . "explore") (mode . "background")
                           (description . "Explore the parser")))
     (agentel-copilot-subagent-test-done "task-1" "Agent started in background with agent_id: agent-9. You'll be notified when it completes.")
     (agentel-copilot-subagent-test-said "agent-9"))
    (should (equal (agentel-copilot-subagent-test-name session "agent-9")
                   "Explore the parser"))))

(ert-deftest agentel-copilot-subagent-in-the-foreground-is-named-after-its-task ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-dispatch
     session
     (agentel-copilot-subagent-test-call
      "task-1" "Explore the parser"
      '((agent_type . "explore") (mode . "sync") (description . "Explore the parser")))
     (agentel-copilot-subagent-test-said "agent-9" "The parser is small.")
     (agentel-copilot-subagent-test-done "task-1" "The parser is small."))
    (should (equal (agentel-copilot-subagent-test-name session "agent-9")
                   "Explore the parser"))))

(ert-deftest agentel-copilot-subagent-in-the-foreground-is-named-in-the-turn ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-run session "subagent please")
    (should (equal (agentel-copilot-subagent-test-name session "agent-1")
                   "Explore the repository"))))

(ert-deftest agentel-copilot-subagent-runs-while-a-parallel-foreground-task-completes ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-dispatch
     session
     (agentel-copilot-subagent-test-call
      "task-1" "Slow" '((agent_type . "explore") (description . "Slow")))
     (agentel-copilot-subagent-test-call
      "task-2" "Quick" '((agent_type . "explore") (description . "Quick")))
     (agentel-copilot-subagent-test-said "agent-8" "Quick done.")
     (agentel-copilot-subagent-test-said "agent-9" "Still slow.")
     (agentel-copilot-subagent-test-done "task-2" "Quick done."))
    (should (eq (agentel-copilot-subagent-test-state session "agent-9") 'running))
    (should (eq (agentel-copilot-subagent-test-state session "agent-8") 'idle))
    (should (equal (agentel-copilot-subagent-test-name session "agent-8") "Quick"))))

(ert-deftest agentel-copilot-subagent-in-the-foreground-is-matched-by-its-last-message ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-dispatch
     session
     (agentel-copilot-subagent-test-call
      "task-1" "Count" '((agent_type . "explore") (description . "Count")))
     (agentel-copilot-subagent-test-said "agent-9" "Counting first.")
     `((sessionUpdate . "tool_call_update") (toolCallId . "call-1")
       (title . "wc -l a.txt") (status . "pending")
       (_meta . ((github.com/copilot . ((agentId . "agent-9"))))))
     (agentel-copilot-subagent-test-said "agent-8" "Unrelated.")
     (agentel-copilot-subagent-test-said "agent-9" "It has 3 lines.")
     (agentel-copilot-subagent-test-done "task-1" "It has 3 lines."))
    (should (equal (agentel-copilot-subagent-test-name session "agent-9") "Count"))
    (should (eq (agentel-copilot-subagent-test-state session "agent-9") 'idle))
    (should (eq (agentel-copilot-subagent-test-state session "agent-8") 'running))))

(ert-deftest agentel-copilot-subagent-in-the-background-is-named-in-the-turn ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-run session "background subagent please")
    (should (equal (agentel-copilot-subagent-test-name session "agent-1")
                   "Explore the repository"))))

(ert-deftest agentel-copilot-subagent-runs-while-another-background-task-completes ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-dispatch
     session
     (agentel-copilot-subagent-test-said "agent-9")
     (agentel-copilot-subagent-test-call
      "task-2" "Review" '((agent_type . "explore") (mode . "background")))
     (agentel-copilot-subagent-test-done "task-2" "Agent started in background with agent_id: agent-8."))
    (should (eq (agentel-copilot-subagent-test-state session "agent-9") 'running))))

(ert-deftest agentel-copilot-subagent-in-the-foreground-is-idle-once-its-task-fails ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-dispatch
     session
     (agentel-copilot-subagent-test-call
      "task-1" "Explore" '((agent_type . "explore") (description . "Explore")))
     (agentel-copilot-subagent-test-said "agent-9")
     '((sessionUpdate . "tool_call_update") (toolCallId . "task-1") (status . "failed")))
    (should (eq (agentel-copilot-subagent-test-state session "agent-9") 'idle))))

(ert-deftest agentel-copilot-subagent-is-idle-once-read-agent-tells-so ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-dispatch
     session
     (agentel-copilot-subagent-test-said "agent-9")
     (agentel-copilot-subagent-test-call
      "read-1" "read_agent" '((agent_id . "agent-9") (since_turn . 0)))
     (agentel-copilot-subagent-test-done "read-1" agentel-copilot-subagent-test-idle))
    (should (eq (agentel-copilot-subagent-test-state session "agent-9") 'idle))))

(ert-deftest agentel-copilot-subagent-runs-while-read-agent-tells-it-runs ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-dispatch
     session
     (agentel-copilot-subagent-test-said "agent-9")
     (agentel-copilot-subagent-test-call
      "read-1" "read_agent" '((agent_id . "agent-9") (since_turn . 0)))
     (agentel-copilot-subagent-test-done
      "read-1" "Agent is running. agent_id: agent-9, agent_type: explore, status: running"))
    (should (eq (agentel-copilot-subagent-test-state session "agent-9") 'running))))

(ert-deftest agentel-copilot-subagent-runs-again-when-an-idle-one-sends-an-update ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-dispatch
     session
     (agentel-copilot-subagent-test-said "agent-9")
     (agentel-copilot-subagent-test-call
      "read-1" "read_agent" '((agent_id . "agent-9") (since_turn . 0)))
     (agentel-copilot-subagent-test-done "read-1" agentel-copilot-subagent-test-idle)
     (agentel-copilot-subagent-test-said "agent-9"))
    (should (eq (agentel-copilot-subagent-test-state session "agent-9") 'running))))

(ert-deftest agentel-copilot-subagent-is-idle-once-the-turn-of-its-parent-ends ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-dispatch
     session
     (agentel-copilot-subagent-test-said "agent-9")
     '((sessionUpdate . "state_update") (state . "idle") (stopReason . "cancelled")))
    (should (eq (agentel-copilot-subagent-test-state session "agent-9") 'idle))))

(ert-deftest agentel-copilot-subagent-in-the-background-is-idle-after-the-turn ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-run session "background subagent please")
    (should (eq (agentel-copilot-subagent-test-state session "agent-1") 'idle))))

(ert-deftest agentel-copilot-subagent-in-the-foreground-is-idle-after-the-turn ()
  (agentel-copilot-subagent-test-with-copilot session
    (agentel-copilot-subagent-test-run session "subagent please")
    (should (eq (agentel-copilot-subagent-test-state session "agent-1") 'idle))))

(provide 'agentel-copilot-subagent-test)
;;; agentel-copilot-subagent-test.el ends here
