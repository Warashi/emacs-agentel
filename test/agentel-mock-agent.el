;;; agentel-mock-agent.el --- A scripted stand-in for claude-agent-acp  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Shinnosuke Sawada-Dazai
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run with `emacs --batch -Q -l test/agentel-mock-agent.el'.  It speaks
;; ACP over stdio and mimics the message shapes of claude-agent-acp
;; 0.93.0.  What it does for a prompt depends on words in the prompt:
;;
;;   tool        a finished Read tool call
;;   permission  a Bash tool call that asks for permission first
;;   ask         an AskUserQuestion form elicitation
;;   subagent    a subagent that works in its own session when negotiated,
;;               otherwise its output stays in the parent
;;   resume subagent  send work to the last finished subagent
;;   background  a subagent that keeps working until the client cancels
;;   async       a background shell command, announced like the adapter
;;               only to a client with terminal_output capability, or
;;               in a terminal of its own with version 2; it completes
;;               when the next prompt arrives
;;   slow        waits until the client cancels the turn
;;   stream      with version 2, a foreground command whose output comes
;;               while it runs; it ends when the client cancels the turn
;;   fail        fails the prompt request
;;   markdown    answers with headings, emphasis, a list and code
;;   wakeup      after the prompt ends, starts a turn of its own that
;;               answers with markdown, as for a scheduled wakeup
;;   workflow    with version 2, a Workflow tool call that goes on in the
;;               background after the turn; it ends when the next prompt
;;               arrives
;;
;; It answers initialize with the version asked for, up to 2, in the
;; shape of claude-agent-acp 0.106.0 for 2, with the terminal output and
;; the prompt suggestions of 0.113.0; the copilot flavor answers 1 like
;; Copilot CLI 1.0.109.
;;
;; Anything else is echoed back.  The initialize response carries the
;; client capabilities it received under `_meta.receivedCapabilities'
;; so tests can inspect them.  A client that advertises
;; `session.promptSuggestions' gets "Run the tests" suggested after each
;; turn, withdrawn when the next prompt arrives.
;;
;; With `agentel-mock-flavor' set to copilot before loading, the session
;; config options take the shape of Copilot CLI 1.0.88 (`copilot --acp'),
;; and subagent runs a task tool call in the session like Copilot CLI
;; 1.0.117, in the background when the prompt also says background.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)

(defvar agentel-mock--next-id 1000)
(defvar agentel-mock--waiting (make-hash-table :test 'equal)
  "Callbacks for requests sent to the client, by request id.")
(defvar agentel-mock--sessions (make-hash-table :test 'equal)
  "Session state by session id.")
(defvar agentel-mock--prompt-id nil
  "Request id of the prompt that waits for a cancel.")
(defvar agentel-mock--background nil
  "Session id of the subagent that works until a cancel.")
(defvar agentel-mock--client-capabilities nil
  "Client capabilities of the initialize request.")
(defvar agentel-mock--version 1
  "ACP version agreed in initialize.")
(defvar agentel-mock--workflow nil
  "(SESSION-ID . TOOL-CALL-ID) of the workflow running in the background.")
(defvar agentel-mock--async nil
  "(SESSION-ID . TASK-ID) of the background command still running.")
(defvar agentel-mock--asking nil
  "Id of the request to the client that a cancel withdraws.")
(defvar agentel-mock--streaming nil
  "(SESSION-ID . TOOL-CALL-ID) of the foreground command whose output comes.")
(defvar agentel-mock--suggested nil
  "Non-nil when the client holds a suggestion of the next prompt.")
(defvar agentel-mock--counter 0)
(defconst agentel-mock--markdown
  "## Plan\n\nI will **change** `agentel-chat.el` and *then* test it:\n\n* write a test\n* run [make](https://www.gnu.org/software/make/)\n* ~~skip the docs~~ read https://www.gnu.org/software/emacs/manual/ first\n\n| File | Change |\n|---|---|\n| `agentel-chat.el` | greet |\n| `test/agentel-chat-test.el` | test the greeting |\n\n```emacs-lisp\n(defun agentel-hello ()\n  \"Say hello.\"\n  (message \"hello\"))\n```\n"
  "Reply to a prompt that asks for markdown.")
(defvar agentel-mock-flavor 'claude
  "Agent whose session config options the mock mimics, claude or copilot.")
(defconst agentel-mock--copilot-mode
  "https://agentclientprotocol.com/protocol/session-modes#"
  "Prefix of the mode values of Copilot CLI.")
(defvar agentel-mock--delay 0.02
  "Seconds between streamed chunks.")

(defun agentel-mock--send (object)
  "Write OBJECT as one JSON line."
  ;; `json-serialize' returns unibyte UTF-8, which `princ' would print
  ;; byte by byte as raw characters.
  (princ (concat (decode-coding-string (json-serialize object) 'utf-8) "\n")))

(defun agentel-mock--respond (id result)
  "Answer request ID with RESULT."
  (agentel-mock--send `((jsonrpc . "2.0") (id . ,id) (result . ,result))))

(defun agentel-mock--error (id code message)
  "Fail request ID with CODE and MESSAGE."
  (agentel-mock--send `((jsonrpc . "2.0") (id . ,id)
                        (error . ((code . ,code) (message . ,message))))))

(defun agentel-mock--update (session-id update)
  "Send UPDATE for SESSION-ID.
Version 2 has no `tool_call', whose first `tool_call_update' makes it."
  (sleep-for agentel-mock--delay)
  (when (and (= agentel-mock--version 2)
             (equal (alist-get 'sessionUpdate update) "tool_call"))
    (setq update (cons '(sessionUpdate . "tool_call_update")
                       (assq-delete-all 'sessionUpdate (copy-alist update)))))
  (agentel-mock--send `((jsonrpc . "2.0") (method . "session/update")
                        (params . ((sessionId . ,session-id)
                                   (update . ,update))))))

(defun agentel-mock--request (method params callback)
  "Send a request METHOD with PARAMS and call CALLBACK with its result."
  (let ((id (cl-incf agentel-mock--next-id)))
    (puthash id callback agentel-mock--waiting)
    (setq agentel-mock--asking id)
    (agentel-mock--send `((jsonrpc . "2.0") (id . ,id) (method . ,method)
                          (params . ,params)))))

(defun agentel-mock--say (session-id text &optional kind meta)
  "Stream TEXT to SESSION-ID in word sized chunks.
KIND is the session update name and defaults to an agent message.
META is the `_meta' of each chunk, if any."
  (dolist (chunk (split-string text "\\b" t))
    (agentel-mock--update
     session-id `((sessionUpdate . ,(or kind "agent_message_chunk"))
                  (content . ((type . "text") (text . ,chunk)))
                  ,@(when meta `((_meta . ,meta)))))))

(defun agentel-mock--claude-config-options (state)
  "Return the configOptions of session STATE as claude-agent-acp does."
  (let* ((model (alist-get 'model state))
         (options
         (list
          `((id . "mode") (name . "Mode") (category . "mode") (type . "select")
            (currentValue . ,(alist-get 'mode state))
            (options . [((value . "default") (name . "Manual"))
                        ((value . "acceptEdits") (name . "Accept edits"))
                        ((value . "plan") (name . "Plan"))
                        ((value . "auto") (name . "Auto"))]))
          `((id . "model") (name . "Model") (category . "model") (type . "select")
            (currentValue . ,model)
            (options . [((value . "default") (name . "Default (recommended)"))
                        ((value . "opus[1m]") (name . "Opus 5.5"))
                        ((value . "sonnet") (name . "Sonnet 5"))
                        ((value . "haiku") (name . "Haiku 4.5"))])))))
    ;; Like the real adapter, a model without effort levels drops the option.
    (unless (equal model "haiku")
      (setq options
            (append options
                    (list `((id . "effort") (name . "Effort")
                            (category . "thought_level") (type . "select")
                            (currentValue . ,(alist-get 'effort state))
                            (options . [((value . "low") (name . "Low"))
                                        ((value . "medium") (name . "Medium"))
                                        ((value . "high") (name . "High"))
                                        ((value . "max") (name . "Max"))]))))))
    (vconcat options)))

(defun agentel-mock--copilot-config-options (state)
  "Return the configOptions of session STATE as Copilot CLI does."
  (let* ((model (alist-get 'model state))
         (options
          (list
           `((id . "mode") (name . "Mode") (category . "mode") (type . "select")
             (currentValue . ,(alist-get 'mode state))
             (options . [((value . ,(concat agentel-mock--copilot-mode "agent"))
                          (name . "Agent"))
                         ((value . ,(concat agentel-mock--copilot-mode "plan"))
                          (name . "Plan"))
                         ((value . ,(concat agentel-mock--copilot-mode "autopilot"))
                          (name . "Autopilot"))]))
           `((id . "model") (name . "Model") (category . "model") (type . "select")
             (currentValue . ,model)
             (options . [((value . "claude-sonnet-5") (name . "Claude Sonnet 5"))
                         ((value . "gpt-5.5") (name . "GPT-5.5"))
                         ((value . "claude-haiku-4.5") (name . "Claude Haiku 4.5"))])))))
    (unless (equal model "claude-haiku-4.5")
      (setq options
            (append options
                    (list `((id . "reasoning_effort") (name . "Reasoning Effort")
                            (category . "thought_level") (type . "select")
                            (currentValue . ,(alist-get 'reasoning_effort state))
                            (options . [((value . "low") (name . "low"))
                                        ((value . "medium") (name . "medium"))
                                        ((value . "high") (name . "high"))]))))))
    (vconcat options)))

(defun agentel-mock--config-options (state)
  "Return the configOptions of session STATE.
Version 2 names the id of an option `configId'."
  (let ((options (if (eq agentel-mock-flavor 'copilot)
                     (agentel-mock--copilot-config-options state)
                   (agentel-mock--claude-config-options state))))
    (if (= agentel-mock--version 2)
        (vconcat (mapcar (lambda (option)
                           (cons (cons 'configId (alist-get 'id option))
                                 (assq-delete-all 'id (copy-alist option))))
                         options))
      options)))

(defun agentel-mock--new-session (id)
  "Create session state for ID and announce its commands."
  (puthash id (if (eq agentel-mock-flavor 'copilot)
                  (list (cons 'mode (concat agentel-mock--copilot-mode "agent"))
                        (cons 'model "claude-sonnet-5")
                        (cons 'reasoning_effort "medium") (cons 'used 0))
                (list (cons 'mode "default") (cons 'model "sonnet")
                      (cons 'effort "medium") (cons 'used 0)))
           agentel-mock--sessions)
  id)

(defun agentel-mock--commands ()
  "Return the available commands of a session.
Version 2 tags each command and its input with a type."
  (if (= agentel-mock--version 2)
      [((type . "command") (name . "compact")
        (description . "Clear history but keep a summary")
        (input . ((type . "text") (hint . "<optional instructions>"))))
       ((type . "command") (name . "context")
        (description . "Show current context usage"))
       ((type . "command") (name . "review")
        (description . "Review a pull request"))]
    [((name . "compact")
      (description . "Clear history but keep a summary")
      (input . ((hint . "<optional instructions>"))))
     ((name . "context")
      (description . "Show current context usage")
      (input . nil))
     ((name . "review")
      (description . "Review a pull request")
      (input . nil))]))

(defun agentel-mock--setup-result (session-id &rest fields)
  "Return the result of a request setting up SESSION-ID, with FIELDS.
Version 2 gives the commands in the result instead of an update."
  `(,@fields
    (configOptions . ,(agentel-mock--config-options
                       (gethash session-id agentel-mock--sessions)))
    ,@(when (= agentel-mock--version 2)
        `((availableCommands . ,(agentel-mock--commands))))))

(defun agentel-mock--announce-commands (session-id)
  "Send the available commands of SESSION-ID after version 1 set it up."
  (when (= agentel-mock--version 1)
    (agentel-mock--update
     session-id
     `((sessionUpdate . "available_commands_update")
       (availableCommands . ,(agentel-mock--commands))))))

(defun agentel-mock--usage (session-id)
  "Report grown usage for SESSION-ID."
  (let ((state (gethash session-id agentel-mock--sessions)))
    (setf (alist-get 'used state) (+ (alist-get 'used state) 12000))
    (puthash session-id state agentel-mock--sessions)
    (agentel-mock--update
     session-id `((sessionUpdate . "usage_update")
                  (used . ,(alist-get 'used state))
                  (size . 200000)
                  (cost . ((amount . ,(* 0.00001 (alist-get 'used state)))
                           (currency . "USD")))))))

(defun agentel-mock--background-work ()
  "Return the `background' field of the work running in the background."
  `(background
    . ,(vconcat
        (when agentel-mock--workflow
          `(((type . "tool_call") (toolCallId . ,(cdr agentel-mock--workflow)))))
        (when (and agentel-mock--async (= agentel-mock--version 2))
          `(((type . "terminal") (terminalId . ,(cdr agentel-mock--async))))))))

(defun agentel-mock--state (session-id state &rest fields)
  "Tell the client SESSION-ID is in STATE, with the alist FIELDS.
The background work is listed unless FIELDS has it."
  (agentel-mock--update session-id `((sessionUpdate . "state_update")
                                     (state . ,state)
                                     ,@fields
                                     ,@(unless (assq 'background fields)
                                         (list (agentel-mock--background-work))))))

(defun agentel-mock--finish (id session-id &optional stop-reason)
  "End prompt ID of SESSION-ID with STOP-REASON.
Version 2 answered the prompt when it took it, so the turn ends with
the session becoming idle."
  (setq agentel-mock--prompt-id nil)
  (agentel-mock--usage session-id)
  (if (= agentel-mock--version 2)
      (agentel-mock--state session-id "idle"
                           `(stopReason . ,(or stop-reason "end_turn")))
    (agentel-mock--respond id `((stopReason . ,(or stop-reason "end_turn")))))
  (when (agentel-mock--suggestions-p)
    (agentel-mock--suggest session-id "Run the tests")))

(defun agentel-mock--suggestions-p ()
  "Return non-nil if the client takes suggestions of the next prompt."
  (assq 'promptSuggestions (alist-get 'session agentel-mock--client-capabilities)))

(defun agentel-mock--suggest (session-id text)
  "Suggest TEXT as the next prompt of SESSION-ID, or withdraw it when nil.
Like claude-agent-acp 0.109.0 on, after the end of the turn."
  (setq agentel-mock--suggested text)
  (agentel-mock--update
   session-id `((sessionUpdate . "prompt_suggestions_update")
                (suggestions . ,(if text
                                    `[((prompt . [((type . "text") (text . ,text))]))]
                                  [])))))

(defun agentel-mock--fail (id session-id code message)
  "Fail prompt ID of SESSION-ID with CODE and MESSAGE."
  (if (= agentel-mock--version 2)
      (agentel-mock--state session-id "idle" '(stopReason . "error")
                           `(error . ((code . ,code) (message . ,message))))
    (agentel-mock--error id code message)))

(defun agentel-mock--tool (session-id)
  "Show a finished Read tool call in SESSION-ID."
  (let ((tool-id (format "toolu_%d" (cl-incf agentel-mock--counter))))
    (agentel-mock--update
     session-id `((sessionUpdate . "tool_call") (toolCallId . ,tool-id)
                  (title . "Read README.org") (kind . "read") (status . "pending")
                  (rawInput . ((file_path . "/tmp/README.org")))
                  (content . [])
                  (locations . [((path . "/tmp/README.org") (line . 1))])
                  (_meta . ((claudeCode . ((toolName . "Read")))))))
    (agentel-mock--update
     session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,tool-id)
                  (status . "completed")
                  (content . [((type . "content")
                               (content . ((type . "text")
                                           (text . "#+title: agentel\nline 2\nline 3"))))])))))

(defun agentel-mock--permission (id session-id)
  "Ask for permission to run a command in SESSION-ID, then end prompt ID."
  (let ((tool-id (format "toolu_%d" (cl-incf agentel-mock--counter))))
    (agentel-mock--update
     session-id `((sessionUpdate . "tool_call") (toolCallId . ,tool-id)
                  (title . "rm -rf build") (kind . "execute") (status . "pending")
                  (rawInput . ((command . "rm -rf build")
                               (description . "Remove the build directory")))
                  (content . [((type . "content")
                               (content . ((type . "text")
                                           (text . "Remove the build directory"))))])
                  (_meta . ((claudeCode . ((toolName . "Bash")))))))
    (setq agentel-mock--prompt-id (cons id session-id))
    (when (= agentel-mock--version 2)
      (agentel-mock--state session-id "requires_action"))
    (agentel-mock--request
     "session/request_permission"
     `((sessionId . ,session-id)
       ,@(let ((tool `((toolCallId . ,tool-id) (title . "rm -rf build")
                       (kind . "execute")
                       (rawInput . ((command . "rm -rf build"))))))
           ;; Version 2 puts the tool call under the subject and adds a
           ;; heading of its own.
           (if (= agentel-mock--version 2)
               `((title . "rm -rf build")
                 (subject . ((type . "tool_call") (toolCall . ,tool))))
             `((toolCall . ,tool))))
       (options . [((optionId . "allow-once") (name . "Yes") (kind . "allow_once"))
                   ((optionId . "allow-with-updates")
                    (name . "Yes, and don't ask again for rm commands")
                    (kind . "allow_always"))
                   ((optionId . "reject") (name . "No") (kind . "reject_once"))]))
     (lambda (result)
       (let* ((outcome (alist-get 'outcome result))
              (option (alist-get 'optionId outcome))
              (allowed (member option '("allow-once" "allow-with-updates"))))
         (agentel-mock--update
          session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,tool-id)
                       (status . ,(if allowed "completed" "failed"))
                       (content . [((type . "content")
                                    (content . ((type . "text")
                                                (text . ,(if allowed "removed"
                                                           "denied by user")))))])))
         (agentel-mock--say session-id
                            (format "Permission outcome: %s."
                                    (or option (alist-get 'outcome outcome))))
         (agentel-mock--finish id session-id))))))

(defun agentel-mock--ask (id session-id)
  "Ask the user a question in SESSION-ID, then end prompt ID."
  (setq agentel-mock--prompt-id (cons id session-id))
  (agentel-mock--request
   "elicitation/create"
   `((mode . "form") (sessionId . ,session-id)
     (message . "Please answer the following questions.")
     (requestedSchema
      . ((type . "object")
         (properties
          . ((question_0 . ((type . "string") (title . "Color")
                            (description . "Which color do you prefer?")
                            (oneOf . [((const . "Red") (title . "Red")
                                       (description . "Warm"))
                                      ((const . "Blue") (title . "Blue")
                                       (description . "Cool"))])))
             (question_0_custom . ((type . "string") (title . "Other")
                                   (description . "Type your own answer (optional).")
                                   (_meta . ((_askUserQuestionCustomAnswer
                                              . ((questionId . "question_0")
                                                 (isCustomAnswer . t)))))))
             (question_1 . ((type . "array") (title . "Fruits")
                            (description . "Which fruits do you like?")
                            (items . ((anyOf . [((const . "Apple") (title . "Apple"))
                                                ((const . "Banana") (title . "Banana"))
                                                ((const . "Cherry") (title . "Cherry"))]))))))))))
   (lambda (result)
     (agentel-mock--say session-id
                        (format "Elicitation result: %s."
                                (json-serialize result)))
     (agentel-mock--finish id session-id))))

(defun agentel-mock--subagent (id session-id)
  "Run a subagent under SESSION-ID, then end prompt ID."
  (let* ((native (assq 'subagents agentel-mock--client-capabilities))
         (child (and native (format "task-%d" (cl-incf agentel-mock--counter))))
         (target (or child session-id)))
    (agentel-mock--say session-id "Delegating to a subagent.")
    (agentel-mock--update
     session-id '((sessionUpdate . "tool_call") (toolCallId . "toolu_agent")
                  (title . "Explore the repository") (status . "pending")
                  (rawInput . ((description . "Explore the repository")))
                  (_meta . ((claudeCode . ((toolName . "Agent")))))))
    (when child
      (setf (alist-get 'subagent-id (gethash session-id agentel-mock--sessions))
            child)
      (agentel-mock--update
       session-id `((sessionUpdate . "subagent_update")
                    (sessionId . ,child) (title . "Explore")
                    (description . "Explore the repository")
                    (capabilities . ((cancel . ,(make-hash-table))))
                    (state . ((state . "running")))))
      (agentel-mock--session-message session-id child "List the files and summarize them."))
    (agentel-mock--say target "I will look at the files.")
    (agentel-mock--tool target)
    (agentel-mock--say target "The repository has a README.")
    (when child
      (agentel-mock--update
       session-id `((sessionUpdate . "subagent_update")
                    (sessionId . ,child)
                    (state . ((state . "idle") (stopReason . "end_turn"))))))
    (agentel-mock--update
     session-id '((sessionUpdate . "tool_call_update")
                  (toolCallId . "toolu_agent") (status . "completed")
                  (_meta . ((claudeCode . ((toolName . "Agent")))))))
    (agentel-mock--say session-id "The subagent reported a README.")
    (agentel-mock--finish id session-id)))

(defun agentel-mock--session-message (parent child text)
  "Deliver TEXT from PARENT to CHILD."
  (agentel-mock--update
   child `((sessionUpdate . "session_message")
           (messageId . ,(format "message-%d" (cl-incf agentel-mock--counter)))
           (senderSessionId . ,parent) (recipientSessionId . ,child)
           (content . [((type . "text") (text . ,text))]))))

(defun agentel-mock--resume-subagent (id session-id)
  "Resume the last subagent of SESSION-ID and end prompt ID."
  (let* ((state (gethash session-id agentel-mock--sessions))
         (child (alist-get 'subagent-id state)))
    (unless child
      (error "No subagent to resume"))
    (agentel-mock--update
     session-id `((sessionUpdate . "subagent_update")
                  (sessionId . ,child) (state . ((state . "running")))))
    (agentel-mock--session-message session-id child "Check the new files.")
    (agentel-mock--say child "I am checking the new files.")
    (agentel-mock--tool child)
    (agentel-mock--update
     session-id `((sessionUpdate . "subagent_update")
                  (sessionId . ,child)
                  (state . ((state . "idle") (stopReason . "end_turn")))))
    (agentel-mock--say session-id "The resumed subagent checked the files.")
    (agentel-mock--finish id session-id)))

(defun agentel-mock--copilot-subagent (id session-id background)
  "Run a subagent under SESSION-ID the way Copilot CLI does, then end prompt ID.
The subagent runs as a task tool call of the session, and its tool
calls, thoughts and reply carry its agentId.  With BACKGROUND the task
ends as soon as the subagent starts and the session goes on meanwhile,
and the subagent ends with the read_agent tool call of the session that
tells it is idle."
  (let ((task (format "toolu_task_%d" (cl-incf agentel-mock--counter)))
        (tool (format "call_%d" (cl-incf agentel-mock--counter)))
        (meta '((github.com/copilot . ((agentId . "agent-1"))))))
    (agentel-mock--say session-id "Delegating to a subagent.")
    (agentel-mock--update
     session-id `((sessionUpdate . "tool_call") (toolCallId . ,task)
                  (title . "Explore the repository") (kind . "other")
                  (status . "pending")
                  (rawInput . ((name . "explore-repo") (agent_type . "explore")
                               (description . "Explore the repository")
                               (prompt . "List the files and summarize them.")
                               ,@(when background '((mode . "background")))))))
    (when background
      (agentel-mock--update
       session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,task)
                    (status . "completed")
                    (content . [((type . "content")
                                 (content . ((type . "text")
                                             (text . "Agent started in background with agent_id: agent-1. You'll be notified when it completes."))))])))
      (agentel-mock--say session-id "Waiting for it."))
    (agentel-mock--update
     session-id `((sessionUpdate . "tool_call") (toolCallId . ,tool)
                  (title . "Viewing /tmp/README.org") (kind . "read")
                  (status . "pending") (rawInput . ((path . "/tmp/README.org")))
                  (_meta . ,meta)))
    (agentel-mock--update
     session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,tool)
                  (status . "completed") (_meta . ,meta)))
    (agentel-mock--say session-id "Summarizing the files." "agent_thought_chunk" meta)
    (agentel-mock--say session-id "The repository has a README." nil meta)
    (when background
      (let ((read (format "read_%d" (cl-incf agentel-mock--counter))))
        (agentel-mock--update
         session-id `((sessionUpdate . "tool_call") (toolCallId . ,read)
                      (title . "read_agent") (kind . "read") (status . "pending")
                      (rawInput . ((agent_id . "agent-1") (since_turn . 0)))))
        (agentel-mock--update
         session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,read)
                      (status . "completed")
                      (content . [((type . "content")
                                   (content . ((type . "text")
                                               (text . "Agent is idle (waiting for messages). agent_id: agent-1, agent_type: explore, status: idle, description: Explore the repository, elapsed: 2s, total_turns: 1\n\n[Turn 0]\nThe repository has a README."))))])))))
    (unless background
      (agentel-mock--update
       session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,task)
                    (status . "completed")
                    (content . [((type . "content")
                                 (content . ((type . "text")
                                             (text . "The repository has a README."))))]))))
    (agentel-mock--say session-id " The subagent reported a README.")
    (agentel-mock--finish id session-id)))

(defun agentel-mock--background (id session-id)
  "Run a subagent under SESSION-ID that works until prompt ID is cancelled.
Like the adapter, the turn stays open while the subagent lives."
  (let ((child (format "task-%d" (cl-incf agentel-mock--counter))))
    (agentel-mock--update
     session-id `((sessionUpdate . "subagent_update")
                  (sessionId . ,child)
                  (title . "general-purpose")
                  (description . "Watch the build")
                  (capabilities . ((cancel . ,(make-hash-table))))
                  (state . ((state . "running")))))
    (agentel-mock--update
     child `((sessionUpdate . "tool_call") (toolCallId . "toolu_watch")
             (title . "make watch") (kind . "execute") (status . "in_progress")))
    (setq agentel-mock--background child
          agentel-mock--prompt-id (cons id session-id))))

(defun agentel-mock--async-tasks-p ()
  "Return non-nil if the client advertised terminal output."
  (alist-get 'terminal_output (alist-get '_meta agentel-mock--client-capabilities)))

(defun agentel-mock--base64 (text)
  "Return TEXT encoded as terminal output.
Like claude-agent-acp 0.107.1 on, a line feed goes with a carriage return."
  (base64-encode-string
   (encode-coding-string (string-replace "\n" "\r\n" text) 'utf-8)
   t))

(defun agentel-mock--terminal-start (session-id)
  "Start a background command in a terminal of SESSION-ID, as version 2 does."
  (let ((task (format "toolu_bash%d" (cl-incf agentel-mock--counter))))
    (agentel-mock--update session-id `((sessionUpdate . "terminal_update")
                                       (terminalId . ,task)))
    (agentel-mock--update
     session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,task)
                  (name . "Bash") (title . "Terminal") (kind . "execute")
                  (status . "pending") (rawInput . ,(make-hash-table))
                  (content . [((type . "terminal") (terminalId . ,task))])))
    (agentel-mock--update session-id `((sessionUpdate . "terminal_update")
                                       (terminalId . ,task) (command . "npm run dev")))
    (agentel-mock--update
     session-id `((sessionUpdate . "terminal_update") (terminalId . ,task)
                  (output . ((data . ,(agentel-mock--base64 "Listening on port 3000"))))))
    (agentel-mock--update
     session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,task)
                  (status . "completed")))
    (setq agentel-mock--async (cons session-id task))
    (agentel-mock--state session-id "running")))

(defun agentel-mock--stream-start (session-id)
  "Run a foreground command in a terminal of SESSION-ID, as version 2 does.
Its output comes while its tool call stays pending, as with
claude-agent-acp 0.106.0."
  (let ((task (format "toolu_bash%d" (cl-incf agentel-mock--counter))))
    (agentel-mock--update session-id `((sessionUpdate . "terminal_update")
                                       (terminalId . ,task)))
    (agentel-mock--update
     session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,task)
                  (name . "Bash") (title . "make test") (kind . "execute")
                  (status . "pending") (rawInput . ((command . "make test")))
                  (content . [((type . "terminal") (terminalId . ,task))])))
    (agentel-mock--update session-id `((sessionUpdate . "terminal_update")
                                       (terminalId . ,task) (command . "make test")))
    (agentel-mock--update
     session-id `((sessionUpdate . "terminal_output_chunk") (terminalId . ,task)
                  (data . ,(agentel-mock--base64 "Ran 1 test\n"))))
    (setq agentel-mock--streaming (cons session-id task))))

(defun agentel-mock--stream-end ()
  "End the foreground command of `agentel-mock--stream-start'."
  (pcase-let ((`(,session-id . ,task) agentel-mock--streaming))
    (agentel-mock--update session-id `((sessionUpdate . "terminal_update")
                                       (terminalId . ,task)
                                       (exitStatus . ((exitCode . 0)))))
    (agentel-mock--update
     session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,task)
                  (status . "completed")))
    (setq agentel-mock--streaming nil)))

(defun agentel-mock--terminal-end ()
  "End the background command, as version 2 does."
  (pcase-let ((`(,session-id . ,task) agentel-mock--async))
    (agentel-mock--update
     session-id `((sessionUpdate . "terminal_output_chunk") (terminalId . ,task)
                  (data . ,(agentel-mock--base64 "\n[exited with code 0]\n"))))
    (agentel-mock--update session-id `((sessionUpdate . "terminal_update")
                                       (terminalId . ,task)
                                       (exitStatus . ,(make-hash-table))))
    (setq agentel-mock--async nil)
    (agentel-mock--state session-id "idle")))

(defun agentel-mock--async (id session-id)
  "Start a background command in SESSION-ID and end prompt ID."
  (when (= agentel-mock--version 2)
    (agentel-mock--terminal-start session-id))
  (when (and (= agentel-mock--version 1) (agentel-mock--async-tasks-p))
    (let ((task (format "bash-%d" (cl-incf agentel-mock--counter))))
      (agentel-mock--update
       session-id `((sessionUpdate . "tool_call") (toolCallId . ,task)
                    (title . "Terminal") (status . "pending") (rawInput . nil)
                    (content . [((type . "terminal") (terminalId . ,task))])
                    (_meta . ((terminal_info . ((terminal_id . ,task)))))))
      (agentel-mock--update
       session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,task)
                    (title . "npm run dev")
                    (rawInput . ((command . "npm run dev") (run_in_background . t)))))
      (agentel-mock--update
       session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,task)
                    (_meta . ((terminal_output . ((terminal_id . ,task)
                                                 (data . "Listening on port 3000")))))))
      (agentel-mock--update
       session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,task)
                    (status . "completed")))
      (setq agentel-mock--async (cons session-id task))))
  (agentel-mock--say session-id "Started a background command.")
  (agentel-mock--finish id session-id))

(defun agentel-mock--workflow-start (id session-id)
  "Start a workflow in the background of SESSION-ID and end prompt ID."
  (let ((tool (format "toolu_wf%d" (cl-incf agentel-mock--counter))))
    (agentel-mock--update
     session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,tool)
                  (name . "Workflow") (rawInput . ,(make-hash-table))
                  (status . "pending") (title . "Workflow") (kind . "other")
                  (content . [])))
    (agentel-mock--update
     session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,tool)
                  (status . "in_progress")
                  (rawOutput . "Workflow launched in background.")))
    (setq agentel-mock--workflow (cons session-id tool))
    (agentel-mock--state session-id "running")
    (agentel-mock--say session-id "Started a workflow.")
    (agentel-mock--finish id session-id)
    (agentel-mock--update
     session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,tool)
                  (title . "Workflow: research: sleep-0")
                  (content . [((type . "content")
                               (content . ((type . "text")
                                           (text . "Two agents sleep\n\nLast activity: sleep-0\n\n0 tokens · 0 tool calls · 0s\n\n**research**\n- sleep-0: running\n- sleep-1: running"))))])))))

(defun agentel-mock--workflow-end ()
  "End the workflow running in the background."
  (pcase-let ((`(,session-id . ,tool) agentel-mock--workflow))
    (agentel-mock--update
     session-id `((sessionUpdate . "tool_call_update") (toolCallId . ,tool)
                  (status . "completed")))
    (setq agentel-mock--workflow nil)
    (agentel-mock--state session-id "idle")))

(defun agentel-mock--prompt (id params)
  "Handle prompt request ID with PARAMS."
  (let* ((session-id (alist-get 'sessionId params))
         (text (mapconcat (lambda (block) (or (alist-get 'text block) ""))
                          (alist-get 'prompt params) "")))
    (when agentel-mock--async
      (if (= agentel-mock--version 2)
          (agentel-mock--terminal-end)
        (agentel-mock--update
         (car agentel-mock--async)
         `((sessionUpdate . "tool_call_update")
           (toolCallId . ,(cdr agentel-mock--async))
           (_meta . ((terminal_exit . ((terminal_id . ,(cdr agentel-mock--async))
                                       (exit_code) (signal))))))))
      (setq agentel-mock--async nil))
    (when agentel-mock--workflow
      (agentel-mock--workflow-end))
    ;; A prompt spends the suggestion the client holds.
    (when agentel-mock--suggested
      (agentel-mock--suggest session-id nil))
    (when (= agentel-mock--version 2)
      (agentel-mock--respond id `((messageId . ,(format "msg-%d" (cl-incf agentel-mock--counter)))))
      (agentel-mock--state session-id "running"))
    (agentel-mock--update
     session-id `((sessionUpdate . "session_info_update")
                  (title . ,(truncate-string-to-width text 40))))
    (agentel-mock--say session-id "Thinking about it." "agent_thought_chunk")
    (cond
     ((string-match-p "fail" text)
      (agentel-mock--fail id session-id -32000 "Authentication required"))
     ((string-match-p "slow" text)
      (agentel-mock--say session-id "Working slowly")
      (setq agentel-mock--prompt-id (cons id session-id)))
     ((and (= agentel-mock--version 2) (string-match-p "stream" text))
      (agentel-mock--stream-start session-id)
      (setq agentel-mock--prompt-id (cons id session-id)))
     ((and (eq agentel-mock-flavor 'copilot) (string-match-p "subagent" text))
      (agentel-mock--copilot-subagent id session-id
                                      (string-match-p "background" text)))
     ((string-match-p "resume subagent" text)
      (agentel-mock--resume-subagent id session-id))
     ((string-match-p "permission" text) (agentel-mock--permission id session-id))
     ((string-match-p "ask" text) (agentel-mock--ask id session-id))
     ((string-match-p "background" text) (agentel-mock--background id session-id))
     ((string-match-p "async" text) (agentel-mock--async id session-id))
     ((and (= agentel-mock--version 2) (string-match-p "workflow" text))
      (agentel-mock--workflow-start id session-id))
     ((string-match-p "subagent" text) (agentel-mock--subagent id session-id))
     ((string-match-p "wakeup" text)
      (agentel-mock--say session-id "I will wait.")
      (agentel-mock--finish id session-id)
      (when (= agentel-mock--version 2)
        (agentel-mock--state session-id "running"))
      (agentel-mock--say session-id agentel-mock--markdown)
      (agentel-mock--usage session-id)
      (when (= agentel-mock--version 2)
        (agentel-mock--state session-id "idle" '(stopReason . "end_turn"))))
     ((string-match-p "markdown" text)
      (agentel-mock--say session-id agentel-mock--markdown)
      (agentel-mock--finish id session-id))
     (t
      (when (string-match-p "tool" text)
        (agentel-mock--tool session-id))
      (agentel-mock--say session-id (concat "Echo: " text))
      (agentel-mock--finish id session-id)))))

(defun agentel-mock--set-config (id params)
  "Handle `session/set_config_option' request ID with PARAMS.
Like the real adapter, a model may be given by an alias and other
unknown values are rejected."
  (let* ((session-id (alist-get 'sessionId params))
         (state (gethash session-id agentel-mock--sessions))
         (config-id (alist-get 'configId params))
         (value (alist-get 'value params))
         (option (seq-find (lambda (o) (equal (or (alist-get 'configId o)
                                                  (alist-get 'id o))
                                              config-id))
                           (agentel-mock--config-options state)))
         (values (mapcar (lambda (v) (alist-get 'value v)) (alist-get 'options option))))
    (when (and (equal config-id "model") (equal value "opus"))
      (setq value "opus[1m]"))
    (cond
     ;; Version 2 tags a select value with its type.
     ((and (= agentel-mock--version 2)
           (not (equal (alist-get 'type params) "id")))
      (agentel-mock--error id -32602 (format "Invalid params: type %s"
                                             (alist-get 'type params))))
     ((not (member value values))
      (agentel-mock--error id -32603 (format "Invalid value for config option %s: %s"
                                             config-id value)))
     (t
      (setf (alist-get (intern config-id) state) value)
      (puthash session-id state agentel-mock--sessions)
      (agentel-mock--respond id `((configOptions . ,(agentel-mock--config-options state))))))))

(defun agentel-mock--replay-subagent (session-id)
  "Replay a finished subagent into the history of SESSION-ID."
  (let ((child "task-replayed"))
    (setf (alist-get 'subagent-id (gethash session-id agentel-mock--sessions)) child)
    (agentel-mock--update
     session-id `((sessionUpdate . "subagent_update") (sessionId . ,child)
                  (title . "Explore") (description . "Review the parser")
                  (state . ((state . "running")))))
    (agentel-mock--session-message session-id child "Read the parser.")
    (agentel-mock--say child "Replayed subagent text.")
    (agentel-mock--update
     session-id `((sessionUpdate . "subagent_update")
                  (sessionId . ,child)
                  (state . ((state . "idle") (stopReason . "end_turn")))))))

(defun agentel-mock--load (id params)
  "Handle `session/load' request ID with PARAMS by replaying history."
  (let ((session-id (agentel-mock--new-session (alist-get 'sessionId params))))
    (agentel-mock--say session-id "What was the plan?" "user_message_chunk")
    (agentel-mock--say session-id "The plan was to write tests first.")
    (agentel-mock--replay-subagent session-id)
    (agentel-mock--respond id (agentel-mock--setup-result session-id))
    (agentel-mock--announce-commands session-id)))

(defun agentel-mock--resume (id params)
  "Handle `session/resume' request ID with PARAMS of version 2.
Like the adapter, the history is replayed only from the start asked for,
each message led by an empty one, and a state ends it."
  (let ((session-id (agentel-mock--new-session (alist-get 'sessionId params))))
    (when (equal (alist-get 'type (alist-get 'replayFrom params)) "start")
      (agentel-mock--update session-id '((sessionUpdate . "user_message") (messageId . "m1")
                                         (content . [])))
      (agentel-mock--say session-id "What was the plan?" "user_message_chunk")
      (agentel-mock--update session-id '((sessionUpdate . "agent_message") (messageId . "m2")
                                         (content . [])))
      (agentel-mock--say session-id "The plan was to write tests first.")
      (agentel-mock--replay-subagent session-id))
    (agentel-mock--state session-id "idle")
    (agentel-mock--respond id (agentel-mock--setup-result session-id))))

(defun agentel-mock--handle-request (id method params)
  "Handle the client request ID calling METHOD with PARAMS."
  (pcase method
    ("initialize"
     (setq agentel-mock--version
           (if (eq agentel-mock-flavor 'copilot)
               1
             (min 2 (alist-get 'protocolVersion params))))
     (setq agentel-mock--client-capabilities
           (alist-get (if (= agentel-mock--version 2) 'capabilities 'clientCapabilities)
                      params))
     (let ((received `(_meta . ((receivedCapabilities
                                 . ,(or agentel-mock--client-capabilities
                                        (make-hash-table)))))))
       (agentel-mock--respond
        id (if (= agentel-mock--version 2)
               `((protocolVersion . 2)
                 (info . ((name . "agentel-mock") (version . "0")))
                 (capabilities . ((session . ((status . ,(make-hash-table))))))
                 (authMethods . [])
                 ,received)
             `((protocolVersion . 1)
               (agentCapabilities . ((loadSession . t)
                                     (sessionCapabilities . ((list . ,(make-hash-table))
                                                             (resume . ,(make-hash-table))))))
               (agentInfo . ((name . "agentel-mock") (version . "0")))
               (authMethods . [])
               ,received)))))
    ("session/new"
     (let ((session-id (agentel-mock--new-session
                        (format "mock-%d-%d" (emacs-pid)
                                (cl-incf agentel-mock--counter)))))
       (agentel-mock--respond
        id (agentel-mock--setup-result session-id `(sessionId . ,session-id)))
       (agentel-mock--announce-commands session-id)))
    ((and "session/load" (guard (= agentel-mock--version 1))) (agentel-mock--load id params))
    ((and "session/resume" (guard (= agentel-mock--version 2)))
     (agentel-mock--resume id params))
    ("session/list"
     (agentel-mock--respond
      id `((sessions . [((sessionId . "old-1") (cwd . ,(alist-get 'cwd params))
                         (title . "Write the parser")
                         (updatedAt . "2026-09-24T10:00:00Z"))
                        ((sessionId . "old-2") (cwd . ,(alist-get 'cwd params))
                         (title . "Fix the renderer")
                         (updatedAt . "2026-09-23T09:00:00Z"))]))))
    ("session/set_config_option" (agentel-mock--set-config id params))
    ("session/prompt" (agentel-mock--prompt id params))
    (_ (agentel-mock--error id -32601 (format "Method not found: %s" method)))))

(defun agentel-mock--handle (message)
  "Handle one parsed JSON-RPC MESSAGE."
  (let ((id (alist-get 'id message))
        (method (alist-get 'method message)))
    (cond
     ((and id (not method))
      (when-let* ((callback (gethash id agentel-mock--waiting)))
        (remhash id agentel-mock--waiting)
        (funcall callback (alist-get 'result message))))
     (id (agentel-mock--handle-request id method (alist-get 'params message)))
     ((equal method "session/cancel")
      ;; Like the SDK, withdraw the question the client has not answered.
      (when (and agentel-mock--asking
                 (gethash agentel-mock--asking agentel-mock--waiting))
        (remhash agentel-mock--asking agentel-mock--waiting)
        (agentel-mock--send `((jsonrpc . "2.0") (method . "$/cancel_request")
                              (params . ((requestId . ,agentel-mock--asking))))))
      (when (and agentel-mock--background
                 (equal (alist-get 'sessionId (alist-get 'params message))
                        agentel-mock--background))
        (agentel-mock--update
         (cdr agentel-mock--prompt-id)
         `((sessionUpdate . "subagent_update")
           (sessionId . ,agentel-mock--background)
           (state . ((state . "idle") (stopReason . "cancelled")))))
        (setq agentel-mock--background nil)
        (agentel-mock--say (cdr agentel-mock--prompt-id) "Parent continued.")
        (agentel-mock--finish (car agentel-mock--prompt-id)
                              (cdr agentel-mock--prompt-id)))
      (when agentel-mock--streaming
        (agentel-mock--stream-end))
      (when agentel-mock--prompt-id
        (agentel-mock--finish (car agentel-mock--prompt-id)
                              (cdr agentel-mock--prompt-id) "cancelled")
        (setq agentel-mock--prompt-id nil))
      (when agentel-mock--background
        (sleep-for 0.1)
        (agentel-mock--say agentel-mock--background "Child continued after parent cancel.")
        (agentel-mock--update
         (alist-get 'sessionId (alist-get 'params message))
         `((sessionUpdate . "subagent_update")
           (sessionId . ,agentel-mock--background)
           (state . ((state . "idle") (stopReason . "end_turn")))))
        (setq agentel-mock--background nil))))))

(defun agentel-mock-main ()
  "Serve ACP on stdio until stdin closes."
  (set-language-environment "UTF-8")
  (setq locale-coding-system 'utf-8)
  (condition-case nil
      (while t
        (let ((line (read-from-minibuffer "")))
          (unless (string-empty-p line)
            (agentel-mock--handle
             (json-parse-string line :object-type 'alist
                                :null-object nil :false-object nil)))))
    (end-of-file nil)))

(when noninteractive
  (agentel-mock-main))

(provide 'agentel-mock-agent)
;;; agentel-mock-agent.el ends here
