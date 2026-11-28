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
    (should (= (agentel-copilot-subagent-test-tool-calls session) 1))))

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

(provide 'agentel-copilot-subagent-test)
;;; agentel-copilot-subagent-test.el ends here
