;;; agentel-acp-v1-test.el --- Tests for agentel-acp-v1  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Shinnosuke Sawada-Dazai
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'agentel-acp-v1)

(ert-deftest agentel-acp-v1-initialize-names-the-info-and-capabilities-of-the-client ()
  (should (equal (agentel-acp-v1--request
                  nil "initialize"
                  '((protocolVersion . 1) (info . ((name . "agentel")))
                    (capabilities . ((subagents)))))
                 '("initialize" (protocolVersion . 1) (clientInfo . ((name . "agentel")))
                   (clientCapabilities . ((subagents)))))))

(ert-deftest agentel-acp-v1-resume-loads-the-session ()
  (should (equal (agentel-acp-v1--request
                  nil "session/resume"
                  '((replayFrom . ((type . "start"))) (sessionId . "s1") (cwd . "/tmp/")))
                 '("session/load" (sessionId . "s1") (cwd . "/tmp/")))))

(ert-deftest agentel-acp-v1-config-value-goes-without-its-type ()
  (should (equal (agentel-acp-v1--request
                  nil "session/set_config_option"
                  '((sessionId . "s1") (configId . "model") (type . "id") (value . "opus")))
                 '("session/set_config_option"
                   (sessionId . "s1") (configId . "model") (value . "opus")))))

(ert-deftest agentel-acp-v1-leaves-other-requests-as-they-are ()
  (should (equal (agentel-acp-v1--request nil "session/prompt" '((sessionId . "s1")))
                 '("session/prompt" (sessionId . "s1")))))

(defun agentel-acp-v1-test-update (update)
  "Return the version 2 update for the version 1 UPDATE of session s1."
  (pcase (agentel-acp-v1--update nil `((sessionId . "s1") (update . ,update)))
    (`(,params) (should (equal (alist-get 'sessionId params) "s1"))
     (alist-get 'update params))
    (other (ert-fail (format "Expected one update, got %S" other)))))

(ert-deftest agentel-acp-v1-config-options-are-named-by-config-id ()
  (should (equal (agentel-acp-v1--result
                  nil "session/new" nil
                  '((sessionId . "s1")
                    (configOptions . [((id . "model") (category . "model"))])))
                 '((configOptions . [((configId . "model") (category . "model"))])
                   (sessionId . "s1"))))
  (should (equal (agentel-acp-v1-test-update
                  '((sessionUpdate . "config_option_update")
                    (configOptions . [((id . "mode") (currentValue . "plan"))])))
                 '((sessionUpdate . "config_option_update")
                   (configOptions . [((configId . "mode") (currentValue . "plan"))])))))

(ert-deftest agentel-acp-v1-answer-to-a-prompt-makes-the-session-idle ()
  (let (delivered)
    (cl-letf (((symbol-function 'agentel-connection-deliver)
               (lambda (connection params) (push (cons connection params) delivered))))
      (should (equal (agentel-acp-v1--result 'conn "session/prompt" '((sessionId . "s1"))
                                             '((stopReason . "cancelled")))
                     '((stopReason . "cancelled")))))
    (should (equal delivered
                   '((conn (sessionId . "s1")
                           (update . ((sessionUpdate . "state_update") (state . "idle")
                                      (stopReason . "cancelled")))))))))

(ert-deftest agentel-acp-v1-drops-the-states-the-agent-tells ()
  (should-not (agentel-acp-v1--update
               nil '((sessionId . "s1")
                     (update . ((sessionUpdate . "state_update") (state . "idle")))))))

(ert-deftest agentel-acp-v1-leaves-results-without-config-options-as-they-are ()
  (should (equal (agentel-acp-v1--result nil "session/list" nil
                                         '((sessions . [])))
                 '((sessions . []))))
  (should-not (agentel-acp-v1--result nil "session/cancel" nil nil)))

(ert-deftest agentel-acp-v1-tool-call-starts-with-its-first-update ()
  (should (equal (agentel-acp-v1-test-update
                  '((sessionUpdate . "tool_call") (toolCallId . "t1") (title . "Read")))
                 '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
                   (title . "Read")))))

(ert-deftest agentel-acp-v1-plan-is-the-one-plan-of-the-session ()
  (should (equal (agentel-acp-v1-test-update
                  '((sessionUpdate . "plan")
                    (entries . [((content . "Ship") (status . "pending"))])))
                 '((sessionUpdate . "plan_update")
                   (plan . ((planId . "plan") (type . "items")
                            (entries . [((content . "Ship") (status . "pending"))])))))))

(ert-deftest agentel-acp-v1-permission-names-its-tool-call-as-the-subject ()
  (should (equal (agentel-acp-v1--agent-request
                  nil "session/request_permission"
                  '((sessionId . "s1") (toolCall . ((toolCallId . "t1")))
                    (options . [])))
                 '((subject . ((type . "tool_call") (toolCall . ((toolCallId . "t1")))))
                   (sessionId . "s1") (options . []))))
  (should (equal (agentel-acp-v1--agent-request
                  nil "session/elicitation" '((sessionId . "s1")))
                 '((sessionId . "s1")))))

(provide 'agentel-acp-v1-test)
;;; agentel-acp-v1-test.el ends here
