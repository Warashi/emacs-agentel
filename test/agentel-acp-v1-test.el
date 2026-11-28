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

(provide 'agentel-acp-v1-test)
;;; agentel-acp-v1-test.el ends here
