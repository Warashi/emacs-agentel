;;; agentel-suggestion-test.el --- Tests for agentel-suggestion  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Shinnosuke Sawada-Dazai
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'agentel-suggestion)
(require 'agentel-test-helper)

(defun agentel-suggestion-test-shown ()
  "Return the suggestion shown in the input area of this buffer, or nil."
  (when-let* ((overlay agentel-suggestion--overlay)
              (string (overlay-get overlay 'before-string)))
    (substring-no-properties string)))

(defun agentel-suggestion-test-received (session)
  "Return the client capabilities the mock agent of SESSION received."
  (alist-get 'receivedCapabilities
             (alist-get '_meta (agentel-connection-info
                                (agentel-session-connection session)))))

(defun agentel-suggestion-test-turn (session text)
  "Send TEXT as a prompt of SESSION and wait for the turn to end."
  (agentel-test-send text)
  (agentel-test-wait-for-text (regexp-quote (concat "Echo: " text)))
  (agentel-test-wait-until (lambda () (eq (agentel-session-state session) 'idle))))

(ert-deftest agentel-suggestion-is-not-asked-for-by-default ()
  (let ((agentel-suggestion-enabled nil))
    (agentel-test-with-started session nil
      (should-not (assq 'promptSuggestions
                        (alist-get 'session (agentel-suggestion-test-received session))))
      (agentel-suggestion-test-turn session "hello")
      (should-not (agentel-suggestion-test-shown)))))

(ert-deftest agentel-suggestion-shows-the-next-prompt-in-the-empty-input ()
  (let ((agentel-suggestion-enabled t))
    (agentel-test-with-started session nil
      (should (assq 'promptSuggestions
                    (alist-get 'session (agentel-suggestion-test-received session))))
      (agentel-suggestion-test-turn session "hello")
      (agentel-test-wait-until (lambda () (agentel-suggestion-test-shown)))
      (should (equal (agentel-suggestion-test-shown) "Run the tests"))
      (goto-char (point-max))
      (insert "f")
      (should-not (agentel-suggestion-test-shown))
      (delete-char -1)
      (should (equal (agentel-suggestion-test-shown) "Run the tests")))))

(ert-deftest agentel-suggestion-is-taken-with-completion ()
  (let ((agentel-suggestion-enabled t))
    (agentel-test-with-started session nil
      (agentel-suggestion-test-turn session "hello")
      (agentel-test-wait-until (lambda () (agentel-suggestion-test-shown)))
      (goto-char (point-max))
      (completion-at-point)
      (should (equal (agentel-chat-input) "Run the tests"))
      (should-not (agentel-suggestion-test-shown)))))

(ert-deftest agentel-suggestion-goes-when-a-prompt-is-sent-and-the-agent-withdraws-it ()
  (let ((agentel-suggestion-enabled t))
    (agentel-test-with-started session nil
      (agentel-suggestion-test-turn session "hello")
      (agentel-test-wait-until (lambda () (agentel-suggestion-test-shown)))
      (agentel-test-send "slow")
      (should-not (agentel-suggestion-test-shown))
      (agentel-test-wait-until
       (lambda () (null (agentel-store-get
                         (agentel-store-find (agentel-session-store session) 'suggestion)
                         'text))))
      (agentel-chat-cancel)
      (agentel-test-wait-until (lambda () (eq (agentel-session-state session) 'idle))))))

(provide 'agentel-suggestion-test)
;;; agentel-suggestion-test.el ends here
