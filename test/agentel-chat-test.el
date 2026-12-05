;;; agentel-chat-test.el --- Tests for agentel-chat  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Shinnosuke Sawada-Dazai
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'agentel-chat)

(defmacro agentel-chat-test-with-session (&rest body)
  "Run BODY in the chat buffer of a registered session bound to `session'."
  (declare (indent 0))
  `(let ((agentel-session--registry nil)
         (agentel-session-changed-functions nil)
         (agentel-session-update-functions (list #'agentel-conversation--on-update)))
     (let* ((session (agentel-session-create :cwd "/tmp/project/"))
            (buffer (agentel-chat-open session :input t)))
       (agentel-session-register session "s1")
       (unwind-protect
           (with-current-buffer buffer ,@body)
         (kill-buffer buffer)))))

(defun agentel-chat-test-update (update)
  "Dispatch UPDATE to session s1."
  (agentel-session-dispatch `((sessionId . "s1") (update . ,update))))

(defun agentel-chat-test-chunk (kind text)
  "Dispatch a text chunk of KIND with TEXT to session s1."
  (agentel-chat-test-update
   `((sessionUpdate . ,kind) (content . ((type . "text") (text . ,text))))))

(defun agentel-chat-test-transcript ()
  "Return the transcript of the current chat buffer as plain text."
  (buffer-substring-no-properties (point-min) agentel-chat--transcript-end))

(agentel-conversation-define 'agentel-chat-test-counter
  (lambda (msg model)
    (pcase msg
      (`(add ,n) `((count . ,(+ n (or (alist-get 'count model) 0))))))))
(agentel-ui-define-view 'agentel-chat-test-counter
  (lambda (entry _options) (format "count %s" (agentel-store-get entry 'count))))

(defun agentel-chat-test-count (session key n)
  "Send the counter under KEY in the transcript of SESSION the message to add N."
  (agentel-conversation-send session key 'agentel-chat-test-counter
                             `(add ,n)))

(ert-deftest agentel-chat-shows-a-changed-entry-in-place ()
  (agentel-chat-test-with-session
    (agentel-chat-test-count session 'c 1)
    (agentel-chat-test-count session 'd 1)
    (agentel-chat-test-count session 'c 2)
    (should (equal (agentel-chat-test-transcript) "count 3\n\ncount 1"))))

(ert-deftest agentel-chat-shows-the-entries-the-buffer-chooses ()
  (agentel-chat-test-with-session
    (agentel-chat-test-count session 'c 1)
    (agentel-chat-test-count session 'd 2)
    (setq-local agentel-chat-transcript-function (lambda (items) (last items)))
    (agentel-chat-render)
    (should (equal (agentel-chat-test-transcript) "count 2"))
    (agentel-chat-test-count session 'e 3)
    (should (equal (agentel-chat-test-transcript) "count 3"))
    (kill-local-variable 'agentel-chat-transcript-function)
    (agentel-chat-render)
    (should (equal (agentel-chat-test-transcript) "count 1\n\ncount 2\n\ncount 3"))))

(ert-deftest agentel-chat-hides-the-gap-before-the-prompt-when-nothing-is-chosen ()
  (agentel-chat-test-with-session
    (agentel-chat-test-chunk "agent_message_chunk" "Hello")
    (setq-local agentel-chat-transcript-function #'ignore)
    (agentel-chat-render)
    (should (equal (agentel-chat-test-shown) "❯ "))))

(ert-deftest agentel-chat-shows-the-transcript-in-the-buffer-of-the-session ()
  (agentel-chat-test-with-session
    (with-temp-buffer
      (agentel-chat-test-count session 'c 1))
    (should (equal (agentel-chat-test-transcript) "count 1"))))

(ert-deftest agentel-chat-keeps-the-transcript-while-the-session-has-no-buffer ()
  (agentel-chat-test-with-session
    (kill-buffer buffer)
    (agentel-chat-test-chunk "agent_message_chunk" "Hello")
    (setq buffer (agentel-chat-open session :input t))
    (with-current-buffer buffer
      (should (equal (agentel-chat-test-transcript) "Hello"))
      (should (equal (agentel-chat-input) "")))))

(ert-deftest agentel-chat-shows-the-transcript-again-in-a-new-buffer ()
  (agentel-chat-test-with-session
    (agentel-chat-test-chunk "user_message_chunk" "hi")
    (agentel-chat-test-update '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
                                (title . "Read") (status . "completed")))
    (let ((shown (agentel-chat-test-transcript)))
      (kill-buffer buffer)
      (setq buffer (agentel-chat-open session :input t))
      (with-current-buffer buffer
        (should (equal (agentel-chat-test-transcript) shown))
        (agentel-chat-test-update '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
                                    (title . "Read again")))
        (should (string-match-p "Read again\\'" (agentel-chat-test-transcript)))))))

(ert-deftest agentel-chat-stops-following-the-transcript-in-another-mode ()
  (agentel-chat-test-with-session
    (fundamental-mode)
    (let ((text (buffer-string)))
      (agentel-conversation-note session "later")
      (should (equal (buffer-string) text)))))

(ert-deftest agentel-chat-open-shows-an-empty-input ()
  (agentel-chat-test-with-session
    (should (equal (agentel-chat-input) ""))
    (should (equal (agentel-chat-test-transcript) ""))))

(ert-deftest agentel-chat-input-start-is-where-the-input-begins ()
  (agentel-chat-test-with-session
    (goto-char (point-max))
    (insert "draft")
    (agentel-chat-test-chunk "agent_message_chunk" "Hello")
    (should (equal (buffer-substring-no-properties (agentel-chat-input-start) (point-max))
                   "draft"))))

(ert-deftest agentel-chat-input-start-is-nil-without-an-input ()
  (let* ((agentel-session--registry nil)
         (agentel-session-changed-functions nil)
         (buffer (agentel-chat-open (agentel-session-create))))
    (unwind-protect
        (with-current-buffer buffer
          (should-not (agentel-chat-input-start)))
      (kill-buffer buffer))))

(ert-deftest agentel-chat-hides-the-gap-before-the-prompt-until-something-is-said ()
  (agentel-chat-test-with-session
    (should (invisible-p (point-min)))
    (agentel-chat-test-chunk "agent_message_chunk" "Hello")
    (should-not (invisible-p (1- agentel-chat--input-start)))
    (should-not (text-property-any (point-min) (point-max) 'invisible t))))

(ert-deftest agentel-chat-streams-agent_message_chunks-into-one-message ()
  (agentel-chat-test-with-session
    (agentel-chat-test-chunk "agent_message_chunk" "Hello")
    (agentel-chat-test-chunk "agent_message_chunk" ", world")
    (should (equal (agentel-chat-test-transcript) "Hello, world"))))

(ert-deftest agentel-chat-keeps-the-input-while-the-agent-writes ()
  (agentel-chat-test-with-session
    (goto-char (point-max))
    (insert "draft\nsecond line")
    (agentel-chat-test-chunk "agent_message_chunk" "Hello")
    (should (equal (agentel-chat-input) "draft\nsecond line"))
    (should (equal (agentel-chat-test-transcript) "Hello"))))

(ert-deftest agentel-chat-scrolls-the-prompt-to-the-bottom-instead-of-recentering ()
  ;; Redisplay does not run in batch mode, so check the setting that
  ;; makes it scroll only as far as point.
  (agentel-chat-test-with-session
    (should (local-variable-p 'scroll-conservatively))
    (should (> scroll-conservatively 100))))

(ert-deftest agentel-chat-separates-thoughts-from-messages ()
  (agentel-chat-test-with-session
    (agentel-chat-test-chunk "agent_thought_chunk" "Hmm")
    (agentel-chat-test-chunk "agent_message_chunk" "Answer")
    (let ((text (agentel-chat-test-transcript)))
      (should (string-match-p "Hmm" text))
      (should (string-match-p "\n\nAnswer\\'" text)))))

(ert-deftest agentel-chat-shows-user-messages-with-a-marker ()
  (agentel-chat-test-with-session
    (agentel-chat-test-chunk "user_message_chunk" "What now?")
    (should (string-match-p "What now\\?" (agentel-chat-test-transcript)))))

(ert-deftest agentel-chat-collapses-tool-output-until-toggled ()
  (agentel-chat-test-with-session
    (agentel-chat-test-update
     '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
       (title . "Read README.org") (kind . "read") (status . "pending")))
    (agentel-chat-test-update
     '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
       (status . "completed")
       (content . [((type . "content")
                    (content . ((type . "text") (text . "file body"))))])))
    (should (string-match-p "Read README.org" (agentel-chat-test-transcript)))
    (should-not (string-match-p "file body" (agentel-chat-test-transcript)))
    (goto-char (point-min))
    (search-forward "Read README")
    (agentel-chat-toggle)
    (should (string-match-p "file body" (agentel-chat-test-transcript)))))

(defun agentel-chat-test-ret-on (text)
  "Run the command RET runs on the first TEXT of the transcript."
  (goto-char (point-min))
  (search-forward text)
  (goto-char (match-beginning 0))
  (call-interactively (keymap-lookup nil "RET" nil nil (point))))

(ert-deftest agentel-chat-ret-opens-the-line-a-tool-call-works-on ()
  (let ((file (make-temp-file "agentel-chat-test" nil nil "one\ntwo\nthree\n")))
    (unwind-protect
        (agentel-chat-test-with-session
          (agentel-chat-test-update
           `((sessionUpdate . "tool_call_update") (toolCallId . "t1")
             (title . "Read the file") (status . "completed")
             (locations . [((path . ,file) (line . 2))])))
          (save-window-excursion
            (agentel-chat-test-ret-on "Read the")
            (should (equal (buffer-file-name) file))
            (should (equal (thing-at-point 'line t) "two\n"))
            (kill-buffer)))
      (delete-file file))))

(ert-deftest agentel-chat-ret-opens-the-file-of-a-tool-call-without-a-line ()
  (let ((file (make-temp-file "agentel-chat-test" nil nil "one\ntwo\n")))
    (unwind-protect
        (agentel-chat-test-with-session
          (agentel-chat-test-update
           `((sessionUpdate . "tool_call_update") (toolCallId . "t1")
             (title . "Write the file") (status . "completed")
             (locations . [((path . ,file))])))
          (save-window-excursion
            (agentel-chat-test-ret-on "Write the")
            (should (equal (buffer-file-name) file))
            (kill-buffer)))
      (delete-file file))))

(ert-deftest agentel-chat-ret-on-a-tool-call-without-files-toggles-it ()
  (agentel-chat-test-with-session
    (agentel-chat-test-update
     '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
       (title . "ls") (status . "completed")
       (content . [((type . "content")
                    (content . ((type . "text") (text . "file body"))))])))
    (agentel-chat-test-ret-on "ls")
    (should (string-match-p "file body" (agentel-chat-test-transcript)))))

(ert-deftest agentel-chat-ret-on-a-missing-file-is-a-user-error ()
  (agentel-chat-test-with-session
    (agentel-chat-test-update
     '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
       (title . "Read gone") (status . "completed")
       (locations . [((path . "/nonexistent/agentel/gone") (line . 1))])))
    (should-error (agentel-chat-test-ret-on "Read gone") :type 'user-error)))

(ert-deftest agentel-chat-keeps-the-colors-of-a-diff-in-tool-output ()
  (agentel-chat-test-with-session
    (agentel-chat-test-update
     '((sessionUpdate . "tool_call_update") (toolCallId . "t1") (title . "Edit the file a")
       (status . "completed")
       (content . [((type . "diff") (path . "/tmp/a")
                    (patch . ((text . "--- /tmp/a\n+++ /tmp/a\n@@ -1 +1 @@\n-x\n+y\n"))))])))
    (goto-char (point-min))
    (search-forward "Edit the")
    (agentel-chat-toggle)
    (goto-char (point-min))
    (search-forward "+y")
    (should (memq 'diff-added (ensure-list (get-text-property (1- (point)) 'face))))))

(ert-deftest agentel-chat-keeps-a-long-tool-title-on-one-line-until-toggled ()
  (agentel-chat-test-with-session
    (agentel-chat-test-update
     '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
       (title . "cat <<'EOF' > notes.txt\nhello\nEOF") (status . "completed")))
    (should (string-match-p "\\`.*cat <<'EOF' > notes\\.txt…\\'"
                            (agentel-chat-test-transcript)))
    (goto-char (point-min))
    (search-forward "cat")
    (agentel-chat-toggle)
    (should (string-match-p "notes\\.txt\n +hello\n +EOF\\'"
                            (agentel-chat-test-transcript)))))

(ert-deftest agentel-chat-shows-why-a-tool-is-called-before-its-title ()
  (agentel-chat-test-with-session
    (agentel-chat-test-update
     '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
       (title . "rm -rf build") (status . "pending")
       (rawInput . ((command . "rm -rf build")
                    (description . "Remove the build directory")))))
    (should (string-match-p "\\`.*Remove the build directory — rm -rf build\\'"
                            (agentel-chat-test-transcript)))))

(ert-deftest agentel-chat-shows-a-reason-already-in-the-title-once ()
  (agentel-chat-test-with-session
    (agentel-chat-test-update
     '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
       (title . "Explore the repository") (status . "pending")
       (rawInput . ((description . "Explore the repository")))))
    (should (string-match-p "\\`[^—]*Explore the repository\\'"
                            (agentel-chat-test-transcript)))))

(ert-deftest agentel-chat-keeps-a-tool-on-one-line-whatever-the-reason-says ()
  (agentel-chat-test-with-session
    (agentel-chat-test-update
     '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
       (title . "make") (status . "pending")
       (rawInput . ((description . "Build\nand test")))))
    (should (string-match-p "\\`.*Build…\\'" (agentel-chat-test-transcript)))))

(ert-deftest agentel-chat-cannot-fold-a-short-tool-title-without-output ()
  (agentel-chat-test-with-session
    (agentel-chat-test-update
     '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
       (title . "ls") (status . "completed")))
    (goto-char (point-min))
    (search-forward "ls")
    (agentel-chat-toggle)
    (should (string-match-p "\\`.*ls\\'" (agentel-chat-test-transcript)))))

(ert-deftest agentel-chat-cannot-fold-a-tool-title-ending-in-a-newline ()
  (agentel-chat-test-with-session
    (agentel-chat-test-update
     '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
       (title . "ls\n") (status . "completed")))
    (should (string-match-p "\\`  ✓ ls\\'" (agentel-chat-test-transcript)))))

(ert-deftest agentel-chat-shows-a-tool-call-the-user-stopped ()
  (agentel-chat-test-with-session
    (agentel-chat-test-update
     '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
       (title . "sleep") (status . "cancelled")))
    (should (string-match-p "\\`  ⊘ sleep\\'" (agentel-chat-test-transcript)))))

(ert-deftest agentel-chat-shows-a-plan-told-as-text ()
  (agentel-chat-test-with-session
    (agentel-chat-test-update
     '((sessionUpdate . "plan_update")
       (plan . ((type . "markdown") (planId . "plan-mode")
                (content . "- Add a greeting\n- Test it")))))
    (should (equal (agentel-chat-test-transcript)
                   "Plan\n  - Add a greeting\n  - Test it"))))

(ert-deftest agentel-chat-marks-a-cancelled-plan-step ()
  (agentel-chat-test-with-session
    (agentel-chat-test-update
     '((sessionUpdate . "plan_update")
       (plan . ((type . "items") (planId . "todo")
                (entries . [((content . "Ship") (status . "cancelled"))])))))
    (should (equal (agentel-chat-test-transcript) "Plan\n  [~] Ship"))))

(ert-deftest agentel-chat-shows-a-paused-tool-call ()
  (agentel-chat-test-with-session
    (agentel-chat-test-update
     '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
       (title . "wait") (status . "paused")))
    (should (string-match-p "\\`  ⏸ wait\\'" (agentel-chat-test-transcript)))))

(ert-deftest agentel-chat-fits-a-tool-in-the-width-it-is-shown-in ()
  (let ((tool (agentel-store-model--make
               :type 'tool
               :data `((title . ,(make-string 100 ?t)) (status . done)))))
    (should (= (string-width (agentel-ui-view tool :width 20 :collapsed t)) 20))
    (should (= (string-width (agentel-ui-view tool :width 30 :collapsed t)) 30))))

(ert-deftest agentel-chat-shows-the-end-of-the-terminal-of-a-folded-running-tool ()
  (let ((agentel-chat-running-output-lines 2)
        (tool (agentel-store-model--make
               :type 'tool
               :data '((title . "make") (status . running)
                       (output . "one\ntwo\nthree\n") (terminal . t)))))
    (should (equal (substring-no-properties
                    (agentel-ui-view tool :width 80 :collapsed t))
                   "▸ ⟳ make\n    two\n    three"))))

(ert-deftest agentel-chat-shows-the-end-of-the-terminal-of-a-folded-pending-tool ()
  ;; claude-agent-acp keeps a Bash tool call pending while its output comes.
  (let ((agentel-chat-running-output-lines 1)
        (tool (agentel-store-model--make
               :type 'tool
               :data '((title . "make") (status . pending) (output . "one\ntwo")
                       (terminal . t)))))
    (should (equal (substring-no-properties
                    (agentel-ui-view tool :width 80 :collapsed t))
                   "▸ … make\n    two"))))

(ert-deftest agentel-chat-folds-a-pending-tool-whose-output-is-no-terminal ()
  ;; A file change waits for permission pending, its diff in the output.
  (let ((tool (agentel-store-model--make
               :type 'tool
               :data '((title . "Edit a") (status . pending)
                       (output . "--- a\n+++ a\n@@ -1 +1 @@\n-x\n+y")))))
    (should (equal (substring-no-properties
                    (agentel-ui-view tool :width 80 :collapsed t))
                   "▸ … Edit a"))))

(ert-deftest agentel-chat-folds-the-output-of-a-tool-that-ended ()
  (let ((tool (agentel-store-model--make
               :type 'tool
               :data '((title . "make") (status . done) (output . "built")
                       (terminal . t)))))
    (should (equal (substring-no-properties
                    (agentel-ui-view tool :width 80 :collapsed t))
                   "▸ ✓ make"))))

(ert-deftest agentel-chat-fits-a-folded-thought-in-the-width-it-is-shown-in ()
  (let ((thought (agentel-store-model--make
                  :type 'thought :data `((text . ,(make-string 100 ?h))))))
    (should (= (string-width (agentel-ui-view thought :width 20 :collapsed t)) 20))))

(ert-deftest agentel-chat-folds-stderr-to-its-latest-line ()
  (let ((stderr (agentel-store-model--make
                 :type 'stderr :data '((lines "Fetching inputs" "Building the shell")))))
    (should (equal (substring-no-properties
                    (agentel-ui-view stderr :width 80 :collapsed t))
                   "▸ Starting: Building the shell"))
    (should (string-match-p "Fetching inputs\n.*Building the shell"
                            (agentel-ui-view stderr :width 80 :collapsed nil)))))

(ert-deftest agentel-chat-unfolds-stderr-of-a-failed-start ()
  (let ((stderr (agentel-store-model--make
                 :type 'stderr
                 :data '((lines "Fetching inputs" "Refused") (failed . t)))))
    (should (string-match-p "Fetching inputs\n.*Refused"
                            (agentel-ui-view stderr :width 80 :collapsed t)))))

(ert-deftest agentel-chat-updating-an-old-tool-keeps-later-entries-intact ()
  (agentel-chat-test-with-session
    (agentel-chat-test-update
     '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
       (title . "Run tests") (kind . "execute") (status . "in_progress")))
    (agentel-chat-test-chunk "agent_message_chunk" "Meanwhile")
    (goto-char (point-min))
    (search-forward "Run")
    (agentel-chat-toggle)
    (agentel-chat-test-update
     '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
       (status . "completed")
       (content . [((type . "content")
                    (content . ((type . "text") (text . "ok 3 tests"))))])))
    (agentel-chat-test-chunk "agent_message_chunk" " done")
    (let ((text (agentel-chat-test-transcript)))
      (should (string-match-p "ok 3 tests\n\nMeanwhile done\\'" text)))))

(ert-deftest agentel-chat-updating-tools-in-any-order-keeps-each-in-place ()
  (agentel-chat-test-with-session
    (dolist (id '("t1" "t2" "t3"))
      (agentel-chat-test-update
       `((sessionUpdate . "tool_call_update") (toolCallId . ,id) (title . ,id))))
    (dolist (id '("t2" "t3" "t1"))
      (agentel-chat-test-update
       `((sessionUpdate . "tool_call_update") (toolCallId . ,id)
         (title . ,(concat id " again")))))
    (should (string-match-p "\\`.*t1 again\n\n.*t2 again\n\n.*t3 again\\'"
                            (agentel-chat-test-transcript)))))

(ert-deftest agentel-chat-shows-the-latest-plan ()
  (agentel-chat-test-with-session
    (agentel-chat-test-update
     '((sessionUpdate . "plan_update")
       (plan . ((planId . "todo") (type . "items")
                (entries . [((content . "Write tests") (status . "in_progress"))
                            ((content . "Implement") (status . "pending"))])))))
    (agentel-chat-test-update
     '((sessionUpdate . "plan_update")
       (plan . ((planId . "todo") (type . "items")
                (entries . [((content . "Write tests") (status . "completed"))
                            ((content . "Implement") (status . "in_progress"))])))))
    (let ((text (agentel-chat-test-transcript)))
      (should (= 1 (how-many "Write tests" (point-min) (point-max))))
      (should (string-match-p "\\[x\\] Write tests" text)))))

(ert-deftest agentel-chat-transcript-is-read-only ()
  (agentel-chat-test-with-session
    (agentel-chat-test-chunk "agent_message_chunk" "Hello")
    (goto-char (point-min))
    (should-error (insert "x") :type 'text-read-only)))

(ert-deftest agentel-chat-fits-summary-lines-again-when-the-window-widens ()
  (agentel-chat-test-with-session
    (save-window-excursion
      (delete-other-windows)
      (split-window-right 21)
      (set-window-buffer (selected-window) (current-buffer))
      (let ((agentel-ui--followers nil))
        (agentel-ui-follow-width #'agentel-chat--fit-width)
        (agentel-store-dispatch (agentel-session-store session) 'wide
                                'agentel-chat-test-wide (make-string 100 ?p))
        (agentel-chat-test-chunk "agent_message_chunk" (make-string 100 ?m))
        (agentel-chat-test-update
         `((sessionUpdate . "tool_call_update") (toolCallId . "t1")
           (title . ,(make-string 100 ?t)) (status . "completed")))
        (should-not (string-match-p "t\\{40\\}" (agentel-chat-test-transcript)))
        (delete-other-windows)
        (agentel-ui--check-widths)
        (should (string-match-p "t\\{40\\}" (agentel-chat-test-transcript)))
        (should (string-match-p "m\\{100\\}" (agentel-chat-test-transcript)))
        (should (string-match-p "p\\{40\\}" (agentel-chat-test-shown)))))))

(ert-deftest agentel-chat-formats-a-message-for-the-window-width ()
  (agentel-chat-test-with-session
    (save-window-excursion
      (delete-other-windows)
      (split-window-right 21)
      (set-window-buffer (selected-window) (current-buffer))
      (let ((agentel-ui--followers nil)
            (agentel-ui-max-line-width 10)
            (agentel-chat-format-message-function
             (lambda (text width)
               (propertize (format "%s %s" text width) 'agentel-ui-fits-width t))))
        (agentel-ui-follow-width #'agentel-chat--fit-width)
        (agentel-chat-test-chunk "agent_message_chunk" "Done.")
        (agentel-conversation-finish-message session)
        (should (string-search (format "Done. %d" (window-max-chars-per-line))
                               (agentel-chat-test-transcript)))
        (delete-other-windows)
        (agentel-ui--check-widths)
        (should (string-search (format "Done. %d" (window-max-chars-per-line))
                               (agentel-chat-test-transcript)))))))

(ert-deftest agentel-chat-keeps-the-transcript-before-the-input-in-an-unselected-window ()
  (agentel-chat-test-with-session
    (save-window-excursion
      (delete-other-windows)
      (set-window-buffer (split-window-right) (current-buffer))
      (agentel-chat-test-chunk "user_message_chunk" "hi")
      (agentel-chat-test-update
       '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
         (title . "Read") (status . "completed")))
      (should (string-match-p "Read" (agentel-chat-test-transcript)))
      (should (equal (agentel-chat-input) "")))))

(ert-deftest agentel-chat-notice-appears-in-transcript ()
  (agentel-chat-test-with-session
    (agentel-conversation-note session "Agent exited" 'error)
    (should (string-match-p "Agent exited" (agentel-chat-test-transcript)))))

(defun agentel-chat-test-shown ()
  "Return the text of the current buffer as shown, with overlay strings."
  (let ((text "") (pos (point-min)))
    (while (< pos (point-max))
      (dolist (overlay (overlays-at pos))
        (when (and (= (overlay-start overlay) pos) (overlay-get overlay 'before-string))
          (setq text (concat text (overlay-get overlay 'before-string)))))
      (unless (invisible-p pos)
        (setq text (concat text (string (char-after pos)))))
      (setq pos (1+ pos)))
    (substring-no-properties text)))

(agentel-store-define 'agentel-chat-test-last #'agentel-chat-test-text)
(agentel-ui-define-view 'agentel-chat-test-last
  (lambda (model _options) (agentel-store-model-data model))
  :pin 20)

(agentel-store-define 'agentel-chat-test-first #'agentel-chat-test-text)
(agentel-ui-define-view 'agentel-chat-test-first
  (lambda (model _options) (agentel-store-model-data model))
  :pin 10)

(agentel-store-define 'agentel-chat-test-wide #'agentel-chat-test-text)
(agentel-ui-define-view 'agentel-chat-test-wide
  (lambda (model options)
    (agentel-ui-one-line "" (agentel-store-model-data model) (plist-get options :width)))
  :pin 10)

(ert-deftest agentel-chat-pins-the-models-of-the-session-above-the-prompt ()
  (agentel-chat-test-with-session
    (let ((store (agentel-session-store session)))
      (agentel-chat-test-chunk "agent_message_chunk" "Hello")
      (agentel-store-dispatch store 'last 'agentel-chat-test-last "last")
      (agentel-store-dispatch store 'first 'agentel-chat-test-first nil)
      (should (equal (agentel-chat-test-shown) "Hello\n\nlast\n❯ "))
      (agentel-store-dispatch store 'first 'agentel-chat-test-first "one\ntwo")
      (should (equal (agentel-chat-test-shown) "Hello\n\none\ntwo\nlast\n❯ "))
      (agentel-chat-test-chunk "agent_message_chunk" " again")
      (agentel-chat-test-update '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
                                  (title . "Read")))
      (goto-char (point-max))
      (insert "typed")
      (should (string-suffix-p "\n\none\ntwo\nlast\n❯ typed" (agentel-chat-test-shown)))
      (agentel-chat--set-input "")
      (should (string-suffix-p "Read\n\none\ntwo\nlast\n❯ " (agentel-chat-test-shown))))))

(ert-deftest agentel-chat-pins-nothing-without-lines ()
  (agentel-chat-test-with-session
    (agentel-chat-test-chunk "agent_message_chunk" "Hello")
    (agentel-store-dispatch (agentel-session-store session) 'first
                            'agentel-chat-test-first nil)
    (should (equal (agentel-chat-test-shown) "Hello\n\n❯ "))))

(defun agentel-chat-test-text (message _data)
  "Return the data of a test model changed by MESSAGE, its text."
  message)

(agentel-store-define 'agentel-chat-test-late #'agentel-chat-test-text)
(agentel-ui-define-view 'agentel-chat-test-late
  (lambda (model _options) (agentel-store-model-data model))
  :header 20)

(agentel-store-define 'agentel-chat-test-early #'agentel-chat-test-text)
(agentel-ui-define-view 'agentel-chat-test-early
  (lambda (model _options) (agentel-store-model-data model))
  :header 10)

(ert-deftest agentel-chat-header-shows-the-models-of-the-session-in-order ()
  (agentel-chat-test-with-session
    (let ((store (agentel-session-store session)))
      (agentel-store-dispatch store 'late 'agentel-chat-test-late "ctx")
      (agentel-store-dispatch store 'early 'agentel-chat-test-early nil)
      (should (equal agentel-chat--header-line "💤 project  │  project  │  ctx"))
      (agentel-store-dispatch store 'early 'agentel-chat-test-early "model")
      (should (equal agentel-chat--header-line
                     "💤 project  │  project  │  model  │  ctx")))))

(ert-deftest agentel-chat-header-shows-a-session-before-it-starts ()
  (let* ((agentel-session--registry nil)
         (session (agentel-session-create :cwd "/tmp/project/"))
         (buffer (agentel-chat-open session :input t)))
    (unwind-protect
        (with-current-buffer buffer
          (should (equal agentel-chat--header-line "⏳ project  │  project")))
      (kill-buffer buffer))))

(ert-deftest agentel-chat-header-starts-with-the-state ()
  (agentel-chat-test-with-session
    (agentel-session-send session '(retitle "Fix things"))
    (should (string-prefix-p "💤 " agentel-chat--header-line))))

(ert-deftest agentel-chat-header-shows-that-the-session-waits ()
  (agentel-chat-test-with-session
    (let ((agentel-session-changed-functions (list #'agentel-chat--on-changed)))
      (agentel-chat-test-ask session "Allow?")
      (should (string-prefix-p "🙋 " agentel-chat--header-line))
      (agentel-conversation-send session "Allow?" 'agentel-chat-test-question '(answer))
      (should (string-prefix-p "💤 " agentel-chat--header-line)))))

(ert-deftest agentel-chat-header-shows-that-a-subagent-waits ()
  (agentel-chat-test-with-session
    (let ((agentel-session-changed-functions (list #'agentel-chat--on-changed))
          (child (agentel-session-create :parent session)))
      (agentel-chat-test-ask child "Allow?")
      (should (string-prefix-p "🙋 " agentel-chat--header-line)))))

(ert-deftest agentel-chat-header-shows-the-project-before-the-title ()
  (agentel-chat-test-with-session
    (agentel-session-send session '(retitle "Fix things"))
    (should (equal agentel-chat--header-line "💤 project  │  Fix things"))))

(ert-deftest agentel-chat-header-of-a-subagent-shows-the-project-of-its-parent ()
  (agentel-chat-test-with-session
    (setf (agentel-session-project session) "repo")
    (let* ((child (agentel-session-create :parent session :cwd "/tmp/project/"))
           (buffer (agentel-chat-open child)))
      (agentel-session-register child "c1")
      (agentel-session-send child '(retitle "Explore"))
      (unwind-protect
          (with-current-buffer buffer
            (should (equal agentel-chat--header-line "💤 repo  │  Explore")))
        (kill-buffer buffer)))))

(ert-deftest agentel-chat-header-line-escapes-percent-signs ()
  ;; `format-mode-line' renders nothing in batch mode, so check the
  ;; mode line format the :eval form produces instead.
  (agentel-chat-test-with-session
    (agentel-store-dispatch (agentel-session-store session) 'late
                            'agentel-chat-test-late "ctx 12%")
    (should (string-match-p "ctx 12%%\\'" (eval (cadr header-line-format) t)))))

(agentel-conversation-define 'agentel-chat-test-question
  (lambda (msg _data)
    (pcase msg
      (`(ask ,text) `((text . ,text) (waiting . t)))
      ('(answer) nil))))

(agentel-ui-define-view 'agentel-chat-test-question
  (lambda (item _options) (agentel-store-get item 'text)))

(defvar agentel-chat-test-answered nil
  "Texts of the questions answered, last first.")

(agentel-chat-define-answer 'agentel-chat-test-question
  (lambda (item) (push (agentel-store-get item 'text) agentel-chat-test-answered)))

(defun agentel-chat-test-ask (session text)
  "Ask the question TEXT in SESSION."
  (agentel-conversation-send session text 'agentel-chat-test-question `(ask ,text)))

(ert-deftest agentel-chat-answer-answers-the-oldest-question ()
  (agentel-chat-test-with-session
    (let ((agentel-chat-test-answered nil))
      (agentel-chat-test-ask session "first")
      (agentel-chat-test-ask session "second")
      (agentel-chat-answer)
      (should (equal agentel-chat-test-answered '("first"))))))

(ert-deftest agentel-chat-answer-skips-answered-questions ()
  (agentel-chat-test-with-session
    (let ((agentel-chat-test-answered nil))
      (agentel-chat-test-ask session "first")
      (agentel-conversation-send session "first" 'agentel-chat-test-question '(answer))
      (agentel-chat-test-ask session "second")
      (agentel-chat-answer)
      (should (equal agentel-chat-test-answered '("second"))))))

(ert-deftest agentel-chat-answer-answers-the-session-before-its-subagents ()
  (agentel-chat-test-with-session
    (let ((agentel-chat-test-answered nil)
          (child (agentel-session-create :parent session)))
      (agentel-chat-test-ask child "child")
      (agentel-chat-test-ask session "parent")
      (agentel-chat-answer)
      (should (equal agentel-chat-test-answered '("parent"))))))

(ert-deftest agentel-chat-answer-answers-a-subagent ()
  (agentel-chat-test-with-session
    (let ((agentel-chat-test-answered nil)
          (child (agentel-session-create :parent session)))
      (agentel-chat-test-ask child "child")
      (agentel-chat-answer)
      (should (equal agentel-chat-test-answered '("child"))))))

(ert-deftest agentel-chat-answer-without-questions-is-a-user-error ()
  (agentel-chat-test-with-session
    (should-error (agentel-chat-answer) :type 'user-error)))

(ert-deftest agentel-chat-ordered-completion-keeps-the-order ()
  (let ((table (agentel-chat-ordered-completion '("Yes" "No"))))
    (should (eq (completion-metadata-get
                 (completion-metadata "" table nil) 'display-sort-function)
                #'identity))
    (should (equal (all-completions "" table) '("Yes" "No")))))

(provide 'agentel-chat-test)
;;; agentel-chat-test.el ends here

(defun agentel-chat-test-fill-with-entries ()
  "Show a tool call with output, a thought and a tool call in this buffer."
  (agentel-chat-test-update
   '((sessionUpdate . "tool_call_update") (toolCallId . "t1")
     (title . "first tool") (status . "completed")
     (content . [((type . "content")
                  (content . ((type . "text") (text . "output body"))))])))
  (agentel-chat-test-chunk "agent_thought_chunk" "pondering")
  (agentel-chat-test-update
   '((sessionUpdate . "tool_call_update") (toolCallId . "t2")
     (title . "second tool") (status . "completed"))))

(defun agentel-chat-test-line-at-point ()
  "Return the line at point."
  (buffer-substring-no-properties (line-beginning-position) (line-end-position)))

(ert-deftest agentel-chat-sends-the-input-with-c-return ()
  (should (eq (keymap-lookup agentel-chat-mode-map "C-<return>") #'agentel-chat-send))
  (should (eq (keymap-lookup agentel-chat-mode-map "C-c C-c") #'agentel-chat-send)))

(ert-deftest agentel-chat-binds-n-and-p-on-entries ()
  (should (eq (keymap-lookup agentel-chat-entry-map "n") #'agentel-chat-next-entry))
  (should (eq (keymap-lookup agentel-chat-entry-map "p") #'agentel-chat-previous-entry)))

(ert-deftest agentel-chat-moves-between-foldable-entries ()
  (agentel-chat-test-with-session
    (agentel-chat-test-fill-with-entries)
    (goto-char (point-min))
    (agentel-chat-next-entry)
    (should (string-match-p "Thinking" (agentel-chat-test-line-at-point)))
    (should (bolp))
    (agentel-chat-next-entry)
    (should (string-match-p "second tool" (agentel-chat-test-line-at-point)))
    (agentel-chat-previous-entry)
    (should (string-match-p "Thinking" (agentel-chat-test-line-at-point)))
    (agentel-chat-previous-entry)
    (should (string-match-p "first tool" (agentel-chat-test-line-at-point)))))

(ert-deftest agentel-chat-moves-from-inside-an-unfolded-entry ()
  (agentel-chat-test-with-session
    (agentel-chat-test-fill-with-entries)
    (goto-char (point-min))
    (agentel-chat-toggle)
    (search-forward "output body")
    (agentel-chat-next-entry)
    (should (string-match-p "Thinking" (agentel-chat-test-line-at-point)))
    (end-of-line)
    (agentel-chat-previous-entry)
    (should (string-match-p "Thinking" (agentel-chat-test-line-at-point)))
    (agentel-chat-previous-entry)
    (should (= (point) (point-min)))
    (search-forward "output body")
    (agentel-chat-previous-entry)
    (should (= (point) (point-min)))))

(ert-deftest agentel-chat-stays-at-the-first-and-last-entry ()
  (agentel-chat-test-with-session
    (agentel-chat-test-fill-with-entries)
    (goto-char (point-min))
    (should-error (agentel-chat-previous-entry) :type 'user-error)
    (should (= (point) (point-min)))
    (search-forward "second tool")
    (let ((pos (point)))
      (should-error (agentel-chat-next-entry) :type 'user-error)
      (should (= (point) pos)))))
