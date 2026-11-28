;;; agentel-list-test.el --- Tests for agentel-list  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Shinnosuke Sawada-Dazai
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'agentel-list)
(require 'agentel-test-helper)

(defmacro agentel-list-test-with-sessions (&rest body)
  "Run BODY with a parent `parent', its child `child' and another `other'."
  (declare (indent 0))
  `(let ((agentel-session--registry nil)
         (agentel-list--store (agentel-store-create))
         (agentel-session-changed-functions (list #'agentel-list--on-changed)))
     (let* ((parent (agentel-session-create :cwd "/tmp/one/" :project "repo-one"))
            (other (agentel-session-create :cwd "/tmp/two/"))
            (child (agentel-session-create :parent parent :cwd "/tmp/one/")))
       (agentel-session-register parent "p")
       (agentel-session-register other "o")
       (agentel-session-register child "c")
       (agentel-session-send parent '(retitle "Fix things"))
       (agentel-session-send child '(retitle "Explore"))
       (agentel-chat-open parent :input t)
       (agentel-chat-open child)
       (agentel-chat-open other :input t)
       (unwind-protect
           (with-current-buffer (agentel-list-noselect)
             ,@body)
         (dolist (s (list parent child other))
           (kill-buffer (agentel-session-buffer s)))
         (kill-buffer agentel-list-buffer-name)))))

(defun agentel-list-test-after (&rest messages)
  "Return the data of the list after MESSAGES, starting with no session."
  (let (data)
    (dolist (message messages data)
      (setq data (agentel-list--update message data)))))

(defun agentel-list-test-seen (session &rest properties)
  "Return the message that SESSION was seen as PROPERTIES say."
  `(changed ,(append (list :session session :live t) properties)))

(ert-deftest agentel-list-update-marks-a-turn-that-ended-out-of-sight ()
  (should (equal (alist-get 'unread (agentel-list-test-after
                                     (agentel-list-test-seen 'a :in-turn t)
                                     (agentel-list-test-seen 'a :in-turn nil)))
                 '(a))))

(ert-deftest agentel-list-update-does-not-mark-a-turn-that-ended-in-sight ()
  (should-not (alist-get 'unread (agentel-list-test-after
                                  (agentel-list-test-seen 'a :in-turn t)
                                  (agentel-list-test-seen 'a :in-turn nil :shown t)))))

(ert-deftest agentel-list-update-does-not-mark-a-subagent ()
  (should-not (alist-get 'unread (agentel-list-test-after
                                  (agentel-list-test-seen 'c :in-turn t :parent 'p)
                                  (agentel-list-test-seen 'c :in-turn nil :parent 'p)))))

(ert-deftest agentel-list-update-does-not-mark-a-session-that-was-not-in-a-turn ()
  (should-not (alist-get 'unread (agentel-list-test-after
                                  (agentel-list-test-seen 'a :in-turn nil)
                                  (agentel-list-test-seen 'a :in-turn nil)))))

(ert-deftest agentel-list-update-unmarks-sessions-once-shown ()
  (should (equal (alist-get 'unread (agentel-list-test-after
                                     (agentel-list-test-seen 'a :in-turn t)
                                     (agentel-list-test-seen 'b :in-turn t)
                                     (agentel-list-test-seen 'a :in-turn nil)
                                     (agentel-list-test-seen 'b :in-turn nil)
                                     '(shown (a))))
                 '(b))))

(ert-deftest agentel-list-update-keeps-sessions-in-the-order-they-appeared ()
  (let ((data (agentel-list-test-after (agentel-list-test-seen 'a)
                                       (agentel-list-test-seen 'b)
                                       (agentel-list-test-seen 'a :in-turn t))))
    (should (equal (mapcar #'car (alist-get 'sessions data)) '(a b)))))

(ert-deftest agentel-list-update-forgets-a-removed-session ()
  (let ((data (agentel-list-test-after
               (agentel-list-test-seen 'a :in-turn t)
               (agentel-list-test-seen 'a :in-turn nil)
               '(changed (:session a :live nil)))))
    (should-not (alist-get 'sessions data))
    (should-not (alist-get 'unread data))))

(ert-deftest agentel-list-update-leaves-the-data-it-was-given-alone ()
  (let* ((before (agentel-list-test-after (agentel-list-test-seen 'a :in-turn t)))
         (copy (copy-tree before)))
    (agentel-list--update (agentel-list-test-seen 'a :in-turn nil) before)
    (agentel-list--update '(shown (a)) before)
    (should (equal before copy))))

(defun agentel-list-test-view (&rest messages)
  "Return the lines of the list after MESSAGES, starting with no session."
  (split-string (substring-no-properties
                 (agentel-ui-view (agentel-store-model--make
                                   :type 'agentel-list
                                   :data (apply #'agentel-list-test-after messages))))
                "\n" t))

(ert-deftest agentel-list-view-shows-subagents-below-their-session ()
  (should (equal (agentel-list-test-view
                  (agentel-list-test-seen 'p :state 'idle :project "repo" :name "Fix"
                                          :titled t)
                  (agentel-list-test-seen 'o :state 'running :project "two" :name "two")
                  (agentel-list-test-seen 'c :state 'idle :name "Explore" :parent 'p))
                 '("  💤 repo" "    Fix" "    └ 💤 Explore" "  🏃 two"))))

(ert-deftest agentel-list-view-shows-the-work-of-a-session-below-it ()
  (should (equal (agentel-list-test-view
                  (agentel-list-test-seen 'p :state 'idle :project "repo" :name "Fix"
                                          :titled t
                                          :work (list (list :title "Workflow: research"
                                                            :open #'ignore)))
                  (agentel-list-test-seen 'c :state 'idle :name "Explore" :parent 'p))
                 '("  💤 repo" "    Fix" "    └ ⚙ Workflow: research" "    └ 💤 Explore"))))

(ert-deftest agentel-list-opens-the-work-at-point ()
  (let* (opened
         (agentel-list-work-functions
          (list (lambda (session)
                  (when (equal (agentel-session-id session) "p")
                    (list (list :title "Workflow: research"
                                :open (lambda () (setq opened t)))))))))
    (agentel-list-test-with-sessions
      (agentel-session-changed parent)
      (agentel-list--render)
      (goto-char (point-min))
      (search-forward "Workflow: research")
      (agentel-list-visit)
      (should opened))))

(defun agentel-list-test-folded-view (folded &rest messages)
  "Return the lines of the list after MESSAGES with the sessions FOLDED."
  (let ((table (make-hash-table :test 'eq :weakness 'key)))
    (dolist (session folded)
      (puthash session t table))
    (split-string (substring-no-properties
                   (agentel-ui-view (agentel-store-model--make
                                     :type 'agentel-list
                                     :data (apply #'agentel-list-test-after messages))
                                    :folded table))
                  "\n" t)))

(ert-deftest agentel-list-view-hides-the-subagents-of-a-folded-session-and-counts-them ()
  (should (equal (agentel-list-test-folded-view
                  '(p)
                  (agentel-list-test-seen 'p :state 'idle :project "repo" :name "Fix"
                                          :titled t)
                  (agentel-list-test-seen 'c :state 'idle :name "Explore" :parent 'p)
                  (agentel-list-test-seen 'g :state 'idle :name "Dig" :parent 'c)
                  (agentel-list-test-seen 'o :state 'running :project "two" :name "two"))
                 '("  💤 ▸2 repo" "    Fix" "  🏃 two"))))

(ert-deftest agentel-list-view-folds-a-subagent-that-has-subagents ()
  (should (equal (agentel-list-test-folded-view
                  '(c)
                  (agentel-list-test-seen 'p :state 'idle :project "repo")
                  (agentel-list-test-seen 'c :state 'idle :name "Explore" :parent 'p)
                  (agentel-list-test-seen 'g :state 'idle :name "Dig" :parent 'c))
                 '("  💤 repo" "    └ 💤 ▸1 Explore"))))

(ert-deftest agentel-list-view-puts-waiting-then-unread-sessions-first ()
  (should (equal (agentel-list-test-view
                  (agentel-list-test-seen 'a :state 'idle :project "a")
                  (agentel-list-test-seen 'b :state 'running :project "b" :in-turn t)
                  (agentel-list-test-seen 'c :state 'waiting :project "c")
                  (agentel-list-test-seen 'b :state 'idle :project "b"))
                 '("  🙋 c" "● 💤 b" "  💤 a"))))

(ert-deftest agentel-list-view-puts-idle-sessions-before-the-others ()
  (should (equal (agentel-list-test-view
                  (agentel-list-test-seen 'r :state 'running :project "r")
                  (agentel-list-test-seen 'e :state 'exited :project "e")
                  (agentel-list-test-seen 'i :state 'idle :project "i"))
                 '("  💤 i" "  🏃 r" "  🔌 e"))))

(ert-deftest agentel-list-view-marks-each-line-with-its-session ()
  (let ((text (agentel-ui-view
               (agentel-store-model--make
                :type 'agentel-list
                :data (agentel-list-test-after
                       (agentel-list-test-seen 'p :state 'idle :project "repo"
                                               :name "Fix" :titled t))))))
    (should (eq (get-text-property 0 'agentel-list-session text) 'p))
    (should (eq (get-text-property (1- (length text)) 'agentel-list-session text) 'p))))

(defun agentel-list-test-lines ()
  "Return the lines of the list."
  (split-string (buffer-substring-no-properties (point-min) (point-max))
                "\n" t))

(ert-deftest agentel-list-shows-the-project-then-the-title-of-a-session ()
  (agentel-list-test-with-sessions
    (should (equal (agentel-list-test-lines)
                   '("  💤 repo-one" "    Fix things"
                     "    └ 💤 Explore"
                     "  💤 two")))))

(ert-deftest agentel-list-shows-the-directory-of-a-session-outside-a-project ()
  (agentel-list-test-with-sessions
    (agentel-session-send other '(retitle "Something"))
    (agentel-list--refresh)
    (should (equal (last (agentel-list-test-lines) 2)
                   '("  💤 two" "    Something")))))

(ert-deftest agentel-list-shows-when-a-subagent-waits-for-the-user ()
  (agentel-list-test-with-sessions
    (agentel-test-ask child)
    (agentel-list--refresh)
    (should (equal (agentel-list-test-lines)
                   '("  🙋 repo-one" "    Fix things"
                     "    └ 🙋 Explore"
                     "  💤 two")))))

(ert-deftest agentel-list-puts-sessions-waiting-for-the-user-first ()
  (agentel-list-test-with-sessions
    (agentel-test-ask other)
    (agentel-list--refresh)
    (should (equal (agentel-list-test-lines)
                   '("  🙋 two"
                     "  💤 repo-one" "    Fix things"
                     "    └ 💤 Explore")))))

(ert-deftest agentel-list-marks-a-session-whose-turn-ended-out-of-sight ()
  (agentel-list-test-with-sessions
    (agentel-session-send other '(start-turn))
    (agentel-session-send other '(finish-turn))
    (agentel-list--refresh)
    (should (equal (agentel-list-test-lines)
                   '("● 💤 two"
                     "  💤 repo-one" "    Fix things"
                     "    └ 💤 Explore")))))

(ert-deftest agentel-list-does-not-mark-a-session-whose-other-work-ended-out-of-sight ()
  (agentel-list-test-with-sessions
    (let* ((working t)
           (agentel-session-running-functions (list (lambda (_session) working))))
      (agentel-session-changed other)
      (setq working nil)
      (agentel-session-changed other))
    (agentel-list--refresh)
    (should (equal (car (last (agentel-list-test-lines))) "  💤 two"))))

(ert-deftest agentel-list-puts-waiting-sessions-before-unread-ones ()
  (agentel-list-test-with-sessions
    (agentel-session-send other '(start-turn))
    (agentel-session-send other '(finish-turn))
    (agentel-test-ask child)
    (agentel-list--refresh)
    (should (equal (car (agentel-list-test-lines)) "  🙋 repo-one"))))

(ert-deftest agentel-list-pending-is-the-waiting-then-the-unread-sessions ()
  (agentel-list-test-with-sessions
    (agentel-session-send other '(start-turn))
    (agentel-session-send other '(finish-turn))
    (agentel-test-ask child)
    (should (equal (agentel-list-pending) (list parent other)))))

(ert-deftest agentel-list-pending-puts-the-idle-sessions-last ()
  (agentel-list-test-with-sessions
    (agentel-test-ask other)
    (should (equal (agentel-list-pending) (list other parent)))))

(ert-deftest agentel-list-pending-leaves-out-sessions-at-work-or-ended ()
  (agentel-list-test-with-sessions
    (agentel-session-send parent '(start-turn))
    (agentel-session-send other '(end exited))
    (should-not (agentel-list-pending))))

(ert-deftest agentel-list-does-not-mark-a-session-whose-turn-ended-in-sight ()
  (agentel-list-test-with-sessions
    (save-window-excursion
      (switch-to-buffer (agentel-session-buffer other))
      (agentel-session-send other '(start-turn))
      (agentel-session-send other '(finish-turn)))
    (agentel-list--refresh)
    (should (equal (car (last (agentel-list-test-lines))) "  💤 two"))))

(ert-deftest agentel-list-does-not-mark-a-subagent ()
  (agentel-list-test-with-sessions
    (agentel-session-send child '(start-turn))
    (agentel-session-send child '(finish-turn))
    (agentel-list--refresh)
    (should-not (seq-some (lambda (line) (string-prefix-p "●" line))
                          (agentel-list-test-lines)))))

(ert-deftest agentel-list-unmarks-a-session-once-shown ()
  (agentel-list-test-with-sessions
    (agentel-session-send other '(start-turn))
    (agentel-session-send other '(finish-turn))
    (save-window-excursion
      (switch-to-buffer (agentel-session-buffer other))
      (agentel-list--forget-shown (selected-frame)))
    (agentel-list--refresh)
    (should (equal (car (last (agentel-list-test-lines))) "  💤 two"))))

(ert-deftest agentel-list-fits-a-narrow-window ()
  (agentel-list-test-with-sessions
    (should (<= (apply #'max (mapcar #'string-width (agentel-list-test-lines)))
                40))))

(ert-deftest agentel-list-keeps-point-on-its-session-across-refreshes ()
  (agentel-list-test-with-sessions
    (goto-char (point-min))
    (search-forward "two")
    (agentel-session-send parent '(start-turn))
    (agentel-list--refresh)
    (should (eq (agentel-list--session) other))))

(ert-deftest agentel-list-keeps-the-window-on-its-line-across-refreshes ()
  (agentel-list-test-with-sessions
    (let ((list-window (display-buffer (current-buffer))))
      (with-selected-window list-window
        (goto-char (point-min))
        (search-forward "Fix things"))
      (with-temp-buffer
        (agentel-session-send other '(start-turn))
        (agentel-list--refresh))
      (with-selected-window list-window
        (should (equal (buffer-substring-no-properties
                        (line-beginning-position) (line-end-position))
                       "    Fix things")))
      (delete-window list-window))))

(ert-deftest agentel-list-follows-changes ()
  (agentel-list-test-with-sessions
    (agentel-session-send other '(start-turn))
    (agentel-list--refresh)
    (goto-char (point-min))
    (should (search-forward "🏃 two" nil t))))

(ert-deftest agentel-list-stops-following-the-sessions-in-another-mode ()
  (agentel-list-test-with-sessions
    (should (memq #'agentel-list--schedule-refresh
                  (agentel-store-subscribers agentel-list--store)))
    (fundamental-mode)
    (should-not (memq #'agentel-list--schedule-refresh
                      (agentel-store-subscribers agentel-list--store)))))

(ert-deftest agentel-list-visits-the-session-on-its-title-line ()
  (agentel-list-test-with-sessions
    (goto-char (point-min))
    (search-forward "Fix things")
    (agentel-list-visit)
    (should (eq (window-buffer (selected-window)) (agentel-session-buffer parent)))))

(ert-deftest agentel-list-visits-the-session-at-point ()
  (agentel-list-test-with-sessions
    (goto-char (point-min))
    (search-forward "Explore")
    (agentel-list-visit)
    (should (eq (window-buffer (selected-window)) (agentel-session-buffer child)))))

(ert-deftest agentel-list-visits-a-session-whose-buffer-was-killed ()
  (agentel-list-test-with-sessions
    (kill-buffer (agentel-session-buffer child))
    (goto-char (point-min))
    (search-forward "Explore")
    (agentel-list-visit)
    (should (buffer-live-p (agentel-session-buffer child)))))

(defun agentel-list-test-line ()
  "Return the line at point."
  (buffer-substring-no-properties (line-beginning-position) (line-end-position)))

(ert-deftest agentel-list-moves-to-the-next-session-past-the-title-line ()
  (agentel-list-test-with-sessions
    (goto-char (point-min))
    (agentel-list-next)
    (should (bolp))
    (should (equal (agentel-list-test-line) "    └ 💤 Explore"))
    (agentel-list-next)
    (should (equal (agentel-list-test-line) "  💤 two"))))

(ert-deftest agentel-list-moves-to-the-first-line-of-the-previous-session ()
  (agentel-list-test-with-sessions
    (goto-char (point-min))
    (search-forward "two")
    (agentel-list-previous)
    (should (equal (agentel-list-test-line) "    └ 💤 Explore"))
    (agentel-list-previous)
    (should (bolp))
    (should (equal (agentel-list-test-line) "  💤 repo-one"))))

(ert-deftest agentel-list-moves-by-as-many-sessions-as-the-prefix ()
  (agentel-list-test-with-sessions
    (goto-char (point-min))
    (agentel-list-next 2)
    (should (equal (agentel-list-test-line) "  💤 two"))
    (agentel-list-next -2)
    (should (equal (agentel-list-test-line) "  💤 repo-one"))))

(ert-deftest agentel-list-stays-at-the-ends-of-the-list ()
  (agentel-list-test-with-sessions
    (goto-char (point-min))
    (agentel-list-previous)
    (should (equal (agentel-list-test-line) "  💤 repo-one"))
    (search-forward "two")
    (agentel-list-next)
    (should (equal (agentel-list-test-line) "  💤 two"))))

(ert-deftest agentel-list-binds-n-and-p-to-the-next-and-previous-session ()
  (should (eq (keymap-lookup agentel-list-mode-map "n") #'agentel-list-next))
  (should (eq (keymap-lookup agentel-list-mode-map "p") #'agentel-list-previous)))

(ert-deftest agentel-list-folds-and-unfolds-the-subagents-at-point ()
  (agentel-list-test-with-sessions
    (goto-char (point-min))
    (agentel-list-toggle)
    (should (equal (agentel-list-test-lines)
                   '("  💤 ▸1 repo-one" "    Fix things" "  💤 two")))
    (should (eq (agentel-list--session) parent))
    (agentel-list-toggle)
    (should (equal (agentel-list-test-lines)
                   '("  💤 repo-one" "    Fix things"
                     "    └ 💤 Explore"
                     "  💤 two")))))

(ert-deftest agentel-list-keeps-a-session-folded-across-refreshes ()
  (agentel-list-test-with-sessions
    (goto-char (point-min))
    (agentel-list-toggle)
    (agentel-session-send child '(start-turn))
    (agentel-list--refresh)
    (should (equal (agentel-list-test-lines)
                   '("  💤 ▸1 repo-one" "    Fix things" "  💤 two")))))

(ert-deftest agentel-list-view-shows-no-count-for-a-folded-session-without-subagents ()
  (should (equal (agentel-list-test-folded-view
                  '(p)
                  (agentel-list-test-seen 'p :state 'idle :project "repo"))
                 '("  💤 repo"))))

(ert-deftest agentel-list-unfolds-a-session-whose-subagents-are-gone ()
  (agentel-list-test-with-sessions
    (goto-char (point-min))
    (agentel-list-toggle)
    (agentel-list--send `(changed (:session ,child :live nil)))
    (agentel-list--render)
    (should (equal (agentel-list-test-lines)
                   '("  💤 repo-one" "    Fix things" "  💤 two")))
    (agentel-list-toggle)
    (should-not (gethash parent agentel-list--folded))))

(ert-deftest agentel-list-keeps-a-new-subagent-hidden-and-counts-it ()
  (agentel-list-test-with-sessions
    (goto-char (point-min))
    (agentel-list-toggle)
    (let ((new (agentel-session-create :parent parent :cwd "/tmp/one/")))
      (agentel-session-register new "n")
      (agentel-chat-open new)
      (unwind-protect
          (progn
            (agentel-list--refresh)
            (should (equal (agentel-list-test-lines)
                           '("  💤 ▸2 repo-one" "    Fix things" "  💤 two")))
            (should (eq (agentel-list--session) parent)))
        (kill-buffer (agentel-session-buffer new))))))

(ert-deftest agentel-list-shows-a-folded-session-waiting-for-a-subagent-first ()
  (agentel-list-test-with-sessions
    (goto-char (point-min))
    (agentel-list-toggle)
    (agentel-test-ask child)
    (agentel-list--refresh)
    (should (equal (agentel-list-test-lines)
                   '("  🙋 ▸1 repo-one" "    Fix things" "  💤 two")))))

(ert-deftest agentel-list-does-nothing-to-fold-a-session-without-subagents ()
  (agentel-list-test-with-sessions
    (goto-char (point-min))
    (search-forward "two")
    (let ((lines (agentel-list-test-lines)))
      (agentel-list-toggle)
      (should (equal (agentel-list-test-lines) lines))
      (should (eq (agentel-list--session) other)))))

(ert-deftest agentel-list-binds-tab-to-fold-a-session ()
  (should (eq (keymap-lookup agentel-list-mode-map "TAB") #'agentel-list-toggle)))

(defun agentel-list-test-window ()
  "Return the window showing the list, or nil."
  (get-buffer-window agentel-list-buffer-name))

(ert-deftest agentel-list-opens-in-a-side-window-and-moves-to-it ()
  (agentel-list-test-with-sessions
    (save-window-excursion
      (switch-to-buffer (agentel-session-buffer parent))
      (agentel-list)
      (let ((window (agentel-list-test-window)))
        (should (eq (selected-window) window))
        (should (eq (window-parameter window 'window-side) agentel-list-side))
        (should (window-parameter window 'no-other-window))))))

(ert-deftest agentel-list-moves-to-the-list-already-shown ()
  (agentel-list-test-with-sessions
    (save-window-excursion
      (switch-to-buffer (agentel-session-buffer parent))
      (agentel-list)
      (other-window -1 t)
      (let ((windows (length (window-list))))
        (agentel-list)
        (should (eq (selected-window) (agentel-list-test-window)))
        (should (= (length (window-list)) windows))))))

(ert-deftest agentel-list-closes-the-list-from-inside ()
  (agentel-list-test-with-sessions
    (save-window-excursion
      (switch-to-buffer (agentel-session-buffer parent))
      (agentel-list)
      (agentel-list)
      (should-not (agentel-list-test-window))
      (should (eq (window-buffer (selected-window)) (agentel-session-buffer parent))))))

(ert-deftest agentel-list-stays-when-a-session-is-visited ()
  (agentel-list-test-with-sessions
    (save-window-excursion
      (switch-to-buffer (agentel-session-buffer parent))
      (agentel-list)
      (goto-char (point-min))
      (search-forward "two")
      (agentel-list-visit)
      (should (eq (window-buffer (selected-window)) (agentel-session-buffer other)))
      (should (agentel-list-test-window)))))

(ert-deftest agentel-list-stays-when-other-windows-are-deleted ()
  (agentel-list-test-with-sessions
    (save-window-excursion
      (switch-to-buffer (agentel-session-buffer parent))
      (agentel-list)
      (other-window -1 t)
      (delete-other-windows)
      (should (agentel-list-test-window)))))

(ert-deftest agentel-list-does-not-stop-a-subagent-alone ()
  (agentel-list-test-with-sessions
    (goto-char (point-min))
    (search-forward "Explore")
    (should-error (agentel-list-kill) :type 'user-error)))

(ert-deftest agentel-list-rejects-an-unknown-message ()
  (should-error (agentel-list--update '(forget) nil)
                :type 'agentel-store-unknown-message))

(provide 'agentel-list-test)
;;; agentel-list-test.el ends here
