;;; agentel-list.el --- List of running sessions for agentel  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Shinnosuke Sawada-Dazai
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `agentel-list' shows every running session with its subagents below
;; it and whether it works or waits for the user, like the session
;; sidebar of GUI agent apps.  A session takes two lines, its state
;; with its project and then its title, so the list stays readable in a
;; narrow window.  Sessions waiting for the user come first, then the
;; unread ones, marked with a dot: those whose turn ended while their
;; buffer was out of sight, until it is shown again.  The idle sessions
;; follow, free for the user's next prompt.  The list stays
;; open in a side window until closed with the same command, and
;; `other-window' passes over it.
;;
;; The list is one model of `agentel-ui'.  Hooks send it what they see
;; of a session whenever the session changes, so its view depends on
;; nothing else, and the buffer draws the view again soon after the
;; model changes.  `agentel-list-toggle' folds the subagents of a
;; session into a count; the buffer keeps which are folded, not the model.
;;
;; Features list the work of a session that is no session of its own,
;; such as work in the background, through `agentel-list-work-functions'.
;; It shows below the session, and visiting it opens it.

;;; Code:

(require 'agentel-session)
(require 'agentel-chat)
(require 'agentel-store)
(require 'agentel-ui)

(defconst agentel-list-buffer-name "*agentel sessions*"
  "Name of the session list buffer.")

(defcustom agentel-list-side 'left
  "Side of the frame where `agentel-list' shows the list."
  :type '(choice (const left) (const right))
  :group 'agentel)

(defcustom agentel-list-width 40
  "Width of the window of `agentel-list'."
  :type 'natnum
  :group 'agentel)

(defface agentel-list-unread-face
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face of the mark of unread sessions."
  :group 'agentel)

(defface agentel-list-title-face
  '((t :inherit shadow))
  "Face of the title line of a session."
  :group 'agentel)

(defvar-local agentel-list--folded nil
  "Hash table of the sessions whose subagents the list hides.
Its keys are weak, so the table does not grow with the sessions gone.")

(defvar agentel-list--refresh-timer nil
  "Timer that refreshes the list after sessions changed.")

(defvar agentel-list-work-functions nil
  "Abnormal hook returning the work of a session shown below it.
Each function is called with the session and returns a list of
plists, each with the :title of a work and an :open function that
shows it, called without arguments.")

(defun agentel-list--shown-p (session)
  "Return non-nil when the buffer of SESSION is in a visible window."
  (when-let* ((buffer (agentel-session-buffer session)))
    (get-buffer-window buffer 'visible)))

;;;; Model

(defun agentel-list--see (sessions seen)
  "Return SESSIONS with SEEN in place of what was seen of its session.
A session no longer live is left out, and a new one goes last."
  (let ((session (plist-get seen :session)))
    (cond ((not (plist-get seen :live))
           (seq-remove (lambda (entry) (eq (car entry) session)) sessions))
          ((assq session sessions)
           (mapcar (lambda (entry)
                     (if (eq (car entry) session) (cons session seen) entry))
                   sessions))
          (t (append sessions (list (cons session seen)))))))

(defun agentel-list--ended-out-of-sight-p (before seen)
  "Return non-nil if the turn of a top-level session ended out of sight.
BEFORE and SEEN are what was seen of it before and now."
  (and (plist-get seen :live)
       (plist-get before :in-turn)
       (not (plist-get seen :in-turn))
       (not (plist-get seen :parent))
       (not (plist-get seen :shown))))

(defun agentel-list--update (message data)
  "Return the DATA of the list changed by MESSAGE.
DATA has the sessions, each with what was seen of it last, oldest
first, and the unread sessions: top-level ones whose turn ended while
their buffer was out of sight, until they are shown again."
  (let-alist data
    (pcase message
      (`(changed ,seen)
       (let ((session (plist-get seen :session)))
         `((sessions . ,(agentel-list--see .sessions seen))
           (unread . ,(cond ((not (plist-get seen :live)) (remq session .unread))
                            ((and (agentel-list--ended-out-of-sight-p
                                   (alist-get session .sessions) seen)
                                  (not (memq session .unread)))
                             (cons session .unread))
                            (t .unread))))))
      (`(shown ,sessions)
       `((sessions . ,.sessions)
         (unread . ,(seq-remove (lambda (session) (memq session sessions))
                                .unread))))
      (_ (agentel-store-reject message)))))

(defun agentel-list--children (session sessions)
  "Return the entries of SESSIONS that are subagents of SESSION."
  (seq-filter (lambda (entry) (eq (plist-get (cdr entry) :parent) session))
              sessions))

(defun agentel-list--descendant-count (session sessions)
  "Return how many subagents SESSION has in SESSIONS, at any depth."
  (let ((children (agentel-list--children session sessions)))
    (+ (length children)
       (apply #'+ (mapcar (lambda (entry)
                            (agentel-list--descendant-count (car entry) sessions))
                          children)))))

(defun agentel-list--folded-p (session sessions folded)
  "Return non-nil if SESSION hides its subagents in SESSIONS.
FOLDED is the hash table of the sessions that are folded.  A session
without subagents shows none to hide."
  (and (gethash session folded)
       (agentel-list--children session sessions)))

(defun agentel-list--state (session seen sessions folded)
  "Return the state of SESSION, with the count of the subagents it hides.
SEEN is what was seen of SESSION, SESSIONS are all the sessions and
FOLDED those folded.  The result ends with a space."
  (concat (agentel-ui-state (plist-get seen :state)) " "
          (if (agentel-list--folded-p session sessions folded)
              (format "▸%d " (agentel-list--descendant-count session sessions))
            "")))

(defun agentel-list--session-lines (session seen sessions unread depth folded)
  "Return the lines of SESSION and its subagents indented by DEPTH.
SEEN is what was seen of SESSION, SESSIONS and UNREAD are those of the
data of the list.  A session in the hash table FOLDED hides its
subagents and shows how many there are after its state.  Each session
leads with its state, which is short and would be cut off at the end of
a long line in a narrow window.  A top-level session shows its project,
or its directory outside of one, and then its title; a subagent has no
project of its own and shows only its title."
  (concat
   (propertize
    (concat (if (memq session unread)
                (propertize "●" 'face 'agentel-list-unread-face)
              " ")
            " "
            (if (> depth 0)
                (concat (make-string (* 2 depth) ?\s) "└ "
                        (agentel-list--state session seen sessions folded)
                        (plist-get seen :name) "\n")
              (concat (agentel-list--state session seen sessions folded)
                      (plist-get seen :project) "\n"
                      (if (plist-get seen :titled)
                          (concat "    " (propertize (plist-get seen :name)
                                                     'face 'agentel-list-title-face)
                                  "\n")
                        ""))))
    'agentel-list-session session)
   (mapconcat (lambda (work)
                (propertize
                 (concat "  " (make-string (* 2 (1+ depth)) ?\s) "└ ⚙ "
                         (plist-get work :title) "\n")
                 'agentel-list-session session
                 'agentel-list-open (plist-get work :open)))
              (plist-get seen :work)
              "")
   (if (agentel-list--folded-p session sessions folded)
       ""
     (mapconcat (pcase-lambda (`(,child . ,seen))
                  (agentel-list--session-lines child seen sessions unread
                                               (1+ depth) folded))
                (agentel-list--children session sessions)
                ""))))

(defun agentel-list--rank (session seen unread)
  "Return where SESSION goes in the list, lower first.
SEEN is what was seen of it and UNREAD the unread sessions.  Those
that need the user rank below 3: waiting, unread, then idle."
  (cond ((eq (plist-get seen :state) 'waiting) 0)
        ((memq session unread) 1)
        ((eq (plist-get seen :state) 'idle) 2)
        (t 3)))

(defun agentel-list--ranked (data)
  "Return the top-level entries of the list DATA in the order shown.
Each entry is (SESSION . SEEN) with its rank, lower first, and
sessions within a rank oldest first."
  (let-alist data
    (seq-sort-by #'cadr #'<
                 (mapcar (pcase-lambda (`(,session . ,seen))
                           (list session (agentel-list--rank session seen .unread) seen))
                         (seq-remove (lambda (entry) (plist-get (cdr entry) :parent))
                                     .sessions)))))

(defun agentel-list--view (model options)
  "Return the text of the list MODEL shown with the plist OPTIONS.
The option `:folded' is a hash table of the sessions hiding their
subagents.  Sessions waiting for the user come first, then the unread ones,
then the idle ones, oldest first within a rank."
  (let ((folded (or (plist-get options :folded)
                    (make-hash-table :test 'eq)))
        (data (agentel-store-model-data model)))
    (let-alist data
      (mapconcat (pcase-lambda (`(,session ,_rank ,seen))
                   (agentel-list--session-lines session seen .sessions .unread 0
                                                folded))
                 (agentel-list--ranked data)
                 ""))))

(agentel-store-define 'agentel-list #'agentel-list--update)
(agentel-ui-define-view 'agentel-list #'agentel-list--view)

(defvar agentel-list--store (agentel-store-create)
  "Store of the list, whose one model is under the key `sessions'.")

(defun agentel-list--data (key)
  "Return the value the data of the list has under KEY."
  (when-let* ((model (agentel-store-find agentel-list--store 'sessions)))
    (agentel-store-get model key)))

(defun agentel-list-pending ()
  "Return the top-level sessions that need the user, in the order listed.
Those waiting for an answer come first, then the unread ones, then
the idle ones free for a prompt."
  (when-let* ((model (agentel-store-find agentel-list--store 'sessions)))
    (seq-keep (pcase-lambda (`(,session ,rank ,_seen))
                (and (< rank 3) session))
              (agentel-list--ranked (agentel-store-model-data model)))))

(defun agentel-list--send (message)
  "Send MESSAGE to the model of the list."
  (agentel-store-dispatch agentel-list--store 'sessions 'agentel-list message))

(defun agentel-list--on-changed (session)
  "Tell the list what is seen of SESSION now that it changed."
  (agentel-list--send
   `(changed (:session ,session
                       :live ,(and (memq session (agentel-session-list)) t)
                       :parent ,(agentel-session-parent session)
                       :in-turn ,(and (agentel-session-in-turn session)
                                      (not (agentel-session-ended session)))
                       :shown ,(and (agentel-list--shown-p session) t)
                       :state ,(agentel-session-state session)
                       :project ,(agentel-session-project-name session)
                       :name ,(agentel-session-name session)
                       :titled ,(and (agentel-session-title session) t)
                       :work ,(apply #'append
                                     (mapcar (lambda (function) (funcall function session))
                                             agentel-list-work-functions))))))

(defun agentel-list--forget-shown (_frame)
  "Tell the list which of the unread sessions are now shown."
  (when-let* ((seen (seq-filter #'agentel-list--shown-p
                                (agentel-list--data 'unread))))
    (agentel-list--send `(shown ,seen))))

;;;; Buffer

(defun agentel-list--position (pos)
  "Return where POS is as (SESSION LINE COLUMN).
LINE counts the lines from the first one of SESSION."
  (save-excursion
    (goto-char pos)
    (let ((session (get-text-property (point) 'agentel-list-session)))
      (list session
            (if session
                (count-lines (text-property-any (point-min) (point-max)
                                                'agentel-list-session session)
                             (line-beginning-position))
              0)
            (current-column)))))

(defun agentel-list--goto (position)
  "Move point to POSITION returned by `agentel-list--position'."
  (pcase-let ((`(,session ,line ,column) position))
    (goto-char (or (and session
                        (text-property-any (point-min) (point-max)
                                           'agentel-list-session session))
                   (point-min)))
    (when (and session (zerop (forward-line line)))
      (unless (eq (get-text-property (point) 'agentel-list-session) session)
        (forward-line -1)))
    (move-to-column column)
    (point)))

(defun agentel-list--render ()
  "Redraw the list in the current buffer.
Point and the point of every window showing the list stay on the line
of the same session, since the lines are drawn again from scratch."
  (let ((point (agentel-list--position (point)))
        (windows (mapcar (lambda (w) (cons w (agentel-list--position (window-point w))))
                         (get-buffer-window-list nil nil t)))
        (inhibit-read-only t))
    (erase-buffer)
    (when-let* ((model (agentel-store-find agentel-list--store 'sessions)))
      (insert (agentel-ui-view model :folded agentel-list--folded)))
    (pcase-dolist (`(,window . ,position) windows)
      (set-window-point window (agentel-list--goto position)))
    (agentel-list--goto point)))

(defun agentel-list--refresh ()
  "Redraw the session list if it is open."
  (setq agentel-list--refresh-timer nil)
  (when-let* ((buffer (get-buffer agentel-list-buffer-name)))
    (with-current-buffer buffer
      (agentel-list--render))))

(defun agentel-list--schedule-refresh (&rest _)
  "Redraw the session list soon, once for many changes."
  (when (and (get-buffer agentel-list-buffer-name)
             (not agentel-list--refresh-timer))
    (setq agentel-list--refresh-timer
          (run-with-idle-timer 0.1 nil #'agentel-list--refresh))))

(defun agentel-list--session ()
  "Return the session of the row at point."
  (or (get-text-property (point) 'agentel-list-session)
      (user-error "No session on this line")))

(defun agentel-list-next (&optional n)
  "Move to the first line of the Nth next session.
With a negative N, move to the previous ones.  Point stays at the
ends of the list."
  (interactive "p")
  (setq n (or n 1))
  (if (< n 0)
      (agentel-list-previous (- n))
    (dotimes (_ n)
      (let ((next (next-single-property-change (point) 'agentel-list-session)))
        (when (and next (get-text-property next 'agentel-list-session))
          (goto-char next))))))

(defun agentel-list-previous (&optional n)
  "Move to the first line of the Nth previous session.
With a negative N, move to the next ones.  Point stays at the ends
of the list."
  (interactive "p")
  (setq n (or n 1))
  (if (< n 0)
      (agentel-list-next (- n))
    (dotimes (_ n)
      (let ((start (previous-single-property-change
                    (min (1+ (point)) (point-max)) 'agentel-list-session
                    nil (point-min))))
        (goto-char (if (> start (point-min))
                       (previous-single-property-change
                        start 'agentel-list-session nil (point-min))
                     start))))))

(defun agentel-list-toggle ()
  "Hide or show the subagents of the session at point.
Do nothing if the session has none and is not folded."
  (interactive)
  (let ((session (agentel-list--session)))
    (cond ((gethash session agentel-list--folded)
           (remhash session agentel-list--folded)
           (agentel-list--render))
          ((agentel-list--children session (agentel-list--data 'sessions))
           (puthash session t agentel-list--folded)
           (agentel-list--render)))))

(defun agentel-list-visit ()
  "Show the buffer of the session at point, or open the work at point."
  (interactive)
  (if-let* ((open (get-text-property (point) 'agentel-list-open)))
      (funcall open)
    (pop-to-buffer (agentel-chat-buffer (agentel-list--session)))))

(defun agentel-list-answer ()
  "Answer the oldest question of the session at point."
  (interactive)
  (with-current-buffer (agentel-chat-buffer (agentel-list--session))
    (agentel-chat-answer)))

(defun agentel-list-cancel ()
  "Stop the current turn of the session at point."
  (interactive)
  (with-current-buffer (agentel-chat-buffer (agentel-list--session))
    (agentel-chat-cancel)))

(defun agentel-list-kill ()
  "Stop the session at point and kill its buffer."
  (interactive)
  (let ((session (agentel-list--session)))
    (when (agentel-session-parent session)
      (user-error "A subagent stops with the session that started it"))
    (when (yes-or-no-p (format "Stop %s? " (agentel-session-name session)))
      (kill-buffer (agentel-session-buffer session))
      (agentel-list--refresh))))

(defvar-keymap agentel-list-mode-map
  :doc "Keymap of `agentel-list-mode'."
  :parent special-mode-map
  "RET" #'agentel-list-visit
  "TAB" #'agentel-list-toggle
  "n" #'agentel-list-next
  "p" #'agentel-list-previous
  "a" #'agentel-list-answer
  "c" #'agentel-list-cancel
  "k" #'agentel-list-kill)

(define-derived-mode agentel-list-mode special-mode "agentel sessions"
  "Major mode listing agentel sessions."
  (setq truncate-lines t)
  (setq agentel-list--folded (make-hash-table :test 'eq :weakness 'key))
  (let* ((store agentel-list--store)
         (unsubscribe (lambda ()
                        (agentel-store-unsubscribe store #'agentel-list--schedule-refresh))))
    (funcall unsubscribe)
    (agentel-store-subscribe store #'agentel-list--schedule-refresh)
    (add-hook 'change-major-mode-hook unsubscribe nil t)
    (add-hook 'kill-buffer-hook unsubscribe nil t))
  (setq-local revert-buffer-function
              (lambda (&rest _) (agentel-list--render))))

(defun agentel-list-noselect ()
  "Return the session list buffer, creating it if needed."
  (let ((buffer (get-buffer-create agentel-list-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'agentel-list-mode)
        (agentel-list-mode))
      (agentel-list--render))
    buffer))

;;;###autoload
(defun agentel-list ()
  "Show the running agent sessions in a side window and move to it.
When point is already in the list, close it instead.  The window
stays through `delete-other-windows' and `other-window' skips it, so
this command is the way in and out of it."
  (interactive)
  (let ((window (get-buffer-window agentel-list-buffer-name)))
    (cond ((and window (eq window (selected-window)))
           (delete-window window))
          (window (select-window window))
          (t (select-window
              (display-buffer-in-side-window
               (agentel-list-noselect)
               `((side . ,agentel-list-side)
                 (window-width . ,agentel-list-width)
                 (window-parameters (no-other-window . t)
                                    (no-delete-other-windows . t)))))))))

(keymap-set agentel-chat-mode-map "C-c C-l" #'agentel-list)
(add-hook 'agentel-session-changed-functions #'agentel-list--on-changed)
(add-hook 'window-buffer-change-functions #'agentel-list--forget-shown)

(provide 'agentel-list)
;;; agentel-list.el ends here
