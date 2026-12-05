;;; agentel-conversation.el --- Conversations of agentel sessions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Shinnosuke Sawada-Dazai
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The conversation of a session is what was said and done in it, in
;; order: prompts, messages and thoughts of the agent, tool calls, the
;; plan and notes such as why a turn ended.  It is built here from the
;; `session/update' notifications and knows nothing of how it is shown;
;; buffers subscribe to it and draw it their own way.
;;
;; Each item is a model of `agentel-store'.  Features add items of their
;; own types, such as permission requests, with
;; `agentel-conversation-define' and `agentel-conversation-send'.

;;; Code:

(require 'subr-x)
(require 'agentel-session)
(require 'agentel-store)
(require 'agentel-diff)

(defun agentel-conversation-define (type update)
  "Let the conversation hold items of TYPE, changed by UPDATE.
UPDATE is a function taking a message and the data alist of an item,
nil for a new one, and returning its new data."
  (declare (indent 1))
  (agentel-store-define type update))

(defun agentel-conversation--finish-previous (store item)
  "Mark the agent message before ITEM, the last one of STORE, as complete."
  (let ((previous (agentel-store-last store 1)))
    (when (and previous (eq (agentel-store-model-type previous) 'agent)
               (not (agentel-store-get previous 'finished)))
      (agentel-store-update store previous '(finish)))
    item))

(defun agentel-conversation--store (session)
  "Return the store of the conversation of SESSION."
  (or (agentel-session-data session 'conversation)
      (let ((store (agentel-store-create)))
        ;; A message ends when anything else is said after it.
        (agentel-store-subscribe
         store (lambda (item added)
                 (when added (agentel-conversation--finish-previous store item))))
        ;; Making the store changes nothing shown, so listeners are not told.
        (setf (alist-get 'conversation (agentel-session-alist session)) store))))

(defun agentel-conversation-send (session key type message)
  "Send MESSAGE to the item of TYPE under KEY in the conversation of SESSION.
Without such an item, one is added to the end, so a nil KEY adds one
every time.  Return the item.

An item whose data has `waiting' waits for the user to answer it, and
the session waits while it does."
  (let* ((store (agentel-conversation--store session))
         (before (and key (agentel-store-find store key)))
         (was-waiting (and before (agentel-store-get before 'waiting) t))
         (item (agentel-store-dispatch store key type message)))
    (unless (eq was-waiting (and (agentel-store-get item 'waiting) t))
      (agentel-session-waiting-changed session))
    item))

(defun agentel-conversation--waiting-p (session)
  "Return non-nil if an item of the conversation of SESSION waits for an answer."
  (when-let* ((store (agentel-session-data session 'conversation)))
    (agentel-store-find-if store (lambda (item) (agentel-store-get item 'waiting)))))

(add-hook 'agentel-session-waiting-functions #'agentel-conversation--waiting-p)

(defun agentel-conversation-items (session)
  "Return the items of the conversation of SESSION, oldest first."
  (agentel-store-models (agentel-conversation--store session)))

(defun agentel-conversation-find (session key)
  "Return the item under KEY in the conversation of SESSION."
  (agentel-store-find (agentel-conversation--store session) key))

(defun agentel-conversation-subscribe (session function)
  "Call FUNCTION whenever an item of the conversation of SESSION changes.
It is called with the item and non-nil when the item was added."
  (agentel-store-subscribe (agentel-conversation--store session) function))

(defun agentel-conversation-unsubscribe (session function)
  "Stop calling FUNCTION for the changes of the conversation of SESSION."
  (agentel-store-unsubscribe (agentel-conversation--store session) function))

;;;; Items

(defun agentel-conversation--update-text (message data)
  "Return the DATA of a text message changed by MESSAGE."
  (pcase message
    (`(chunk ,text) `((text . ,(concat (alist-get 'text data) text))))
    ('(finish) `((text . ,(alist-get 'text data)) (finished . t)))
    (_ (agentel-store-reject message))))

(dolist (type '(user agent thought))
  (agentel-conversation-define type #'agentel-conversation--update-text))

(dolist (type '(notice error stop))
  (agentel-conversation-define type
    (lambda (message _data)
      (pcase message
        (`(show ,text) `((text . ,text)))
        (_ (agentel-store-reject message))))))

(agentel-conversation-define 'stderr
  (lambda (message data)
    (pcase message
      (`(lines ,lines) `((lines . ,(append (alist-get 'lines data) lines))))
      ('(fail) `((lines . ,(alist-get 'lines data)) (failed . t)))
      (_ (agentel-store-reject message)))))

(defun agentel-conversation--update-tool (message data)
  "Return the DATA of a tool call changed by MESSAGE.
The message carries the fields it changes: `title', `why' the agent
calls it, `status', one of `pending', `running', `done', `failed',
`cancelled' and `paused', `output' as text, `terminal', non-nil
when the output is that of a terminal, and `locations', the files it
works on as a list of (PATH . LINE) with LINE counting from 1 or nil."
  (pcase message
    (`(update ,fields)
     (dolist (field fields data)
       (setf (alist-get (car field) data) (cdr field))))
    (_ (agentel-store-reject message))))

(agentel-conversation-define 'tool #'agentel-conversation--update-tool)

(defun agentel-conversation--update-plan (message _data)
  "Return the data of a plan shown by MESSAGE.
The message (show STEPS) carries the list of steps, each with its
`content' as text and its `status', one of `pending', `running',
`done' and `cancelled'.  (show-text TEXT) carries a plan told as text."
  (pcase message
    (`(show ,steps) `((steps . ,steps)))
    (`(show-text ,text) `((text . ,text)))
    (_ (agentel-store-reject message))))

(agentel-conversation-define 'plan #'agentel-conversation--update-plan)

(defun agentel-conversation-prompt (session text)
  "Record TEXT sent by the user to SESSION."
  (agentel-conversation-send session nil 'user `(chunk ,text)))

(defun agentel-conversation-note (session text &optional type)
  "Record the note TEXT of agentel in the conversation of SESSION.
TYPE is `error' for errors and `stop' for why a turn ended early."
  (agentel-conversation-send session nil (or type 'notice) `(show ,text)))

(defun agentel-conversation-finish-message (session)
  "Mark the agent message at the end of the conversation of SESSION as complete."
  (let* ((store (agentel-conversation--store session))
         (item (agentel-store-last store)))
    (when (and item (eq (agentel-store-model-type item) 'agent)
               (not (agentel-store-get item 'finished)))
      (agentel-store-update store item '(finish)))))

;;;; Updates from the agent

(defun agentel-conversation--text-chunk (session type update)
  "Add the text chunk UPDATE of SESSION to a message of TYPE.
A chunk after a finished message starts another one."
  (let ((text (alist-get 'text (alist-get 'content update)))
        (store (agentel-conversation--store session)))
    (when (and text (not (string-empty-p text)))
      (if-let* ((last (agentel-store-last store))
                ((eq (agentel-store-model-type last) type))
                ((not (agentel-store-get last 'finished))))
          (agentel-store-update store last `(chunk ,text))
        (agentel-store-dispatch store nil type `(chunk ,text))))))

(defconst agentel-conversation--statuses
  '(("pending" . pending) ("in_progress" . running)
    ("completed" . done) ("failed" . failed)
    ("cancelled" . cancelled) ("paused" . paused))
  "Statuses of tool calls and plan steps by their names in the protocol.")

(defun agentel-conversation--diff (item)
  "Return the file change of the diff content ITEM as text, or nil.
It is a git patch, without one for files such as binary ones, where
only the changes are named."
  (let-alist item
    (cond (.patch (agentel-diff-patch .patch.text))
          (.changes (mapconcat (lambda (change)
                                 (let-alist change (format "%s %s" .operation .path)))
                               .changes "\n")))))

(defun agentel-conversation--tool-output (content)
  "Return the tool call CONTENT list as text, or nil without textual content."
  (when-let* ((parts
               (delq nil
                     (mapcar
                      (lambda (item)
                        (pcase (alist-get 'type item)
                          ("content" (alist-get 'text (alist-get 'content item)))
                          ("diff" (agentel-conversation--diff item))
                          ("terminal" nil)))
                      content))))
    (string-join parts "\n")))

(defun agentel-conversation--locations (locations)
  "Return the tool call LOCATIONS as a list of (PATH . LINE).
LINE counts from 1, or is nil when no line is told."
  (mapcar (lambda (location)
            (cons (alist-get 'path location) (alist-get 'line location)))
          locations))

(defun agentel-conversation--tool-fields (update)
  "Return the fields of a tool call told by UPDATE."
  (let ((why (alist-get 'description (alist-get 'rawInput update)))
        (content (alist-get 'content update)))
    (append
     (seq-filter
      #'cdr
      `((title . ,(alist-get 'title update))
        (why . ,(and (stringp why) why))
        (status . ,(cdr (assoc (alist-get 'status update)
                               agentel-conversation--statuses)))
        (output . ,(and content (agentel-conversation--tool-output content)))))
     ;; An empty list replaces the locations too, so it is not filtered out.
     (when-let* ((locations (assq 'locations update)))
       `((locations . ,(agentel-conversation--locations (cdr locations))))))))

(defun agentel-conversation--plan-steps (entries)
  "Return the steps of a plan told by ENTRIES."
  (mapcar (lambda (entry)
            `((content . ,(alist-get 'content entry))
              (status . ,(cdr (assoc (alist-get 'status entry)
                                     agentel-conversation--statuses)))))
          entries))

(defun agentel-conversation--on-update (session update)
  "Record UPDATE of SESSION in its conversation."
  (pcase (alist-get 'sessionUpdate update)
    ("agent_message_chunk" (agentel-conversation--text-chunk session 'agent update))
    ("agent_thought_chunk" (agentel-conversation--text-chunk session 'thought update))
    ("user_message_chunk" (agentel-conversation--text-chunk session 'user update))
    ("tool_call_update"
     (agentel-conversation-send session (cons 'tool (alist-get 'toolCallId update))
                                'tool
                                `(update ,(agentel-conversation--tool-fields update))))
    ;; Each plan is told by its id, such as the todo list and the plan of
    ;; the plan mode, and replaces the previous one of that id.
    ("plan_update"
     (let-alist (alist-get 'plan update)
       (agentel-conversation-send session (cons 'plan .planId) 'plan
                                  (if (equal .type "markdown")
                                      `(show-text ,.content)
                                    `(show ,(agentel-conversation--plan-steps .entries))))))))

(add-hook 'agentel-session-update-functions #'agentel-conversation--on-update)

(provide 'agentel-conversation)
;;; agentel-conversation.el ends here
