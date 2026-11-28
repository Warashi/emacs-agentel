;;; agentel-suggestion.el --- Suggestions of the next prompt for agentel  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Shinnosuke Sawada-Dazai
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; With `agentel-suggestion-enabled', agentel advertises the
;; `session.promptSuggestions' client capability, and claude-agent-acp
;; predicts the prompt the user sends next at the end of each turn,
;; telling it with `prompt_suggestions_update'.  The suggestion shows
;; dimmed in the empty input area, and completion at the start of the
;; input (TAB) takes it.  It goes away while the input has text, when a
;; prompt is sent, and when the agent withdraws it with an empty list.
;;
;; Each prediction costs the agent a request of its own, so it is off
;; by default.

;;; Code:

(require 'agentel-session)
(require 'agentel-connection)
(require 'agentel-store)
(require 'agentel-chat)

(defcustom agentel-suggestion-enabled nil
  "Whether to ask the agent for a suggestion of the next prompt.
The agent makes a request of its own for each suggestion.  It is asked
for when the agent starts, so the change applies to agents started
after it."
  :type 'boolean
  :group 'agentel)

(defface agentel-suggestion-face
  '((t :inherit shadow))
  "Face of the suggested prompt in the input area."
  :group 'agentel)

(defun agentel-suggestion--capabilities ()
  "Return the client capability that asks for suggestions, when enabled."
  (when agentel-suggestion-enabled
    `((session . ((promptSuggestions . ,(make-hash-table)))))))

(add-hook 'agentel-connection-shown-capability-functions #'agentel-suggestion--capabilities)

(defun agentel-suggestion--update (message _data)
  "Return the data of the suggestion of a session changed by MESSAGE.
The data has the suggested `text'.  MESSAGE is (suggest TEXT), or
\(withdraw)."
  (pcase message
    (`(suggest ,text) `((text . ,text)))
    ('(withdraw) '((text)))
    (_ (agentel-store-reject message))))

(agentel-store-define 'agentel-suggestion #'agentel-suggestion--update)

(defun agentel-suggestion--text (session)
  "Return the prompt suggested for SESSION, or nil."
  (when-let* ((model (agentel-store-find (agentel-session-store session) 'suggestion)))
    (agentel-store-get model 'text)))

(defun agentel-suggestion--send (session message)
  "Send MESSAGE to the suggestion of SESSION and show it again."
  (agentel-store-dispatch (agentel-session-store session)
                          'suggestion 'agentel-suggestion message)
  (when-let* ((buffer (agentel-session-buffer session))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (agentel-suggestion--draw))))

(defun agentel-suggestion--prompt-text (suggestion)
  "Return the text of the prompt SUGGESTION, or nil without any."
  (let ((text (mapconcat (lambda (block)
                           (if (equal (alist-get 'type block) "text")
                               (alist-get 'text block)
                             ""))
                         (alist-get 'prompt suggestion) "")))
    (unless (string-blank-p text) text)))

(defun agentel-suggestion--on-update (session update)
  "Follow the suggestion of the next prompt of SESSION through UPDATE."
  (when (equal (alist-get 'sessionUpdate update) "prompt_suggestions_update")
    (let* ((suggestions (alist-get 'suggestions update))
           (text (and (> (length suggestions) 0)
                      (agentel-suggestion--prompt-text (aref suggestions 0)))))
      (agentel-suggestion--send session (if text `(suggest ,text) '(withdraw))))))

(add-hook 'agentel-session-update-functions #'agentel-suggestion--on-update)

;;;; Input area

(defvar-local agentel-suggestion--overlay nil
  "Overlay showing the suggestion at the start of the input area.")

(defun agentel-suggestion--draw (&rest _)
  "Show the suggestion in the input area of this buffer while it is empty."
  (when-let* ((session (agentel-session-current))
              (start (agentel-chat-input-start)))
    (unless agentel-suggestion--overlay
      (setq agentel-suggestion--overlay (make-overlay start start)))
    (move-overlay agentel-suggestion--overlay start start)
    (let ((text (and (= start (point-max)) (agentel-suggestion--text session))))
      (overlay-put agentel-suggestion--overlay 'before-string
                   ;; The cursor stays in front of the suggestion.
                   (and text (propertize text 'face 'agentel-suggestion-face
                                         'cursor t))))))

(defun agentel-suggestion-completion-at-point ()
  "Complete the empty input with the suggested prompt."
  (when-let* ((session (agentel-session-current))
              (start (agentel-chat-input-start))
              ((= start (point) (point-max)))
              (text (agentel-suggestion--text session)))
    (list start start (list text) :exclusive 'no)))

(defun agentel-suggestion--on-send (session _text)
  "Drop the suggestion of SESSION, as a prompt spends it."
  (when (agentel-suggestion--text session)
    (agentel-suggestion--send session '(withdraw)))
  nil)

(defun agentel-suggestion--setup ()
  "Show and complete the suggestion in the current chat buffer."
  (add-hook 'after-change-functions #'agentel-suggestion--draw nil t)
  (add-hook 'completion-at-point-functions
            #'agentel-suggestion-completion-at-point nil t))

(add-hook 'agentel-chat-mode-hook #'agentel-suggestion--setup)
(add-hook 'agentel-chat-send-functions #'agentel-suggestion--on-send)

(provide 'agentel-suggestion)
;;; agentel-suggestion.el ends here
