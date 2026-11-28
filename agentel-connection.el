;;; agentel-connection.el --- Agent process connection for agentel  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Shinnosuke Sawada-Dazai
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A connection is one agent process spoken to over ACP with acp.el.
;; It initializes the agent with the capabilities the loaded features
;; declare, routes `session/update' notifications to the session
;; registry, and hands requests from the agent to the handler the
;; feature registered for the method.
;;
;; The features speak ACP version 2.  For an agent of another version,
;; the translator registered in `agentel-connection-translators' turns
;; what goes to the agent into its version and what comes from it into
;; version 2, where it goes out and comes in.

;;; Code:

(require 'acp)
(require 'cl-lib)
(require 'lisp-mnt)
(require 'agentel-session)

(defvar agentel-connection-capability-functions nil
  "Functions returning client capability entries to advertise.
Each is called with no arguments and returns an alist that is merged
into `clientCapabilities' of the initialize request.")

(defvar agentel-connection-shown-capability-functions nil
  "Functions returning client capability entries for shown sessions.
They are like `agentel-connection-capability-functions', but left out
for a connection whose sessions are not shown, which starts with
:on-update, as what they ask for only serves the user.")

(defvar agentel-connection-request-handlers nil
  "Alist of ACP method name to the function handling that request.
The function is called with the connection, the request id and the
params, and must answer with `agentel-connection-respond' or
`agentel-connection-respond-error'.")

(defvar agentel-connection-notification-functions nil
  "Abnormal hook run for notifications other than `session/update'.
Each function is called with the connection, the method and the
params, for example to withdraw a question on `$/cancel_request'.")

(defvar agentel-connection-exit-functions nil
  "Abnormal hook run with a connection whose agent exited on its own.")

(defvar agentel-connection-stderr-functions nil
  "Abnormal hook run with a connection and the lines its agent wrote to stderr.")

(defvar agentel-connection-translators nil
  "Alist of ACP version to the translator between it and version 2.
A translator is a plist of functions, each of which may be left out:

:request  called with the connection, the method and the params of a
          request or notification agentel sends, returns (METHOD
          . PARAMS) to send instead.
:result   called with the connection, the method and the params of the
          request as sent, and its result, returns the result to hand
          on.  It may tell updates with `agentel-connection-deliver'.
:update   called with the connection and the params of a
          `session/update', returns the list of params to route.
:agent-request  called with the connection, the method and the params
          of a request of the agent, returns the params to handle.")

(defconst agentel-connection--stderr-lines 20
  "Number of stderr lines of the agent kept for error reports.")

(cl-defstruct (agentel-connection (:constructor agentel-connection--make)
                                  (:copier nil))
  "One agent process."
  client protocol-version info stderr stopping on-update)

(defun agentel-connection--record-stderr (connection text)
  "Keep the last lines of the stderr TEXT of CONNECTION and pass them on."
  (let ((new (split-string text "\n" t "[ \t]+")))
    (setf (agentel-connection-stderr connection)
          (last (append (agentel-connection-stderr connection) new)
                agentel-connection--stderr-lines))
    (when new
      (run-hook-with-args 'agentel-connection-stderr-functions connection new))))

(defun agentel-connection--merge-capability (key left right)
  "Merge two values of client capability KEY, LEFT and RIGHT."
  (cond
   ((equal left right) left)
   ((and (consp left) (consp right)
         (consp (car left)) (consp (car right)))
    (let ((merged (copy-tree left)))
      (dolist (entry right merged)
        (if-let* ((existing (assq (car entry) merged)))
            (setcdr existing
                    (agentel-connection--merge-capability
                     (car entry) (cdr existing) (cdr entry)))
          (setq merged (append merged (list (copy-tree entry))))))))
   ((and (eq key 'capabilities) (vectorp left) (vectorp right))
    (vconcat (delete-dups (append (append left nil) (append right nil)))))
   (t (error "Conflicting client capability %s: %S and %S" key left right))))

(defun agentel-connection--capabilities (shown)
  "Return the merged client capabilities declared by the loaded features.
SHOWN adds those for a connection whose sessions are shown."
  (let (merged)
    (dolist (feature (append agentel-connection-capability-functions
                             (and shown agentel-connection-shown-capability-functions)))
      (dolist (entry (funcall feature))
        (if-let* ((existing (assq (car entry) merged)))
            (setcdr existing
                    (agentel-connection--merge-capability
                     (car entry) (cdr existing) (cdr entry)))
          (setq merged (append merged (list (copy-tree entry)))))))
    (or merged
        ;; An empty alist would be serialized as null instead of {}.
        (make-hash-table))))

(defun agentel-connection--version ()
  "Return the version of agentel from its package header."
  (or (ignore-errors
        (with-temp-buffer
          (insert-file-contents (locate-library "agentel.el"))
          (lm-header "Version")))
      "0"))

(defun agentel-connection--translator (connection key &optional version)
  "Return the function KEY of the translator of CONNECTION, or nil.
VERSION is the ACP version, by default the one CONNECTION speaks."
  (plist-get (alist-get (or version (agentel-connection-version connection))
                        agentel-connection-translators)
             key))

(defun agentel-connection-deliver (connection params)
  "Route the `session/update' PARAMS of version 2 that came on CONNECTION."
  (if-let* ((on-update (agentel-connection-on-update connection)))
      (funcall on-update params)
    (agentel-session-dispatch params connection)))

(defun agentel-connection--on-notification (connection notification)
  "Handle NOTIFICATION from the agent on CONNECTION."
  (let-alist notification
    (if (equal .method "session/update")
        (dolist (params (if-let* ((translate (agentel-connection--translator
                                              connection :update)))
                            (funcall translate connection .params)
                          (list .params)))
          (agentel-connection-deliver connection params))
      (run-hook-with-args 'agentel-connection-notification-functions
                          connection .method .params))))

(defun agentel-connection--on-request (connection request)
  "Handle REQUEST from the agent on CONNECTION."
  (let-alist request
    (if-let* ((handler (alist-get .method agentel-connection-request-handlers
                                  nil nil #'equal)))
        (funcall handler connection .id
                 (if-let* ((translate (agentel-connection--translator
                                       connection :agent-request)))
                     (funcall translate connection .method .params)
                   .params))
      (agentel-connection-respond-error
       connection .id -32601 (format "Method not found: %s" .method)))))

(defun agentel-connection--on-exit (connection)
  "Mark the sessions of CONNECTION as ended after its process exited."
  (dolist (session (agentel-session-list))
    (when (and (eq (agentel-session-connection session) connection)
               (not (agentel-session-ended session)))
      (agentel-session-send session '(end exited))))
  (unless (agentel-connection-stopping connection)
    (run-hook-with-args 'agentel-connection-exit-functions connection)))

(defun agentel-connection-version (connection)
  "Return the ACP version CONNECTION speaks.
It is the version asked for from the start, as initialize itself is
sent in it."
  (or (agentel-connection-protocol-version connection)
      (alist-get 'protocolVersion (agentel-connection-info connection))))

(defun agentel-connection--initialize-params (version shown)
  "Return the params of the initialize request for ACP VERSION.
SHOWN is non-nil for a connection whose sessions are shown."
  (let ((info `((name . "agentel") (version . ,(agentel-connection--version))))
        (capabilities (agentel-connection--capabilities shown)))
    (if (= version 2)
        `((protocolVersion . 2) (info . ,info) (capabilities . ,capabilities))
      `((protocolVersion . ,version)
        (clientInfo . ,info)
        (clientCapabilities . ,capabilities)))))

(cl-defun agentel-connection-start (&key command args env cwd (protocol-version 1)
                                         on-ready on-failure on-update)
  "Start the agent COMMAND with ARGS in CWD and initialize it.
ENV is a list of \"VAR=value\" strings added to the environment.
PROTOCOL-VERSION is the ACP version to speak, 1 or 2.
ON-READY is called with the connection once the agent answered
initialize, and ON-FAILURE with the error when it did not or answered
another version.  ON-UPDATE
is called with the params of each `session/update' in place of the
session registry, for a connection whose sessions are not shown.
Return the connection."
  (let* ((client (acp-make-client :command command
                                  :command-params args
                                  :environment-variables env))
         (connection (agentel-connection--make :client client :on-update on-update
                                               :protocol-version protocol-version))
         (default-directory (file-name-as-directory (or cwd default-directory))))
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification)
                        (agentel-connection--on-notification connection notification)))
    (acp-subscribe-to-errors
     :client client
     :on-error (lambda (error)
                 (agentel-connection--record-stderr
                  connection (or (alist-get 'message error) ""))))
    (acp-subscribe-to-requests
     :client client
     :on-request (lambda (request)
                   (agentel-connection--on-request connection request)))
    (let* ((failed nil)
           (fail (lambda (error)
                   ;; A request whose sending signalled stays pending, so
                   ;; the exit of the agent fails it once more.
                   (unless failed
                     (setq failed t)
                     (when on-failure (funcall on-failure error))))))
      ;; The agent starts with the first request, so a missing command
      ;; or an agent already gone signals here.
      (condition-case err
          (agentel-connection-request
           connection "initialize"
           (agentel-connection--initialize-params protocol-version (not on-update))
           :on-success
           (lambda (result)
             (let ((version (alist-get 'protocolVersion result)))
               ;; The capabilities went under the keys of the version
               ;; asked for, so another version would silently lack them.
               (if (not (equal version protocol-version))
                   (funcall fail `((message . ,(format "The agent speaks ACP version %s, not %s"
                                                       version protocol-version))))
                 (setf (agentel-connection-info connection) result)
                 (when on-ready (funcall on-ready connection)))))
           :on-failure fail)
        (error (funcall fail `((message . ,(error-message-string err)))))))
    (when-let* ((process (agentel-connection-process connection)))
      (add-function :after (process-sentinel process)
                    (lambda (process _event)
                      (unless (process-live-p process)
                        (agentel-connection--on-exit connection))))
      ;; The default sentinel of the stderr pipe writes "Process ...
      ;; finished" into the stderr buffer, which acp.el reports as stderr.
      (when-let* ((stderr (get-process (concat (process-name process) " stderr"))))
        (set-process-sentinel stderr #'ignore)))
    connection))

(defun agentel-connection-process (connection)
  "Return the process of CONNECTION."
  (map-elt (agentel-connection-client connection) :process))

(defun agentel-connection-live-p (connection)
  "Return non-nil if the agent process of CONNECTION runs."
  (when-let* ((process (agentel-connection-process connection)))
    (process-live-p process)))

(defun agentel-connection--outgoing (connection method params)
  "Return (METHOD . PARAMS) as CONNECTION sends them to its agent."
  (if-let* ((translate (agentel-connection--translator connection :request)))
      (funcall translate connection method params)
    (cons method params)))

(cl-defun agentel-connection-request (connection method params &key on-success on-failure)
  "Send the request METHOD with PARAMS on CONNECTION.
ON-SUCCESS is called with the result and ON-FAILURE with the error."
  (pcase-let ((`(,method . ,params) (agentel-connection--outgoing connection method params))
              (translate (agentel-connection--translator connection :result)))
    (acp-send-request
     :client (agentel-connection-client connection)
     :request `((:method . ,method) (:params . ,params))
     :on-success (if translate
                     (lambda (result)
                       (let ((result (funcall translate connection method params result)))
                         (when on-success (funcall on-success result))))
                   on-success)
     :on-failure on-failure)))

(defun agentel-connection-notify (connection method params)
  "Send the notification METHOD with PARAMS on CONNECTION."
  (pcase-let ((`(,method . ,params) (agentel-connection--outgoing connection method params)))
    (acp-send-notification
     :client (agentel-connection-client connection)
     :notification `((:method . ,method) (:params . ,params)))))

(defun agentel-connection-respond (connection id result)
  "Answer the agent request ID on CONNECTION with RESULT."
  (acp-send-response
   :client (agentel-connection-client connection)
   :response `((:request-id . ,id) (:result . ,result))))

(defun agentel-connection-respond-error (connection id code message)
  "Fail the agent request ID on CONNECTION with CODE and MESSAGE."
  (acp-send-response
   :client (agentel-connection-client connection)
   :response `((:request-id . ,id)
               (:error . ((code . ,code) (message . ,message))))))

(defun agentel-connection-shutdown (connection)
  "Stop the agent process of CONNECTION."
  (setf (agentel-connection-stopping connection) t)
  (acp-shutdown :client (agentel-connection-client connection))
  (agentel-connection--on-exit connection))

(provide 'agentel-connection)
;;; agentel-connection.el ends here
