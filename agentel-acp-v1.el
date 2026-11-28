;;; agentel-acp-v1.el --- ACP version 1 for agentel  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Shinnosuke Sawada-Dazai
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The features of agentel speak ACP version 2.  This file translates
;; between them and an agent of version 1, as the translator of
;; `agentel-connection-translators'; nothing else knows version 1.
;;
;; What agentel sends is turned into version 1: initialize names its
;; info and capabilities `clientInfo' and `clientCapabilities',
;; `session/resume' becomes `session/load', which always replays the
;; history, and the value of a config option goes without its type.

;;; Code:

(require 'map)
(require 'agentel-connection)

(defun agentel-acp-v1--request (_connection method params)
  "Return (METHOD . PARAMS) of version 2 as version 1 sends them."
  (pcase method
    ("initialize"
     (cons method (mapcar (lambda (entry)
                            (pcase (car entry)
                              ('info (cons 'clientInfo (cdr entry)))
                              ('capabilities (cons 'clientCapabilities (cdr entry)))
                              (_ entry)))
                          params)))
    ("session/resume" (cons "session/load" (map-delete (copy-alist params) 'replayFrom)))
    ("session/set_config_option" (cons method (map-delete (copy-alist params) 'type)))
    (_ (cons method params))))

(setf (alist-get 1 agentel-connection-translators)
      (list :request #'agentel-acp-v1--request))

(provide 'agentel-acp-v1)
;;; agentel-acp-v1.el ends here
