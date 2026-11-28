;;; agentel-dump-test.el --- Tests for agentel-dump  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Shinnosuke Sawada-Dazai
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'agentel-dump)
(require 'agentel-test-helper)

(defun agentel-dump-test--entries (directory)
  "Return the entries of the one dump file in DIRECTORY, oldest first."
  (let ((files (directory-files directory t "\\.jsonl\\'")))
    (should (= (length files) 1))
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8))
        (insert-file-contents (car files)))
      (mapcar (lambda (line) (json-parse-string line :object-type 'alist))
              (split-string (buffer-string) "\n" t)))))

(defun agentel-dump-test--find (entries direction predicate)
  "Return the first of ENTRIES in DIRECTION whose message PREDICATE accepts."
  (seq-find (lambda (entry)
              (and (equal (alist-get 'direction entry) direction)
                   (funcall predicate (alist-get 'message entry))))
            entries))

(ert-deftest agentel-dump-writes-what-goes-each-way-to-a-file-per-agent ()
  (let ((agentel-dump-directory (make-temp-file "agentel-dump" t)))
    (unwind-protect
        (progn
          (agentel-test-with-started session nil
            (agentel-test-send "こんにちは")
            (agentel-test-wait-until
             (lambda ()
               (agentel-dump-test--find
                (agentel-dump-test--entries agentel-dump-directory) "client"
                (lambda (message)
                  (equal (alist-get 'method message) "session/prompt"))))))
          (let* ((entries (agentel-dump-test--entries agentel-dump-directory))
                 (first (car entries)))
            (should (equal (alist-get 'direction first) "client"))
            (should (equal (alist-get 'method (alist-get 'message first)) "initialize"))
            (should (numberp (alist-get 'time first)))
            (should (agentel-dump-test--find
                     entries "agent"
                     (lambda (message)
                       (and (equal (alist-get 'id message)
                                   (alist-get 'id (alist-get 'message first)))
                            (alist-get 'result message)))))
            (should (agentel-dump-test--find
                     entries "client"
                     (lambda (message)
                       (let-alist message
                         (and (equal .method "session/prompt")
                              (equal (alist-get 'text (aref .params.prompt 0))
                                     "こんにちは"))))))))
      (delete-directory agentel-dump-directory t))))

(ert-deftest agentel-dump-writes-nothing-without-a-directory ()
  (let ((agentel-dump-directory nil)
        (written nil))
    (cl-letf (((symbol-function 'write-region)
               (lambda (&rest _) (setq written t))))
      (agentel-test-with-started _session nil))
    (should-not written)))

(provide 'agentel-dump-test)
;;; agentel-dump-test.el ends here
