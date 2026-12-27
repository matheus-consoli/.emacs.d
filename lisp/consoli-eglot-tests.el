;;; consoli-eglot-tests.el --- Eglot sync regressions -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'consoli-eglot)

(ert-deftest consoli-eglot-interrupted-change-full-sync ()
  (with-temp-buffer
    (insert "local value = 1\n")
    (setq-local buffer-file-name "/tmp/consoli-eglot-test.lua")
    ;; A before-change with no matching after-change leaves marker pairs.
    (eglot--before-change 1 6)
    ;; A later completed edit must not hide the older unfinished record.
    (eglot--before-change (point-max) (point-max))
    (let ((beg (point-max)))
      (insert "-- next edit\n")
      (eglot--after-change beg (point-max) 0))
    (cancel-timer eglot--change-idle-timer)
    (let (sent)
      (cl-letf (((symbol-function 'eglot--current-server-or-lose) (lambda () 'server))
                ((symbol-function 'eglot-server-capable) (lambda (&rest _) 2))
                ((symbol-function 'jsonrpc-notify)
                 (lambda (_server _method params)
                   (jsonrpc--json-encode params)
                   (setq sent params)))
                ((symbol-function 'jsonrpc--call-deferred) #'ignore))
        (eglot--signal-textDocument/didChange))
      (should (equal (plist-get sent :contentChanges)
                     (vector (list :text (buffer-string)))))
      (should-not eglot--recent-changes))))

(ert-deftest consoli-eglot-completed-change-remains-incremental ()
  (with-temp-buffer
    (insert "local value = 1\n")
    (eglot--before-change 1 6)
    (delete-region 1 6)
    (goto-char 1)
    (insert "global")
    (eglot--after-change 1 7 5)
    (cancel-timer eglot--change-idle-timer)
    (let ((changes eglot--recent-changes))
      (consoli-eglot--recover-incomplete-changes)
      (should (eq eglot--recent-changes changes))
      (should (equal (cddar changes) '(5 "global"))))))

;;; consoli-eglot-tests.el ends here
