;;; consoli-eglot.el --- Recover interrupted Eglot changes -*- lexical-binding: t; -*-

(require 'eglot)

(defun consoli-eglot--recover-incomplete-changes (&rest _)
  "Use a full sync if Eglot has an unfinished before-change record.
An interrupted edit can leave markers in `eglot--recent-changes'.
Those records cannot be encoded as LSP incremental changes.  Eglot's
own recovery sentinel sends the current buffer text instead."
  (when (and (consp eglot--recent-changes)
             (not (seq-every-p
                   (lambda (change)
                     (pcase change
                       (`(,_ ,_ ,(pred integerp) ,(pred stringp)) t)
                       (_ nil)))
                   eglot--recent-changes)))
    (setq eglot--recent-changes :emacs-messup)))

(advice-add 'eglot--signal-textDocument/didChange :before
            #'consoli-eglot--recover-incomplete-changes)

(provide 'consoli-eglot)
;;; consoli-eglot.el ends here
