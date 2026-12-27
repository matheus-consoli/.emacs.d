;;; consoli-project-icons.el --- Language icons for project completion -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'project)
(require 'nerd-icons-completion)

(defconst consoli-project-icons--extensions
  '(("el" "el") ("rs" "rs") ("py" "py" "pyi")
    ("js" "js" "jsx" "mjs" "cjs") ("ts" "ts" "tsx" "mts" "cts")
    ("c" "c" "h") ("cpp" "cpp" "cc" "cxx" "hpp" "hh" "hxx")
    ("go" "go") ("rb" "rb") ("java" "java") ("kt" "kt" "kts")
    ("cs" "cs") ("swift" "swift") ("php" "php") ("lua" "lua")
    ("sh" "sh" "bash" "zsh") ("ex" "ex" "exs") ("erl" "erl" "hrl")
    ("hs" "hs" "lhs") ("ml" "ml" "mli") ("clj" "clj" "cljs" "cljc")
    ("lisp" "lisp" "cl") ("scm" "scm" "ss") ("rkt" "rkt")
    ("scala" "scala" "sc") ("dart" "dart") ("zig" "zig")
    ("vue" "vue") ("svelte" "svelte") ("nix" "nix")
    ("lean" "lean") ("roc" "roc") ("u" "u") ("r" "r" "R")
    ("jl" "jl") ("sql" "sql") ("tex" "tex") ("pl" "pl" "pm"))
  "Representative icon extension followed by source extensions to count.
Documentation, data, and lock files do not contribute to language detection.")

(defvar consoli-project-icons--cache (make-hash-table :test #'equal)
  "Project roots mapped to (TIME . REPRESENTATIVE-EXTENSION).")

(defun consoli-project-icons--detect (root)
  "Estimate ROOT's main language by the number of tracked source files.
Ignore common dependency and generated directories.  Return an extension."
  (let ((default-directory root)
        (counts (make-hash-table :test #'equal))
        (best-count 0)
        best)
    (with-temp-buffer
      (when (eq 0 (process-file "git" nil (list t nil) nil "ls-files" "-z"))
        (dolist (file (split-string (buffer-string) "\0" t))
          (unless (string-match-p
                   "\\(?:\\`\\|/\\)\\(?:vendor\\|node_modules\\|dist\\|build\\|generated\\)/"
                   file)
            (when-let* ((extension (file-name-extension file))
                        (language (cl-find-if
                                   (lambda (entry) (member extension (cdr entry)))
                                   consoli-project-icons--extensions)))
              (let* ((key (car language))
                     (count (1+ (gethash key counts 0))))
                (puthash key count counts)
                (when (> count best-count)
                  (setq best key best-count count))))))))
    best))

(defun consoli-project-icons--language (root)
  "Return ROOT's language extension, caching results for sixty seconds."
  (let* ((now (float-time))
         (cached (gethash root consoli-project-icons--cache)))
    (if (and cached (< (- now (car cached)) 60))
        (cdr cached)
      (let ((extension (condition-case nil
                           (consoli-project-icons--detect root)
                         (file-error nil))))
        (puthash root (cons now extension) consoli-project-icons--cache)
        extension))))

(cl-defmethod nerd-icons-completion-get-icon :around (candidate (_category (eql file)))
  "Show a language icon for known local project roots."
  (or (when (and (not (file-remote-p candidate))
                 (file-directory-p candidate))
        (let ((root (file-name-as-directory (expand-file-name candidate))))
          (when (member root (mapcar #'expand-file-name (project-known-project-roots)))
            (when-let* ((extension (consoli-project-icons--language root)))
              (concat (nerd-icons-icon-for-file
                       (concat "source." extension)
                       :height nerd-icons-completion-icon-size)
                      " ")))))
      (cl-call-next-method)))

(provide 'consoli-project-icons)
;;; consoli-project-icons.el ends here
