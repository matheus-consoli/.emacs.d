;;; -*- lexical-binding: t; -*-
;; Raise the GC threshold before any other startup configuration allocates memory.
(setq-default garbage-collection-messages nil
              gc-cons-threshold most-positive-fixnum
              gc-cons-percentage 0.6)

;; UTF-8 encoding setup
(prefer-coding-system       'utf-8)
(set-default-coding-systems 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)
(setq-default default-buffer-file-coding-system 'utf-8)

;; tell emacs to use plists for lsp
(setenv "LSP_USE_PLISTS" "true")
(setq-default lsp-use-plists t)

(menu-bar-mode -1)
(tool-bar-mode -1)
(scroll-bar-mode -1)
(set-frame-parameter nil 'ns-appearance 'dark)
(set-frame-parameter nil 'ns-transparent-titlebar nil)

;; Set frame geometry and cursor defaults before creating graphical frames.
(setf (alist-get 'right-divider-width default-frame-alist) 0
      (alist-get 'internal-border-width default-frame-alist) 0)

;; Cursor configuration
(setq-default cursor-type '(bar . 1)
              blink-cursor-delay 5
              blink-cursor-interval 0.75
              cursor-in-non-selected-windows '(hbar . 1))

;; Start the scratch buffer in Org mode in GUI, terminal, and daemon sessions.
(setopt initial-major-mode 'org-mode
        initial-scratch-message nil
        inhibit-startup-screen t)

(make-directory (concat user-emacs-directory "backup/auto-saves") t)

;; Disable package.el in favor of straight.el
(setq-default package-enable-at-startup nil)

(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 16 1024 1024)  ; 16MB
                  gc-cons-percentage 0.8)
            (garbage-collect)))

;; Optimizations for improving IO performance. Increase max bytes read from a sub-process in a single op
;; default value: 3145728 (3M)
(setq-default read-process-output-max (* 1024 1024)) ;; cat /proc/sys/fs/pipe-max-size

;; keep the eln cache clean
(setq-default load-prefer-newer t)
;; Don't ping things that look like domain names.
(setq-default ffap-machine-p-known 'reject)

(setq-default native-comp-deferred-compilation t
              package-quickstart t
              native-comp-jit-compilation t
              native-comp-prune-cache t
              native-comp-async-jobs-number (- (num-processors) 1)
              native-comp-async-query-on-exit t
              native-comp-async-report-warnings-errors nil
              confirm-kill-processes t
              native-comp-always-compile t
              package-native-compile t)

(defconst znver3-march '("-march=znver3" "-mtune=znver3"))
(defconst arm-march '("-march=armv8-a+crc+lse+rcpc+rdma+dotprod+aes+sha3+sm4+fp16fml+rng+sb+ssbs+i8mm+bf16+flagm"))

(defconst system-arch (shell-command-to-string "uname -m"))

(defconst arch-specific-options
  (cond
   ((string-match-p "aarch64\\|arm64" system-arch)
    arm-march)
   ((string-match-p "x86_64" system-arch)
    znver3-march)
   (t '())))

(defconst options (append '("-Ofast"
                            "-g0"
                            "-fno-finite-math-only"
                            "-funroll-loops"
                            "-finline-functions"
                            "-fomit-frame-pointer"
                            "-floop-nest-optimize"
                            "-fipa-pta"
                            "-fno-semantic-interposition"
                            "-flto=auto")
                          arch-specific-options))

(setq-default native-comp-speed 3
              native-comp-compiler-options options
              native-comp-driver-options options)

;; DEBUG
;; (setq debug-on-error t)
;;       debug-on-message "")

;; Profile emacs startup
(add-hook 'emacs-startup-hook
          (lambda ()
            (message "Emacs loaded in %s with %d garbage collections."
                     (format "%.2f seconds"
                             (float-time
                              (time-subtract after-init-time before-init-time)))
                     gcs-done)))

(setq-default inhibit-compacting-font-caches t)

;; Load font system
(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))
(require 'font-config)

;; Register font setup before startup creates the first graphical frame.
(consoli-fonts/init)

;; from minimal-emacs.d
(when (and (not (daemonp)) (not noninteractive))
  ;; Resizing the Emacs frame can be costly when changing the font. Disable this
  ;; to improve startup times with fonts larger than the system default.
  (setq frame-resize-pixelwise t)

  ;; Without this, Emacs will try to resize itself to a specific column size
  (setq frame-inhibit-implied-resize t)

  ;; A second, case-insensitive pass over `auto-mode-alist' is time wasted.
  ;; No second pass of case-insensitive search over auto-mode-alist.
  (setopt auto-mode-case-fold nil)

  ;; Reduce *Message* noise at startup. An empty scratch buffer (or the
  ;; dashboard) is more than enough, and faster to display.
  (setq initial-buffer-choice nil
        inhibit-startup-buffer-menu t
        inhibit-x-resources t)

  ;; Disable bidirectional text scanning for a modest performance boost.
  (setq-default bidi-display-reordering 'left-to-right
                bidi-paragraph-direction 'left-to-right)

  ;; Give up some bidirectional functionality for slightly faster re-display.
  (setq bidi-inhibit-bpa t)

  ;; Remove "For information about GNU Emacs..." message at startup
  (advice-add 'display-startup-echo-area-message :override #'ignore)

  ;; Suppress the vanilla startup screen completely. We've disabled it with
  ;; `inhibit-startup-screen', but it would still initialize anyway.
  (advice-add 'display-startup-screen :override #'ignore)

  ;; Unset command line options irrelevant to the current OS. These options
  ;; are still processed by `command-line-1` but have no effect.
  (unless (eq system-type 'darwin)
    (setq command-line-ns-option-alist nil))
  (unless (memq initial-window-system '(x pgtk))
    (setq command-line-x-option-alist nil)))

(when (and (not (daemonp))
           (not noninteractive))
  (put 'mode-line-format
       'initial-value (default-toplevel-value 'mode-line-format))
  (setq-default mode-line-format nil)
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (setq mode-line-format nil))))

(defun minimal-emacs--startup-load-user-init-file (fn &rest args)
  "Advice to reset `mode-line-format'. FN and ARGS are the function and args."
  (unwind-protect
      ;; Start up as normal
      (apply fn args)
    ;; If we don't undo inhibit-{message, redisplay} and there's an error, we'll
    ;; see nothing but a blank Emacs frame.
    (setq-default inhibit-message nil)
    (setq-default inhibit-redisplay nil)
    ;; Restore the mode-line
    (unless (default-toplevel-value 'mode-line-format)
      (setq-default mode-line-format (get 'mode-line-format
                                          'initial-value)))))

(advice-add 'startup--load-user-init-file :around
            #'minimal-emacs--startup-load-user-init-file)

;; end of code taken from minimal-emacs.d

;; Bootstrap straight.el; these options must be set before bootstrap.
;; Emacs 31's autoload generator binds `load-suffixes' to source files.
;; Load the decompressor first so compressed built-in sources can be read
;; without recursively trying to decompress jka-compr.el.gz itself.
(require 'jka-compr)

(setq-default straight-cache-autoloads t
              straight-use-package-by-default t
              straight-vc-git-default-clone-depth 1)
(setq straight-check-for-modifications '(check-on-save find-when-checking))
(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name
        "straight/repos/straight.el/bootstrap.el"
        (or (bound-and-true-p straight-base-dir)
            user-emacs-directory)))
      (bootstrap-version 7))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

(provide 'early-init)
