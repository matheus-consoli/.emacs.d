;;; spellbound-tale-theme.el --- Warm paper with enchanted violet accents -*- lexical-binding: t; -*-

;;; Commentary:

;; Inspired by Codex's Xcode Light preset with custom violet (#7816E2),
;; warm paper (#F0EEE9), and charcoal (#2E2C2B) overrides.  Xcode's ruby
;; strings, magenta keywords, indigo constants, blue types, and teal names
;; provide syntax contrast.  Comments are slightly deepened and the blue
;; selection is softened to keep code readable on highlighted surfaces.

;;; Code:

(require 'tale-themes-common)

(deftheme spellbound-tale
  "A warm light theme with violet accents and jewel-toned Xcode syntax.")

(let ((spellbound-palette
       '((bg-main . "#F0EEE9")
         (bg-alt . "#E8F2FF")
         (bg-popup . "#FAF8F5")
         (bg-contrast . "#EBE7F2")
         (bg-code . "#F3F1ED")
         (bg-dim . "#E7E4DF")
         (bg-selection . "#DCE8F5")
         (bg-special . "#F5F3EF")

         (fg-main . "#2E2C2B")
         (fg-bright . "#191721")
         (fg-popup . "#2E2C2B")

         (grey-subtle . "#53626F")
         (grey-border . "#CCC6D6")
         (grey-docstring . "#4B5368")
         (grey-comment-blue . "#53626F")

         (purple . "#7816E2")
         (lavender . "#326D74")
         (magenta . "#9B2393")
         (rose . "#1C00CF")
         (green . "#27623F")
         (teal . "#326D74")
         (yellow . "#C41A16")
         (blue . "#0B4F79")

         (focus-bg . "#E7E2F0")
         (hover-bg . "#EBE7F2")
         (primary-selection . "#DCE8F5")
         (secondary-selection . "#E7E2F0")
         (visual-selection . "#DCE8F5")

         (success-fg . "#27623F")
         (warning-fg . "#785026")
         (error-fg . "#C41A16")

         (diff-added-bg . "#E3EEE2")
         (diff-added-fg . "#27623F")
         (diff-removed-bg . "#F6E3E0")
         (diff-removed-fg . "#C41A16")
         (diff-changed-bg . "#EBE5F5")
         (diff-changed-fg . "#7816E2")

         (hint-fg . "#53626F")
         (completion-bg . "#FAF8F5"))))

  (tale-themes--create-theme 'spellbound-tale spellbound-palette)
  (tale-themes--set-variables 'spellbound-tale spellbound-palette)
  ;; Xcode distinguishes indigo constants from teal function names;
  ;; the shared generator uses the accent slot for both by default.
  (let-alist spellbound-palette
    (custom-theme-set-faces
     'spellbound-tale
     `(cursor ((t (:background ,.purple))))
     `(font-lock-constant-face ((t (:foreground ,.rose :weight bold))))
     `(font-lock-number-face ((t (:foreground ,.rose :weight bold))))
     `(font-lock-escape-face ((t (:foreground ,.rose :weight bold))))
     `(font-lock-function-name-face ((t (:foreground ,.teal :weight bold))))
     `(font-lock-function-call-face ((t (:foreground ,.teal)))))))

;;;###autoload
(defun spellbound-tale-theme ()
  "Apply the spellbound-tale-theme."
  (interactive)
  (load-theme 'spellbound-tale t))

(provide-theme 'spellbound-tale)

;;; spellbound-tale-theme.el ends here
