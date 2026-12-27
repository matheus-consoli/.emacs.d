;;; midnight-sun-tale-theme.el --- A lavender-tinted light theme with cool accents -*- lexical-binding: t; -*-

;;; Commentary:

;; Based on Hermes's synthLightColors at revision
;; ba07a99eda0ad84187434d0a8beb5f6ead704b23:
;; https://github.com/NousResearch/hermes-agent/blob/ba07a99eda0ad84187434d0a8beb5f6ead704b23/apps/desktop/src/themes/context.tsx#L164
;; Its #8b80e8 ring produces white surfaces, near-black ink, and pale
;; lavender chrome through sRGB mixing.  Syntax uses deeper violet, blue,
;; and teal inks for readable code; the original ring remains the cursor.

;;; Code:

(require 'tale-themes-common)

(deftheme midnight-sun-tale
  "A white and pale-lavender theme with deep violet ink and cool accents.")

(let ((midnight-sun-palette
       '((bg-main . "#ffffff")
         (bg-alt . "#f8f7fe")
         (bg-popup . "#ffffff")
         (bg-contrast . "#f3f2fd")
         (bg-code . "#f8f7fe")
         (bg-dim . "#f4f4f9")
         (bg-selection . "#deddee")
         (bg-special . "#f4f4f9")

         (fg-main . "#161616")
         (fg-bright . "#08081c")
         (fg-popup . "#161616")

         (grey-subtle . "#605d74")
         (grey-border . "#deddee")
         (grey-docstring . "#4b476b")
         (grey-comment-blue . "#605d74")

         (purple . "#5943a0")
         (lavender . "#4b476b")
         (magenta . "#6b4094")
         (rose . "#8a3a72")
         (green . "#28634f")
         (teal . "#21626d")
         (yellow . "#365c83")
         (blue . "#3d5097")

         (focus-bg . "#deddee")
         (hover-bg . "#f3f2fd")
         (primary-selection . "#deddee")
         (secondary-selection . "#e3edf5")
         (visual-selection . "#deddee")

         (success-fg . "#28634f")
         (warning-fg . "#704c7f")
         (error-fg . "#a3372c")

         (diff-added-bg . "#e4f1ed")
         (diff-added-fg . "#28634f")
         (diff-removed-bg . "#f8e6ea")
         (diff-removed-fg . "#a3372c")
         (diff-changed-bg . "#eeebfa")
         (diff-changed-fg . "#5943a0")

         (hint-fg . "#605d74")
         (completion-bg . "#ffffff"))))

  (tale-themes--create-theme 'midnight-sun-tale midnight-sun-palette)
  (tale-themes--set-variables 'midnight-sun-tale midnight-sun-palette)
  ;; Keep the original ring color for the cursor.
  (custom-theme-set-faces
   'midnight-sun-tale
   '(cursor ((t (:background "#8b80e8"))))))

;;;###autoload
(defun midnight-sun-tale-theme ()
  "Apply the midnight-sun-tale-theme."
  (interactive)
  (load-theme 'midnight-sun-tale t))

(provide-theme 'midnight-sun-tale)

;;; midnight-sun-tale-theme.el ends here
