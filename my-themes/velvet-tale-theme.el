;;; velvet-tale-theme.el --- A dark theme of velvet, copper, and deep water -*- lexical-binding: t; -*-

;;; Commentary:

;; Obsidian grounds a palette of Velvet Merlot, Blackberry, Petrol Teal,
;; Ocean Depth, Smoked Clay, Antique Copper, and Gilded Sand.  The original
;; dark hues define surfaces and accents; lighter tints keep syntax readable.

;;; Code:

(require 'tale-themes-common)

(deftheme velvet-tale
  "A dark velvet theme with wine, plum, deep teal, and warm copper accents.")

(let ((velvet-palette
       '((bg-main . "#131413")        ; Obsidian
         (bg-alt . "#1E191C")
         (bg-popup . "#162634")       ; Ocean Depth
         (bg-contrast . "#381B2C")    ; Blackberry
         (bg-code . "#1B2023")
         (bg-dim . "#101110")
         (bg-selection . "#381B2C")
         (bg-special . "#19171A")

         (fg-main . "#DCCBB7")
         (fg-bright . "#F2E6D8")
         (fg-popup . "#DCCBB7")

         (grey-subtle . "#B79D7E")   ; Gilded Sand
         (grey-border . "#744B4E")   ; Smoked Clay
         (grey-docstring . "#BDA099")
         (grey-comment-blue . "#A48183")

         (purple . "#C098B5")        ; Blackberry tint
         (lavender . "#D5B5C8")
         (magenta . "#D18C9A")       ; Velvet Merlot tint
         (rose . "#D79976")          ; Antique Copper tint
         (green . "#98B4A2")
         (teal . "#80B5B4")          ; Petrol Teal tint
         (yellow . "#B79D7E")
         (blue . "#93ADC5")          ; Ocean Depth tint

         (focus-bg . "#744B4E")
         (hover-bg . "#30232B")
         (primary-selection . "#381B2C")
         (secondary-selection . "#0F4649") ; Petrol Teal
         (visual-selection . "#4A0D18")    ; Velvet Merlot

         (success-fg . "#A5C5B2")
         (warning-fg . "#DFC09A")
         (error-fg . "#E9A0AB")

         (diff-added-bg . "#0F4649")
         (diff-added-fg . "#B5D6C8")
         (diff-removed-bg . "#4A0D18")
         (diff-removed-fg . "#E9A0AB")
         (diff-changed-bg . "#974421") ; Antique Copper
         (diff-changed-fg . "#F2E6D8")

         (hint-fg . "#B79D7E")
         (completion-bg . "#162634"))))

  (tale-themes--create-theme 'velvet-tale velvet-palette)
  (tale-themes--set-variables 'velvet-tale velvet-palette))

;;;###autoload
(defun velvet-tale-theme ()
  "Apply the velvet-tale-theme."
  (interactive)
  (load-theme 'velvet-tale t))

(provide-theme 'velvet-tale)

;;; velvet-tale-theme.el ends here
