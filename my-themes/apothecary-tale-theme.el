;;; apothecary-tale-theme.el --- An artisanal light theme on birch paper -*- lexical-binding: t; -*-

;;; Commentary:

;; Birch Paper and Charcoal evoke handwritten labels and aged stationery.
;; Pollen trims the interface; Dried Petals and Olive Sage anchor syntax.
;; Red Sands is used for hints, with deeper earth tones for code so that
;; text remains readable on shaded lines, selections, and code blocks.
;; Muted plum and bottle teal provide complementary syntax colors.

;;; Code:

(require 'tale-themes-common)

(deftheme apothecary-tale
  "An artisanal light theme of birch paper, botanical inks, and earthen pigments.")

(let ((apothecary-palette
       '((bg-main . "#ECE1C9")        ; Birch Paper
         (bg-alt . "#E7DAC0")
         (bg-popup . "#F5ECD9")
         (bg-contrast . "#E2D4B8")
         (bg-code . "#E8DCC5")
         (bg-dim . "#DED1B6")
         (bg-selection . "#E2D4B8")
         (bg-special . "#F2E8D3")

         (fg-main . "#342B22")        ; Charcoal
         (fg-bright . "#281F19")
         (fg-popup . "#342B22")

         (grey-subtle . "#69543F")
         (grey-border . "#CFA96F")    ; Pollen
         (grey-docstring . "#514C34") ; Olive Sage
         (grey-comment-blue . "#69543F")

         (purple . "#5D4656")         ; Dried lavender ink
         (lavender . "#634A38")
         (magenta . "#793828")        ; Dried Petals
         (rose . "#7B4928")           ; Deepened Red Sands
         (green . "#3F5B45")          ; Botanical green
         (teal . "#35595C")           ; Bottle teal
         (yellow . "#805025")         ; Earthy amber ink
         (blue . "#514C34")

         (focus-bg . "#E2D4B8")
         (hover-bg . "#E7DAC0")
         (primary-selection . "#E2D4B8")
         (secondary-selection . "#E4DCC9")
         (visual-selection . "#E2D4B8")

         (success-fg . "#3F5B45")
         (warning-fg . "#78491F")
         (error-fg . "#793828")

         (diff-added-bg . "#DDE2C9")
         (diff-added-fg . "#3F5B45")
         (diff-removed-bg . "#EAD3C3")
         (diff-removed-fg . "#793828")
         (diff-changed-bg . "#EDDBB6")
         (diff-changed-fg . "#78491F")

         (hint-fg . "#8D5830")        ; Red Sands
         (completion-bg . "#F5ECD9"))))

  (tale-themes--create-theme 'apothecary-tale apothecary-palette)
  (tale-themes--set-variables 'apothecary-tale apothecary-palette))

;;;###autoload
(defun apothecary-tale-theme ()
  "Apply the apothecary-tale-theme."
  (interactive)
  (load-theme 'apothecary-tale t))

(provide-theme 'apothecary-tale)

;;; apothecary-tale-theme.el ends here
