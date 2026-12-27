;;; consoli-markdown.el --- Reading view for Markdown -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'dom)
(require 'face-remap)
(require 'olivetti)
(require 'seq)
(require 'shr)
(require 'url-util)

(defgroup consoli-markdown nil
  "Rendered Markdown reading view."
  :group 'text)

(defface consoli-markdown-prose
  '((t :inherit variable-pitch))
  "Use the same prose font as Org's variable-pitch mode."
  :group 'consoli-markdown)

(defface consoli-markdown-heading-1
  '((t :inherit font-lock-function-name-face))
  "Document title in rendered Markdown."
  :group 'consoli-markdown)

(defface consoli-markdown-heading-2
  '((t :inherit font-lock-keyword-face))
  "Section heading in rendered Markdown."
  :group 'consoli-markdown)

(defface consoli-markdown-heading-3
  '((t :inherit font-lock-type-face))
  "Subsection heading in rendered Markdown."
  :group 'consoli-markdown)

(defface consoli-markdown-heading-4
  '((t :inherit font-lock-builtin-face))
  "Fourth-level heading in rendered Markdown."
  :group 'consoli-markdown)

(defface consoli-markdown-heading-5
  '((t :inherit font-lock-constant-face))
  "Fifth-level heading in rendered Markdown."
  :group 'consoli-markdown)

(defface consoli-markdown-heading-6
  '((t :inherit font-lock-variable-name-face))
  "Sixth-level heading in rendered Markdown."
  :group 'consoli-markdown)

(defface consoli-markdown-code
  '((t :inherit fixed-pitch :extend t))
  "Code in rendered Markdown."
  :group 'consoli-markdown)

(defface consoli-markdown-quote
  '((t :inherit shadow :slant italic))
  "Block quotes in rendered Markdown."
  :group 'consoli-markdown)

(defface consoli-markdown-table-header
  '((((class color) (background light)) :background "#e6e9ed" :weight bold)
    (((class color) (background dark)) :background "#30343b" :weight bold)
    (t :weight bold :underline t))
  "Header row in a rendered Markdown table."
  :group 'consoli-markdown)

(defface consoli-markdown-table-row
  '((((class color) (background light)) :background "#f3f4f6")
    (((class color) (background dark)) :background "#202329"))
  "Alternating row in a rendered Markdown table."
  :group 'consoli-markdown)

(defconst consoli-markdown--width 84
  "Maximum width of the reading column in frame columns.")

(defvar-local consoli-markdown--source nil)
(defvar-local consoli-markdown--preview-buffer nil)

(defun consoli-markdown--document (source)
  "Convert the current contents of SOURCE to an HTML DOM."
  (unless (libxml-available-p)
    (user-error "Markdown preview needs Emacs built with libxml2"))
  (let ((converter (or (executable-find "cmark-gfm")
                       (user-error "Install cmark-gfm to render Markdown")))
        (text (with-current-buffer source
                (save-restriction
                  (widen)
                  (buffer-substring-no-properties (point-min) (point-max)))))
        (coding-system-for-read 'utf-8-unix)
        (coding-system-for-write 'utf-8-unix))
    (with-temp-buffer
      (insert text)
      (unless (eq 0 (call-process-region
                     (point-min) (point-max) converter t '(t nil) nil
                     "-e" "footnotes" "-e" "table" "-e" "strikethrough"
                     "-e" "autolink" "-e" "tasklist"))
        (user-error "cmark-gfm could not render this buffer"))
      (libxml-parse-html-region (point-min) (point-max)))))

(defun consoli-markdown--add-heading-ids (document)
  "Add fragment targets for Markdown headings in DOCUMENT."
  (let ((used (make-hash-table :test #'equal)))
    (dolist (heading
             (dom-search document
                         (lambda (node)
                           (memq (dom-tag node) '(h1 h2 h3 h4 h5 h6)))))
      (let* ((title (downcase (string-trim (dom-inner-text heading))))
             (slug (replace-regexp-in-string
                    "[[:space:]]" "-"
                    (replace-regexp-in-string "[^[:alnum:]_[:space:]-]" "" title)))
             (id slug)
             (suffix 1))
        (while (gethash id used)
          (setq id (format "%s-%d" slug suffix)
                suffix (1+ suffix)))
        (puthash id t used)
        (dom-set-attribute heading 'id id)))))

(defun consoli-markdown--checkbox (node)
  "Render a disabled task-list checkbox from NODE."
  (when (equal (dom-attr node 'type) "checkbox")
    (shr-insert (if (assq 'checked (dom-attributes node)) "☑" "☐"))))

(defun consoli-markdown--heading (node)
  "Render NODE with the color of its heading level."
  (shr-ensure-paragraph)
  (pcase-let ((`(,level ,height ,face)
               (alist-get (dom-tag node)
                          '((h1 1 1.75 consoli-markdown-heading-1)
                            (h2 2 1.42 consoli-markdown-heading-2)
                            (h3 3 1.18 consoli-markdown-heading-3)
                            (h4 4 1.0 consoli-markdown-heading-4)
                            (h5 5 1.0 consoli-markdown-heading-5)
                            (h6 6 1.0 consoli-markdown-heading-6))))
              (start (point)))
    (shr-generic node)
    (add-face-text-property start (point)
                            (list (list :height height :weight 'bold :slant 'normal) face))
    (put-text-property start (pos-eol) 'outline-level level))
  (shr-ensure-paragraph))

(defun consoli-markdown--table-heading (node)
  "Render the contents of the table header NODE in bold."
  (shr-fontize-dom node 'bold))

(defun consoli-markdown--table-width (text)
  "Measure table TEXT in pixels on graphical frames and columns otherwise."
  (if shr-use-fonts
      (string-pixel-width text (current-buffer))
    (string-width text)))

(defun consoli-markdown--table-wrap (text width)
  "Wrap propertized table TEXT at WIDTH, preferring word boundaries."
  (if (<= (consoli-markdown--table-width text) width)
      (list text)
    (let ((glyphs (string-glyph-split text))
          (start 0)
          lines)
      (while glyphs
        (let ((end start)
              (used 0)
              last-space after-space)
          (cl-loop for glyph = (car glyphs)
                   while glyph
                   for size = (consoli-markdown--table-width glyph)
                   while (or (= end start) (<= (+ used size) width))
                   do (when (equal glyph " ")
                        (setq last-space end after-space (cdr glyphs)))
                   do (cl-incf end (length glyph))
                   do (cl-incf used size)
                   do (pop glyphs))
          (if (and glyphs last-space (> last-space start))
              (progn
                (push (substring text start last-space) lines)
                (setq start (1+ last-space) glyphs after-space))
            (push (substring text start end) lines)
            (setq start end))
          (while (equal (car glyphs) " ")
            (pop glyphs)
            (cl-incf start))))
      (nreverse lines))))

(defun consoli-markdown--table-space (width edge)
  "Pad to pixel EDGE graphically, or insert WIDTH spaces in a terminal."
  (if shr-use-fonts
      (insert (propertize " " 'display `(space :align-to (,edge))))
    (when (> width 0)
      (insert (make-string width ?\s)))))

(defun consoli-markdown--table-row (cells widths alignments padding face)
  "Insert a table row of CELLS with WIDTHS, ALIGNMENTS, PADDING, and FACE."
  (dotimes (_ (max 1 (apply #'max (mapcar #'length cells))))
    (shr-indent)
    (let ((start (point))
          (edge shr-indentation))
      (cl-loop for column in cells for width across widths
               for alignment in alignments
               for text = (or (car column) "")
               for gap = (max 0 (- width (consoli-markdown--table-width text)))
               for before = (pcase alignment ("right" gap) ("center" (/ gap 2)) (_ 0))
               do (consoli-markdown--table-space (+ padding before)
                                                 (+ edge padding before))
               do (insert text)
               do (cl-incf edge (+ width (* 2 padding)))
               do (consoli-markdown--table-space (+ padding (- gap before)) edge))
      (when face
        (add-face-text-property start (point) face t)))
    (setq cells (mapcar #'cdr cells))
    (insert "\n")))

(defun consoli-markdown--table (node)
  "Render a Markdown table with padded, aligned, alternating rows."
  (let* ((header (dom-by-tag (dom-child-by-tag node 'thead) 'tr))
         (body (dom-by-tag (dom-child-by-tag node 'tbody) 'tr))
         (rows (mapcar #'dom-non-text-children (append header body)))
         (columns (length (car rows)))
         (unit (if shr-use-fonts (frame-char-width) 1))
         (available (- shr-internal-width shr-indentation)))
    (if (or (zerop columns) (< available (* 4 unit columns)))
        (shr-tag-table node)
      (let* ((padding unit)
             (budget (- available (* 2 padding columns)))
             (shr-table-depth (1+ shr-table-depth))
             (natural (make-vector columns 1))
             (alignments (mapcar (lambda (cell) (dom-attr cell 'align)) (car rows)))
             (rendered
              (mapcar (lambda (row)
                        (mapcar (lambda (cell) (nth 3 (shr-render-td-1 cell budget nil)))
                                row))
                      rows)))
        (dolist (row rendered)
          (cl-loop for cell in row for column from 0
                   do (aset natural column
                            (apply #'max (aref natural column)
                                   (mapcar #'consoli-markdown--table-width cell)))))
        (let* ((minimum (min (* 12 unit) (/ budget columns)))
               (base (seq-map (lambda (width) (min width minimum)) natural))
               (base-width (seq-reduce #'+ base 0))
               (extra (- (seq-reduce #'+ natural 0) base-width))
               (remaining (min (- budget base-width) extra))
               (widths (cl-map 'vector
                               (lambda (width floor)
                                 (+ floor (if (zerop extra) 0
                                            (/ (* (- width floor) remaining) extra))))
                               natural base)))
          (shr-ensure-paragraph)
          (cl-loop for row in rendered for index from 0
                   for cells = (cl-loop for lines in row for width across widths
                                        collect (cl-mapcan
                                                 (lambda (line)
                                                   (consoli-markdown--table-wrap line width))
                                                 lines))
                   do (consoli-markdown--table-row
                       cells widths alignments padding
                       (cond ((< index (length header)) 'consoli-markdown-table-header)
                             ((cl-oddp (- index (length header))) 'consoli-markdown-table-row))))
          (shr-ensure-paragraph))))))

(defun consoli-markdown--code-block (node)
  "Render the contents of NODE as a preformatted code block."
  (shr-ensure-paragraph)
  (let ((start (point)))
    (shr-tag-pre node)
    (add-face-text-property start (point) 'consoli-markdown-code)
    (put-text-property start (point) 'line-prefix
                       (propertize "  " 'face 'consoli-markdown-code)))
  (shr-ensure-paragraph))

(defun consoli-markdown--quote (node)
  "Render NODE as an indented block quote."
  (shr-ensure-paragraph)
  (let ((start (point)))
    (shr-tag-blockquote node)
    (add-face-text-property start (point) 'consoli-markdown-quote)))

(defun consoli-markdown--local-path (path)
  "Decode a relative or absolute local link PATH."
  (when (and path (not (file-remote-p default-directory))
             (not (string-match-p "\\`\\(?:[[:alpha:]][[:alnum:]+.-]*:\\|//\\)" path)))
    (let ((file (expand-file-name
                 (decode-coding-string (url-unhex-string path) 'utf-8))))
      (unless (file-remote-p file) file))))

(defun consoli-markdown--image (node)
  "Render a local image from NODE, or show its alternative text."
  (let* ((src (dom-attr node 'src))
         (alt (or (dom-attr node 'alt) "Image"))
         (file (and (zerop shr-table-depth) (display-graphic-p)
                    (consoli-markdown--local-path src)))
         (image (and file (file-regular-p file) (file-readable-p file)
                     (ignore-errors
                       (create-image file nil nil
                                     :max-width (* shr-width (frame-char-width))
                                     :max-height (frame-pixel-height)
                                     :ascent 'center)))))
    (if image
        (progn
          (shr-ensure-newline)
          (insert-image image (if (string-empty-p alt) "Image" alt))
          (shr-ensure-newline))
      (shr-insert (if (string-empty-p alt) "Image" alt)))))

(defun consoli-markdown--jump (fragment)
  "Jump to the rendered target named by FRAGMENT."
  (let ((id (decode-coding-string (url-unhex-string fragment) 'utf-8))
        (position (point-min)))
    (while (and (< position (point-max))
                (not (member id (get-text-property position 'shr-target-id))))
      (setq position
            (next-single-property-change position 'shr-target-id nil (point-max))))
    (when (= position (point-max))
      (user-error "Heading or anchor not found: %s" id))
    (goto-char position)))

(defun consoli-markdown-follow-link (&optional event)
  "Open the rendered link at point or at mouse EVENT."
  (interactive (list last-nonmenu-event))
  (when (mouse-event-p event)
    (mouse-set-point event))
  (let ((url (get-text-property (point) 'shr-url)))
    (unless url (user-error "No link at point"))
    (pcase-let* ((parts (split-string url "#"))
                 (path (car parts))
                 (fragment (when (cdr parts) (string-join (cdr parts) "#")))
                 (file (unless (string-empty-p path)
                         (consoli-markdown--local-path path))))
      (cond
       ((string-empty-p path)
        (if (string-empty-p fragment)
            (goto-char (point-min))
          (consoli-markdown--jump fragment)))
       (file
        (unless (file-exists-p file)
          (user-error "File not found: %s" file))
        (find-file file)
        (when (derived-mode-p 'markdown-mode 'markdown-ts-mode)
          (consoli-markdown-preview)
          (when fragment (consoli-markdown--jump fragment))))
       ((string-prefix-p "//" url) (browse-url (concat "https:" url)))
       ((string-match-p "\\`\\(?:https?\\|mailto\\):" url) (browse-url url))
       (t (user-error "Unsupported link: %s" url))))))

(defun consoli-markdown-refresh ()
  "Render the source again, including unsaved edits."
  (interactive)
  (unless (buffer-live-p consoli-markdown--source)
    (user-error "The Markdown source buffer was closed"))
  (let* ((source consoli-markdown--source)
         (document (consoli-markdown--document source))
         (width (max 12 (min consoli-markdown--width
                             (- (window-total-width) 4))))
         (line (line-number-at-pos))
         (inhibit-read-only t)
         (shr-width width)
         (shr-use-fonts (display-graphic-p))
         (shr-use-colors nil)
         (shr-inhibit-images t)
         (shr-bullet "•  ")
         (shr-hr-line ?─)
         (shr-external-rendering-functions
          '((h1 . consoli-markdown--heading)
            (h2 . consoli-markdown--heading)
            (h3 . consoli-markdown--heading)
            (h4 . consoli-markdown--heading)
            (h5 . consoli-markdown--heading)
            (h6 . consoli-markdown--heading)
            (input . consoli-markdown--checkbox)
            (pre . consoli-markdown--code-block)
            (blockquote . consoli-markdown--quote)
            (table . consoli-markdown--table)
            (th . consoli-markdown--table-heading)
            (img . consoli-markdown--image))))
    (consoli-markdown--add-heading-ids document)
    (setq default-directory (buffer-local-value 'default-directory source)
          olivetti-body-width (+ width 2))
    (atomic-change-group
      (erase-buffer)
      (shr-insert-document document))
    (if olivetti-mode
        (olivetti-set-buffer-windows)
      (olivetti-mode 1))
    (goto-char (point-min))
    (forward-line (1- line))
    (set-buffer-modified-p nil)))

(defun consoli-markdown-edit ()
  "Return to the original Markdown buffer."
  (interactive)
  (if (buffer-live-p consoli-markdown--source)
      (switch-to-buffer consoli-markdown--source)
    (quit-window)))

(defvar-keymap consoli-markdown-view-mode-map
  "C-x C-q" #'consoli-markdown-edit
  "q" #'consoli-markdown-edit
  "g" #'consoli-markdown-refresh
  "TAB" #'shr-next-link
  "<backtab>" #'shr-previous-link)

(define-key consoli-markdown-view-mode-map [remap shr-browse-url]
            #'consoli-markdown-follow-link)

(define-derived-mode consoli-markdown-view-mode special-mode "Markdown View"
  "Read a rendered Markdown document."
  (setq-local cursor-type '(bar . 1)
              line-spacing 0.18
              olivetti-minimum-body-width 12
              truncate-lines nil
              header-line-format " ")
  (face-remap-add-relative 'shr-text 'consoli-markdown-prose)
  (face-remap-add-relative 'shr-code 'consoli-markdown-code))

;;;###autoload
(defun consoli-markdown-preview ()
  "Open the current Markdown buffer in a rendered reading view."
  (interactive)
  (let ((source (current-buffer)))
    (unless (buffer-live-p consoli-markdown--preview-buffer)
      (setq consoli-markdown--preview-buffer
            (generate-new-buffer (format "*Markdown: %s*" (buffer-name)))))
    (let ((preview consoli-markdown--preview-buffer))
      (with-current-buffer preview
        (unless (derived-mode-p 'consoli-markdown-view-mode)
          (consoli-markdown-view-mode))
        (setq consoli-markdown--source source)
        (consoli-markdown-refresh))
      (switch-to-buffer preview))))

(provide 'consoli-markdown)
;;; consoli-markdown.el ends here
