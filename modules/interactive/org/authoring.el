;;; authoring.el --- Org mode: authoring shortcuts -*- lexical-binding: t; -*-

;;; Commentary:
;; Authoring helpers, inline template completion, and semantic writing shortcuts.

;;; Code:

(require 'hub-utils)

(require 'hub-denote)
(require 'hub-noise)
(require 'hub-org-callout)
(require 'cl-lib)
(require 'face-remap)
(require 'subr-x)

(defun hub/org-setup-proportional-text ()
  "Use proportional prose when visiting an Org file in graphical Emacs."
  (when (and buffer-file-name (display-graphic-p))
    (variable-pitch-mode 1)))

(add-hook 'org-mode-hook #'hub/org-setup-proportional-text)

(with-eval-after-load 'org-modern
  ;; Match the fixed-pitch family without overriding the labels' size or weight.
  (let ((family (face-attribute 'fixed-pitch :family nil 'default)))
    (dolist (face '(org-modern-todo org-modern-done org-modern-tag))
      (set-face-attribute face nil :family family))))

(defvar-local hub/org--task-styling nil
  "Whether to preview Org Modern task markup in this buffer.")

(defvar-local hub/org--article-headings nil
  "Whether to hide the full heading prefix in this buffer.")

(defface hub/org-article-ink
  '((((class color) (background light)) :foreground "#18312D")
    (((class color) (background dark)) :foreground "#DCE8E2"))
  "Prose ink of the personal article palette."
  :group 'org)

(defface hub/org-article-heading-ink
  '((((class color) (background light)) :foreground "#2E514B")
    (((class color) (background dark)) :foreground "#B9DCCD"))
  "Quiet green ink shared by article headings at every level."
  :group 'org)

(defface hub/org-article-accent
  '((((class color) (background light)) :foreground "#3D7A70")
    (((class color) (background dark)) :foreground "#88B8AC"))
  "Article accent for links and note markers."
  :group 'org)

(defface hub/org-article-gutter
  '((((class color) (background light)) :inherit fixed-pitch :height 0.8 :weight normal :foreground "#64756F")
    (((class color) (background dark)) :inherit fixed-pitch :height 0.8 :weight normal :foreground "#A0AEA8")
    (t :inherit fixed-pitch))
  "Quiet depth label next to an article heading."
  :group 'org)

(defconst hub/org--article-heading-scale
  '((org-document-title 1.65 bold)
    (org-level-1 1.48 bold) (org-level-2 1.32 bold)
    (org-level-3 1.15 semibold) (org-level-4 1.05 semibold)
    (org-level-5 1.0 normal) (org-level-6 1.0 normal)
    (org-level-7 1.0 normal) (org-level-8 1.0 normal))
  "Article heading scale relative to the body size.")

(defvar-local hub/org--article-face-cookies nil
  "Face remappings owned by Article style in this buffer.")

(defvar-local hub/org--article-gutter-layout nil
  "Window and margin for which the current label capacity was computed.")

(defvar-local hub/org--article-gutter-columns nil
  "Available label-font columns, or nil outside graphical Article style.")

(defvar-local hub/org--article-heading-spacing t
  "Non-nil to add display-only space above Article headings.")

(defvar-local hub/org--article-heading-spacers nil
  "Vector of zero-width display spaces indexed by heading level minus one.")

(defun hub/org--article-face-ascent (window face)
  "Return the ascent of FACE as displayed in WINDOW."
  (when-let* ((font (font-at 0 window (propertize "A" 'face face))))
    (aref (query-font font) 4)))

(defun hub/org--make-article-heading-spacers (window)
  "Build first-line spacers for Article headings displayed in WINDOW."
  (let (body)
    (vconcat
     (cl-mapcar (lambda (face fraction)
		  (when-let* ((ascent (hub/org--article-face-ascent window face)))
		    (unless body (setq body (window-font-height window)))
		    `(space :width (0) :height (,(+ ascent (round (* body fraction))))
			    :ascent 100)))
		'(org-level-1 org-level-2 org-level-3) '(0.75 0.5 0.25)))))

(defun hub/org--update-article-gutter (window)
  "Refresh WINDOW's gutter and spacing when its layout changes."
  ;; Choose one stable layout if the same buffer is shown in several windows.
  (when (eq window (get-buffer-window (current-buffer) t))
    (let* ((margin (or (car (window-margins window)) 0))
	   (char-width (frame-char-width (window-frame window)))
	   (layout (list window margin char-width (frame-char-height (window-frame window))
			 text-scale-mode-amount)))
      (unless (equal layout hub/org--article-gutter-layout)
	(setq hub/org--article-gutter-layout layout)
	(let ((columns (if (zerop margin)
			   0
			 (/ (* margin char-width)
			    (max 1 (window-font-width window 'hub/org-article-gutter))))))
	  (let ((spacers (hub/org--make-article-heading-spacers window)))
	    (unless (and (equal columns hub/org--article-gutter-columns)
			 (equal spacers hub/org--article-heading-spacers))
	      (setq hub/org--article-gutter-columns columns
		    hub/org--article-heading-spacers spacers)
	      (font-lock-flush))))))))

(defun hub/org--article-heading-display ()
  "Return the display label for the heading prefix in the current match."
  (if (not hub/org--article-gutter-columns)
      ""
    (let* ((label (format "H%d" (- (match-end 1) (match-beginning 1))))
	   (padding (- hub/org--article-gutter-columns (length label) 1)))
      (if (< padding 0)
	  (propertize (concat label " ") 'face 'hub/org-article-gutter)
	`((margin left-margin)
	  ,(propertize (concat (make-string padding ?\s) label)
		       'face 'hub/org-article-gutter))))))

(defun hub/org--article-apply-heading-spacer ()
  "Put the heading spacer on the space after the stars in the current match."
  (let ((level-index (1- (- (match-end 1) (match-beginning 1))))
	(start (match-beginning 0))
	(space (match-end 1)))
    (when (and hub/org--article-heading-spacing
	       (< level-index (length hub/org--article-heading-spacers))
	       (> start (point-min))
	       (save-match-data
		 (save-excursion
		   (goto-char start)
		   (forward-line -1)
		   (not (looking-at-p "[ \t]*$")))))
      (when-let* ((display (aref hub/org--article-heading-spacers level-index)))
	;; Using the existing prefix space keeps the spacer on the first
	;; visual line and lets Org Modern clean it up with the gutter label.
	(put-text-property space (1+ space) 'display display))))
  nil)

(defconst hub/org--article-heading-keywords
  '(("^\\(\\*+\\) "
     (0 (list 'face nil 'display (hub/org--article-heading-display)))
     (0 (hub/org--article-apply-heading-spacer))))
  "Replace heading prefixes for display without marking headings invisible.")

(defun hub/org--update-article-style (window)
  "Apply or remove Article colours and gutter for the buffer shown in WINDOW."
  (mapc #'face-remap-remove-relative hub/org--article-face-cookies)
  (remove-hook 'pre-redisplay-functions #'hub/org--update-article-gutter t)
  (setq hub/org--article-face-cookies nil
	hub/org--article-gutter-layout nil
	hub/org--article-gutter-columns nil
	hub/org--article-heading-spacers nil)
  (let ((frame (and window (window-frame window))))
    (when (and hub/org--article-headings (display-graphic-p frame))
      (let ((body-size (face-attribute 'default :height frame t))
	    (family (face-attribute 'variable-pitch :family frame 'default)))
	(push (face-remap-add-relative 'default 'hub/org-article-ink)
	      hub/org--article-face-cookies)
	(dolist (face '(org-link org-footnote))
	  (push (face-remap-add-relative face 'hub/org-article-accent)
		hub/org--article-face-cookies))
	(pcase-dolist (`(,face ,scale ,weight) hub/org--article-heading-scale)
	  (push (face-remap-add-relative face 'hub/org-article-heading-ink
					 (list :family family :height (round (* body-size scale))
					       :weight weight))
		hub/org--article-face-cookies)))
      (setq hub/org--article-gutter-columns 0)
      (when window
	(hub/org--update-article-gutter window))
      (add-hook 'pre-redisplay-functions #'hub/org--update-article-gutter nil t))))

(defun hub/org--refresh-styling-previews ()
  "Apply the active styling previews without enabling other Org Modern features."
  ;; Org Modern constructs its font-lock rules on activation.
  (font-lock-remove-keywords nil hub/org--article-heading-keywords)
  (when (bound-and-true-p org-modern-mode)
    (org-modern-mode -1))
  (when (or hub/org--task-styling hub/org--article-headings)
    (dolist (option '(org-modern-star org-modern-hide-stars
				      org-modern-timestamp org-modern-table
				      org-modern-priority org-modern-list org-modern-horizontal-rule
				      org-modern-block-name org-modern-block-fringe org-modern-keyword
				      org-modern-footnote org-modern-internal-target
				      org-modern-radio-target org-modern-progress))
      (set (make-local-variable option) nil))
    (dolist (option '(org-modern-todo org-modern-tag org-modern-checkbox))
      (set (make-local-variable option)
	   (and hub/org--task-styling (default-value option))))
    (org-modern-mode 1)
    ;; Org folding skips headings whose first character is invisible.
    (when hub/org--article-headings
      (font-lock-add-keywords nil hub/org--article-heading-keywords 'append))))

(defun hub/org-toggle-task-styling ()
  "Toggle Org Modern TODO labels, tags, and checkboxes in this buffer."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Task styling is only available in Org buffers"))
  (require 'org-modern)
  (setq hub/org--task-styling (not hub/org--task-styling))
  (hub/org--refresh-styling-previews))

(defun hub/org--set-article-style (enabled window)
  "Set Article style to ENABLED in the Org buffer shown in WINDOW."
  (setq hub/org--article-headings enabled)
  (hub/org--update-article-style window)
  (hub/org--refresh-styling-previews))

(defun hub/org--declares-article-class-p ()
  "Return non-nil if this Org file declares the `hub-article' LaTeX class.
Read the first nonempty declaration in this buffer without following setup files."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((case-fold-search t))
	(catch 'class
	  (while (re-search-forward "^[ \t]*#\\+LATEX_CLASS:[ \t]*" nil t)
	    (let* ((element (org-element-at-point))
		   (value (and (org-element-type-p element 'keyword)
			       (equal (org-element-property :key element) "LATEX_CLASS")
			       (org-element-property :value element))))
	      (when (and value (not (string-empty-p (string-trim value))))
		(throw 'class (equal (string-trim value) "hub-article")))))
	  nil)))))

(defun hub/org--apply-article-default (window)
  "Choose the default Article style at the first graphical display in WINDOW."
  (when (display-graphic-p (window-frame window))
    (remove-hook 'pre-redisplay-functions #'hub/org--apply-article-default t)
    (when (and (not (bound-and-true-p org-indent-mode))
	       (or (hub/denote-source-note-file-p buffer-file-name)
		   (hub/org--declares-article-class-p))
	       (require 'org-modern nil t))
      (hub/org--set-article-style t window))))

(defun hub/org--queue-article-default ()
  "Defer selecting an Article default until an authored Org file is displayed."
  (when (and buffer-file-name (not (hub/noise-file-p buffer-file-name)))
    (add-hook 'pre-redisplay-functions #'hub/org--apply-article-default nil t)))

(add-hook 'org-mode-hook #'hub/org--queue-article-default)

(defun hub/org-toggle-article-headings ()
  "Toggle Article typography and heading labels without changing Org source."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Article headings are only available in Org buffers"))
  (when (and (not hub/org--article-headings) (bound-and-true-p org-indent-mode))
    (user-error "Turn off Org Indent mode before enabling article headings"))
  (require 'org-modern)
  (remove-hook 'pre-redisplay-functions #'hub/org--apply-article-default t)
  (hub/org--set-article-style (not hub/org--article-headings)
			      (get-buffer-window (current-buffer) t)))

(defun hub/org-toggle-article-heading-spacing ()
  "Toggle display-only space above headings in the current Article buffer."
  (interactive)
  (unless hub/org--article-gutter-columns
    (user-error "Enable graphical Article style before toggling heading spacing"))
  (setq hub/org--article-heading-spacing (not hub/org--article-heading-spacing))
  (font-lock-flush))

(defconst hub/org-confluence-status-colours
  '("Grey" "Red" "Yellow" "Green" "Blue" "Purple")
  "Confluence status colours offered by Org authoring shortcuts.")

(defvar-local hub/org-epigraph--overlays nil
  "Display overlays used to right-align epigraph block contents.")

(defface hub/org-confluence-status-grey
  '((t :inherit default :foreground "#172B4D" :background "#DFE1E6" :box (:line-width (1 . -1) :color "#DFE1E6")))
  "Face for grey Confluence status links."
  :group 'hub/org)

(defface hub/org-confluence-status-red
  '((t :inherit default :foreground "#FFFFFF" :background "#DE350B" :box (:line-width (1 . -1) :color "#DE350B")))
  "Face for red Confluence status links."
  :group 'hub/org)

(defface hub/org-confluence-status-yellow
  '((t :inherit default :foreground "#172B4D" :background "#FFAB00" :box (:line-width (1 . -1) :color "#FFAB00")))
  "Face for yellow Confluence status links."
  :group 'hub/org)

(defface hub/org-confluence-status-green
  '((t :inherit default :foreground "#FFFFFF" :background "#00875A" :box (:line-width (1 . -1) :color "#00875A")))
  "Face for green Confluence status links."
  :group 'hub/org)

(defface hub/org-confluence-status-blue
  '((t :inherit default :foreground "#FFFFFF" :background "#0052CC" :box (:line-width (1 . -1) :color "#0052CC")))
  "Face for blue Confluence status links."
  :group 'hub/org)

(defface hub/org-confluence-status-purple
  '((t :inherit default :foreground "#FFFFFF" :background "#6554C0" :box (:line-width (1 . -1) :color "#6554C0")))
  "Face for purple Confluence status links."
  :group 'hub/org)

(defun hub/org-confluence-status-face (colour)
  "Return a status chip face for COLOUR."
  (pcase (downcase (or colour ""))
    ("red" 'hub/org-confluence-status-red)
    ("yellow" 'hub/org-confluence-status-yellow)
    ("green" 'hub/org-confluence-status-green)
    ("blue" 'hub/org-confluence-status-blue)
    ("purple" 'hub/org-confluence-status-purple)
    (_ 'hub/org-confluence-status-grey)))

(defun hub/org-confluence-status-activate (start end _path bracketp)
  "Add chip-like display properties to a generic or legacy status link.

START and END delimit the link.  BRACKETP is non-nil for bracket links with an
optional description."
  (when bracketp
    (save-excursion
      (goto-char start)
      (when (re-search-forward "\\[\\[\\(?:status\\|confluence-status\\):[^]]+\\]\\[\\([^]]+\\)\\]\\]" end t)
	(let* ((description-start (match-beginning 1))
	       (description-end (match-end 1))
	       (display-title (upcase (match-string-no-properties 1))))
	  (add-text-properties description-start description-end
			       `(display ,display-title)))))))

(with-eval-after-load 'ol
  (dolist (protocol '("status" "confluence-status"))
    (org-link-set-parameters
     protocol
     :face #'hub/org-confluence-status-face
     :activate-func #'hub/org-confluence-status-activate)))

(defun hub/org-yas-ready-p ()
  "Return non-nil when Yasnippet can expand snippets in this buffer."
  (and (fboundp 'yas-expand-snippet)
       (bound-and-true-p yas-minor-mode)))

(defun hub/org-callout-template-snippet ()
  "Return a Yasnippet-compatible semantic callout template."
  (format "#+ATTR_CALLOUT: :type ${1|%s|} :title \"${2:Title}\"\n#+begin_callout\n$0\n#+end_callout"
	  (string-join hub/org-callout-types ",")))

(defun hub/org-quote-template-snippet (author)
  "Return a Yasnippet-compatible quote template with optional AUTHOR."
  (concat (unless (string-empty-p author)
	    (format "#+ATTR_QUOTE: :author %S\n" author))
	  "#+begin_quote\n$0\n#+end_quote"))

(defun hub/org-image-template-snippet ()
  "Return a Yasnippet-compatible Org image template."
  "#+CAPTION: ${1:}\n[[${2:./img/image.png}]]")

(defun hub/org-remove-empty-caption-at (marker)
  "Remove an empty Org #+CAPTION line at MARKER."
  (when (marker-buffer marker)
    (with-current-buffer (marker-buffer marker)
      (save-excursion
	(goto-char marker)
	(when (looking-at "^[ \t]*#\\+CAPTION:[ \t]*$")
	  (delete-region (line-beginning-position)
			 (min (point-max) (1+ (line-end-position)))))))))

(defun hub/org-expand-image-snippet (snippet caption-marker)
  "Expand image SNIPPET and cleanup empty caption at CAPTION-MARKER."
  (letrec ((cleanup (lambda ()
		      (remove-hook 'yas-after-exit-snippet-hook cleanup t)
		      (hub/org-remove-empty-caption-at caption-marker))))
    (add-hook 'yas-after-exit-snippet-hook cleanup nil t)
    (yas-expand-snippet snippet)))

(defun hub/org-image-template-path (path)
  "Return image PATH for insertion in the current Org buffer."
  (let ((expanded (expand-file-name path)))
    (if buffer-file-name
	(let ((relative (file-relative-name expanded (file-name-directory buffer-file-name))))
	  (if (or (string-prefix-p "../" relative)
		  (string-prefix-p "/" relative))
	      expanded
	    (concat "./" relative)))
      expanded)))

(defun hub/org-insert-image-template ()
  "Insert an Org image template at point.

When Yasnippet is available, an empty caption field is removed after the
snippet exits.  Skipping the caption with TAB or clearing it therefore leaves
only the image link."
  (interactive)
  (if (hub/org-yas-ready-p)
      (hub/org-expand-image-snippet (hub/org-image-template-snippet) (point-marker))
    (let ((caption (read-string "Image caption: "))
	  (path (hub/org-image-template-path (read-file-name "Image file: "))))
      (unless (string-empty-p caption)
	(insert (format "#+CAPTION: %s\n" caption)))
      (insert (format "[[%s]]" path)))))

(defun hub/org-tempo-complete-image ()
  "Expand the `<im' Org Tempo shortcut as an image template."
  (when (looking-back "^ *\\(<im\\)" (line-beginning-position))
    (replace-match "" t t nil 1)
    (hub/org-insert-image-template)
    t))

(defun hub/org-insert-callout-template ()
  "Insert a semantic Org callout template at point."
  (interactive)
  (if (hub/org-yas-ready-p)
      (yas-expand-snippet (hub/org-callout-template-snippet))
    (let* ((type (completing-read "Callout type: " hub/org-callout-types nil t nil nil "info"))
	   (title (read-string "Callout title: ")))
      (insert (format "#+ATTR_CALLOUT: :type %s" type))
      (unless (string-empty-p title)
	(insert (format " :title %S" title)))
      (insert "\n#+begin_callout\n\n#+end_callout")
      (forward-line -1))))

(defun hub/org-tempo-complete-callout ()
  "Expand the `<co' Org Tempo shortcut as a semantic callout."
  (when (looking-back "^ *\\(<co\\)" (line-beginning-position))
    (replace-match "" t t nil 1)
    (hub/org-insert-callout-template)
    t))

(defun hub/org-insert-quote-template ()
  "Insert an Org quote template, prompting for an optional author."
  (interactive)
  (let ((author (string-trim (read-string "Quote author (optional): "))))
    (if (hub/org-yas-ready-p)
	(yas-expand-snippet (hub/org-quote-template-snippet author))
      (insert (hub/org-quote-template-snippet author))
      (search-backward "$0" nil t)
      (replace-match "" t t))))

(defun hub/org-tempo-complete-quote ()
  "Expand the `<q' Org Tempo shortcut as a semantic quote."
  (when (looking-back "^ *\\(<q\\)" (line-beginning-position))
    (replace-match "" t t nil 1)
    (hub/org-insert-quote-template)
    t))

(defun hub/org-footnote-definition-point (label &optional separator)
  "Create footnote definition for LABEL and return its insertion point.
SEPARATOR replaces Org's default post-label separator when non-nil."
  (require 'org-footnote)
  (let ((definition-start (org-footnote-create-definition label))
	(separator (or separator " ")))
    (goto-char definition-start)
    (search-forward (format "[fn:%s]" label) nil t)
    (when (looking-at "[ \t]*")
      (replace-match separator t t))
    (point)))

(defun hub/org-sort-footnotes ()
  "Sort Org footnote definitions to match reference order."
  (require 'org-footnote)
  (org-footnote-sort))

(defun hub/org-expand-footnote-snippet (label return-marker)
  "Expand a footnote body snippet for LABEL and return to RETURN-MARKER."
  (ignore label)
  (letrec ((return-to-reference
	    (lambda ()
	      (remove-hook 'yas-after-exit-snippet-hook return-to-reference t)
	      (hub/org-sort-footnotes)
	      (when (marker-buffer return-marker)
		(goto-char return-marker)))))
    (add-hook 'yas-after-exit-snippet-hook return-to-reference nil t)
    (yas-expand-snippet "${1:Footnote text}")))

(defun hub/org-footnote-insert-properties (properties)
  "Insert footnote metadata PROPERTIES at point.
PROPERTIES is an alist of Org property names to values."
  (when properties
    (insert "\n:PROPERTIES:\n")
    (dolist (property properties)
      (insert (format ":%s: %s\n" (car property) (cdr property))))
    (insert ":END:\n")))

(defun hub/org-insert-footnote-template-with-properties (&optional properties prompt separator)
  "Insert a footnote reference and edit its definition with PROPERTIES.
PROMPT is used when Yasnippet is unavailable.  With Yasnippet, point returns to
original text after leaving the footnote body field.  SEPARATOR replaces Org's
default post-label separator when non-nil."
  (require 'org-footnote)
  (let* ((label (org-footnote-unique-label))
	 (reference-end nil)
	 (definition-point nil))
    (insert (format "[fn:%s]" label))
    (setq reference-end (point-marker))
    (setq definition-point (hub/org-footnote-definition-point label separator))
    (goto-char definition-point)
    (hub/org-footnote-insert-properties properties)
    (if (hub/org-yas-ready-p)
	(hub/org-expand-footnote-snippet label reference-end)
      (insert (read-string (or prompt "Footnote: ")))
      (hub/org-sort-footnotes)
      (goto-char reference-end))))

(defun hub/org-insert-footnote-template ()
  "Insert a footnote reference and edit its bottom definition.

With Yasnippet, point returns to the original text after leaving the footnote
body field.  Without Yasnippet, prompt for the body immediately and return."
  (interactive)
  (hub/org-insert-footnote-template-with-properties nil "Footnote: "))

(defun hub/org-insert-traditional-footnote-template ()
  "Insert a footnote forced to remain a traditional bottom footnote."
  (interactive)
  (hub/org-insert-footnote-template-with-properties
   '(("HUB_NOTE_KIND" . "footnote"))
   "Footnote: "))

(defun hub/org-insert-forced-footnote-template ()
  "Insert a colon-separated footnote forced to stay a bottom footnote."
  (interactive)
  (hub/org-insert-footnote-template-with-properties
   '(("HUB_NOTE_KIND" . "footnote"))
   "Footnote: "
   ":"))

(defun hub/org-tempo-complete-footnote-kind (shortcut insert-function)
  "Expand SHORTCUT and call INSERT-FUNCTION for an inline footnote."
  (when (looking-back (format "\\(<%s\\)" (regexp-quote shortcut)) (line-beginning-position))
    (replace-match "" t t nil 1)
    (funcall insert-function)
    t))

(defun hub/org-tempo-complete-footnote ()
  "Expand the `<fn' Org Tempo shortcut as a default footnote or sidenote.

Unlike block-oriented Org Tempo shortcuts, footnotes are inline text objects, so
this shortcut is intentionally accepted anywhere on the current line."
  (hub/org-tempo-complete-footnote-kind "fn" #'hub/org-insert-footnote-template))

(defun hub/org-tempo-complete-traditional-footnote ()
  "Expand the `<ft' Org Tempo shortcut as a traditional bottom footnote."
  (hub/org-tempo-complete-footnote-kind "ft" #'hub/org-insert-traditional-footnote-template))

(defun hub/org-tempo-complete-forced-footnote ()
  "Expand the `<ff' Org Tempo shortcut as a colon-separated bottom footnote."
  (hub/org-tempo-complete-footnote-kind "ff" #'hub/org-insert-forced-footnote-template))

(defun hub/org-insert-confluence-status ()
  "Insert an Org link representing a Confluence status macro."
  (interactive)
  (let* ((colour (completing-read "Status colour: " hub/org-confluence-status-colours nil t nil nil "Grey"))
	 (title (upcase (read-string "Status text: " colour))))
    (insert (format "[[confluence-status:%s][%s]]" colour title))))

(defun hub/org-tempo-complete-status ()
  "Expand the `<st' Org Tempo shortcut as a Confluence status link."
  (when (looking-back "\\(<st\\)" (line-beginning-position))
    (replace-match "" t t nil 1)
    (hub/org-insert-confluence-status)
    t))

(defun hub/org-epigraph--clear-overlays ()
  "Remove epigraph display overlays in the current buffer."
  (mapc #'delete-overlay hub/org-epigraph--overlays)
  (setq hub/org-epigraph--overlays nil))

(defun hub/org-epigraph--display-width ()
  "Return the display width used for Org epigraph alignment."
  (max 1
       (min (or (and (boundp 'visual-fill-column-width)
		     visual-fill-column-width)
		fill-column)
	    (window-body-width))))

(defun hub/org-epigraph--line-text ()
  "Return visible text for the current line without final newline."
  (buffer-substring-no-properties (line-beginning-position) (line-end-position)))

(defun hub/org-epigraph-refresh-overlays (&rest _ignore)
  "Right-align contents of Org epigraph blocks with display overlays."
  (when (derived-mode-p 'org-mode)
    (hub/org-epigraph--clear-overlays)
    (save-excursion
      (goto-char (point-min))
      (let ((case-fold-search t)
	    (width (hub/org-epigraph--display-width)))
	(while (re-search-forward "^[[:blank:]]*#\\+begin_epigraph\\b.*$" nil t)
	  (let ((limit (save-excursion
			 (and (re-search-forward "^[[:blank:]]*#\\+end_epigraph\\b.*$" nil t)
			      (match-beginning 0)))))
	    (when limit
	      (forward-line 1)
	      (while (< (point) limit)
		(let* ((text (hub/org-epigraph--line-text))
		       (padding (max 0 (- width (string-width text)))))
		  (unless (string-blank-p text)
		    (let ((overlay (make-overlay (line-beginning-position)
						 (line-beginning-position))))
		      (overlay-put overlay 'before-string (make-string padding ?\s))
		      (push overlay hub/org-epigraph--overlays))))
		(forward-line 1)))))))))

(define-minor-mode hub/org-epigraph-align-mode
  "Visually right-align contents of Org epigraph blocks."
  :lighter nil
  (if hub/org-epigraph-align-mode
      (progn
	(add-hook 'after-change-functions #'hub/org-epigraph-refresh-overlays nil t)
	(add-hook 'window-configuration-change-hook #'hub/org-epigraph-refresh-overlays nil t)
	(hub/org-epigraph-refresh-overlays))
    (remove-hook 'after-change-functions #'hub/org-epigraph-refresh-overlays t)
    (remove-hook 'window-configuration-change-hook #'hub/org-epigraph-refresh-overlays t)
    (hub/org-epigraph--clear-overlays)))

(defun hub/org-setup-authoring-templates ()
  "Configure Org Tempo structure templates and custom TAB completions."
  (hub/org-set-structure-template "c" "comment")
  (hub/org-set-structure-template "C" "center")
  (hub/org-set-structure-template "sf" "standfirst")
  (hub/org-set-structure-template "ep" "epigraph")
  (hub/org-set-structure-template "pq" "pullquote")
  (hub/org-set-structure-template "ci" "info")
  (hub/org-set-structure-template "cw" "warning")
  (hub/org-set-structure-template "ca" "authorsnote")
  (hub/org-set-structure-template "me" "metrics")
  (hub/org-set-structure-template "mi" "metric")
  (hub/org-set-structure-template "pi" "pillars")
  (hub/org-set-structure-template "pa" "pillar")
  (hub/org-set-structure-template "gr" "graph")
  (hub/org-set-structure-template
   "cp" "src copilot :results value raw replace :exports results :eval never-export")
  (require 'org-tempo)
  (add-hook 'org-tab-before-tab-emulation-hook #'hub/org-tempo-complete-callout -90)
  (add-hook 'org-tab-before-tab-emulation-hook #'hub/org-tempo-complete-image -90)
  (add-hook 'org-tab-before-tab-emulation-hook #'hub/org-tempo-complete-quote -90)
  (add-hook 'org-tab-before-tab-emulation-hook #'hub/org-tempo-complete-footnote -90)
  (add-hook 'org-tab-before-tab-emulation-hook #'hub/org-tempo-complete-traditional-footnote -90)
  (add-hook 'org-tab-before-tab-emulation-hook #'hub/org-tempo-complete-forced-footnote -90)
  (add-hook 'org-tab-before-tab-emulation-hook #'hub/org-tempo-complete-status -90))

(provide 'org/authoring)
;;; authoring.el ends here
