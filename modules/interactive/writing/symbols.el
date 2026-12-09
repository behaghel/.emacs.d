;;; symbols.el --- Explicit Unicode symbol entry -*- lexical-binding: t; -*-

;;; Commentary:
;; Expand ASCII shorthand on demand, leaving literal Org syntax alone.

;;; Code:

(declare-function evil-visual-range "evil-states" ())
(declare-function evil-visual-state-p "evil-states" ())
(declare-function org-element-context "org-element" (&optional element))
(declare-function org-element-lineage "org-element-ast" (datum &optional types with-self))

(defcustom hub/prose-symbols-alist
  '(("->" . ?→) ("<-" . ?←) ("<->" . ?↔)
    ("=>" . ?⇒) ("<=>" . ?⇔)
    ("<=" . ?≤) (">=" . ?≥) ("!=" . ?≠)
    ("+/-" . ?±) ("..." . ?…))
  "ASCII shorthands and the Unicode characters they insert on expansion."
  :type '(alist :key-type string :value-type character)
  :group 'editing)

(defun hub/prose-symbols--complete-p (spelling start end)
  "Return non-nil if SPELLING at START to END is a complete token."
  (let ((neighbors (if (equal spelling "...") '(?.) '(?< ?> ?= ?! ?+ ?- ?/))))
    (not (or (memq (char-before start) neighbors)
	     (memq (char-after end) neighbors)))))

(defun hub/prose-symbols--match ()
  "Return the longest configured shorthand ending at point."
  (let ((end (point)) best)
    (dolist (entry hub/prose-symbols-alist best)
      (let* ((spelling (car entry))
	     (size (length spelling))
	     (start (- end size)))
	(when (and (> size (length (car best)))
		   (>= start (point-min))
		   (equal spelling (buffer-substring-no-properties start end))
		   (hub/prose-symbols--complete-p spelling start end))
	  (setq best entry))))))

(defun hub/prose-symbols--org-prose-p (position)
  "Return non-nil if POSITION is prose or heading text in Org."
  (save-excursion
    (save-match-data
      (goto-char position)
      (let ((context (org-element-context)))
	(and (org-element-lineage context '(paragraph headline) t)
	     (not (org-element-lineage
		   context '(src-block example-block fixed-width inline-src-block
				       code verbatim table table-cell link keyword
				       drawer property-drawer node-property
				       latex-fragment latex-environment comment comment-block)
		   t)))))))

(defun hub/prose-symbols--allowed-p (position)
  "Return non-nil if expansion at POSITION is allowed in this buffer."
  (cond
   ((or (derived-mode-p 'prog-mode) (bound-and-true-p org-src-mode)) nil)
   ((derived-mode-p 'org-mode) (hub/prose-symbols--org-prose-p position))
   (t t)))

(defun hub/prose-symbols--region-arguments ()
  "Return arguments for expanding a contiguous active selection."
  (cond
   ((and (fboundp 'evil-visual-state-p) (evil-visual-state-p))
    (let ((range (evil-visual-range)))
      (when (eq (nth 2 range) 'block)
	(user-error "Symbol expansion needs a contiguous selection"))
      (list (nth 0 range) (nth 1 range))))
   ((use-region-p)
    (when (bound-and-true-p rectangle-mark-mode)
      (user-error "Symbol expansion needs a contiguous selection"))
    (list (region-beginning) (region-end)))))

(defun hub/prose-symbols--region-matches (start end)
  "Collect eligible shorthands from START to END in reverse buffer order."
  (let ((spellings (delete "" (mapcar #'car hub/prose-symbols-alist)))
	(case-fold-search nil) matches)
    (when spellings
      (save-excursion
	(save-match-data
	  (goto-char start)
	  (let ((pattern (regexp-opt spellings)))
	    (while (re-search-forward pattern end t)
	      (let ((spelling (match-string-no-properties 0))
		    (from (match-beginning 0))
		    (to (match-end 0)))
		(when (and (hub/prose-symbols--complete-p spelling from to)
			   (hub/prose-symbols--allowed-p from))
		  (push (list from to (cdr (assoc spelling hub/prose-symbols-alist)))
			matches))))))))
    matches))

(defun hub/prose-symbols--replace (start end glyph)
  "Replace the text from START to END with GLYPH and leave point after it."
  (goto-char start)
  (delete-region start end)
  (insert-char glyph))

(defun hub/prose-expand-symbol (&optional start end)
  "Expand ASCII shorthands to real Unicode in prose.
With an active region from START to END, expand all complete tokens there.
Otherwise expand the one token immediately before point."
  (interactive (hub/prose-symbols--region-arguments))
  (barf-if-buffer-read-only)
  (if (and start end)
      (let ((matches (hub/prose-symbols--region-matches start end)))
	(unless matches
	  (user-error "No expandable symbol shorthands in the region"))
	;; Later replacements cannot shift earlier match positions.
	(save-excursion
	  (atomic-change-group
	    (dolist (match matches)
	      (apply #'hub/prose-symbols--replace match)))))
    (let* ((match (or (hub/prose-symbols--match)
		      (user-error "No known symbol shorthand immediately before point")))
	   (from (- (point) (length (car match)))))
      (unless (hub/prose-symbols--allowed-p from)
	(user-error "Symbol expansion is only available in prose"))
      (atomic-change-group
	(hub/prose-symbols--replace from (point) (cdr match))))))

(defvar-keymap hub/prose-symbols-mode-map
  :doc "Keymap for explicit shorthand expansion in Prose Symbols mode."
  "M-+" #'hub/prose-expand-symbol
  "C-c u" #'hub/prose-expand-symbol)

(define-minor-mode hub/prose-symbols-mode
  "Enable keys for expanding ASCII shorthand to Unicode on demand."
  :lighter nil
  :keymap hub/prose-symbols-mode-map)

(add-hook 'org-mode-hook #'hub/prose-symbols-mode)

(provide 'writing/symbols)
;;; symbols.el ends here
