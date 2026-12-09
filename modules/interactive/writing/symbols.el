;;; symbols.el --- Explicit Unicode symbol entry -*- lexical-binding: t; -*-

;;; Commentary:
;; Expand ASCII shorthand on demand, leaving literal Org syntax alone.

;;; Code:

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

(defun hub/prose-symbols--match ()
  "Return the longest configured shorthand ending at point."
  (let ((end (point)) best)
    (dolist (entry hub/prose-symbols-alist best)
      (let* ((spelling (car entry))
	     (size (length spelling))
	     (start (- end size))
	     (neighbors (if (equal spelling "...") '(?.) '(?< ?> ?= ?! ?+ ?- ?/))))
	(when (and (> size (length (car best)))
		   (>= start (point-min))
		   (equal spelling (buffer-substring-no-properties start end))
		   ;; Don't transform the suffix of a different ASCII operator.
		   (not (memq (char-before start) neighbors))
		   (not (memq (char-after end) neighbors)))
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

(defun hub/prose-expand-symbol ()
  "Replace the ASCII shorthand immediately before point with real Unicode."
  (interactive "*")
  (let* ((match (or (hub/prose-symbols--match)
		    (user-error "No known symbol shorthand immediately before point")))
	 (start (- (point) (length (car match)))))
    (when (or (derived-mode-p 'prog-mode)
	      (bound-and-true-p org-src-mode)
	      (and (derived-mode-p 'org-mode)
		   (not (hub/prose-symbols--org-prose-p start))))
      (user-error "Symbol expansion is only available in prose"))
    (atomic-change-group
      (delete-region start (point))
      (insert-char (cdr match)))))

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
