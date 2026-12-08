;;; org-authoring-test.el --- Org authoring helper tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Tests for interactive Org authoring templates and Tempo integrations.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'test-helpers)
(require 'org/authoring)

(defmacro hub-org-authoring-test--with-buffer (&rest body)
  "Run BODY in a temporary Org buffer."
  (declare (indent 0))
  `(with-temp-buffer
     (org-mode)
     ,@body))

(ert-deftest hub/org-insert-quote-template-prompts-for-optional-author ()
  "The quote template inserts attribution metadata when an author is provided."
  (hub-org-authoring-test--with-buffer
   (cl-letf (((symbol-function 'hub/org-yas-ready-p) (lambda () nil))
	     ((symbol-function 'read-string) (lambda (&rest _args) "Ada Lovelace")))
     (hub/org-insert-quote-template))
   (should (equal (buffer-string)
		  "#+ATTR_QUOTE: :author \"Ada Lovelace\"\n#+begin_quote\n\n#+end_quote"))
   (should (equal (buffer-substring-no-properties (point) (point-max))
		  "\n#+end_quote"))))

(ert-deftest hub/org-insert-quote-template-allows-plain-quote ()
  "An empty quote author prompt keeps the standard quote shape."
  (hub-org-authoring-test--with-buffer
   (cl-letf (((symbol-function 'hub/org-yas-ready-p) (lambda () nil))
	     ((symbol-function 'read-string) (lambda (&rest _args) "")))
     (hub/org-insert-quote-template))
   (should (equal (buffer-string) "#+begin_quote\n\n#+end_quote"))))

(ert-deftest hub/org-tempo-complete-quote-expands-q-shortcut ()
  "The `<q' shortcut expands through the semantic quote template."
  (hub-org-authoring-test--with-buffer
   (insert "<q")
   (cl-letf (((symbol-function 'hub/org-insert-quote-template)
	      (lambda () (insert "QUOTE"))))
     (should (hub/org-tempo-complete-quote))
     (should (equal (buffer-string) "QUOTE")))))

(ert-deftest hub/org-status-links-display-chips-without-rewriting-source ()
  "Generic and legacy status links share chip faces and label-only display."
  (dolist (protocol '("status" "confluence-status"))
    (hub-org-authoring-test--with-buffer
     (let* ((source (format "[[%s:green][Ready Bépo 😀]]" protocol))
	    (face (org-link-get-parameter protocol :face))
	    (activate (org-link-get-parameter protocol :activate-func)))
       (should (functionp face))
       (should (eq (funcall face "green") 'hub/org-confluence-status-green))
       (should (functionp activate))
       (insert source)
       (funcall activate (point-min) (point-max) "green" t)
       (goto-char (point-min))
       (search-forward "Ready")
       (should (equal (get-text-property (1- (point)) 'display) "READY BÉPO 😀"))
       (should (equal (buffer-substring-no-properties (point-min) (point-max)) source))))))

(ert-deftest hub/org-task-styling-rejects-non-org-buffers ()
  "The task preview is not available in other editing modes."
  (with-temp-buffer
    (should-error (call-interactively #'hub/org-toggle-task-styling) :type 'user-error)))

(ert-deftest hub/org-task-styling-previews-only-task-markup ()
  "Compare native and preview styles without editing the task document."
  (skip-unless (require 'org-modern nil t))
  (let ((text (concat "* TODO Review the draft :writing:\n"
		      "- [ ] Check the title\n\n"
		      "| Name | Qty |\n|------+-----|\n| A    |   2 |\n\n"
		      "#+begin_example\n  Untouched indentation\n#+end_example\n")))
    (hub-org-authoring-test--with-buffer
     (insert text)
     (set-buffer-modified-p nil)
     (let* ((position-of (lambda (literal)
			   (save-excursion
			     (goto-char (point-min))
			     (search-forward literal)
			     (match-beginning 0))))
	    (check (funcall position-of "[ ]"))
	    (tag (funcall position-of "writing:"))
	    (todo (funcall position-of "TODO"))
	    (plain (mapcar position-of '("* " "- " "| Name" "#+begin_example")))
	    (appearance (lambda (positions)
			  (mapcar (lambda (pos)
				    (mapcar (lambda (property) (get-text-property pos property))
					    '(face display invisible wrap-prefix line-prefix)))
				  positions))))
       (font-lock-ensure)
       (let ((original-plain (funcall appearance plain))
	     (original-task (funcall appearance (list todo tag check))))
	 (call-interactively #'hub/org-toggle-task-styling)
	 (font-lock-ensure)
	 (should (eq (get-text-property todo 'face) 'org-modern-todo))
	 (should (eq (get-text-property tag 'face) 'org-modern-tag))
	 (dolist (face '(org-modern-todo org-modern-done org-modern-tag))
	   (should (equal (face-attribute face :family)
			  (face-attribute 'fixed-pitch :family nil 'default))))
	 (should (equal (get-text-property check 'display) "□"))
	 (should (equal (funcall appearance plain) original-plain))
	 (hub-org-authoring-test--with-buffer
	  (should-not (bound-and-true-p org-modern-mode)))
	 (call-interactively #'hub/org-toggle-task-styling)
	 (font-lock-ensure)
	 (should (equal (funcall appearance (list todo tag check)) original-task))
	 (should (equal (buffer-substring-no-properties (point-min) (point-max)) text))
	 (should-not (buffer-modified-p)))))))

(ert-deftest hub/org-article-headings-hide-prefixes-without-changing-the-outline ()
  "Article headings align with body text while still folding as Org headings."
  (skip-unless (require 'org-modern nil t))
  (hub-org-authoring-test--with-buffer
   (let ((text "* Field notes\nFirst paragraph.\n\n*** Second visit\nMore prose.\n"))
     (insert text)
     (set-buffer-modified-p nil)
     (call-interactively #'hub/org-toggle-article-headings)
     (font-lock-ensure)
     (dolist (heading '("* " "*** "))
       (goto-char (point-min))
       (re-search-forward (concat "^" (regexp-quote heading)))
       (should-not (invisible-p (point)))
       (should (eq (get-text-property (point) 'face)
		   (if (equal heading "* ") 'org-level-1 'org-level-3)))
       (should-not (get-text-property (point) 'line-prefix))
       (cl-loop for pos from (line-beginning-position) below (point)
		do (should (equal (get-text-property pos 'display) ""))
		do (should-not (invisible-p pos)))
       (forward-line)
       (should-not (get-text-property (point) 'line-prefix)))
     (goto-char (point-min))
     (org-cycle)
     (should (invisible-p (line-beginning-position 2)))
     (org-show-all)
     (call-interactively #'hub/org-toggle-article-headings)
     (font-lock-ensure)
     (should-not (get-text-property (point-min) 'display))
     (should (equal (buffer-substring-no-properties (point-min) (point-max)) text))
     (should-not (buffer-modified-p)))))

(ert-deftest hub/org-article-headings-tab-folds-and-reopens-from-the-title ()
  "TAB recognizes a displayed heading in the middle of a document."
  (skip-unless (require 'org-modern nil t))
  (save-window-excursion
    (hub-org-authoring-test--with-buffer
     (switch-to-buffer (current-buffer))
     (insert "* First heading\nFirst body\n\n** Second heading\nSecond body\n\n* Third heading\nThird body\n")
     (call-interactively #'hub/org-toggle-article-headings)
     (font-lock-ensure)
     (goto-char (point-min))
     (search-forward "Second heading")
     (backward-word 2)
     (let ((body (line-beginning-position 2))
	   (key (kbd "<tab>")))
       (ert-info ((format "TAB binding: %S" (key-binding key)))
		 (execute-kbd-macro key)
		 (should (org-invisible-p body t))
		 (execute-kbd-macro key)
		 (should-not (invisible-p body)))))))

(ert-deftest hub/org-article-headings-requires-unindented-org ()
  "Do not enable the article preview when Org Indent controls alignment."
  (hub-org-authoring-test--with-buffer
   (org-indent-mode 1)
   (should-error (call-interactively #'hub/org-toggle-article-headings) :type 'user-error)
   (should (bound-and-true-p org-indent-mode))))

(ert-deftest hub/org-article-headings-and-task-styling-toggle-independently ()
  "Each preview works alone, and disabling one preserves the other."
  (skip-unless (require 'org-modern nil t))
  (hub-org-authoring-test--with-buffer
   (insert "* TODO Review the draft :writing:\n- [ ] Check the title\n")
   (let ((todo (+ (point-min) 2)))
     (dolist (case '((hub/org-toggle-article-headings t nil)
		     (hub/org-toggle-task-styling t t)
		     (hub/org-toggle-article-headings nil t)
		     (hub/org-toggle-article-headings t t)
		     (hub/org-toggle-task-styling t nil)
		     (hub/org-toggle-article-headings nil nil)))
       (pcase-let ((`(,toggle ,prefix-hidden ,badge-visible) case))
	 (call-interactively toggle)
	 (font-lock-ensure)
	 (should (eq (equal (get-text-property (point-min) 'display) "") prefix-hidden))
	 (should (eq (eq (get-text-property todo 'face) 'org-modern-todo) badge-visible)))))))

(ert-deftest hub/org-article-style-keeps-depth-visible-as-the-gutter-changes ()
  "Article labels follow Org depth and fall back inline in a narrow window."
  (skip-unless (require 'org-modern nil t))
  (save-window-excursion
    (hub-org-authoring-test--with-buffer
     (switch-to-buffer (current-buffer))
     (insert "* Title\n** Second\n*** Third\n**** Fourth\nBody with [[https://example.com][a link]].\n")
     (goto-char (point-min))
     (search-forward "Fourth")
     (beginning-of-line)
     (let ((window (selected-window)))
       (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
		 ((symbol-function 'window-font-width) (lambda (&rest _) (frame-char-width))))
	 (set-window-margins window 8 0)
	 (call-interactively #'hub/org-toggle-article-headings)
	 (font-lock-ensure)
	 (should (memq 'hub/org-article-ink (flatten-tree (alist-get 'default face-remapping-alist))))
	 (dolist (face '(org-document-title org-level-1 org-level-4 org-level-5))
	   (let ((remapping (flatten-tree (alist-get face face-remapping-alist))))
	     (should (memq 'hub/org-article-heading-ink remapping))
	     (should-not (memq 'hub/org-article-ink remapping))))
	 (should (assq 'org-link face-remapping-alist))
	 (should (equal (get-text-property (point) 'display) '((margin left-margin) "     H4")))
	 (org-do-demote)
	 (font-lock-ensure)
	 (should (equal (get-text-property (line-beginning-position) 'display)
			'((margin left-margin) "     H5")))
	 (set-window-margins window 5 0)
	 (hub/org--update-article-gutter window)
	 (font-lock-ensure)
	 (should (equal (get-text-property (line-beginning-position) 'display)
			'((margin left-margin) "  H5")))
	 (set-window-margins window 1 0)
	 (hub/org--update-article-gutter window)
	 (font-lock-ensure)
	 (should (equal (get-text-property (line-beginning-position) 'display) "H5 "))
	 (should-not (invisible-p (line-beginning-position)))
	 (re-search-forward "Fourth")
	 (let ((body (line-beginning-position 2)))
	   (execute-kbd-macro (kbd "<tab>"))
	   (should (org-invisible-p body t))
	   (execute-kbd-macro (kbd "<tab>"))
	   (should-not (invisible-p body)))
	 (let ((source (buffer-substring-no-properties (point-min) (point-max))))
	   (set-buffer-modified-p nil)
	   (call-interactively #'hub/org-toggle-article-headings)
	   (font-lock-ensure)
	   (should-not (get-text-property (line-beginning-position) 'display))
	   (should-not (assq 'org-level-4 face-remapping-alist))
	   (should (equal (window-margins window) '(1)))
	   (should (equal (buffer-substring-no-properties (point-min) (point-max)) source))
	   (should-not (buffer-modified-p))))))))

(ert-deftest hub/org-article-style-defaults-on-first-graphical-display ()
  "Only Denote notes and explicitly marked articles opt in on display."
  (skip-unless (require 'org-modern nil t))
  (let ((directory (make-temp-file "article-style-" t)))
    (unwind-protect
	(save-window-excursion
	  (dolist (case '(("20261017T031500--a-note.org" "" t)
			  ("essay.org" "#+LaTeX_Class: hub-article\n" t)
			  ("ordinary.org" "" nil)
			  ("work.org" "#+LATEX_CLASS: veriff\n" nil)
			  ("example.org" "#+begin_example\n#+LATEX_CLASS: hub-article\n#+end_example\n" nil)
			  ("draft.comments.org" "#+LATEX_CLASS: hub-article\n" nil)
			  ("indented.org" "#+STARTUP: indent\n#+LATEX_CLASS: hub-article\n" nil)))
	    (pcase-let* ((`(,name ,header ,expected) case)
			 (file (expand-file-name name directory))
			 (source (concat header "\n* Heading\nA paragraph.\n")))
	      (with-temp-file file (insert source))
	      (let ((buffer (find-file-noselect file)))
		(unwind-protect
		    (with-current-buffer buffer
		      (should-not hub/org--article-headings)
		      (switch-to-buffer buffer)
		      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
				((symbol-function 'window-font-width) (lambda (&rest _) (frame-char-width))))
			(run-hook-with-args 'pre-redisplay-functions (selected-window))
			(should (eq hub/org--article-headings expected))
			(when expected
			  (call-interactively #'hub/org-toggle-article-headings)
			  (run-hook-with-args 'pre-redisplay-functions (selected-window))
			  (should-not hub/org--article-headings)))
		      (should-not (buffer-modified-p))
		      (should (equal (buffer-substring-no-properties (point-min) (point-max)) source)))
		  (kill-buffer buffer))))))
      (delete-directory directory t))))

(provide 'org-authoring-test)
;;; org-authoring-test.el ends here
