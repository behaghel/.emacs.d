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

(provide 'org-authoring-test)
;;; org-authoring-test.el ends here
