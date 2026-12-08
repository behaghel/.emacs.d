;;; context-panel-providers-test.el --- Mixed provider integration -*- lexical-binding: t; -*-

;;; Commentary:
;; Exercise real Marginalia and comments providers without sidecars or accounts.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'face-remap)
(require 'org-comments)
(require 'cp-org-marginalia-context-panel)
(require 'test-helpers)
(require 'org/context-panel)
(require 'org/authoring)

(ert-deftest hub/org-proportional-type-follows-graphical-file-editing ()
  "Use proportional text in graphical documents, not temporary or TTY Org."
  (dolist (case '((t "/tmp/writing.org" t) (t nil nil) (nil "/tmp/writing.org" nil)))
    (pcase-let ((`(,graphical ,file ,expected) case))
      (with-temp-buffer
	(setq buffer-file-name file)
	(insert "* A heading\nA paragraph with ordinary prose.\n")
	(let ((original (buffer-string)))
	  (set-buffer-modified-p nil)
	  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) graphical)))
	    (org-mode))
	  (should (eq (not (null (memq 'variable-pitch (cdr (assq 'default face-remapping-alist)))))
		      expected))
	  (should (equal (buffer-string) original))
	  (should-not (buffer-modified-p)))))))

(ert-deftest hub/context-panel-bottom-focus-lands-in-copilot-input ()
  "The existing down-focus command enters the composer, not its footer."
  (require 'org-copilot)
  (let ((source (generate-new-buffer " *bottom input focus source*"))
	input entered-insert)
    (unwind-protect
	(save-window-excursion
	  (delete-other-windows)
	  (switch-to-buffer source)
	  (org-mode)
	  (org-copilot-chat)
	  (setq input (org-copilot-chat-input-buffer source))
	  (select-window (get-buffer-window source))
	  (cl-letf (((symbol-function 'evil-insert-state)
		     (lambda () (setq entered-insert t))))
	    (should (eq (command-remapping #'hub/window-focus-far-up)
			#'hub/context-panels-focus-bottom-input))
	    (call-interactively (command-remapping #'hub/window-focus-far-up))
	    (should (eq (current-buffer) input))
	    (should (= (point) (point-max)))
	    (should entered-insert)))
      (when (buffer-live-p source) (kill-buffer source))
      (when (buffer-live-p input) (kill-buffer input)))))

(ert-deftest hub/context-panel-opening-does-not-claim-another-documents-chat ()
  "Opening comments cannot retarget a retained chat from another source."
  (require 'org-copilot)
  (let ((first (generate-new-buffer " *retained chat owner*"))
	(second (generate-new-buffer " *comments-only source*"))
	chat inputs)
    (unwind-protect
	(save-window-excursion
	  (delete-other-windows)
	  (with-current-buffer first
	    (org-mode)
	    (setq chat (org-copilot-chat--buffer first))
	    (should (hub/context-panels--copilot-chat-session-p)))
	  (switch-to-buffer second)
	  (org-mode)
	  (hub/context-panels--open-ui)
	  (should (get-buffer-window context-panels-side-panel-buffer))
	  (should-not context-panels-bottom-panel-buffer)
	  (should (eq first (buffer-local-value 'org-copilot-chat-source-buffer chat)))
	  (should-not (get-buffer-window chat)))
      (dolist (source (list first second))
	(when (buffer-live-p source)
	  (push (buffer-local-value 'org-copilot-chat--input-buffer source) inputs)
	  (kill-buffer source)))
      (dolist (input inputs)
	(when (buffer-live-p input) (kill-buffer input))))))

(ert-deftest hub/context-panel-marginalia-and-comments-preserve-row-actions ()
  "Standard Org note rows coexist with rich comments and their custom actions."
  (save-window-excursion
    (with-temp-buffer
      (org-mode)
      (insert "Alpha[fn:one] beta.\n\n[fn:one] *Native note*.\n")
      (set-buffer-modified-p nil)
      (let* ((source (current-buffer))
	     (content (buffer-string))
	     (reference (plist-get (car (cp-org-marginalia-collect)) :reference-pos))
	     (comment '(:type comment :id "c1" :status "OPEN" :author "Alice"
			      :target-start 1 :target-end 6 :target-text "Alpha"
			      :body "Comment body.")))
	(cl-letf (((symbol-function 'org-comments-collect)
		   (lambda (&rest _) (list comment))))
	  (context-panels-register-provider (org-comments-context-panel-provider))
	  (cp-org-marginalia-context-panel-mode 1)
	  (with-temp-buffer
	    (org-comments-panel-mode)
	    (setq-local context-panels-source-buffer source)
	    (let ((panel (current-buffer))
		  (reply-binding (key-binding (kbd "r")))
		  (edit-binding (key-binding (kbd "e"))))
	      (context-panels-render-side-panel source)
	      (search-forward "Native note")
	      (should (eq (plist-get (context-panels-item-at-point) :provider)
			  'marginalia))
	      (should (eq (key-binding (kbd "<return>"))
			  #'context-panels-jump-at-point))
	      (context-panels-jump-at-point)
	      (should (eq (current-buffer) source))
	      (should (= (point) reference))
	      (with-current-buffer panel
		(goto-char (point-min))
		(search-forward "Comment body.")
		(should (get-text-property (1- (point)) 'org-comments-comment))
		(should (eq (lookup-key (current-local-map) (kbd "r"))
			    #'org-comments-reply))
		(should (eq (lookup-key (current-local-map) (kbd "e"))
			    #'org-comments-edit))
		(should (eq (key-binding (kbd "r")) reply-binding))
		(should (eq (key-binding (kbd "e")) edit-binding))
		(should (string-match-p "[Rr]eply" (context-panels-item-help-text)))
		(context-panels-jump-at-point)
		(should (eq (current-buffer) source))
		(should (= (point) 1)))))
	  (cp-org-marginalia-context-panel-mode -1)
	  (should (context-panels-registered-provider 'comments))
	  (should context-panels-mode)
	  (context-panels-unregister-provider 'comments)
	  (context-panels-mode -1)
	  (should (equal (buffer-string) content))
	  (should-not (buffer-modified-p)))))))

(ert-deftest hub/context-panel-reopened-source-is-readable-through-both-openers ()
  "Ordinary reopen prepares both providers and preserves mixed navigation."
  (let* ((directory (make-temp-file "context-panel-reading-" t))
	 (file (expand-file-name "source.org" directory))
	 (old-width (frame-width))
	 source)
    (unwind-protect
	(save-window-excursion
	  (set-frame-width (selected-frame) 160)
	  (with-temp-file file
	    (insert "Alpha[fn:side]\nBeta[fn:foot]\n\n"
		    "[fn:side] *Sidenote body*.\n\n"
		    "[fn:foot]\n:PROPERTIES:\n:HUB_NOTE_KIND: footnote\n:END:\n\n"
		    "Footnote body.\n"))
	  (setq source (find-file-noselect file))
	  (with-current-buffer source
	    (org-comments-append-to-sidecar
	     (org-comments-create-record file 1 6
					 "Comment body. Additional words make this paragraph exceed the panel width."
					 "reading"
					 "Demo" "2026-11-14")))
	  (kill-buffer source)
	  (dolist (opener '(context-panels-open hub/context-panels-toggle-open))
	    (setq source (find-file-noselect file))
	    (switch-to-buffer source)
	    (let ((content (buffer-string)))
	      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t)))
		(call-interactively opener))
	      (should (context-panels-registered-provider 'comments))
	      (should (context-panels-registered-provider 'marginalia))
	      (let ((panel context-panels-side-panel-buffer))
		(should (get-buffer-window panel))
		(with-current-buffer panel
		  (should (memq 'variable-pitch (cdr (assq 'default face-remapping-alist))))
		  (should-not truncate-lines)
		  (should word-wrap)
		  (goto-char (point-min))
		  (search-forward "Comment body.")
		  (should (> (count-screen-lines (line-beginning-position)
						 (line-end-position) nil
						 (get-buffer-window panel))
			     1))
		  (should (string-match-p "\n\n✣ "  (buffer-string))))
		(dolist (case '(("Comment body." . "Alpha")
				("Sidenote body" . "[fn:side]")
				("Footnote body." . "[fn:foot]")))
		  (dolist (key '("RET" "<return>"))
		    (with-current-buffer panel
		      (select-window (get-buffer-window panel))
		      (goto-char (point-min))
		      (search-forward (car case))
		      (should (equal (get-text-property (1- (point)) 'wrap-prefix) "  "))
		      (execute-kbd-macro (kbd key)))
		    (should (eq (window-buffer (selected-window)) source))
		    (with-current-buffer source
		      (should (looking-at-p (regexp-quote (cdr case))))))))
	      (with-current-buffer source
		(should (equal (buffer-string) content))
		(should-not (buffer-modified-p))
		(context-panels-close)))
	    (kill-buffer source)))
      (when (buffer-live-p source) (kill-buffer source))
      (dolist (buffer (buffer-list))
	(when-let* ((path (buffer-file-name buffer)))
	  (when (string-prefix-p directory path) (kill-buffer buffer))))
      (set-frame-width (selected-frame) old-width)
      (delete-directory directory t))))

(ert-deftest hub/context-panel-preparation-excludes-auxiliary-and-temporary-buffers ()
  "Personal preparation does not activate marginalia in sidecars or parsers."
  (dolist (file '(nil "/tmp/reading.comments.org" "/tmp/reading.copilot.org"))
    (with-temp-buffer
      (setq-local buffer-file-name file)
      (org-mode)
      (should-not (context-panels-registered-provider 'marginalia))
      (should-not (local-variable-p 'context-panels-side-item-body-indent)))))

(ert-deftest hub/context-panel-icon-led-content-and-thread-state ()
  "Notes are icon-led bodies; state marks the thread, not message authors."
  (dolist (state '("OPEN" "TODO" "RESOLVED"))
    (with-temp-buffer
      (org-mode)
      (insert "Alpha[fn:side] beta[fn:foot].\n\n[fn:side] Quiet note.\n\n"
	      "[fn:foot]\n:PROPERTIES:\n:HUB_NOTE_KIND: footnote\n:END:\n\nBottom note.\n")
      (let* ((source (current-buffer))
	     (original (buffer-string))
	     (comment (list :type 'comment :id "thread" :status state
			    :author "Demo" :created-at "2026-11-14"
			    :target-start 1 :target-end 6 :target-text "Alpha"
			    :body "Could we make this claim more specific?"
			    :replies '((:id "reply-alice" :author "Alice"
					    :body "I will add the supporting figure.")
				       (:id "reply-demo" :author "Demo"
					    :body "Thanks, that addresses it.")))))
	(setq-local org-comments-active-comment-key "thread")
	(cl-letf (((symbol-function 'org-comments-collect)
		   (lambda (&rest _) (list comment))))
	  (context-panels-register-provider (org-comments-context-panel-provider))
	  (cp-org-marginalia-context-panel-mode 1)
	  (unwind-protect
	      (with-temp-buffer
		(org-comments-panel-mode)
		(setq-local context-panels-source-buffer source)
		(context-panels-render-side-panel source)
		(let ((text (buffer-string)))
		  (should (string-match-p "✣ Quiet note\\.\n" text))
		  (should (string-match-p "† Bottom note\\.\n" text))
		  (should-not (string-match-p "Sidenote ·\\|Footnote ·\\|Comment ·" text))
		  (should-not (string-match-p "\\[OPEN\\]\\|\\[TODO\\]\\|\\[RESOLVED\\]" text))
		  (should (string-match-p
			   (concat "✍️? " (pcase state
					   ("TODO" "◇ ")
					   ("RESOLVED" "✓ ")
					   (_ ""))
				   "“Alpha”\n") text)))
		(unless (equal state "OPEN")
		  (goto-char (point-min))
		  (search-forward (if (equal state "TODO") "◇" "✓"))
		  (should (equal (get-text-property (1- (point)) 'help-echo)
				 (if (equal state "TODO") "To do" "Resolved")))
		  (should (memq (if (equal state "TODO")
				    'org-comments-panel-state-todo
				  'org-comments-panel-state-resolved)
				(ensure-list (get-text-property (1- (point)) 'face)))))
		(dolist (reply '(("supporting figure" . "reply-alice")
				 ("Thanks, that addresses it" . "reply-demo")))
		  (goto-char (point-min))
		  (search-forward (car reply))
		  (should (equal (plist-get (context-panels-item-at-point) :id)
				 (cdr reply)))))
	    (with-current-buffer source
	      (cp-org-marginalia-context-panel-mode -1)
	      (context-panels-unregister-provider 'comments)
	      (context-panels-mode -1))))
	(should (equal (buffer-string) original))
	(should (equal (plist-get comment :status) state))))))

(ert-deftest hub/context-panel-movement-and-help-follow-the-selected-kind ()
  "Existing panel keys keep source position and describe only the selected kind."
  (save-window-excursion
    (with-temp-buffer
      (org-mode)
      (insert "Alpha[fn:one] beta.\n\n[fn:one] A useful note.\n")
      (goto-char 3)
      (let* ((source (current-buffer))
	     (content (buffer-string))
	     (comment '(:type comment :id "review" :status "OPEN" :author "Demo"
			      :target-start 1 :target-end 6 :target-text "Alpha"
			      :body "Could we clarify this?")))
	(switch-to-buffer source)
	(cl-letf (((symbol-function 'org-comments-collect)
		   (lambda (&optional buffer &rest _)
		     (when (eq (or buffer (current-buffer)) source) (list comment)))))
	  (context-panels-register-provider (org-comments-context-panel-provider))
	  (cp-org-marginalia-context-panel-mode 1)
	  (unwind-protect
	      (let* ((panel (context-panels-open source))
		     (panel-window (get-buffer-window panel))
		     (source-window (get-buffer-window source))
		     (source-start (window-start source-window))
		     (source-point (with-current-buffer source (point))))
		(select-window panel-window)
		(with-current-buffer panel
		  (goto-char (point-min))
		  (search-forward "A useful note")
		  (execute-kbd-macro (kbd "]c"))
		  (should (eq (selected-window) panel-window))
		  (should (eq (plist-get (context-panels-item-at-point) :provider) 'comments))
		  (execute-kbd-macro (kbd "[c"))
		  (should (eq (plist-get (context-panels-item-at-point) :provider) 'marginalia))
		  (should (= (with-current-buffer source (point)) source-point))
		  (should (= (window-start source-window) source-start))
		  (let (help)
		    (cl-letf (((symbol-function 'context-panels-describe-item)
			       (lambda () (interactive) (setq help (context-panels-item-help-text)))))
		      (call-interactively (key-binding (kbd "?"))))
		    (should (string-match-p "A useful note" help))
		    (should-not (string-match-p "[Rr]eply\\|[Dd]elete\\|[Pp]ush" help)))
		  (let ((position (point)) (help-window-select t))
		    (call-interactively (key-binding (kbd "?")))
		    (should (get-buffer-window "*Context Item Help*" (selected-frame)))
		    (should (eq (selected-window) panel-window))
		    (call-interactively (key-binding (kbd "?")))
		    (should-not (get-buffer-window "*Context Item Help*" (selected-frame)))
		    (should (eq (selected-window) panel-window))
		    (should (= (point) position))
		    (should (= (with-current-buffer source (point)) source-point))
		    (should (= (window-start source-window) source-start)))
		  (let ((error (should-error (org-comments-edit) :type 'user-error)))
		    (should (string-match-p "not a comment" (error-message-string error))))
		  (execute-kbd-macro (kbd "]c"))
		  (let ((help (context-panels-item-help-text)))
		    (should (string-match-p "[Rr]eply" help))
		    (should-not (string-match-p "r: reply\\|r    reply" help)))
		  ;; Reproduce ordinary re-registration restoring package defaults
		  ;; after a personally named mixed panel is already displayed.
		  (with-current-buffer source
		    (let ((org-comments-panel-buffer-name " *different configured panel*"))
		      (context-panels-register-provider (org-comments-context-panel-provider))))
		  (execute-kbd-macro (kbd "q"))
		  (should-not (get-buffer-window panel))
		  (should (buffer-live-p source))))
	    (with-current-buffer source
	      (context-panels-close)
	      (cp-org-marginalia-context-panel-mode -1)
	      (context-panels-unregister-provider 'comments)
	      (context-panels-mode -1))))
	(with-current-buffer source
	  (should (equal (buffer-string) content)))))))

(ert-deftest hub/context-panel-interaction-keeps-bottom-view-adapters ()
  "Shared side-row commands do not migrate existing bottom-view behavior."
  (with-temp-buffer
    (let ((source (current-buffer)) called)
      (with-temp-buffer
	(setq-local context-panels-source-buffer source context-panels-view-id 'page-comments)
	(cl-letf (((symbol-function 'org-comments-next-item-at-point)
		   (lambda () (setq called 'next)))
		  ((symbol-function 'org-comments-previous-item-at-point)
		   (lambda () (setq called 'previous)))
		  ((symbol-function 'org-comments-help-current-ui)
		   (lambda () (setq called 'help))))
	  (hub/context-panels-next-row)
	  (should (eq called 'next))
	  (hub/context-panels-previous-row)
	  (should (eq called 'previous))
	  (hub/context-panels-describe-item)
	  (should (eq called 'help)))))))

(ert-deftest hub/context-panel-suggestion-actions-refresh-owning-source ()
  "Real panel accept/undo refresh the source and retain stale-edit protection."
  (require 'org-copilot)
  (let* ((directory (make-temp-file "panel-suggestion-actions-" t))
	 (file (expand-file-name "draft.org" directory))
	 source)
    (unwind-protect
	(save-window-excursion
	  (delete-other-windows)
	  (write-region "* Intro\nOriginal.\n" nil file nil 'silent)
	  (setq source (find-file-noselect file))
	  (switch-to-buffer source)
	  (org-mode)
	  (org-copilot-mode 1)
	  (org-suggestions-write-sidecar
	   file (list (list :id "lifecycle-thread" :provider "org-copilot"
			    :session-id "default" :comment-id "lifecycle-comment"
			    :candidates
			    (list (list :id "lifecycle-candidate" :status 'active
					:hunks (list '(:id "h1" :kind replace :primary t
							   :original "Original."
							   :replacement "Revised sentence.")))))))
	  (let ((record (org-comments-create-record
			 file 9 18 "Clarify this sentence."
			 "lifecycle-comment" "Fixture" "2026-11-18T12:00:00Z")))
	    (org-comments-append-to-sidecar
	     (append (list :suggestion-thread-id "lifecycle-thread"
			   :suggestion-ids "lifecycle-candidate") record)))
	  (let ((panel (hub/context-panels--open-ui)))
	    (with-current-buffer panel
	      (goto-char (car (context-panels-item-starts)))
	      (org-comments-accept-suggestion-at-point)
	      (should (eq (plist-get (cdr (org-suggestions-find-candidate
					   (org-suggestions-load-sidecar file)
					   "lifecycle-candidate")) :status)
			  'accepted))
	      (should (equal (with-current-buffer source (buffer-string))
			     "* Intro\nRevised sentence.\n"))
	      (goto-char (car (context-panels-item-starts)))
	      (org-comments-undo-suggestion-at-point)
	      (should (equal (with-current-buffer source (buffer-string))
			     "* Intro\nOriginal.\n"))
	      (with-current-buffer source
		(goto-char (point-min))
		(search-forward "Original.")
		(replace-match "Human revision." t t))
	      (goto-char (car (context-panels-item-starts)))
	      (should-error (org-comments-accept-suggestion-at-point) :type 'user-error)
	      (should (equal (with-current-buffer source (buffer-string))
			     "* Intro\nHuman revision.\n"))
	      (with-temp-buffer
		(insert-file-contents file)
		(should (equal (buffer-string) "* Intro\nOriginal.\n"))))))
      (dolist (buffer (buffer-list))
	(when-let* ((path (buffer-file-name buffer)))
	  (when (file-in-directory-p path directory)
	    (with-current-buffer buffer (set-buffer-modified-p nil))
	    (kill-buffer buffer))))
      (delete-directory directory t))))

(ert-deftest hub/context-panel-row-bindings-work-with-real-evil-after-lexical-reload ()
  "Real Evil resolves scoped row keys after selective lexical definition reload."
  (let* ((default-directory (file-truename default-directory))
	 (build (or (getenv "STRAIGHT_BUILD_PATH") "straight/build"))
	 (evil (expand-file-name "evil" build))
	 (goto-chg (expand-file-name "goto-chg" build))
	 (module (expand-file-name "modules/interactive/org/context-panel.el"))
	 (home (make-temp-file "context-real-evil-" t))
	 (process-environment (copy-sequence process-environment)))
    (unwind-protect
	(progn
	  (skip-unless (file-readable-p (expand-file-name "evil.el" evil)))
	  (setenv "HOME" home)
	  (with-temp-buffer
	    (should
	     (zerop
	      (call-process
	       (expand-file-name invocation-name invocation-directory) nil t nil
	       "--batch" "-Q" "-L" evil "-L" goto-chg "-l" "ert" "-l" "evil"
	       "--eval"
	       (prin1-to-string
		`(progn
		   (define-derived-mode org-comments-panel-mode special-mode "Comments")
		   (define-key org-comments-panel-mode-map (kbd "z") (make-sparse-keymap))
		   (define-key org-comments-panel-mode-map (kbd "z r") #'org-comments-filter-toggle-resolved-current-ui)
		   (define-key org-comments-panel-mode-map (kbd "x") #'org-comments-dismiss-suggestion-at-point)
		   (define-key org-comments-panel-mode-map (kbd "r") #'org-comments-reply)
		   (with-temp-buffer
		     (insert-file-contents ,module)
		     (goto-char (point-min))
		     (condition-case nil
			 (while t
			   (let ((form (read (current-buffer))))
			     (when (or (and (eq (car-safe form) 'defun)
					    (memq (cadr form) '(hub/context-panels--bind-row-keys
								hub/context-panels--bind-normal-comment-keys
								hub/org-technical-buffer--evil-normalize-map)))
				       (and (eq (car-safe form) 'with-eval-after-load)
					    (equal (cadr form) '(quote evil))))
			       (eval form t))))
		       (end-of-file nil)))
		   (defvar quit-called nil)
		   (defvar preview-called nil)
		   (defvar accept-called nil)
		   (defvar undo-called nil)
		   (fset 'org-comments-accept-suggestion-at-point
			 (lambda () (interactive) (setq accept-called t)))
		   (fset 'org-comments-undo-suggestion-at-point
			 (lambda () (interactive) (setq undo-called t)))
		   (fset 'org-copilot-visualize-at-point
			 (lambda () (interactive) (setq preview-called t)))
		   (fset 'org-comments-close-current-ui
			 (lambda () (interactive) (setq quit-called t)))
		   (fset 'org-comments-filter-toggle-resolved-current-ui
			 (lambda () (interactive) (setq filter-toggled t)))
		   (defvar filter-toggled nil)
		   (define-key evil-normal-state-map (kbd "r") #'evil-forward-char)
		   (evil-mode 1)
		   (with-temp-buffer
		     (switch-to-buffer (current-buffer))
		     (org-comments-panel-mode)
		     (should (eq evil-state 'normal))
		     (hub/context-panels--bind-normal-comment-keys)
		     (hub/context-panels--bind-row-keys)
		     (should (eq (key-binding (kbd "z r")) #'org-comments-filter-toggle-resolved-current-ui))
		     (execute-kbd-macro (kbd "z r"))
		     (should filter-toggled)
		     (should (eq (key-binding (kbd "x")) #'org-comments-dismiss-suggestion-at-point))
		     (should (eq (key-binding (kbd "?")) #'hub/context-panels-describe-item))
		     (should (eq (key-binding (kbd "]c")) #'hub/context-panels-next-row))
		     (should (eq (key-binding (kbd "[c")) #'hub/context-panels-previous-row))
		     (should (eq (key-binding (kbd "q")) #'org-comments-close-current-ui))
		     (should (eq (key-binding (kbd "v")) #'org-copilot-visualize-at-point))
		     (execute-kbd-macro (kbd "v"))
		     (should preview-called)
		     (should (eq (key-binding (kbd "a")) #'org-comments-accept-suggestion-at-point))
		     (should (eq (key-binding (kbd "u")) #'org-comments-undo-suggestion-at-point))
		     (execute-kbd-macro (kbd "a"))
		     (should accept-called)
		     (execute-kbd-macro (kbd "u"))
		     (should undo-called)
		     (should (eq (key-binding (kbd "r")) #'org-comments-reply))
		     (execute-kbd-macro (kbd "q"))
		     (should quit-called)))))))))
      (delete-directory home t))))

(provide 'context-panel-providers-test)
;;; context-panel-providers-test.el ends here
