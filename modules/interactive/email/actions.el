;;; actions.el --- Email: mu4e custom actions -*- lexical-binding: t; -*-

;;; Commentary:
;; Additional actions for mu4e headers/view buffers:
;; - spam helpers (move to spam + block sender)
;; - one-tap noise predicates to feed bookmark filters

;;; Code:

(require 'hub-utils)
(require 'cl-lib)
(require 'seq)
(require 'email/noise)
(require 'email/mailboxes)

(declare-function hub/mu4e-headers-mark-and-advance "email/view" (mark))

(defgroup hub/mu4e-actions nil
  "Custom mu4e actions."
  :group 'mu4e)

(defcustom hub/mu4e-spam-suffix "/spam"
  "Folder suffix used when resolving the Spam target for a context."
  :type 'string
  :group 'hub/mu4e-actions)

(defun hub/mu4e--current-context ()
  "Return the currently active mu4e context object, if any."
  (when (fboundp 'mu4e-context-current)
    (or (mu4e-context-current)
	(car-safe (and (boundp 'mu4e-contexts) mu4e-contexts)))))

(defun hub/mu4e--resolve-folder (suffix &optional msg)
  "Resolve SUFFIX (e.g. `/spam') relative to MSG's account or current context."
  (cond
   ((and (fboundp 'contextual-default-folder)
	 (fboundp 'funcall))
    (funcall (contextual-default-folder suffix) msg))
   ((hub/mu4e--current-context)
    (concat "/" (mu4e-context-name (hub/mu4e--current-context)) suffix))
   (t nil)))

(defun hub/mu4e--spam-folder (msg)
  "Return the Spam folder to use for MSG."
  (hub/mu4e--resolve-folder hub/mu4e-spam-suffix msg))

(defun hub/mu4e--sender-email (msg)
  "Extract sender email address from MSG.
Handles both mu4e 1.12+ plists (:name N :email E) and legacy
cons cells (NAME . EMAIL)."
  (let* ((from (and (fboundp 'mu4e-message-field)
		    (mu4e-message-field msg :from)))
	 (entry (car-safe from)))
    (cond
     ;; mu4e 1.12+: plist with :email key — check before the generic cons test
     ((and (listp entry) (plist-get entry :email)) (plist-get entry :email))
     ;; Legacy: cons cell ("Name" . "email@example.com")
     ((and (consp entry) (stringp (cdr entry))) (cdr entry))
     ((stringp entry) entry)
     (t nil))))

;;; Archive and mark read -----------------------------------------------------

(defvar mu4e-mu-binary)
(defvar mu4e-mu-home)
(defvar mu4e-change-filenames-when-moving)

(defun hub/mail-refile--safe-folders (id inbox rename)
  "Return safe indexed folders for ID before moving from INBOX with RENAME.
Mu propagates flags and basename changes to duplicates even when moving
by document number.  Never rename another copy or affect another account."
  (and (stringp id) (not (string-empty-p id))
       (not (string-match-p "[\"\\\\[:cntrl:]]" id))
       (with-temp-buffer
	 (let ((status (apply #'call-process mu4e-mu-binary nil t nil
			      "find" "--fields=m"
			      (append (when mu4e-mu-home
					(list (concat "--muhome=" mu4e-mu-home)))
				      (list (format "msgid:\"%s\"" id))))))
	   (and (equal status 0)
		(let ((folders (split-string (buffer-string) "\n" t)))
		  (when (if rename
			    (equal folders (list inbox))
			  (let ((root (file-name-directory inbox)))
			    (and (member inbox folders)
				 (seq-every-p (lambda (f) (string-prefix-p root f))
					      folders))))
		    folders)))))))

(defvar hub/mail-refile--pending (make-hash-table :test 'equal)
  "Pending archive confirmations and expected folders by message ID.")

(defun hub/mail-refile--update (msg moved primary)
  "Handle mu's MOVED notifications for a PRIMARY refile and its copies.
Mu sends the archive update first, then one update per duplicate.  Use
individual document IDs: a Message-ID move could also unflag Sent or Trash."
  (let* ((id (plist-get msg :message-id))
	 (job (gethash id hub/mail-refile--pending))
	 (doc (plist-get msg :docid))
	 (folder (plist-get msg :maildir))
	 (flags (plist-get msg :flags)))
    (when (and job moved (integerp doc))
      (cond
       (primary
	(when (and (equal doc (plist-get job :doc))
		   (equal folder (plist-get job :target))
		   (memq 'seen flags) (not (memq 'flagged flags)))
	  (setf (plist-get job :confirmed) t)))
       ((and (plist-get job :confirmed)
	     (member folder (plist-get job :folders))
	     (not (memq doc (plist-get job :handled))))
	(push doc (plist-get job :handled))
	(setf (plist-get job :folders)
	      (cl-remove folder (plist-get job :folders) :test #'equal :count 1))
	(unless (plist-get job :folders)
	  (remhash id hub/mail-refile--pending))
	(when (and (memq 'flagged flags) (not (memq 'trashed flags)))
	  (mu4e--server-move doc nil "-F" t)))))))

(with-eval-after-load 'mu4e-headers
  (advice-add 'mu4e~headers-update-handler :before #'hub/mail-refile--update))

(defun hub/mail-refile--execute (docid msg target)
  "Refile DOCID for MSG into TARGET, marking Inbox mail read and unflagged."
  (let ((folder (plist-get msg :maildir)))
    (cond
     ((member folder '("/work/history" "/work/recovered"))
      (message "Retained copy left in place"))
     ((member folder '("/work/inbox" "/gmail/inbox" "/behaghel.fr/inbox"
		       "/behaghel.org/inbox"))
      (unless (equal target (concat (file-name-directory folder) "archive"))
	(user-error "Unexpected archive destination for %s" folder))
      (when (memq 'trashed (plist-get msg :flags))
	(user-error "Cannot archive a deleted Inbox copy"))
      ;; Only the synchronized Archive must not inherit the Inbox UID.
      (let* ((mu4e-change-filenames-when-moving (equal folder "/behaghel.org/inbox"))
	     (id (plist-get msg :message-id))
	     (folders (hub/mail-refile--safe-folders id folder mu4e-change-filenames-when-moving))
	     (retained (seq-filter (lambda (f) (member f (list target "/work/history" "/work/recovered"))) folders)))
	(unless folders
	  (user-error "Cannot safely isolate indexed copies; message not refiled"))
	(mu4e--mark-check-target target)
	(when retained
	  (let ((job (list :doc docid :target target :folders retained :confirmed nil :handled nil))
		(pending hub/mail-refile--pending))
	    (puthash id job pending)
	    (run-at-time 60 nil (lambda ()
				  (when (eq job (gethash id pending))
				    (remhash id pending))))))
	(mu4e--server-move docid target "+S-u-N-F")))
     (t (mu4e--server-move docid (mu4e--mark-check-target target) "-N")))))

;;; Reversible Trash ---------------------------------------------------------

(defun hub/mail-guard-retained (mark msg)
  "Reject a destructive MARK on a retained MSG before execution."
  (when (and (memq mark '(delete trash refile move spam))
	     (member (plist-get msg :maildir) '("/work/history" "/work/recovered")))
    (user-error "Retained copy protected; select the operational message instead")))

(defvar mu4e--mark-map)

(defun hub/mail-preflight-marks ()
  "Check resolved marks before mu4e starts executing a mixed thread."
  (when (and (boundp 'mu4e--mark-map) (hash-table-p mu4e--mark-map))
    (save-excursion
      (maphash
       (lambda (docid value)
	 (when (memq (car value) '(trash delete refile move spam))
	   (let ((msg (and (mu4e~headers-goto-docid docid) (mu4e-message-at-point))))
	     (unless (and (equal (plist-get msg :docid) docid) (plist-get msg :maildir))
	       (user-error "Stale mail selection; refresh before executing marks"))
	     (hub/mail-guard-retained (car value) msg))))
       mu4e--mark-map))))

(defvar hub/mail-trash--index-timer nil)

(defun hub/mail-trash--refresh (docid)
  "Remove DOCID from the display and refresh the index once after the batch."
  (unless (timerp hub/mail-trash--index-timer)
    (setq hub/mail-trash--index-timer
	  (run-at-time 0 nil (lambda ()
			       (setq hub/mail-trash--index-timer nil)
			       (mu4e-update-index-nonlazy)))))
  (mu4e~headers-remove-handler docid))

(defun hub/mail-trash--execute (docid msg target)
  "Move only DOCID's Maildir file for MSG to its account Trash TARGET.
Mu's rename option also strips UIDs on duplicates.  Instead, rename just
one file and let normal index cleanup retire the old path."
  (hub/mail-guard-retained 'trash msg)
  (let* ((root (file-name-as-directory (expand-file-name (mu4e-root-maildir))))
	 (folder (plist-get msg :maildir))
	 (parts (and (stringp folder) (split-string folder "/" t)))
	 (account (car parts))
	 (id (plist-get msg :message-id))
	 (src (plist-get msg :path)))
    (unless (and (equal docid (plist-get msg :docid)) (integerp docid)
		 (assoc account hub/mail-accounts) (= (length parts) 2)
		 (not (member (cadr parts) '("trash" "." "..")))
		 (equal target (concat "/" account "/trash"))
		 (stringp id) (not (string-empty-p id))
		 (stringp src) (not (file-remote-p src))
		 (file-regular-p src) (not (file-symlink-p src))
		 (not (memq 'trashed (plist-get msg :flags))))
      (user-error "Cannot verify Trash source and destination; no move made"))
    (let* ((box (expand-file-name (string-join parts "/") root))
	   (dest (expand-file-name (concat account "/trash/cur") root))
	   (name (file-name-nondirectory src))
	   (flags (cond ((string-match ":2,\\([a-zA-Z]*\\)\\'" name) (match-string 1 name))
			((not (string-match-p ":" name)) ""))))
      (unless (and flags (not (string-match-p "T" flags))
		   (member (file-name-directory src)
			   (list (concat box "/cur/") (concat box "/new/")))
		   (file-directory-p dest)
		   (equal (file-truename src) src) (equal (file-truename dest) dest)
		   (equal (file-attribute-device-number (file-attributes src))
			  (file-attribute-device-number (file-attributes dest))))
	(user-error "Unsafe Maildir path or missing Trash; no move made"))
      (let* ((prefix (format "%d.hubtrash-%s." (time-convert nil 'integer)
			     (secure-hash 'sha256 id)))
	     (base (make-temp-name (expand-file-name prefix dest)))
	     (letters (sort (delete-dups (cons ?S (remove ?F (string-to-list flags)))) #'<)))
	(rename-file src (concat base ":2," (apply #'string letters)) nil)
	(hub/mail-trash--refresh docid)))))

(defun hub/mail-refile--install (marks)
  "Replace only the refile and Trash actions in MARKS."
  (mapcar (lambda (entry)
	    (let ((action (pcase (car entry)
			    ('refile #'hub/mail-refile--execute)
			    ('trash #'hub/mail-trash--execute))))
	      (if action (cons (car entry) (plist-put (copy-sequence (cdr entry)) :action action))
		entry)))
	  marks))

(with-eval-after-load 'mu4e-mark
  (advice-add 'mu4e-mark-resolve-deferred-marks :after #'hub/mail-preflight-marks)
  (add-hook 'mu4e-mark-execute-pre-hook #'hub/mail-guard-retained)
  (setq mu4e-marks (hub/mail-refile--install mu4e-marks)))

;;; Spam helpers --------------------------------------------------------------

(defun hub/mu4e-view-move-to-spam (msg)
  "In view buffers: move MSG to the Spam folder for its context."
  (interactive (list (and (fboundp 'mu4e-message-at-point)
			  (mu4e-message-at-point))))
  (hub/mail-guard-retained 'spam msg)
  (let ((target (hub/mu4e--spam-folder msg)))
    (unless target (user-error "Unable to resolve spam folder for this context"))
    (mu4e-view-move-to-folder target)))

(defun hub/mu4e-headers-block-sender-and-spam (msg)
  "In headers buffers: mark all mail from MSG's sender for the Spam folder."
  (interactive (list (and (fboundp 'mu4e-message-at-point)
			  (mu4e-message-at-point))))
  (let* ((email (hub/mu4e--sender-email msg))
	 (target (hub/mu4e--spam-folder msg)))
    (unless email (user-error "Cannot determine sender email"))
    (unless target (user-error "Unable to resolve spam folder for this context"))
    ;; Re-use mu4e's interactive mark helper with a pre-filled pattern.
    (minibuffer-with-setup-hook (lambda () (insert (concat "from:" email)))
      (call-interactively #'mu4e-headers-mark-pattern))))

(with-eval-after-load 'mu4e-view
  (add-to-list 'mu4e-view-actions
	       '("Move to spam" . hub/mu4e-view-move-to-spam)
	       t))

(with-eval-after-load 'mu4e-headers
  (add-to-list 'mu4e-headers-actions
	       '("Block sender → spam" . hub/mu4e-headers-block-sender-and-spam)
	       t))

(with-eval-after-load 'mu4e-mark
  (add-to-list 'mu4e-marks
	       `(spam
		 :char ("S" . "S")
		 :prompt "Spam"
		 :dyn-target (lambda (target msg)
			       (or (hub/mu4e--spam-folder msg) target))
		 :action (lambda (docid _msg target)
			   (mu4e--server-move docid (mu4e--mark-check-target target) "-N"))))
  (with-eval-after-load 'mu4e-headers
    (defun mu4e-headers-mark-for-spam ()
      "Compatibility wrapper for the current header spam action."
      (interactive)
      (if (fboundp 'hub/mu4e-headers-mark-spam)
	  (hub/mu4e-headers-mark-spam)
	(mu4e-headers-mark-and-next 'spam)))))

;;; Noise helpers -------------------------------------------------------------

(defun hub/mu4e--message-list-id (msg)
  "Best-effort extraction of the List-Id header from MSG."
  (or (and (fboundp 'mu4e-message-field) (mu4e-message-field msg :list))
      (and (fboundp 'mu4e-message-field) (mu4e-message-field msg :mailing-list))
      (let* ((path (and (fboundp 'mu4e-message-readable-path)
			(ignore-errors (mu4e-message-readable-path msg))))
	     (value (when path
		      (with-temp-buffer
			(insert-file-contents path nil 0 4096)
			(goto-char (point-min))
			(when (re-search-forward "^List-Id:\\s-*\\(<[^>]+>\\|.+\\)$" nil t)
			  (string-trim (replace-regexp-in-string
					"[<>]" "" (match-string 1))))))))
	value)))

(defun hub/mu4e--noise-kind ()
  "Prompt the user for the type of noise predicate to add."
  (intern (completing-read "Noise by: " '("list-id" "sender" "subject-regex")
			   nil t nil nil "list-id")))

(defun hub/mu4e--register-noise (entry)
  "Append ENTRY to `hub/noise-predicates' and announce it."
  (unless (listp hub/noise-predicates)
    (setq hub/noise-predicates nil))
  (add-to-list 'hub/noise-predicates entry t #'equal)
  (message "Added noise predicate: %S" entry))

(defun hub/mu4e--noise-entry (msg)
  "Build a noise predicate plist from MSG via user choice."
  (pcase (hub/mu4e--noise-kind)
    ('list-id
     (let* ((lid (or (hub/mu4e--message-list-id msg)
		     (read-string "List-Id: "))))
       (list :name (format "List: %s" lid)
	     :query (format "list:%s" lid)
	     :category :list)))
    ('sender
     (let* ((email (or (hub/mu4e--sender-email msg)
		       (read-string "From address: "))))
       (list :name (format "From: %s" email)
	     :query (format "from:%s" email)
	     :category :sender)))
    ('subject-regex
     (let* ((subject (and (fboundp 'mu4e-message-field)
			  (mu4e-message-field msg :subject)))
	    (pattern (read-string (format "Subject regex [default %s]: " (or subject ""))
				  nil nil subject)))
       (list :name (format "Subject: %s" pattern)
	     :query (format "subject:%s" pattern)
	     :category :subject)))
    (_ (user-error "Unsupported noise rule kind"))))

(defun hub/mu4e-view-add-noise-rule (msg)
  "View buffer entry point to add a noise predicate for MSG."
  (interactive (list (mu4e-message-at-point)))
  (hub/mu4e--register-noise (hub/mu4e--noise-entry msg)))

(defun hub/mu4e-headers-add-noise-rule (msg)
  "Headers buffer entry point to add a noise predicate for MSG."
  (interactive (list (mu4e-message-at-point)))
  (hub/mu4e--register-noise (hub/mu4e--noise-entry msg)))

(with-eval-after-load 'mu4e-view
  (add-to-list 'mu4e-view-actions
	       '("Add noise rule" . hub/mu4e-view-add-noise-rule)
	       t))

(with-eval-after-load 'mu4e-headers
  (add-to-list 'mu4e-headers-actions
	       '("Add noise rule" . hub/mu4e-headers-add-noise-rule)
	       t))

(provide 'email/actions)
;;; actions.el ends here
