;;; thread-copies.el --- Prefer usable mailbox thread copies -*- lexical-binding: t; -*-

;;; Commentary:
;; Related messages bypass the bookmark's flag exclusion.  Let mu build
;; the thread, but keep only the visible rows while looking for better
;; documents in later batches.  Never change flags, paths, or files.

;;; Code:

(require 'hub-utils)
(require 'email/mailboxes)
(require 'cl-lib)
(require 'seq)

(cl-defstruct hub/mail-thread--search
  targets limit (slots (make-hash-table :test #'equal)) rows (count 0))

(defvar-local hub/mail-thread--pending nil
  "Mailbox search collecting rows in this headers buffer, or nil.")

(defvar-local hub/mail-thread--discarded nil
  "Account and Message-ID hashes of explicit local Trash moves for this search.")
(defvar-local hub/mail-thread--hidden 0)

(defun hub/mail-thread--local-trash (query)
  "Identify locally discarded copies for ordinary QUERY results.
Provider-only Trash has no local marker.  Explicit folder inspections
must still show retained records and allow recovery."
  (when (and (stringp query) (fboundp 'mu4e-root-maildir)
	     (not (string-match-p (rx "maildir:" (* (not space)) "/"
				      (or "trash" "history" "recovered") word-end) query))
	     (not (equal query "flag:trashed")))
    (let ((root (mu4e-root-maildir)) (table (make-hash-table :test 'equal)))
      (dolist (entry hub/mail-accounts)
	(let ((dir (expand-file-name (concat (car entry) "/trash/cur") root)))
	  (when (file-directory-p dir)
	    (dolist (name (directory-files dir nil (rx ".hubtrash-") t))
	      (when (string-match (rx string-start (+ digit) ".hubtrash-"
				      (group (= 64 xdigit)) ".") name)
		(puthash (cons (car entry) (match-string 1 name)) t table))))))
      (unless (zerop (hash-table-count table)) table))))

(defun hub/mail-thread--discarded-p (msg)
  "Return non-nil if MSG is a locally discarded copy in this account."
  (let ((id (plist-get msg :message-id)) (folder (plist-get msg :maildir)))
    (and (stringp id) (stringp folder)
	 ;; A live Inbox row can mean the user restored the message upstream.
	 (not (and (string-suffix-p "/inbox" folder)
		   (not (memq 'trashed (plist-get msg :flags)))))
	 (string-match (rx string-start "/" (group (+ (not (any "/")))) "/") folder)
	 (gethash (cons (match-string 1 folder) (secure-hash 'sha256 id))
		  hub/mail-thread--discarded))))

(defun hub/mail-thread--rank (msg targets)
  "Rank MSG by usability and membership in TARGETS."
  (let ((folder (plist-get msg :maildir)))
    (cond ((or (memq 'trashed (plist-get msg :flags))
	       (string-suffix-p "/trash" folder)) 0)
	  ((member folder targets) 3)
	  ((member (file-name-nondirectory folder) '("history" "recovered")) 1)
	  (t 2))))

(defun hub/mail-thread--collect (search messages)
  "Add MESSAGES to SEARCH, upgrading visible rows even after the limit."
  (let ((slots (hub/mail-thread--search-slots search))
	(targets (hub/mail-thread--search-targets search))
	(limit (hub/mail-thread--search-limit search)))
    (dolist (msg messages)
      (let* ((id (plist-get msg :message-id))
	     (folder (plist-get msg :maildir))
	     (key (and (stringp id) (> (length id) 0) (stringp folder)
		       (string-match "\\`/\\([^/]+\\)/" folder)
		       (cons (match-string 1 folder) id)))
	     (slot (and key (gethash key slots))))
	(cond
	 (slot
	  ;; Keep the first row's thread position, not its document ID.
	  (when (> (hub/mail-thread--rank msg targets)
		   (hub/mail-thread--rank (car slot) targets))
	    (setcar slot (plist-put (copy-sequence msg) :meta
				    (plist-get (car slot) :meta)))))
	 ((or (null limit) (< (hub/mail-thread--search-count search) limit))
	  (push msg (hub/mail-thread--search-rows search))
	  (cl-incf (hub/mail-thread--search-count search))
	  (when key (puthash key (hub/mail-thread--search-rows search) slots))))))))

(defun hub/mail-thread--find (args)
  "Request all copies only for threaded mailbox searches in mu4e ARGS."
  (let ((buf (mu4e-get-headers-buffer)))
    (if (not (buffer-live-p buf)) args
      (with-current-buffer buf
	(setq hub/mail-thread--pending nil hub/mail-thread--discarded nil
	      hub/mail-thread--hidden 0)
	(pcase args
	  (`(,query ,threads ,sort ,direction ,limit ,dedup ,related)
	   (setq hub/mail-thread--discarded (and dedup (hub/mail-thread--local-trash query)))
	   (let ((targets (and threads dedup related (hub/mail-preferred-maildirs query))))
	     (if (not targets) args
	       (setq hub/mail-thread--pending
		     (make-hub/mail-thread--search :targets targets :limit limit))
	       (list query threads sort direction nil nil related))))
	  (_ args))))))

(defun hub/mail-thread--append (original messages)
  "Collect MESSAGES across batches or pass them straight to ORIGINAL."
  (let* ((buf (mu4e-get-headers-buffer))
	 (search (and (buffer-live-p buf)
		      (buffer-local-value 'hub/mail-thread--pending buf))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
	(when hub/mail-thread--discarded
	  (let ((total (length messages)))
	    (setq messages (seq-remove #'hub/mail-thread--discarded-p messages))
	    (cl-incf hub/mail-thread--hidden (- total (length messages)))))))
    (if search (hub/mail-thread--collect search messages)
      (funcall original messages))))

(defun hub/mail-thread--found (original count)
  "Render the selected rows and give ORIGINAL their adjusted COUNT."
  (let* ((buf (mu4e-get-headers-buffer))
	 (search (and (buffer-live-p buf)
		      (buffer-local-value 'hub/mail-thread--pending buf))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
	(setq count (max 0 (- count hub/mail-thread--hidden))
	      hub/mail-thread--pending nil hub/mail-thread--discarded nil
	      hub/mail-thread--hidden 0)))
    (when search
      (setq count (hub/mail-thread--search-count search))
      (mu4e~headers-append-handler (nreverse (hub/mail-thread--search-rows search))))
    (funcall original count)))

(with-eval-after-load 'mu4e
  (advice-add 'mu4e--server-find :filter-args #'hub/mail-thread--find)
  (advice-add 'mu4e~headers-append-handler :around #'hub/mail-thread--append)
  (advice-add 'mu4e~headers-found-handler :around #'hub/mail-thread--found))

(provide 'email/thread-copies)
;;; thread-copies.el ends here
