;;; thread-copies.el --- Prefer usable mailbox thread copies -*- lexical-binding: t; -*-

;;; Commentary:
;; Related messages bypass the bookmark's flag exclusion.  Let mu build
;; the thread, but keep only the visible rows while looking for better
;; documents in later batches.  Never change flags, paths, or files.

;;; Code:

(require 'hub-utils)
(require 'email/mailboxes)
(require 'cl-lib)

(cl-defstruct hub/mail-thread--search
  targets limit (slots (make-hash-table :test #'equal)) rows (count 0))

(defvar-local hub/mail-thread--pending nil
  "Mailbox search collecting rows in this headers buffer, or nil.")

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
	(setq hub/mail-thread--pending nil)
	(pcase args
	  (`(,query ,threads ,sort ,direction ,limit ,dedup ,related)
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
    (if search (hub/mail-thread--collect search messages)
      (funcall original messages))))

(defun hub/mail-thread--found (original count)
  "Render the selected rows and give ORIGINAL their adjusted COUNT."
  (let* ((buf (mu4e-get-headers-buffer))
	 (search (and (buffer-live-p buf)
		      (buffer-local-value 'hub/mail-thread--pending buf))))
    (when search
      (with-current-buffer buf (setq hub/mail-thread--pending nil))
      (setq count (hub/mail-thread--search-count search))
      (mu4e~headers-append-handler (nreverse (hub/mail-thread--search-rows search))))
    (funcall original count)))

(with-eval-after-load 'mu4e
  (advice-add 'mu4e--server-find :filter-args #'hub/mail-thread--find)
  (advice-add 'mu4e~headers-append-handler :around #'hub/mail-thread--append)
  (advice-add 'mu4e~headers-found-handler :around #'hub/mail-thread--found))

(provide 'email/thread-copies)
;;; thread-copies.el ends here
