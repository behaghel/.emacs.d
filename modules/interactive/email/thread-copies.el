;;; thread-copies.el --- Prefer usable Work Inbox thread copies -*- lexical-binding: t; -*-

;;; Commentary:
;; Related messages bypass the bookmark's flag exclusion.  Let mu build
;; the thread, then choose the actual document before rendering and limiting
;; results.  Never change flags, paths, or files to hide a stale copy.

;;; Code:

(require 'hub-utils)
(require 'seq)

(defconst hub/mail-work-inbox-query "maildir:/work/inbox AND NOT flag:trashed"
  "Work Inbox query eligible for local thread copy selection.")

(defun hub/mail-thread--rank (msg)
  "Rank MSG for the Work Inbox, preferring actionable folders."
  (let ((folder (plist-get msg :maildir)))
    (cond ((memq 'trashed (plist-get msg :flags)) 0)
	  ((equal folder "/work/inbox") 3)
	  ((member folder '("/work/history" "/work/recovered")) 1)
	  (t 2))))

(defun hub/mail-thread--select (messages)
  "Return preferred MESSAGES in thread order, keeping accounts separate."
  (let ((slots (make-hash-table :test #'equal)) rows)
    (dolist (msg messages (nreverse rows))
      (let* ((id (plist-get msg :message-id))
	     (folder (plist-get msg :maildir))
	     (key (and (stringp id) (> (length id) 0) (stringp folder)
		       (string-match "\\`/\\([^/]+\\)/" folder)
		       (cons (match-string 1 folder) id)))
	     (slot (and key (gethash key slots))))
	(if (not slot)
	    (progn (push msg rows) (when key (puthash key rows slots)))
	  ;; Keep the first row's thread position, not its document ID.
	  (when (> (hub/mail-thread--rank msg) (hub/mail-thread--rank (car slot)))
	    (setcar slot (plist-put (copy-sequence msg) :meta
				    (plist-get (car slot) :meta)))))))))

(defvar-local hub/mail-thread--pending nil
  "Pending Work Inbox search: original limit followed by reversed batches.")

(defun hub/mail-thread--find (args)
  "Adjust mu search ARGS only for a deduplicated threaded Work Inbox."
  (let ((buf (mu4e-get-headers-buffer)))
    (if (not (buffer-live-p buf)) args
      (with-current-buffer buf
	(setq hub/mail-thread--pending nil)
	(if (and (equal (car args) hub/mail-work-inbox-query)
		 (nth 1 args) (nth 5 args) (nth 6 args))
	    (progn
	      (setq hub/mail-thread--pending (list (nth 4 args)))
	      (append (seq-take args 4) '(nil nil t)))
	  args)))))

(defun hub/mail-thread--append (original messages)
  "Collect MESSAGES across batches or pass them straight to ORIGINAL."
  (let ((buf (mu4e-get-headers-buffer)))
    (if (and (buffer-live-p buf) (buffer-local-value 'hub/mail-thread--pending buf))
	(with-current-buffer buf
	  (push messages (cdr hub/mail-thread--pending)))
      (funcall original messages))))

(defun hub/mail-thread--found (original count)
  "Render the selected rows and give ORIGINAL their adjusted COUNT."
  (let* ((buf (mu4e-get-headers-buffer))
	 (pending (and (buffer-live-p buf)
		       (buffer-local-value 'hub/mail-thread--pending buf))))
    (when pending
      (with-current-buffer buf (setq hub/mail-thread--pending nil))
      (let* ((limit (car pending))
	     (rows (hub/mail-thread--select (apply #'append (reverse (cdr pending)))))
	     (visible (if limit (seq-take rows limit) rows)))
	(setq count (length visible))
	(mu4e~headers-append-handler visible)))
    (funcall original count)))

(with-eval-after-load 'mu4e
  (advice-add 'mu4e--server-find :filter-args #'hub/mail-thread--find)
  (advice-add 'mu4e~headers-append-handler :around #'hub/mail-thread--append)
  (advice-add 'mu4e~headers-found-handler :around #'hub/mail-thread--found))

(provide 'email/thread-copies)
;;; thread-copies.el ends here
