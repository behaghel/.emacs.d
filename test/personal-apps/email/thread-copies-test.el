;;; thread-copies-test.el --- Mailbox search tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Exercise mu4e result callbacks without starting the mail server.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'hub-utils)
(load (expand-file-name "../../../modules/interactive/email/thread-copies.el"
			(file-name-directory load-file-name)) nil t)

(ert-deftest hub/mail-mailbox-entry-points ()
  "Keep bookmark keys and direct jumps aligned with the copy policy."
  (let ((bookmarks (hub/mail-mailbox-bookmarks))
	(shortcuts (hub/mail-maildir-shortcuts)))
    (should (equal (mapcar (lambda (entry) (plist-get entry :key)) bookmarks)
		   (string-to-list "wgofiWGOF")))
    (should (equal (mapcar (lambda (entry) (plist-get entry :key)) shortcuts)
		   (string-to-list "wgofWGOFmsSh")))
    (dolist (entry bookmarks)
      (let ((paths (hub/mail-preferred-maildirs (plist-get entry :query))))
	(should (equal (length paths) (if (eq ?i (plist-get entry :key)) 4 1)))))))

(ert-deftest hub/mail-thread-fallback-order ()
  "Prefer active folders over history and unflagged Trash, preserving ties."
  (let ((search (make-hub/mail-thread--search :limit 1)))
    (hub/mail-thread--collect search
			      '((:message-id "a" :maildir "/gmail/trash" :docid 1)
				(:message-id "a" :maildir "/gmail/recovered" :docid 2)
				(:message-id "a" :maildir "/gmail/archive" :docid 3)
				(:message-id "a" :maildir "/gmail/sent" :docid 4)
				(:message-id "b" :maildir "/gmail/inbox" :docid 5)))
    (should (= (hash-table-count (hub/mail-thread--search-slots search)) 1))
    (should (= (plist-get (car (hub/mail-thread--search-rows search)) :docid) 3))))

(ert-deftest hub/mail-thread-mailbox-views ()
  "Prefer the opened folder across accounts, bookmarks and maildir jumps."
  (with-temp-buffer
    (let ((buf (current-buffer)) rows)
      (cl-letf (((symbol-function 'mu4e-get-headers-buffer) (lambda () buf))
		((symbol-function 'mu4e~headers-append-handler)
		 (lambda (messages) (setq rows messages))))
	(dolist (account '("work" "gmail" "behaghel.org" "behaghel.fr"))
	  (let ((inbox (format "/%s/inbox" account))
		(archive (format "/%s/archive" account))
		(sent (format "/%s/sent" account)))
	    (dolist (view `((,(format "maildir:%s AND NOT flag:trashed" inbox) ,inbox)
			    (,(format "maildir:%s AND NOT maildir:%s AND NOT flag:trashed"
				      archive inbox) ,archive)
			    (,(format "maildir:\"%s\"" inbox) ,inbox)
			    (,(format "maildir:\"%s\"" archive) ,archive)
			    (,(format "maildir:\"%s\"" sent) ,sent)
			    ("(maildir:/work/inbox OR maildir:/gmail/inbox OR maildir:/behaghel.org/inbox OR maildir:/behaghel.fr/inbox) AND NOT flag:trashed" ,inbox)))
	      (let ((args (list (car view) t :date 'descending 1 t t))
		    (target (cadr view)))
		(should (equal (nthcdr 4 (hub/mail-thread--find args)) '(nil nil t)))
		(hub/mail-thread--append
		 #'ignore `((:message-id "a" :docid 1 :maildir ,target :flags (trashed))
			    (:message-id "a" :docid 2 :maildir ,(if (equal target inbox) archive inbox))
			    (:message-id "b" :docid 3 :maildir ,target)))
		(hub/mail-thread--append #'ignore `((:message-id "a" :docid 4 :maildir ,target)))
		(should (= (hub/mail-thread--found #'identity 4) 1))
		(should (= (plist-get (car rows) :docid) 4))))))))))

(ert-deftest hub/mail-thread-healthy-copy-across-batches ()
  "Prefer a real usable document before limiting the conversation."
  (with-temp-buffer
    (let ((buf (current-buffer)) rows)
      (cl-letf (((symbol-function 'mu4e-get-headers-buffer) (lambda () buf))
		((symbol-function 'mu4e~headers-append-handler)
		 (lambda (messages) (setq rows messages))))
	(let ((args (list "maildir:/work/inbox AND NOT flag:trashed" t :date 'descending 2 t t)))
	  (should (equal (nthcdr 4 (hub/mail-thread--find args)) '(nil nil t))))
	(hub/mail-thread--append #'ignore
				 '((:message-id "a" :docid 1 :maildir "/work/inbox"
						:flags (trashed) :meta (:level 1 :related t))
				   (:message-id "b" :docid 2 :maildir "/work/history")))
	(hub/mail-thread--append #'ignore
				 '((:message-id "a" :docid 3 :maildir "/work/history"
						:meta (:duplicate t))
				   (:message-id "b" :docid 4 :maildir "/work/inbox")
				   (:message-id "c" :docid 5 :maildir "/work/inbox")))
	(should (= (hub/mail-thread--found #'identity 5) 2))
	(should (equal (mapcar (lambda (m) (plist-get m :docid)) rows) '(3 4)))
	(should (equal (plist-get (car rows) :meta) '(:level 1 :related t)))
	(should (equal (hub/mail-thread--append #'identity '(normal)) '(normal)))))))

(ert-deftest hub/mail-thread-no-unsafe-suppression ()
  "Keep lone trashed mail, other accounts and rows without identity."
  (let ((rows '((:message-id "a" :maildir "/work/inbox" :flags (trashed))
		(:message-id "a" :maildir "/gmail/inbox")
		(:maildir "/work/history") (:maildir "/work/history"))))
    (let ((search (make-hub/mail-thread--search)))
      (hub/mail-thread--collect search rows)
      (should (equal (reverse (hub/mail-thread--search-rows search)) rows)))))

(ert-deftest hub/mail-thread-unrelated-searches-pass-through ()
  "Keep explicit searches, unthreaded views and duplicate inspection intact."
  (with-temp-buffer
    (let ((buf (current-buffer)))
      (cl-letf (((symbol-function 'mu4e-get-headers-buffer) (lambda () buf)))
	(dolist (args `(("flag:trashed" t :date descending 500 t t)
			("maildir:\"/gmail/trash\"" t :date descending 500 t t)
			("maildir:/gmail/inbox AND flag:trashed" t :date descending 500 t t)
			("maildir:/work/inbox AND NOT flag:trashed" nil :date descending 500 t t)
			("maildir:/work/inbox AND NOT flag:trashed" t :date descending 500 nil t)
			("maildir:/work/inbox AND NOT flag:trashed" t :date descending 500 t nil)))
	  (should (equal args (hub/mail-thread--find args)))
	  (should (equal (hub/mail-thread--append #'identity '(normal)) '(normal)))
	  (should (= 1 (hub/mail-thread--found #'identity 1))))))))

(ert-deftest hub/mail-hide-local-trash-only ()
  "Hide local trash and its history twin, not other accounts or explicit lookups."
  (let ((root (make-temp-file "trash-query-" t)))
    (unwind-protect
	(with-temp-buffer
	  (let* ((buf (current-buffer))
		 (dir (expand-file-name "work/trash/cur" root))
		 (name (concat "123.hubtrash-" (secure-hash 'sha256 "a") ".xyz,U=1:2,S"))
		 (rows '((:maildir "/work/history" :message-id "a")
			 (:maildir "/work/trash" :message-id "a")
			 (:maildir "/gmail/inbox" :message-id "a")
			 (:maildir "/work/history" :message-id "b")))
		 rendered)
	    (make-directory dir t)
	    (write-region "test" nil (expand-file-name name dir) nil 'silent)
	    (cl-letf (((symbol-function 'mu4e-get-headers-buffer) (lambda () buf))
		      ((symbol-function 'mu4e-root-maildir) (lambda () root))
		      ((symbol-function 'mu4e~headers-append-handler)
		       (lambda (messages) (setq rendered messages))))
	      (hub/mail-thread--find '("subject:test" t :date descending 50 t t))
	      (should (equal (hub/mail-thread--append #'identity rows) (nthcdr 2 rows)))
	      (should (= (hub/mail-thread--found #'identity 4) 2))
	      (hub/mail-thread--find '("maildir:/work/inbox" t :date descending 1 t t))
	      (hub/mail-thread--append #'ignore rows)
	      (should (= (hub/mail-thread--found #'identity 4) 1))
	      (should (equal rendered (list (nth 2 rows))))
	      (dolist (query '("maildir:/work/trash" "maildir:\"/work/history\"" "flag:trashed"))
		(hub/mail-thread--find (list query t :date 'descending 50 t t))
		(should (equal (hub/mail-thread--append #'identity rows) rows))))))
      (delete-directory root t))))

(provide 'thread-copies-test)
;;; thread-copies-test.el ends here
