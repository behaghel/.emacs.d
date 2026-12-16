;;; thread-copies-test.el --- Work Inbox search tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Exercise mu4e result callbacks without starting the mail server.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'hub-utils)
(load (expand-file-name "../../../modules/interactive/email/thread-copies.el"
			(file-name-directory load-file-name)) nil t)

(ert-deftest hub/mail-thread-healthy-copy-across-batches ()
  "Prefer a real usable document before limiting the conversation."
  (with-temp-buffer
    (let ((buf (current-buffer)) rows)
      (cl-letf (((symbol-function 'mu4e-get-headers-buffer) (lambda () buf))
		((symbol-function 'mu4e~headers-append-handler)
		 (lambda (messages) (setq rows messages))))
	(let ((args (list hub/mail-work-inbox-query t :date 'descending 2 t t)))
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
    (should (equal (hub/mail-thread--select rows) rows))))

(ert-deftest hub/mail-thread-unrelated-searches-pass-through ()
  "Keep explicit searches, unthreaded views and duplicate inspection intact."
  (with-temp-buffer
    (let ((buf (current-buffer)))
      (cl-letf (((symbol-function 'mu4e-get-headers-buffer) (lambda () buf)))
	(dolist (args `(("flag:trashed" t :date descending 500 t t)
			(,hub/mail-work-inbox-query nil :date descending 500 t t)
			(,hub/mail-work-inbox-query t :date descending 500 nil t)
			(,hub/mail-work-inbox-query t :date descending 500 t nil)))
	  (should (equal args (hub/mail-thread--find args)))
	  (should (equal (hub/mail-thread--append #'identity '(normal)) '(normal)))
	  (should (= 1 (hub/mail-thread--found #'identity 1))))))))

(provide 'thread-copies-test)
;;; thread-copies-test.el ends here
