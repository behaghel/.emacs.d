;;; refile-test.el --- Offline Inbox refile tests -*- lexical-binding: t; -*-

;;; Commentary:
;; No real mail, provider or index is needed.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'hub-utils)
(let ((dir (expand-file-name "../../../modules/interactive/email/"
			     (file-name-directory load-file-name))))
  (load (expand-file-name "noise.el" dir) nil t)
  (load (expand-file-name "actions.el" dir) nil t))

(defvar mu4e-mu-binary)
(defvar mu4e-mu-home)
(defvar mu4e-change-filenames-when-moving)

(ert-deftest hub/mail-refile-read-on-execution ()
  "Move one work document as seen, preserving the original mark resolver."
  (let* ((mu4e-mu-binary "fixture-mu") (mu4e-mu-home "/fixture/index")
	 (mu4e-change-filenames-when-moving t)
	 (marks '((refile :dyn-target original :action ignore) (trash :action ignore)))
	 (updated (hub/mail-refile--install marks))
	 (action (plist-get (cdr (assq 'refile updated)) :action))
	 calls)
    (should (eq (plist-get (cdar updated) :dyn-target) 'original))
    (should (eq (plist-get (cdar marks) :action) 'ignore))
    (should (equal updated (hub/mail-refile--install updated)))
    (cl-letf (((symbol-function 'call-process)
	       (lambda (program _in _out _display &rest args)
		 (should (equal program "fixture-mu"))
		 (should (member "--muhome=/fixture/index" args))
		 (insert "/work/inbox\n/work/history\n") 0))
	      ((symbol-function 'mu4e--mark-check-target) #'identity)
	      ((symbol-function 'mu4e--server-move)
	       (lambda (&rest args)
		 (should-not mu4e-change-filenames-when-moving)
		 (push args calls))))
      (funcall action 7 '(:maildir "/work/inbox" :message-id "a@example.invalid")
	       "/work/archive")
      (should (equal calls '((7 "/work/archive" "+S-u-N"))))
      (should mu4e-change-filenames-when-moving))))

(ert-deftest hub/mail-refile-protect-copies ()
  "Refuse ambiguous work updates and keep retained records in place."
  (let ((mu4e-mu-binary "fixture-mu") (mu4e-mu-home nil)
	(msg '(:maildir "/work/inbox" :message-id "a@example.invalid")))
    (cl-letf (((symbol-function 'mu4e--server-move)
	       (lambda (&rest _) (ert-fail "Unexpected move")))
	      ((symbol-function 'mu4e--mark-check-target) #'identity))
      (dolist (answer '("/work/inbox\n/gmail/inbox\n" "" "/work/history\n"))
	(cl-letf (((symbol-function 'call-process)
		   (lambda (&rest _) (insert answer) 0)))
	  (should-error (hub/mail-refile--execute 7 msg "/work/archive")
			:type 'user-error)))
      (should-error (hub/mail-refile--execute 7 msg "/gmail/archive")
		    :type 'user-error)
      (dolist (folder '("/work/history" "/work/recovered"))
	(hub/mail-refile--execute 7 (list :maildir folder) "/work/archive")))))

(ert-deftest hub/mail-refile-account-archives ()
  "Regenerate the basename only for the synchronized archive."
  (let ((mu4e-mu-binary "fixture-mu") (mu4e-mu-home nil))
    (dolist (account '("gmail" "behaghel.fr" "behaghel.org" "work"))
      (let* ((inbox (concat "/" account "/inbox"))
	     (target (concat "/" account "/archive"))
	     (msg (list :maildir inbox :message-id "a@example.invalid"))
	     (sync (equal account "behaghel.org"))
	     (mu4e-change-filenames-when-moving (not sync))
	     (answer (concat inbox "\n")))
	(cl-letf (((symbol-function 'call-process)
		   (lambda (&rest _) (insert answer) 0))
		  ((symbol-function 'mu4e--mark-check-target) #'identity)
		  ((symbol-function 'mu4e--server-move)
		   (lambda (&rest args) (cons mu4e-change-filenames-when-moving args))))
	  (should (equal (hub/mail-refile--execute 7 msg target)
			 (list sync 7 target "+S-u-N")))
	  (should (eq mu4e-change-filenames-when-moving (not sync)))
	  (should-error (hub/mail-refile--execute 7 msg "/other/archive") :type 'user-error)
	  (setq answer (concat inbox "\n/other/inbox\n"))
	  (should-error (hub/mail-refile--execute 7 msg target) :type 'user-error)
	  (when sync
	    (setq answer (concat inbox "\n/behaghel.org/sent\n"))
	    (should-error (hub/mail-refile--execute 7 msg target) :type 'user-error)))))))

(ert-deftest hub/mail-refile-preserve-other-folders ()
  "Leave ordinary refile flags alone outside configured Inboxes."
  (cl-letf (((symbol-function 'mu4e--mark-check-target) #'identity)
	    ((symbol-function 'mu4e--server-move) #'list))
    (should (equal (hub/mail-refile--execute 8 '(:maildir "/gmail/drafts")
					     "/gmail/archive")
		   '(8 "/gmail/archive" "-N")))))

(provide 'refile-test)
;;; refile-test.el ends here
