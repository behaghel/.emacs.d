;;; bookmarks.el --- Email: mu4e bookmarks and noise -*- lexical-binding: t; -*-

;;; Commentary:
;; Combine mailbox bookmarks with cross-folder searches.

;;; Code:

(require 'hub-utils)
(require 'email/noise)
(require 'email/mailboxes)
(require 'email/thread-copies)

(with-eval-after-load 'mu4e
  (setq mu4e-bookmarks
	(append (hub/mail-mailbox-bookmarks)
		'((:name "Important"    :query "flag:flagged AND NOT flag:trashed" :key ?!)
		  (:name "Drafts"       :query "maildir:/drafts/ AND NOT flag:trashed" :key ?d)
		  (:name "Today"        :query "date:today..now AND NOT maildir:/gmail/inbox AND NOT flag:trashed" :key ?h)
		  (:name "Attachments"  :query "flag:attach" :key ?a)
		  (:name "Invites"      :query "mime:text/calendar" :key ?c))))

  (let ((noise (hub/build-noise-query)))
    (when noise
      (add-to-list 'mu4e-bookmarks
		   `(:name "Noise" :key ?n :query ,(concat "maildir:/inbox/ AND (" noise ")"))))))

(provide 'email/bookmarks)
;;; bookmarks.el ends here
