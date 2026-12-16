;;; mailboxes.el --- Shared mu4e mailbox definitions -*- lexical-binding: t; -*-

;;; Commentary:
;; A mailbox with one path gets a maildir shortcut.  A named mailbox also
;; gets a bookmark.  Both entry points prefer the same documents in threads.

;;; Code:

(require 'hub-utils)
(require 'cl-lib)

(defconst hub/mail-accounts
  '(("work" "Work" ?w ?m)
    ("gmail" "GMail" ?g ?s)
    ("behaghel.org" "behaghel.org" ?o ?S)
    ("behaghel.fr" "behaghel.fr" ?f ?h))
  "Maildir root, display name, inbox key and sent key for each account.
Archive uses the uppercase inbox key.")

(cl-defstruct (hub/mailbox (:constructor hub/mailbox--make (paths key &optional name query)))
  paths key name query)

(defconst hub/mailboxes
  (cl-loop for (root name key sent-key) in hub/mail-accounts
	   for inbox = (format "/%s/inbox" root)
	   for archive = (format "/%s/archive" root)
	   for term = (concat "maildir:" inbox)
	   collect inbox into paths
	   collect term into terms
	   collect (hub/mailbox--make (list inbox) key name
				      (concat term " AND NOT flag:trashed")) into inboxes
	   collect (hub/mailbox--make (list archive) (upcase key) (concat name " Archive")
				      (format "maildir:%s AND NOT %s AND NOT flag:trashed"
					      archive term)) into archives
	   collect (hub/mailbox--make (list (format "/%s/sent" root)) sent-key) into sent
	   finally return
	   (append inboxes
		   (list (hub/mailbox--make paths ?i "All inboxes"
					    (format "(%s) AND NOT flag:trashed"
						    (string-join terms " OR "))))
		   archives sent))
  "Mailbox views in bookmark order, including shortcut-only folders.")

(defun hub/mail-maildir-shortcuts ()
  "Return mu4e shortcuts for single-folder views."
  (cl-loop for box in hub/mailboxes
	   for paths = (hub/mailbox-paths box)
	   unless (cdr paths) collect (list :maildir (car paths) :key (hub/mailbox-key box))))

(defun hub/mail-mailbox-bookmarks ()
  "Return mu4e bookmarks for named views."
  (cl-loop for box in hub/mailboxes
	   when (hub/mailbox-name box)
	   collect (list :name (hub/mailbox-name box) :query (hub/mailbox-query box)
			 :key (hub/mailbox-key box))))

(defconst hub/mail--query-targets
  (append (cl-loop for box in hub/mailboxes
		   when (hub/mailbox-query box)
		   collect (cons (hub/mailbox-query box) (hub/mailbox-paths box)))
	  (cl-loop for shortcut in (hub/mail-maildir-shortcuts)
		   for path = (plist-get shortcut :maildir)
		   collect (list (format "maildir:\"%s\"" path) path)
		   collect (list (concat "maildir:" path) path)))
  "Exact bookmark and maildir jump queries paired with preferred paths.")

(defun hub/mail-preferred-maildirs (query)
  "Return target folders for a known mailbox QUERY, not arbitrary searches."
  (cdr (assoc query hub/mail--query-targets)))

(provide 'email/mailboxes)
;;; mailboxes.el ends here
