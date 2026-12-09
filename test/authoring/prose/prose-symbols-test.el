;;; prose-symbols-test.el --- Explicit Unicode symbol entry -*- lexical-binding: t; -*-

;;; Commentary:
;; Verify the expansion keys, undo and the Org contexts that stay literal.

;;; Code:

(require 'ert)
(require 'org)
(require 'ox-html)
(require 'rect)
(require 'test-helpers)
(require 'writing/symbols)

(ert-deftest hub/prose-symbols-key-expands-real-text-and-undo-restores-shorthand ()
  "The buffer and exported prose contain the same authored symbol."
  (with-temp-buffer
    (insert "Draft -> review.\n\n#+begin_src text\ndraft -> review\n#+end_src\n")
    (org-mode)
    (should (bound-and-true-p hub/prose-symbols-mode))
    (goto-char (point-min))
    (search-forward "->")
    (buffer-enable-undo)
    (should (eq (key-binding (kbd "M-+")) 'hub/prose-expand-symbol))
    (should (eq (key-binding (kbd "C-c u")) 'hub/prose-expand-symbol))
    (call-interactively (key-binding (kbd "M-+")))
    (should (eq (char-before) ?→))
    (should (looking-at-p " review"))
    (let* ((org-html-htmlize-output-type nil)
	   (html (org-export-string-as (buffer-string) 'html t)))
      (should (string-match-p "Draft → review" html))
      (should (string-match-p "draft -&gt; review" html)))
    (undo-boundary)
    (let ((last-command nil)) (undo-only 1))
    (should (string-prefix-p "Draft -> review." (buffer-string)))))

(ert-deftest hub/prose-symbols-matches-full-tokens-including-overlaps ()
  "Longer shorthands expand whole rather than matching only their suffix."
  (with-temp-buffer
    (text-mode)
    (should-not (bound-and-true-p hub/prose-symbols-mode))
    (hub/prose-symbols-mode 1)
    (dolist (entry '(("<->" . ?↔) ("<=>" . ?⇔) ("+/-" . ?±) ("..." . ?…)
		     ("->" . ?→) ("<-" . ?←) ("=>" . ?⇒)
		     ("<=" . ?≤) (">=" . ?≥) ("!=" . ?≠)))
      (erase-buffer)
      (insert (concat "word " (car entry)))
      (call-interactively (key-binding (kbd "C-c u")))
      (should (equal (buffer-string) (format "word %c" (cdr entry)))))
    (hub/prose-symbols-mode -1)
    (should-not (eq (key-binding (kbd "M-+")) 'hub/prose-expand-symbol))
    (should-not (eq (key-binding (kbd "C-c u")) 'hub/prose-expand-symbol))))

(ert-deftest hub/prose-symbols-org-preserves-literal-and-unknown-tokens ()
  "An intentional ASCII token outside Org prose cannot be expanded."
  (with-temp-buffer
    (let ((text (concat "#+TITLE: Metadata -> literal\n\n"
			"* Draft -> review\nProse ==> literal .... here.\n"
			"An ~inline -> example~ or [[https://example.com][a -> link]].\n\n"
			"| Table -> cell |\n\n"
			"#+begin_src text\nsource -> code\n#+end_src\n\n"
			"#+begin_example\nexample -> code\n#+end_example\n")))
      (insert text)
      (org-mode)
      (set-buffer-modified-p nil)
      (dolist (literal '("Metadata ->" "inline ->" "a ->" "Table ->" "source ->" "example ->" "==>" "...."))
	(goto-char (point-min))
	(search-forward literal)
	(should-error (call-interactively #'hub/prose-expand-symbol) :type 'user-error))
      (should (equal (buffer-substring-no-properties (point-min) (point-max)) text))
      (should-not (buffer-modified-p))
      (goto-char (point-min))
      (search-forward "Draft ->")
      (call-interactively #'hub/prose-expand-symbol)
      (should (eq (char-before) ?→)))))

(ert-deftest hub/prose-symbols-region-expands-prose-once-and-preserves-literal-text ()
  "One expansion and undo operate only on complete prose tokens in the region."
  (with-temp-buffer
    (let* ((before "Outside ->.\n\n<")
	   (selected (concat "=> Draft -> review; editors <-> readers.\n\n"
			     "#+begin_src text\ninput -> output\n#+end_src\n\n"
			     "Last != first. <-"))
	   (after "> Outside =>.\n")
	   (source (concat before selected after)))
      (insert source)
      (org-mode)
      (buffer-enable-undo)
      (goto-char (+ (point-min) (length before) (length selected)))
      (set-mark (+ (point-min) (length before)))
      (let ((transient-mark-mode t) (mark-active t))
	(call-interactively (key-binding (kbd "M-+"))))
      (should (equal (buffer-string)
		     (concat before "=> Draft → review; editors ↔ readers.\n\n"
			     "#+begin_src text\ninput -> output\n#+end_src\n\n"
			     "Last ≠ first. <-" after)))
      (undo-boundary)
      (let ((last-command nil)) (undo-only 1))
      (should (equal (buffer-string) source)))))

(ert-deftest hub/prose-symbols-does-not-flatten-a-rectangular-selection ()
  "A discontiguous selection must not be rewritten as a linear region."
  (with-temp-buffer
    (text-mode)
    (insert "Input -> output.\nDraft => review.\n")
    (set-buffer-modified-p nil)
    (set-mark (point-min))
    (let ((transient-mark-mode t) (mark-active t) (rectangle-mark-mode t))
      (should-error (call-interactively #'hub/prose-expand-symbol) :type 'user-error))
    (should-not (buffer-modified-p))))

(provide 'prose-symbols-test)
;;; prose-symbols-test.el ends here
