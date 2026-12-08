;;; darwin.el --- macOS-specific interactive tweaks -*- lexical-binding: t; -*-

;;; Commentary:
;; Avoid compiler probes at startup and free M-SPC for Bépo underscore input.
;; Loaded only in interactive sessions on Darwin.

;;; Code:

(require 'seq)

(defvar ffap-c-path)
(defvar ffap-c++-path)

(when (eq system-type 'darwin)
  ;; Dashboard eagerly loads FFAP.  Its defaults otherwise invoke gcc and
  ;; g++ synchronously, which can get stuck in the macOS xcrun tool shim.
  (unless (and (boundp 'ffap-c-path) (boundp 'ffap-c++-path))
    (let* ((sdk-include
	    (seq-some (lambda (sdk)
			(when (and sdk (file-name-absolute-p sdk) (not (file-remote-p sdk)))
			  (let ((include (expand-file-name "usr/include" sdk)))
			    (and (file-directory-p include) include))))
		      (list (getenv "SDKROOT")
			    "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk"
			    "/Applications/Xcode.app/Contents/Developer/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk")))
	   (libcxx (and sdk-include (expand-file-name "c++/v1" sdk-include))))
      (unless (boundp 'ffap-c-path)
	(setq ffap-c-path (append (and sdk-include (list sdk-include))
				  '("/usr/include" "/usr/local/include"))))
      (unless (boundp 'ffap-c++-path)
	(setq ffap-c++-path (if (and libcxx (file-directory-p libcxx))
				(cons libcxx ffap-c-path)
			      ffap-c-path)))))

  ;; Free Meta-SPC globally so macOS/Bépo layouts can use it for "_".
  (global-unset-key (kbd "M-SPC"))

  ;; Ensure Evil states don't grab M-SPC either.
  (with-eval-after-load 'evil
    (define-key evil-normal-state-map (kbd "M-SPC") nil)
    (define-key evil-insert-state-map (kbd "M-SPC") nil)
    (define-key evil-motion-state-map (kbd "M-SPC") nil)
    (define-key evil-visual-state-map (kbd "M-SPC") nil)))

(provide 'os/darwin)
;;; darwin.el ends here
