;;; darwin-ffap-test.el --- macOS ffap startup regression -*- lexical-binding: t; -*-

;;; Commentary:
;; Loading FFAP must not start a compiler merely to discover the SDK.

;;; Code:

(require 'ert)

(ert-deftest hub/darwin-ffap-finds-headers-without-compiler-probes ()
  "Cold FFAP load uses SDK paths without running a compiler."
  (let* ((sdk (make-temp-file "ffap-sdk-" t))
	 (c-dir (expand-file-name "usr/include" sdk))
	 (cxx-dir (expand-file-name "c++/v1" c-dir))
	 (module (expand-file-name "modules/interactive/os/darwin.el"))
	 (process-environment (copy-sequence process-environment)))
    (unwind-protect
	(progn
	  (make-directory cxx-dir t)
	  (with-temp-file (expand-file-name "ffap-test.h" c-dir) (insert "/* C header */\n"))
	  (with-temp-file (expand-file-name "ffap-test.hpp" cxx-dir) (insert "// C++ header\n"))
	  (setenv "SDKROOT" sdk)
	  (with-temp-buffer
	    (let* ((expression
		    `(progn
		       (require 'cl-lib)
		       (let (compiler-calls)
			 (let ((system-type 'darwin)) (load ,module nil t))
			 (cl-letf (((symbol-function 'call-process)
				    (lambda (program &rest args)
				      (push (cons program (nthcdr 3 args)) compiler-calls)
				      1)))
			   (require 'ffap))
			 (when compiler-calls (error "FFAP ran subprocesses: %S" compiler-calls))
			 (unless (and (equal (ffap-c-mode "ffap-test.h")
					     ,(expand-file-name "ffap-test.h" c-dir))
				      (equal (ffap-c++-mode "ffap-test.hpp")
					     ,(expand-file-name "ffap-test.hpp" cxx-dir)))
			   (error "FFAP did not find the SDK headers"))
			 (setq ffap-c-path '("/user/custom/include") ffap-c++-path nil)
			 (let ((system-type 'darwin)) (load ,module nil t))
			 (unless (and (equal ffap-c-path '("/user/custom/include"))
				      (null ffap-c++-path))
			   (error "FFAP user paths were overwritten")))))
		   (result (call-process (expand-file-name invocation-name invocation-directory)
					 nil t nil "-Q" "--batch" "--eval"
					 (prin1-to-string expression))))
	      (ert-info ((buffer-string))
			(should (equal result 0))))))
      (delete-directory sdk t))))

(provide 'darwin-ffap-test)
;;; darwin-ffap-test.el ends here
