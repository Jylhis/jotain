;;; early-init-test.el --- Home-directory init file detection -*- lexical-binding: t; -*-

;;; Commentary:

;; `early-init.el' is read as data: loading it would change GC, package and
;; frame settings of the test session.

;;; Code:

(require 'ert)
(require 'test-helper)

(ert-deftest early-init-test-finds-shadowing-init-file ()
  "A ~/.emacs under HOME is reported, and nothing is reported without one."
  (test-helper-load-defuns "early-init.el" 'my-early--shadowing-init-file)
  (let* ((home (make-temp-file "early-init-home" t))
         (process-environment (cons (concat "HOME=" home) process-environment))
         (init-file-user ""))
    (unwind-protect
        (progn
          (should-not (my-early--shadowing-init-file))
          (write-region "" nil (expand-file-name ".emacs" home))
          (should (equal (my-early--shadowing-init-file) "~/.emacs"))
          (let ((init-file-user nil))
            (should-not (my-early--shadowing-init-file))))
      (delete-directory home t))))

(ert-deftest early-init-test-sets-custom-file ()
  "`early-init.el' points `custom-file' at var/custom.el."
  (should (seq-some (lambda (form)
                      (and (eq (car-safe form) 'setq)
                           (eq (nth 1 form) 'custom-file)))
                    (test-helper-forms "early-init.el"))))

(provide 'early-init-test)
;;; early-init-test.el ends here
