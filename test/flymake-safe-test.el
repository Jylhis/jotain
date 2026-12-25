;;; flymake-safe-test.el --- Flymake backends safe in untrusted buffers -*- lexical-binding: t; -*-

;;; Commentary:

;; Emacs 31 flymake runs a backend in an untrusted buffer only when the backend symbol
;; has the `flymake-always-safe' property.  The modules are read as data.

;;; Code:

(require 'ert)
(require 'test-helper)

(defun flymake-safe-test--marks (file backend)
  "Return non-nil when FILE holds a `function-put' of the safe property on BACKEND."
  (seq-some (lambda (form)
              (equal form `(function-put ',backend 'flymake-always-safe t)))
            (flymake-safe-test--all-forms (test-helper-forms file))))

(defun flymake-safe-test--all-forms (forms)
  "Return FORMS and every list nested in them."
  (let (out)
    (cl-labels ((walk (f) (when (consp f)
                            (push f out)
                            (while (consp f) (walk (car f)) (setq f (cdr f))))))
      (mapc #'walk forms))
    out))

(ert-deftest flymake-safe-test-backends-without-buffer-execution ()
  "The LSP, shellcheck and YAML backends are marked safe."
  (dolist (spec '(("lisp/init-prog.el" eglot-flymake-backend)
                  ("lisp/init-prog.el" sh-shellcheck-flymake)
                  ("lisp/init-lang-data.el" yaml-ts-mode-flymake)))
    (should (flymake-safe-test--marks (car spec) (cadr spec)))))

(provide 'flymake-safe-test)
;;; flymake-safe-test.el ends here
