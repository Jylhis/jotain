;;; ai-test.el --- Tests for the AI assistant wiring -*- lexical-binding: t; -*-

;;; Commentary:

;; `init-ai.el' is read as data.  A buffer with a project-shell environment
;; (envrc, devenv) must not pass it to the `claude' launcher.  gptel
;; defaults to Mistral, keeps the other backends, and never falls back
;; when the Mistral key is missing; those tests skip without gptel.

;;; Code:

(require 'ert)
(require 'test-helper)

(declare-function my-ai--with-global-env "init-ai")
(declare-function gptel-backend-key "gptel-request")
(declare-function gptel-get-backend "gptel-request")
(declare-function gptel-backend-name "gptel-request")
(declare-function gptel-backend-url "gptel-request")
(declare-function gptel-backend-header "gptel-request")
(declare-function gptel--request-data "gptel-request")

(defvar gptel-backend)
(defvar gptel-model)
(defvar gptel--known-backends)
(defvar auth-sources)

(defun ai-test--call-with-gptel (fn)
  "Call FN with gptel configured by the `use-package' form of init-ai.el."
  (unless (require 'gptel nil t)
    (ert-skip "gptel is not installed"))
  (dolist (lib '(gptel-openai gptel-anthropic gptel-gemini gptel-ollama))
    (require lib))
  (require 'auth-source)
  ;; `setopt' writes the top-level value, so save and restore that.
  (let ((backend (default-toplevel-value 'gptel-backend))
        (model (default-toplevel-value 'gptel-model))
        (gptel--known-backends nil)
        (form (test-helper-form "lisp/init-ai.el" 'use-package 'gptel)))
    (unwind-protect
        (progn
          (dolist (f (cdr (memq :config form)))
            (eval f t))
          (funcall fn))
      (set-default-toplevel-value 'gptel-backend backend)
      (set-default-toplevel-value 'gptel-model model))))

(defun ai-test--mistral-key ()
  "Call the key function of the configured Mistral backend."
  (funcall (gptel-backend-key (gptel-get-backend "Mistral"))))

(ert-deftest ai-test-claude-runs-with-global-env ()
  "A buffer-local project environment is replaced by the global one."
  (test-helper-load-defuns "lisp/init-ai.el" 'my-ai--with-global-env)
  (with-temp-buffer
    (setq-local process-environment
                (cons "IN_NIX_SHELL=impure" (default-value 'process-environment)))
    (setq-local exec-path (cons "/project/bin" (default-value 'exec-path)))
    (should (equal (getenv "IN_NIX_SHELL") "impure"))
    (should (equal (my-ai--with-global-env
                    (lambda (tag) (list tag (getenv "IN_NIX_SHELL") exec-path))
                    'ok)
                   (list 'ok (getenv-internal "IN_NIX_SHELL"
                                              (default-value 'process-environment))
                         (default-value 'exec-path))))))

(ert-deftest ai-test-gptel-defaults-to-mistral ()
  "The default backend is Mistral Small 4 with reasoning off."
  (ai-test--call-with-gptel
   (lambda ()
     (should (equal (gptel-backend-name gptel-backend) "Mistral"))
     (should (eq gptel-model 'mistral-small-2603))
     (should (equal (gptel-backend-url gptel-backend)
                    "https://api.mistral.ai/v1/chat/completions"))
     (let ((data (gptel--request-data
                  gptel-backend (list '(:role "user" :content "hi")))))
       (should (equal (plist-get data :model) "mistral-small-2603"))
       (should (equal (plist-get data :reasoning_effort) "none"))))))

(ert-deftest ai-test-gptel-keeps-other-backends ()
  "The other backends stay selectable."
  (ai-test--call-with-gptel
   (lambda ()
     (dolist (name '("Claude" "OpenRouter" "Gemini" "Ollama"))
       (should (gptel-get-backend name))))))

(ert-deftest ai-test-mistral-key-from-environment ()
  "The key comes from MISTRAL_API_KEY."
  (ai-test--call-with-gptel
   (lambda ()
     (let ((process-environment
            (cons "MISTRAL_API_KEY=test-key" process-environment)))
       (should (equal (ai-test--mistral-key) "test-key"))))))

(ert-deftest ai-test-mistral-missing-key-is-an-error ()
  "A missing key names MISTRAL_API_KEY and the way to pick Claude.
An Anthropic key in the environment is not used instead."
  (ai-test--call-with-gptel
   (lambda ()
     (dolist (var '("MISTRAL_API_KEY=" "MISTRAL_API_KEY"))
       (let* ((process-environment
               (append (list var "ANTHROPIC_API_KEY=other")
                       process-environment))
              (auth-sources nil)
              (message (cadr (should-error (ai-test--mistral-key)
                                           :type 'user-error))))
         (should (string-match-p "MISTRAL_API_KEY" message))
         (should (string-match-p "C-c S.*Claude" message)))))))

(ert-deftest ai-test-gptel-request-without-key-signals ()
  "Building the Mistral request header without a key signals the error."
  (ai-test--call-with-gptel
   (lambda ()
     (let ((process-environment
            (cons "MISTRAL_API_KEY" process-environment))
           (auth-sources nil))
       (should-error (funcall (gptel-backend-header gptel-backend) nil)
                     :type 'user-error)))))

(provide 'ai-test)
;;; ai-test.el ends here
