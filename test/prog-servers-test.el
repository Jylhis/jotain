;;; prog-servers-test.el --- Tests for the eglot server resolvers -*- lexical-binding: t; -*-

;;; Commentary:

;; `init-prog.el' is read as data and only the resolver functions are
;; evaluated, with `executable-find' stubbed to a fixed set of programs.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'test-helper)

(defvar my-prog-enable-risky-js-lsp)

(defmacro prog-servers-test--with-programs (programs &rest body)
  "Run BODY with `executable-find' succeeding only for PROGRAMS."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'executable-find)
              (lambda (program &rest _) (and (member program ,programs) program))))
     ,@body))

(defun prog-servers-test--load (&rest names)
  "Evaluate the resolver defuns NAMES out of the programming module."
  (apply #'test-helper-load-defuns "lisp/init-prog.el" names))

(ert-deftest prog-servers-test-ts-server-prefers-rass ()
  "rass wraps typescript-language-server only when both are on PATH."
  (prog-servers-test--load 'my-prog--ts-server 'my-prog--risky-js-extras)
  (let ((my-prog-enable-risky-js-lsp nil))
    (dolist (case '((("rass" "typescript-language-server")
                     ("rass" "--" "typescript-language-server" "--stdio"))
                    (("typescript-language-server")
                     ("typescript-language-server" "--stdio"))
                    (("rass") ("typescript-language-server" "--stdio"))
                    (nil ("typescript-language-server" "--stdio"))))
      (ert-info ((format "PATH has %S" (car case)))
        (prog-servers-test--with-programs (car case)
          (should (equal (my-prog--ts-server) (cadr case))))))))

(ert-deftest prog-servers-test-risky-js-extras-are-opt-in ()
  "ESLint and Tailwind join the rass session only when opted in and installed."
  (prog-servers-test--load 'my-prog--ts-server 'my-prog--risky-js-extras)
  (let ((programs '("rass" "typescript-language-server" "eslint-lsp")))
    (prog-servers-test--with-programs programs
      (let ((my-prog-enable-risky-js-lsp nil))
        (should-not (my-prog--risky-js-extras)))
      (let ((my-prog-enable-risky-js-lsp t))
        (should (equal (my-prog--risky-js-extras)
                       '("--" "eslint-lsp" "--stdio")))
        (should (equal (my-prog--ts-server)
                       '("rass" "--" "typescript-language-server" "--stdio"
                         "--" "eslint-lsp" "--stdio")))))))

(ert-deftest prog-servers-test-python-server-order ()
  "Python prefers the rass preset, then basedpyright, pyright, and pylsp."
  (prog-servers-test--load 'my-prog--python-server)
  (dolist (case '((("rass" "basedpyright" "ruff") ("rass" "python"))
                  (("rass" "basedpyright") ("basedpyright-langserver" "--stdio"))
                  (("basedpyright" "pyright-langserver")
                   ("basedpyright-langserver" "--stdio"))
                  (("pyright-langserver") ("pyright-langserver" "--stdio"))
                  (nil ("pylsp"))))
    (ert-info ((format "PATH has %S" (car case)))
      (prog-servers-test--with-programs (car case)
        (should (equal (my-prog--python-server) (cadr case)))))))

(ert-deftest prog-servers-test-likec4-and-robot-fall-back ()
  "The standalone server wins; otherwise the CLI subcommand is used."
  (prog-servers-test--load 'my-prog--likec4-server 'my-prog--robot-server)
  (prog-servers-test--with-programs '("likec4-lsp" "robotcode")
    (should (equal (my-prog--likec4-server) '("likec4-lsp" "--stdio")))
    (should (equal (my-prog--robot-server) '("robotcode" "language-server"))))
  (prog-servers-test--with-programs nil
    (should (equal (my-prog--likec4-server) '("likec4" "lsp" "--stdio")))
    (should (equal (my-prog--robot-server) '("robotframework_ls")))))

(ert-deftest prog-servers-test-mdx-server-passes-tsdk ()
  "The MDX server gets the TypeScript SDK when one is found, else no options."
  (prog-servers-test--load 'my-prog--mdx-server)
  (cl-letf (((symbol-function 'my-prog--astro-tsdk) (lambda () "/ts/lib")))
    (should (equal (my-prog--mdx-server)
                   '("mdx-language-server" "--stdio"
                     :initializationOptions
                     (:typescript (:enabled t :tsdk "/ts/lib"))))))
  (cl-letf (((symbol-function 'my-prog--astro-tsdk) #'ignore))
    (should (equal (my-prog--mdx-server) '("mdx-language-server" "--stdio")))))

(ert-deftest prog-servers-test-mdx-wiring-is-in-the-source ()
  "init-prog.el maps `mdx-ts-mode' to the server, eglot hook and prettier parser."
  (let ((src (with-temp-buffer
               (insert-file-contents (test-helper-file "lisp/init-prog.el"))
               (buffer-string))))
    (dolist (needle '("(cons '((mdx-ts-mode :language-id \"mdx\")) #'my-prog--mdx-server)"
                      "(add-hook 'mdx-ts-mode-hook #'my-prog--maybe-eglot-ensure)"
                      "\"--parser=mdx\""
                      "'(mdx-ts-mode . prettier-mdx)"))
      (ert-info (needle)
        (should (string-search needle src))))))

(defvar my-eglot--workspace-config)
(defvar my-eglot--loose-file-config)

(ert-deftest prog-servers-test-loose-file-workspace-is-empty ()
  "A transient-project server gets the exclude; a VC project server does not."
  (prog-servers-test--load 'my-eglot--transient-p 'my-eglot--workspace-config-for)
  (eval (test-helper-form "lisp/init-prog.el" 'defconst 'my-eglot--loose-file-config) t)
  (let ((my-eglot--workspace-config '(:gopls (:hints t))))
    (cl-letf (((symbol-function 'eglot--project) #'identity))
      (let ((loose (my-eglot--workspace-config-for '(transient . "/tmp/")))
            (vc (my-eglot--workspace-config-for '(vc Git "/tmp/repo/"))))
        (should (equal (plist-get loose :basedpyright) '(:analysis (:exclude ["**"]))))
        (should (equal (plist-get loose :gopls) '(:hints t)))
        (should (equal vc '(:gopls (:hints t))))))))

(ert-deftest prog-servers-test-transient-project-skips-file-watches ()
  "File watching is refused for a transient project and passed on otherwise."
  (prog-servers-test--load 'my-eglot--transient-p 'my-eglot--skip-transient-watches)
  (cl-letf (((symbol-function 'eglot--project) #'identity))
    (let* ((calls nil)
           (orig (lambda (&rest args) (push args calls) 'registered)))
      (should (equal (my-eglot--skip-transient-watches
                      orig '(transient . "/tmp/") 'workspace/didChangeWatchedFiles 1
                      :watchers [])
                     '(t "OK")))
      (should-not calls)
      (should (eq (my-eglot--skip-transient-watches
                   orig '(vc Git "/tmp/repo/") 'workspace/didChangeWatchedFiles 2
                   :watchers [])
                  'registered))
      (should (eq (my-eglot--skip-transient-watches
                   orig '(transient . "/tmp/") 'workspace/symbol 3)
                  'registered))
      (should (= (length calls) 2)))))

(ert-deftest prog-servers-test-loose-python-file-starts-eglot ()
  "A Python file outside any project reaches `eglot-ensure'; a shell file does not."
  (prog-servers-test--load 'my-prog--maybe-eglot-ensure)
  (dolist (case '((python-mode t) (sh-mode nil)))
    (let (started)
      (cl-letf (((symbol-function 'project-current) #'ignore)
                ((symbol-function 'run-with-idle-timer)
                 (lambda (_secs _repeat fn) (funcall fn)))
                ((symbol-function 'my-prog--eglot-guess-program)
                 (lambda () "basedpyright-langserver"))
                ((symbol-function 'executable-find) (lambda (p &rest _) p))
                ((symbol-function 'eglot-ensure) (lambda () (setq started t))))
        (with-temp-buffer
          (delay-mode-hooks (funcall (car case)))
          (setq buffer-file-name "/tmp/loose-file")
          (my-prog--maybe-eglot-ensure)
          (setq buffer-file-name nil)))
      (ert-info ((format "%s" (car case)))
        (should (eq started (cadr case)))))))

(provide 'prog-servers-test)
;;; prog-servers-test.el ends here
