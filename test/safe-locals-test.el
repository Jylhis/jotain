;;; safe-locals-test.el --- Tests for the safe dir-local predicates -*- lexical-binding: t; -*-

;;; Commentary:

;; The config modules are read as data and only the predicates are
;; evaluated, so no package needs to be installed.  `init-prog.el' cannot
;; be loaded here, so the `apheleia-formatter' property is checked by
;; looking for the `put' form in its source.

;;; Code:

(require 'ert)
(require 'seq)
(require 'test-helper)

(defun safe-locals-test--config-safe-p (value)
  "Run the compile-multi predicate on VALUE."
  (test-helper-load-defuns "lisp/init-project.el" 'my-project--compile-multi-config-safe-p)
  (my-project--compile-multi-config-safe-p value))

(ert-deftest safe-locals-test-compile-multi-accepts ()
  "Well-formed string pairs are safe under t, a mode or a regexp."
  (should (safe-locals-test--config-safe-p '((t ("just check" . "just check")))))
  (should (safe-locals-test--config-safe-p
           '((t ("just check" . "just check") ("just test" . "just test"))
             (go-ts-mode ("go test" . "go test ./..."))
             ("pattern" ("a" . "b")))))
  (should (safe-locals-test--config-safe-p nil)))

(ert-deftest safe-locals-test-compile-multi-rejects ()
  "Non-string commands, improper lists and non-lists are unsafe."
  (should-not (safe-locals-test--config-safe-p
               `((t ("x" . ,(lambda () "x"))))))
  (should-not (safe-locals-test--config-safe-p '((t ("x" . (concat "a" "b"))))))
  (should-not (safe-locals-test--config-safe-p '((t ("x" . "y")) . tail)))
  (should-not (safe-locals-test--config-safe-p '((t ("x" . "y") . tail))))
  (should-not (safe-locals-test--config-safe-p '((t (x . "y")))))
  (should-not (safe-locals-test--config-safe-p '(((shell-command "x") ("x" . "y")))))
  (should-not (safe-locals-test--config-safe-p '((delete-file ("x" . "y")))))
  (should-not (safe-locals-test--config-safe-p '((42 ("x" . "y")))))
  (should-not (safe-locals-test--config-safe-p "just check"))
  (should-not (safe-locals-test--config-safe-p 'just)))

(ert-deftest safe-locals-test-apheleia-formatter ()
  "The formatter predicate takes symbols and symbol lists only."
  (test-helper-load-defuns "lisp/init-prog.el" 'my-prog--apheleia-formatter-safe-p)
  (should (my-prog--apheleia-formatter-safe-p 'treefmt))
  (should (my-prog--apheleia-formatter-safe-p '(isort black)))
  (should-not (my-prog--apheleia-formatter-safe-p "treefmt"))
  (should-not (my-prog--apheleia-formatter-safe-p '(isort "black")))
  (should-not (my-prog--apheleia-formatter-safe-p '(isort . black))))

(ert-deftest safe-locals-test-apheleia-property-registered ()
  "init-prog.el marks `apheleia-formatter' safe with that predicate."
  (let ((src (with-temp-buffer
               (insert-file-contents (test-helper-file "lisp/init-prog.el"))
               (buffer-string))))
    (should (string-match-p
             (regexp-quote "(put 'apheleia-formatter 'safe-local-variable")
             src))))

(ert-deftest safe-locals-test-apheleia-skips-auto-save ()
  "apheleia skips formatting only while super-save is saving."
  (test-helper-load-defuns "lisp/init-prog.el" 'my-prog--apheleia-skip-auto-save-p)
  (defvar super-save-in-progress)
  (let ((super-save-in-progress nil))
    (should-not (my-prog--apheleia-skip-auto-save-p)))
  (let ((super-save-in-progress t))
    (should (my-prog--apheleia-skip-auto-save-p)))
  (let ((src (with-temp-buffer
               (insert-file-contents (test-helper-file "lisp/init-prog.el"))
               (buffer-string))))
    (should (string-match-p
             (regexp-quote
              "(add-hook 'apheleia-skip-functions #'my-prog--apheleia-skip-auto-save-p)")
             src))))

(provide 'safe-locals-test)
;;; safe-locals-test.el ends here
