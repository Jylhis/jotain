;;; lang-data-test.el --- Tests for the JSON Lines wiring -*- lexical-binding: t; -*-

;;; Commentary:

;; `init-lang-data.el' and `init-prog.el' are read as data, so no module is
;; loaded.  `.jsonl' must reach `jsonl-mode' and not the JSON mode, which
;; apheleia would reformat on save and eglot would reject from line 2.

;;; Code:

(require 'ert)
(require 'seq)
(require 'test-helper)

(defun lang-data-test--jsonl-form ()
  "Return the `use-package jsonl-mode' form."
  (test-helper-form "lisp/init-lang-data.el" 'use-package 'jsonl-mode))

(ert-deftest lang-data-test-jsonl-mode-regexp ()
  "The `:mode' regexp matches `.jsonl' and `.ndjson' and not `.json'."
  (let ((regexp (cadr (memq :mode (lang-data-test--jsonl-form)))))
    (should (stringp regexp))
    (should (string-match-p regexp "a.jsonl"))
    (should (string-match-p regexp "a.ndjson"))
    (should-not (string-match-p regexp "a.json"))))

(ert-deftest lang-data-test-jsonl-hook-inhibits-apheleia ()
  "The `jsonl-mode' hook sets `apheleia-inhibit'."
  (let* ((hook (cadr (memq :hook (lang-data-test--jsonl-form))))
         (fn (eval (cdr hook) t)))
    (should (eq (car hook) 'jsonl-mode))
    (with-temp-buffer
      (funcall fn)
      (should (local-variable-p 'apheleia-inhibit))
      (should apheleia-inhibit))))

(ert-deftest lang-data-test-eglot-guard-names-jsonl-mode ()
  "`my-prog--maybe-eglot-ensure' skips `jsonl-mode' buffers."
  (let ((tree (prin1-to-string
               (test-helper-forms "lisp/init-prog.el"))))
    (should (string-match-p "derived-mode-p[^)]*jsonl-mode" tree))))

(provide 'lang-data-test)
;;; lang-data-test.el ends here
