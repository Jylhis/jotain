;;; conventional-commit-test.el --- ERT tests for conventional-commit -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Markus Jylhänkangas

;;; Code:

(require 'ert)
(require 'conventional-commit)

(ert-deftest conventional-commit-test-path-scope ()
  "Each path layout maps to its scope; a root file has none."
  (should (equal (conventional-commit-path-scope "projects/distros/emacs/lisp/a.el") "emacs"))
  (should (equal (conventional-commit-path-scope "hosts/lab/default.nix") "lab"))
  (should (equal (conventional-commit-path-scope "pkgs/by-name/ab/foo/package.nix") "foo"))
  (should (equal (conventional-commit-path-scope "modules/x/y.nix") "modules"))
  (should (equal (conventional-commit-path-scope "docs/man7/a.7") "docs"))
  (should (equal (conventional-commit-path-scope "platform/kit/a.nix") "platform"))
  (should-not (conventional-commit-path-scope "AGENTS.md")))

(ert-deftest conventional-commit-test-scopes-by-frequency ()
  "Scopes are unique and ordered by frequency, root files skipped."
  (should (equal (conventional-commit-scopes
                  '("docs/a" "AGENTS.md" "hosts/lab/a" "hosts/lab/b" "hosts/lab/c"
                    "docs/b" "modules/m/x"))
                 '("lab" "docs" "modules")))
  (should-not (conventional-commit-scopes nil)))

(ert-deftest conventional-commit-test-set-prefix-insert ()
  "A message without a prefix gets PREFIX, point ends on line 1."
  (with-temp-buffer
    (insert "add thing\n\nbody\n")
    (conventional-commit--set-prefix "feat(emacs): ")
    (should (equal (buffer-substring (point-min) (line-end-position))
                   "feat(emacs): add thing"))
    (should (eolp))
    (should (= (line-number-at-pos) 1))
    (should (string-suffix-p "\n\nbody\n" (buffer-string)))))

(ert-deftest conventional-commit-test-set-prefix-replace ()
  "An existing prefix is replaced and the summary text stays."
  (with-temp-buffer
    (insert "fix(old)!: keep this\n\nbody\n")
    (conventional-commit--set-prefix "feat(new): ")
    (should (equal (buffer-substring (point-min) (line-end-position))
                   "feat(new): keep this"))
    (should (eolp)))
  (with-temp-buffer
    (insert "chore: tidy\n")
    (conventional-commit--set-prefix "docs: ")
    (should (equal (buffer-string) "docs: tidy\n"))))

(provide 'conventional-commit-test)
;;; conventional-commit-test.el ends here
