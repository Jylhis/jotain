;;; lang-web-test.el --- Tests for the CSS/SCSS mode routing -*- lexical-binding: t; -*-

;;; Commentary:

;; `init-lang-web.el' is read as data, so no module is loaded.  `.scss'
;; must reach the classic `scss-mode': the CSS grammar does not parse SCSS
;; nesting, variables or mixins.

;;; Code:

(require 'ert)
(require 'seq)
(require 'test-helper)

(ert-deftest lang-web-test-scss-uses-scss-mode ()
  "The `css-mode' use-package maps `.css' to the ts-mode and `.scss' to `scss-mode'."
  (let* ((form (test-helper-form "lisp/init-lang-web.el" 'use-package 'css-mode))
         (modes (cadr (memq :mode form))))
    (should form)
    (should (eq (cdr (assoc "\\.css\\'" modes)) 'css-ts-mode))
    (should (eq (cdr (assoc "\\.scss\\'" modes)) 'scss-mode))))

(ert-deftest lang-web-test-scss-is-not-remapped-to-the-css-grammar ()
  "`treesit-enabled-modes' routes `css-mode' only; `scss-mode' stays classic."
  (let* ((form (test-helper-form "lisp/init-prog.el" 'setopt 'treesit-enabled-modes))
         (modes (cadr (nth 2 form))))
    (should form)
    (should (memq 'css-ts-mode modes))
    (should-not (memq 'scss-ts-mode modes))))

(ert-deftest lang-web-test-module-javascript-extensions ()
  "`.mjs' and `.cjs' open in `js-ts-mode', ahead of the stock `*.config.*' entry."
  (let* ((form (test-helper-form "lisp/init-lang-web.el" 'use-package 'js))
         (modes (list (cadr (memq :mode form)))))
    (should form)
    (dolist (name '("x.js" "x.mjs" "x.cjs" "astro.config.mjs" "eslint.config.cjs"))
      (should (eq (assoc-default name modes #'string-match-p) 'js-ts-mode)))
    (should-not (assoc-default "x.json" modes #'string-match-p))))

(ert-deftest lang-web-test-module-typescript-extensions ()
  "`.mts' and `.cts' open in `typescript-ts-mode'; `.jsx' stays in `tsx-ts-mode'."
  (let* ((form (test-helper-form "lisp/init-lang-web.el" 'use-package 'typescript-ts-mode))
         (modes (cadr (memq :mode form))))
    (should form)
    (dolist (name '("x.mts" "x.cts" "vite.config.mts"))
      (should (eq (assoc-default name modes #'string-match-p) 'typescript-ts-mode)))
    (should (eq (assoc-default "x.jsx" modes #'string-match-p) 'tsx-ts-mode))))

(ert-deftest lang-web-test-markup-modes-get-code-features ()
  "`sgml-mode' (HTML, Astro) and `nxml-mode' run the code setup."
  (dolist (mode '(sgml-mode nxml-mode))
    (let ((form (test-helper-form "lisp/init-prog.el" 'use-package mode)))
      (should form)
      (should (equal (cadr (memq :hook form))
                     (cons mode 'my-prog-enable-code-features))))))

(provide 'lang-web-test)
;;; lang-web-test.el ends here
