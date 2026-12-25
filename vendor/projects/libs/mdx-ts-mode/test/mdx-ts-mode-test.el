;;; mdx-ts-mode-test.el --- Tests for mdx-ts-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Markus Jylhänkangas

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; ERT tests for `mdx-ts-mode'.  They need the tree-sitter grammars
;; markdown, markdown-inline, tsx and yaml, and skip without them.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'mdx-ts-mode)

(defconst mdx-ts-mode-test--fixture
  (expand-file-name
   "fixtures/sample.mdx"
   (file-name-directory (or load-file-name buffer-file-name)))
  "The MDX sample that holds every construct the mode handles.")

(defun mdx-ts-mode-test--ready-p ()
  "Return non-nil if every grammar the tests need is available."
  (cl-every #'treesit-language-available-p
            '(markdown markdown-inline tsx yaml)))

(defmacro mdx-ts-mode-test--with-sample (&rest body)
  "Run BODY in an `mdx-ts-mode' buffer that holds the fixture, fontified."
  (declare (indent 0) (debug t))
  `(progn
     (skip-unless (mdx-ts-mode-test--ready-p))
     (with-temp-buffer
       (insert-file-contents mdx-ts-mode-test--fixture)
       (mdx-ts-mode)
       (font-lock-mode 1)
       (font-lock-ensure)
       ,@body)))

(defun mdx-ts-mode-test--goto (regexp &optional offset)
  "Move to the start of REGEXP in the buffer, plus OFFSET characters."
  (goto-char (point-min))
  (re-search-forward regexp)
  (goto-char (+ (match-beginning 0) (or offset 0))))

(defun mdx-ts-mode-test--face-at (regexp &optional offset)
  "Return the face of the character at REGEXP plus OFFSET."
  (mdx-ts-mode-test--goto regexp offset)
  (let ((face (get-text-property (point) 'face)))
    (if (consp face) face (list face))))

(ert-deftest mdx-ts-mode-test-derives-from-markdown-ts-mode ()
  (skip-unless (mdx-ts-mode-test--ready-p))
  (with-temp-buffer
    (mdx-ts-mode)
    (should (derived-mode-p 'markdown-ts-mode))
    (should (equal mode-name "MDX"))))

(ert-deftest mdx-ts-mode-test-no-auto-mode-entry ()
  (should-not (rassq 'mdx-ts-mode auto-mode-alist)))

(ert-deftest mdx-ts-mode-test-language-at-tsx-parts ()
  (mdx-ts-mode-test--with-sample
    (dolist (spec '(("^import LiveFigure" . 2)
                    ("^export const" . 2)
                    ("^<LiveFigure" . 2)
                    ("^<InkStreamlines" . 2)
                    ("^  caption=\"Streamlines" . 4)
                    ("<Term def" . 2)
                    ("<Sidenote id" . 2)
                    ("^{/\\* a comment" . 2)
                    ("^<Box>" . 2)))
      (mdx-ts-mode-test--goto (car spec) (cdr spec))
      (should (equal (list (car spec) (treesit-language-at (point)))
                     (list (car spec) 'tsx))))))

(ert-deftest mdx-ts-mode-test-language-at-markdown-parts ()
  (mdx-ts-mode-test--with-sample
    (mdx-ts-mode-test--goto "^Prose with")
    (should (eq (treesit-language-at (point)) 'markdown-inline))
    (mdx-ts-mode-test--goto "^# A heading" 3)
    (should (memq (treesit-language-at (point)) '(markdown markdown-inline)))
    (mdx-ts-mode-test--goto "^title:")
    (should (eq (treesit-language-at (point)) 'yaml))))

(ert-deftest mdx-ts-mode-test-no-html-range-rule ()
  (mdx-ts-mode-test--with-sample
    (should-not (cl-find 'html treesit-range-settings :key (lambda (r) (nth 1 r))))
    (should-not (treesit-parser-list nil 'html))
    (should (cl-find 'tsx treesit-range-settings :key (lambda (r) (nth 1 r))))))

(ert-deftest mdx-ts-mode-test-tsx-faces ()
  (mdx-ts-mode-test--with-sample
    (should (memq 'typescript-ts-jsx-tag-face
                  (mdx-ts-mode-test--face-at "^<LiveFigure" 1)))
    (should (memq 'typescript-ts-jsx-tag-face
                  (mdx-ts-mode-test--face-at "<Sidenote id" 1)))
    (should (memq 'typescript-ts-jsx-attribute-face
                  (mdx-ts-mode-test--face-at "^<LiveFigure number" 12)))
    (should (memq 'font-lock-string-face
                  (mdx-ts-mode-test--face-at "caption=\"build" 10)))
    (should (memq 'font-lock-keyword-face
                  (mdx-ts-mode-test--face-at "^import LiveFigure")))
    (should (memq 'font-lock-keyword-face
                  (mdx-ts-mode-test--face-at "^import LiveFigure from" 18)))
    (should (memq 'font-lock-keyword-face
                  (mdx-ts-mode-test--face-at "^export const")))))

(ert-deftest mdx-ts-mode-test-no-markdown-html-face ()
  (mdx-ts-mode-test--with-sample
    (dolist (spec '(("^<LiveFigure" . 1) ("<Term def" . 1) ("^<Box>" . 1)))
      (let ((faces (mdx-ts-mode-test--face-at (car spec) (cdr spec))))
        (should-not (memq 'markdown-ts-html-block faces))
        (should-not (memq 'markdown-ts-html-tag faces))))))

(ert-deftest mdx-ts-mode-test-markdown-faces-kept ()
  (mdx-ts-mode-test--with-sample
    (should (cl-some (lambda (f) (string-match-p "heading" (symbol-name f)))
                     (mdx-ts-mode-test--face-at "^# A heading" 3)))
    (should (cl-some (lambda (f) (string-match-p "table" (symbol-name f)))
                     (mdx-ts-mode-test--face-at "^| a   | b   |")))
    (should (cl-some (lambda (f) (string-match-p "delimiter" (symbol-name f)))
                     (mdx-ts-mode-test--face-at "^```nix")))
    (should (memq 'markdown-ts-emphasis
                  (mdx-ts-mode-test--face-at "^Import _these" 8)))))

(ert-deftest mdx-ts-mode-test-no-global-tsx-parser ()
  (mdx-ts-mode-test--with-sample
    (should-not (treesit-parser-list nil 'tsx))))

(ert-deftest mdx-ts-mode-test-comment-region ()
  (skip-unless (mdx-ts-mode-test--ready-p))
  (with-temp-buffer
    (insert "text\n")
    (mdx-ts-mode)
    (comment-region (point-min) (point-max))
    (should (equal (buffer-string) "{/* text */}\n"))
    (uncomment-region (point-min) (point-max))
    (should (equal (buffer-string) "text\n"))))

(ert-deftest mdx-ts-mode-test-fill-leaves-esm-alone ()
  (skip-unless (mdx-ts-mode-test--ready-p))
  (with-temp-buffer
    (insert "import A from \"a\";\nimport B from \"b\";\n\nA short paragraph\nof two lines.\n")
    (mdx-ts-mode)
    (let ((fill-column 70)
          (before (buffer-string)))
      (goto-char (point-min))
      (fill-paragraph)
      (should (equal (buffer-substring (point-min) (+ (point-min) 40))
                     (substring before 0 40)))
      (goto-char (point-max))
      (forward-line -1)
      (fill-paragraph)
      (should (equal (buffer-string)
                     (concat (substring before 0 (string-search "A short" before))
                             "A short paragraph of two lines.\n"))))))

(ert-deftest mdx-ts-mode-test-indent-jsx ()
  (mdx-ts-mode-test--with-sample
    (mdx-ts-mode-test--goto "^  <Item a")
    (let ((before (current-indentation)))
      (delete-horizontal-space)
      (indent-according-to-mode)
      (should (equal (current-indentation) before)))
    (mdx-ts-mode-test--goto "^    <Leaf>text")
    (let ((before (current-indentation)))
      (delete-horizontal-space)
      (indent-according-to-mode)
      (should (equal (current-indentation) before)))))

(defun mdx-ts-mode-test--indent-region-in (mode text)
  "Return TEXT after `indent-region' over all of it in MODE."
  (with-temp-buffer
    (insert text)
    (funcall mode)
    (indent-region (point-min) (point-max))
    (substring-no-properties (buffer-string))))

(ert-deftest mdx-ts-mode-test-indent-region-matches-parent ()
  (skip-unless (mdx-ts-mode-test--ready-p))
  (let ((text "- item\n  continuation\n"))
    (should (equal (mdx-ts-mode-test--indent-region-in 'mdx-ts-mode text)
                   (mdx-ts-mode-test--indent-region-in 'markdown-ts-mode text)))))

(ert-deftest mdx-ts-mode-test-indent-region-jsx ()
  (skip-unless (mdx-ts-mode-test--ready-p))
  (with-temp-buffer
    (insert "<Box>\n<Item />\n</Box>\n")
    (mdx-ts-mode)
    (font-lock-ensure)
    (indent-region (point-min) (point-max))
    (should (equal (buffer-string) "<Box>\n  <Item />\n</Box>\n"))))

(ert-deftest mdx-ts-mode-test-indent-without-fontification ()
  (skip-unless (mdx-ts-mode-test--ready-p))
  (with-temp-buffer
    (insert "<Box>\n<Item />\n</Box>\n")
    (mdx-ts-mode)
    (font-lock-mode -1)
    (goto-char (point-min))
    (forward-line 1)
    (indent-according-to-mode)
    (should (equal (buffer-string) "<Box>\n  <Item />\n</Box>\n"))))

(ert-deftest mdx-ts-mode-test-indent-typed-jsx ()
  (skip-unless (mdx-ts-mode-test--ready-p))
  (with-temp-buffer
    (mdx-ts-mode)
    (font-lock-ensure)
    (insert "<Box>\n<Item />\n</Box>\n")
    (goto-char (point-min))
    (forward-line 1)
    (indent-according-to-mode)
    (should (equal (buffer-string) "<Box>\n  <Item />\n</Box>\n"))))

(defconst mdx-ts-mode-test--prose-lines
  '("Import *these files* before continuing."
    "import these files before you continue. *Really*"
    "<Term>x</Term> is *explained* by <Term>y</Term>"
    "{x} and *prose* {y}")
  "Paragraphs that look like TSX at the start but are Markdown prose.")

(ert-deftest mdx-ts-mode-test-prose-is-markdown ()
  (skip-unless (mdx-ts-mode-test--ready-p))
  (dolist (line mdx-ts-mode-test--prose-lines)
    (with-temp-buffer
      (insert line "\n")
      (mdx-ts-mode)
      (font-lock-ensure)
      (goto-char (point-min))
      (re-search-forward "\\*")
      (should (equal (list line (treesit-language-at (point)))
                     (list line 'markdown-inline)))
      (let ((face (get-text-property (point) 'face)))
        (should (memq 'markdown-ts-emphasis (if (consp face) face (list face))))))))

(ert-deftest mdx-ts-mode-test-fill-prose-that-starts-like-esm ()
  (skip-unless (mdx-ts-mode-test--ready-p))
  (with-temp-buffer
    (insert "Import *these files*\nbefore continuing.\n")
    (mdx-ts-mode)
    (let ((fill-column 70))
      (goto-char (point-min))
      (fill-paragraph))
    (should (equal (buffer-string) "Import *these files* before continuing.\n"))))

(ert-deftest mdx-ts-mode-test-internal-names-exist ()
  "An Emacs update that moves a built-in name the mode uses fails here."
  (should (fboundp 'typescript-ts-mode--font-lock-settings))
  (should (fboundp 'typescript-ts-mode--indent-rules))
  (should (fboundp 'typescript-ts--standalone-parent-p))
  (let ((rule (car (treesit-range-rules
                    :embed 'tsx :host 'markdown '((html_block) @tsx)))))
    (should (eq (nth 1 rule) 'tsx))))

(ert-deftest mdx-ts-mode-test-override-sets-the-override-slot ()
  (let* ((entry (car (typescript-ts-mode--font-lock-settings 'tsx)))
         (before (copy-sequence entry))
         (copy (mdx-ts--override entry)))
    (should (eq (treesit-query-language (car copy)) 'tsx))
    (should (eq (nth 3 copy) t))
    (should (equal entry before))))

(provide 'mdx-ts-mode-test)

;;; mdx-ts-mode-test.el ends here
