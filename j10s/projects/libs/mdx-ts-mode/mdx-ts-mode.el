;;; mdx-ts-mode.el --- Tree-sitter major mode for MDX -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Markus Jylhänkangas

;; Author: Markus Jylhänkangas <markus@jylhis.com>
;; Maintainer: Markus Jylhänkangas <markus@jylhis.com>
;; URL: https://github.com/Jylhis/jotain
;; Version: 0.1.0
;; Package-Requires: ((emacs "31.1"))
;; Keywords: languages, text

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; `mdx-ts-mode' edits MDX files.  It is derived from the built-in
;; `markdown-ts-mode' and embeds the `tsx' grammar in the MDX parts:
;; import and export lines, block and inline JSX, and brace expressions
;; on their own lines.  It needs the tree-sitter grammars `markdown',
;; `markdown-inline' and `tsx'; `yaml' highlights the frontmatter.
;;
;; The package adds no `auto-mode-alist' entry.

;;; Code:

(require 'treesit)
(require 'markdown-ts-mode)
(require 'typescript-ts-mode)

(defvar-local mdx-ts--parent-fill-function nil
  "The `fill-paragraph-function' that `markdown-ts-mode' installed.")

(defvar-local mdx-ts--parent-indent-function nil
  "The `indent-line-function' that `markdown-ts-mode' left in place.")

(defconst mdx-ts--esm-regexp "\\`\\(?:import\\|export\\)[[:space:]{*]"
  "Regexp that a paragraph of ESM statements starts with.")

(defun mdx-ts--tsx-root (text)
  "Return the root node of TEXT parsed as `tsx', or nil if TEXT has an error."
  (let ((root (treesit-parse-string text 'tsx)))
    (and root (not (treesit-node-check root 'has-error)) root)))

(defun mdx-ts--esm-text-p (text)
  "Return non-nil if TEXT is a paragraph of ESM statements.
It starts with \"import\" or \"export\" in lower case and parses as `tsx'."
  (and (let ((case-fold-search nil))
         (string-match-p mdx-ts--esm-regexp text))
       (mdx-ts--tsx-root text)))

(defun mdx-ts--jsx-text-p (text)
  "Return non-nil if TEXT is a paragraph that is JSX or a brace expression.
It starts with \"<\" or \"{\", ends with \">\" or \"}\" and parses as one
`tsx' statement, so \"<Term>x</Term> is a term.\" and \"{x} and *y* {z}\"
stay Markdown."
  (let ((trimmed (string-trim-right text)))
    (and (string-match-p "\\`[<{]" trimmed)
         (string-match-p "[>}]\\'" trimmed)
         (let ((root (mdx-ts--tsx-root trimmed)))
           (and root (= (treesit-node-child-count root t) 1))))))

(defun mdx-ts--code-text-p (text)
  "Return non-nil if TEXT, a paragraph, is read as TSX."
  (or (mdx-ts--esm-text-p text) (mdx-ts--jsx-text-p text)))

(defun mdx-ts--paragraph-code-p (node)
  "Return non-nil if the Markdown paragraph NODE is read as TSX."
  (mdx-ts--code-text-p (treesit-node-text node t)))

(defun mdx-ts--inline-prose-p (node)
  "Return non-nil if the `inline' NODE is Markdown prose, not TSX.
An inline node of a paragraph that is read as TSX is left out of the
`markdown-inline' parser, so it cannot italicise `export * from'."
  (let ((parent (treesit-node-parent node)))
    (not (and parent
              (equal (treesit-node-type parent) "paragraph")
              (mdx-ts--paragraph-code-p parent)))))

(defun mdx-ts--range-rules ()
  "Return the range rules that embed `tsx' in the MDX parts."
  (treesit-range-rules
   :embed 'tsx
   :host 'markdown
   :local t
   '((html_block) @tsx)

   :embed 'tsx
   :host 'markdown
   :local t
   '(((paragraph) @tsx (:pred mdx-ts--paragraph-code-p @tsx)))

   :embed 'tsx
   :host 'markdown-inline
   :local t
   '((html_tag) @tsx)))

(defun mdx-ts--inline-rule ()
  "Return the rule that gives prose, and only prose, to `markdown-inline'."
  (treesit-range-rules
   :embed 'markdown-inline
   :host 'markdown
   :local t
   '(((inline) @markdown-inline (:pred mdx-ts--inline-prose-p @markdown-inline)))))

(defun mdx-ts--range-embeds-p (rule languages)
  "Return non-nil if range RULE embeds one of LANGUAGES."
  (memq (nth 1 rule) languages))

(defun mdx-ts--setup-ranges ()
  "Replace the HTML and inline range rules of the parent mode."
  (setq-local treesit-range-settings
              (append (mdx-ts--inline-rule)
                      (seq-remove
                       (lambda (rule)
                         (mdx-ts--range-embeds-p rule '(html markdown-inline)))
                       treesit-range-settings)
                      (mdx-ts--range-rules)))
  (dolist (parser (treesit-parser-list nil 'html))
    (treesit-parser-delete parser)))

(defun mdx-ts--delete-global-tsx-parser ()
  "Delete the buffer-wide `tsx' parser that font-lock setup creates.
Only the local parsers of the range rules may see `tsx' text."
  (dolist (parser (treesit-parser-list nil 'tsx))
    (treesit-parser-delete parser)))

(defun mdx-ts--override (setting)
  "Return the font-lock SETTING with its override set to t."
  (let ((copy (copy-sequence setting)))
    (setf (nth 3 copy) t)
    copy))

(defun mdx-ts--font-lock-rules ()
  "Return the font-lock settings that replace the HTML ones of Markdown.
The first two clear the faces that `markdown-ts-mode' gives to HTML
blocks and tags; the TSX rules then override whatever they match."
  (append
   (treesit-font-lock-rules
    :language 'markdown
    :feature 'paragraph
    :override t
    '(((html_block) @default))

    :language 'markdown-inline
    :feature 'paragraph-inline
    :override t
    '(((html_tag) @default)))
   (mapcar #'mdx-ts--override (typescript-ts-mode--font-lock-settings 'tsx))))

(defun mdx-ts--setup-font-lock ()
  "Drop the HTML font-lock rules and add the TSX ones."
  (setq-local treesit-font-lock-settings
              (append
               (seq-remove (lambda (setting)
                             (eq (treesit-query-language (car setting)) 'html))
                           treesit-font-lock-settings)
               (mdx-ts--font-lock-rules)))
  (setq-local treesit-font-lock-feature-list
              (treesit-merge-font-lock-feature-list
               treesit-font-lock-feature-list
               '((comment declaration)
                 (keyword string escape-sequence)
                 (constant expression identifier jsx number pattern property)
                 (function bracket delimiter)))))

(defun mdx-ts--code-block-at-point-p ()
  "Return non-nil if point is in a Markdown block that is read as TSX."
  (let ((block (treesit-parent-until
                (treesit-node-at (point) 'markdown)
                (lambda (node)
                  (member (treesit-node-type node) '("paragraph" "html_block")))
                t)))
    (and block
         (or (equal (treesit-node-type block) "html_block")
             (mdx-ts--paragraph-code-p block)))))

(defun mdx-ts--fill-paragraph (&optional justify)
  "Fill the paragraph at point unless it is TSX.
JUSTIFY is as in `fill-paragraph'.  Return t for TSX so that the
paragraph stays as written."
  (if (mdx-ts--code-block-at-point-p)
      t
    (funcall mdx-ts--parent-fill-function justify)))

(defun mdx-ts--indent-line ()
  "Indent the current line with the TSX rules in JSX, else as the parent mode."
  (if (mdx-ts--tsx-line-p)
      (treesit-indent)
    (funcall mdx-ts--parent-indent-function)))

(defun mdx-ts--tsx-line-p ()
  "Return non-nil if the current line starts in `tsx' text.
The ranges are updated first, so that font lock need not have run."
  (treesit-update-ranges (line-beginning-position) (line-end-position))
  (eq (treesit-language-at (line-beginning-position)) 'tsx))

(defun mdx-ts--indent-region (start end)
  "Indent the lines from START to END as `mdx-ts--indent-line' would.
Lines outside JSX are indented as `indent-region' does in the parent mode,
which `indent-according-to-mode' treats differently from a bare call of
`indent-relative'."
  (save-excursion
    (let ((end (copy-marker end)))
      (goto-char start)
      (beginning-of-line)
      (while (< (point) end)
        (unless (and (bolp) (eolp))
          (if (mdx-ts--tsx-line-p)
              (treesit-indent)
            (let ((indent-line-function mdx-ts--parent-indent-function))
              (indent-according-to-mode))))
        (forward-line 1))
      (set-marker end nil))))

(defun mdx-ts--setup-indent ()
  "Indent lines inside JSX with the rules of `typescript-ts-mode'."
  (setq-local mdx-ts--parent-indent-function indent-line-function)
  (setq-local treesit-simple-indent-rules
              (typescript-ts-mode--indent-rules 'tsx))
  (setq-local treesit-simple-indent-standalone-predicate
              #'typescript-ts--standalone-parent-p))

(define-derived-mode mdx-ts-mode markdown-ts-mode "MDX"
  "Major mode for editing MDX using tree-sitter grammars.
It extends `markdown-ts-mode' with the `tsx' grammar for imports,
exports, JSX and brace expressions."
  (when (and (treesit-ready-p 'tsx t) (treesit-parser-list nil 'markdown))
    (setq-local comment-start "{/* "
                comment-end " */}"
                comment-start-skip "{/\\*[ \t]*"
                comment-end-skip "[ \t]*\\*/}")
    (setq-local mdx-ts--parent-fill-function fill-paragraph-function)
    (setq-local fill-paragraph-function #'mdx-ts--fill-paragraph)
    (mdx-ts--setup-ranges)
    (mdx-ts--setup-font-lock)
    (mdx-ts--setup-indent)
    (treesit-major-mode-setup)
    (setq-local indent-line-function #'mdx-ts--indent-line
                indent-region-function #'mdx-ts--indent-region)
    (mdx-ts--delete-global-tsx-parser)))

(provide 'mdx-ts-mode)

;;; mdx-ts-mode.el ends here
