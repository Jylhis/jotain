;;; jsonl-mode.el --- Major mode for JSON Lines with a drawn pretty view -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Markus Jylhänkangas

;; Author: Markus Jylhänkangas <markus@jylhis.com>
;; Maintainer: Markus Jylhänkangas <markus@jylhis.com>
;; URL: https://github.com/Jylhis/jotain
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, data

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

;; `jsonl-mode' edits JSON Lines files (one JSON value per line).  It is
;; derived from `json-ts-mode', so it needs the tree-sitter JSON grammar.
;;
;; The minor mode `jsonl-pretty-mode' shows each record pretty printed.
;; The view is drawn with `display' text properties that jit-lock applies
;; to the visible part of the buffer.  The buffer text, the modified flag
;; and the undo list never change because of the drawing, so saving
;; writes exactly what was typed.
;;
;; The package adds no `auto-mode-alist' entry.

;;; Code:

(require 'treesit)
(require 'json-ts-mode)
(require 'jit-lock)

(defgroup jsonl nil
  "Editing JSON Lines files."
  :group 'languages
  :prefix "jsonl-")

(defcustom jsonl-pretty-max-size (* 1024 1024)
  "Largest buffer size in characters that turns the pretty view on.
`jsonl-mode' leaves `jsonl-pretty-mode' off in a bigger buffer."
  :type 'natnum
  :safe #'natnump)

(defcustom jsonl-pretty-indent 2
  "Number of spaces for each nesting level of the pretty view."
  :type 'natnum
  :safe #'natnump)

(defcustom jsonl-read-only-regexp nil
  "Regexp for file names whose buffer `jsonl-mode' makes read-only.
When it is a string and matches the variable `buffer-file-name',
`read-only-mode' is turned on, so \\[read-only-mode] still unlocks the buffer by hand.  Set it
in a directory-local variable, which arrives after the mode body ran."
  :type '(choice (const :tag "None" nil) regexp)
  :safe (lambda (value) (or (null value) (stringp value))))

(defconst jsonl--punctuation-query
  (when (treesit-available-p)
    '(["{" "}" "[" "]" "," ":"] @token))
  "Tree-sitter query for the tokens that the pretty view redraws.")

(defun jsonl--depth (node)
  "Return the number of object and array ancestors of NODE."
  (let ((count 0)
        (parent (treesit-node-parent node)))
    (while parent
      (when (member (treesit-node-type parent) '("object" "array"))
        (setq count (1+ count)))
      (setq parent (treesit-node-parent parent)))
    count))

(defun jsonl--newline-indent (level)
  "Return a newline followed by the indent of LEVEL."
  (concat "\n" (make-string (* (max level 0) jsonl-pretty-indent) ?\s)))

(defun jsonl--token-display (node)
  "Return the display string for the punctuation token NODE, or nil."
  (let ((type (treesit-node-type node))
        (parent (treesit-node-parent node)))
    (cond
     ((treesit-node-check node 'missing) nil)
     ((equal type ":")
      (and (equal (treesit-node-type parent) "pair") ": "))
     ((not (member (treesit-node-type parent) '("object" "array"))) nil)
     ((zerop (treesit-node-child-count parent t)) nil)
     ((member type '("{" "["))
      (concat type (jsonl--newline-indent (jsonl--depth node))))
     ((equal type ",")
      (concat "," (jsonl--newline-indent (jsonl--depth node))))
     (t (concat (jsonl--newline-indent (1- (jsonl--depth node))) type)))))

(defun jsonl--draw-token (node)
  "Draw the punctuation token NODE and hide the blanks beside it."
  (when-let* ((display (jsonl--token-display node)))
    (let ((start (treesit-node-start node))
          (end (treesit-node-end node)))
      (put-text-property start end 'jsonl-display display)
      (save-excursion
        (goto-char start)
        (skip-chars-backward " \t")
        (when (< (point) start)
          (put-text-property (point) start 'jsonl-display "")))
      (save-excursion
        (goto-char end)
        (skip-chars-forward " \t")
        (when (> (point) end)
          (put-text-property end (point) 'jsonl-display ""))))))

(defun jsonl--fontify (beg end)
  "Draw the pretty view for the lines between BEG and END."
  (let ((beg (save-excursion (goto-char beg) (line-beginning-position)))
        (end (save-excursion (goto-char end) (line-end-position))))
    (with-silent-modifications
      (remove-text-properties beg end '(jsonl-display nil))
      (when-let* ((root (and (treesit-ready-p 'json t)
                             (treesit-buffer-root-node 'json))))
        (dolist (capture (treesit-query-capture root jsonl--punctuation-query
                                                beg end))
          (jsonl--draw-token (cdr capture)))))
    (cons 'jit-lock-bounds (cons beg end))))

(defconst jsonl--alias '(display jsonl-display)
  "Entry for `char-property-alias-alist': `jsonl-display' acts as `display'.")

(defun jsonl--clear-drawing ()
  "Remove the drawing properties from the whole buffer, narrowed or not."
  (save-restriction
    (widen)
    (with-silent-modifications
      (remove-text-properties (point-min) (point-max) '(jsonl-display nil)))))

(defun jsonl--filter-buffer-substring (beg end &optional delete)
  "Return the text between BEG and END without drawing properties.
DELETE is as for `filter-buffer-substring'."
  (let ((text (buffer-substring--filter beg end delete)))
    (remove-text-properties 0 (length text) '(jsonl-display nil) text)
    text))

;;;###autoload
(define-minor-mode jsonl-pretty-mode
  "Show each JSON Lines record pretty printed without changing the text."
  :lighter " Pretty"
  (if jsonl-pretty-mode
      (progn
        (unless (member jsonl--alias char-property-alias-alist)
          (setq-local char-property-alias-alist
                      (cons jsonl--alias char-property-alias-alist)))
        (setq-local filter-buffer-substring-function
                    #'jsonl--filter-buffer-substring)
        (add-hook 'change-major-mode-hook #'jsonl--clear-drawing nil t)
        (jit-lock-register #'jsonl--fontify)
        (jit-lock-refontify))
    (jit-lock-unregister #'jsonl--fontify)
    (remove-hook 'change-major-mode-hook #'jsonl--clear-drawing t)
    (kill-local-variable 'filter-buffer-substring-function)
    (setq-local char-property-alias-alist
                (remove jsonl--alias char-property-alias-alist))
    (jsonl--clear-drawing)
    (jit-lock-refontify)))

(defun jsonl--apply-read-only ()
  "Make the buffer read-only when `jsonl-read-only-regexp' matches its file."
  (when (and (stringp jsonl-read-only-regexp)
             buffer-file-name
             (string-match-p jsonl-read-only-regexp buffer-file-name))
    (read-only-mode 1)))

;;;###autoload
(define-derived-mode jsonl-mode json-ts-mode "JSONL"
  "Major mode for JSON Lines files, drawn pretty unless the buffer is big."
  (if (<= (buffer-size) jsonl-pretty-max-size)
      (jsonl-pretty-mode 1)
    (setq-local truncate-lines t))
  (add-hook 'hack-local-variables-hook #'jsonl--apply-read-only nil t))

(provide 'jsonl-mode)
;;; jsonl-mode.el ends here
