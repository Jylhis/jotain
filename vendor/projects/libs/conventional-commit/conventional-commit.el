;;; conventional-commit.el --- Conventional Commits prefix picker for magit -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Markus Jylhänkangas

;; Author: Markus Jylhänkangas <markus@jylhis.com>
;; Maintainer: Markus Jylhänkangas <markus@jylhis.com>
;; URL: https://github.com/Jylhis/jotain
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit "4.0"))
;; Keywords: tools, vc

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

;; `conventional-commit-insert' sets the Conventional Commits prefix,
;; type(scope)!: , on the first line of a commit message.  It asks for a
;; type from `conventional-commit-types', for a scope and whether the
;; change is breaking.  The scope candidates come from the staged paths,
;; most frequent first: projects/KIND/NAME gives NAME, hosts/H gives H,
;; pkgs/by-name/XX/P gives P and any other path gives its first segment.
;; A file in the root of the repository gives no scope.  An existing
;; prefix on the first line is replaced and the summary text stays.
;;
;; The package binds no key.  Bind the command in `git-commit-mode-map'.

;;; Code:

(declare-function magit-git-lines "magit-git" (&rest args))

(defgroup conventional-commit nil
  "Conventional Commits prefix picker for magit."
  :group 'git-commit
  :prefix "conventional-commit-")

(defcustom conventional-commit-types
  '(("feat" . "A new feature")
    ("fix" . "A bug fix")
    ("docs" . "Documentation only")
    ("style" . "Formatting, no code change")
    ("refactor" . "Neither a fix nor a feature")
    ("perf" . "A performance improvement")
    ("test" . "Adding or correcting tests")
    ("build" . "Build system or dependencies")
    ("ci" . "CI configuration")
    ("chore" . "Maintenance, no production change")
    ("revert" . "Reverts an earlier commit")
    ("security" . "A security fix"))
  "Conventional Commits types as an alist of (TYPE . DESCRIPTION)."
  :type '(alist :key-type (string :tag "Type") :value-type (string :tag "Description"))
  :group 'conventional-commit)

(defun conventional-commit-path-scope (path)
  "Return the commit scope for PATH, or nil for a root file."
  (let ((parts (split-string path "/" t)))
    (cond
     ((null (cdr parts)) nil)
     ((and (equal (car parts) "projects") (nth 2 parts)) (nth 2 parts))
     ((and (equal (car parts) "hosts") (nth 1 parts)) (nth 1 parts))
     ((and (equal (car parts) "pkgs") (equal (nth 1 parts) "by-name") (nth 3 parts))
      (nth 3 parts))
     (t (car parts)))))

(defun conventional-commit-scopes (paths)
  "Return the unique scopes of PATHS, most frequent first."
  (let (counts)
    (dolist (path paths)
      (when-let* ((scope (conventional-commit-path-scope path)))
        (let ((cell (assoc scope counts)))
          (if cell (setcdr cell (1+ (cdr cell))) (push (cons scope 1) counts)))))
    (mapcar #'car (sort (nreverse counts) (lambda (a b) (> (cdr a) (cdr b)))))))

(defun conventional-commit--scope-candidates ()
  "Return the scopes of the staged paths, most frequent first."
  (require 'magit-git)
  (conventional-commit-scopes (magit-git-lines "diff" "--cached" "--name-only")))

(defun conventional-commit--set-prefix (prefix)
  "Put PREFIX at the start of line 1, replacing an existing prefix.
Leave point at the end of line 1."
  (goto-char (point-min))
  (if (looking-at "[a-z]+\\(([^)\n]*)\\)?!?: ")
      (replace-match prefix t t)
    (insert prefix))
  (end-of-line))

;;;###autoload
(defun conventional-commit-insert ()
  "Set the Conventional Commits prefix of the commit message."
  (interactive)
  (let* ((types conventional-commit-types)
         (completion-extra-properties
          `(:annotation-function
            ,(lambda (type) (format "  %s" (cdr (assoc type types))))))
         (type (completing-read "Type: " types nil t))
         (scope (completing-read "Scope (empty for none): "
                                 (conventional-commit--scope-candidates)))
         (breaking (y-or-n-p "Breaking change? ")))
    (conventional-commit--set-prefix
     (format "%s%s%s: " type
             (if (string-empty-p scope) "" (format "(%s)" scope))
             (if breaking "!" "")))))

(provide 'conventional-commit)
;;; conventional-commit.el ends here
