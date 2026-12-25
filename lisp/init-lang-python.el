;;; init-lang-python.el --- Python language support -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Markus Jylhänkangas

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

;; Built-in `python-ts-mode'.  The LSP server is resolved in `init-prog'
;; from the project's environment.
;;
;; Which Python runs, for the REPL and for Org Babel, is decided here
;; rather than in `init-org'.

;;; Code:

;; python.el declares these without a value and binds them only inside
;; `python-shell-make-comint', so entering `inferior-python-mode' any other
;; way signals "Symbol's value as variable is void".
(defvar python-shell--interpreter nil)
(defvar python-shell--interpreter-args nil)

;;; @doc Built-in Python mode pinned to its tree-sitter variant. The LSP
;;; server (basedpyright, with ruff via `rass` when present; else pyright
;;; or pylsp) comes from the project's environment. ruff (shipped on the
;;; wrapper PATH) backs `python-flymake` and `python-check` (C-c C-v).
;;; When IPython is on PATH it becomes the `run-python` REPL; Org Babel
;;; blocks, session or not, run plain `python3`.
(use-package python
  :ensure nil
  :mode ("\\.py\\'" . python-ts-mode)
  :interpreter ("python3" . python-ts-mode)
  :custom
  (python-shell-interpreter "python3")
  (python-check-command "ruff check --output-format=concise")
  (python-flymake-command '("ruff" "check" "--quiet" "--output-format=concise"
                            "--stdin-filename=stdin" "-"))
  ;; ruff names the file given by --stdin-filename in each line, not "stdin".
  (python-flymake-command-output-pattern
   (list "^\\(?:.*?\\):\\(?1:[0-9]+\\):\\(?:\\(?2:[0-9]+\\):?\\)? \\(?3:.*\\)$"
         1 2 nil 3))
  ;; ruff reads `lint.per-file-ignores' by the --stdin-filename name, so
  ;; give it the visited file's name.
  :hook (python-base-mode
         . (lambda ()
             (when buffer-file-name
               (setq-local python-flymake-command
                           (list "ruff" "check" "--quiet" "--output-format=concise"
                                 (concat "--stdin-filename=" buffer-file-name) "-")))))
  :config
  ;; Since Org 9.7 a non-`auto' value overrides both
  ;; `org-babel-python-command-session' (whose `auto' would inherit the
  ;; IPython interpreter and args below) and
  ;; `org-babel-python-command-nonsession' (default "python").
  (setopt org-babel-python-command "python3")
  ;; IPython is not shipped, so only use it when present.
  ;; `--simple-prompt' disables the prompt_toolkit UI that comint cannot
  ;; drive.
  (when (executable-find "ipython")
    (setopt python-shell-interpreter "ipython"
            python-shell-interpreter-args "-i --simple-prompt")))

(provide 'init-lang-python)
;;; init-lang-python.el ends here
