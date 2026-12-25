;;; init-lang-go.el --- Go language support -*- lexical-binding: t; -*-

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

;; Go tree-sitter modes, gopls workspace settings, struct-tag editing,
;; and a test runner.  gopls (eglot), goimports (apheleia), and dlv
;; (dape) are wired in `init-prog'.
;;
;; No Go binaries ship with this config.  Expected on the project PATH:
;; go, gopls, goimports, dlv, and optionally gomodifytags and
;; golangci-lint (a compile-multi entry in `init-project').

;;; Code:

(declare-function my-eglot-set-workspace-config "init-prog" (key settings))
(defvar go-ts-mode-map)

;; gopls only emits inlay hints for the kinds enabled here; init-prog
;; turns on `eglot-inlay-hints-mode' to show them.  `gofumpt' stays nil
;; so gopls agrees with the goimports formatter apheleia runs on save.
(my-eglot-set-workspace-config
 :gopls
 '(:usePlaceholders t
   :completeUnimported t
   :staticcheck t
   :hints (:parameterNames t
           :assignVariableTypes t
           :constantValues t
           :functionTypeParameters t
           :rangeVariableTypes t
           :compositeLiteralTypes t
           :compositeLiteralFields t)
   :analyses (:unusedparams t
              :shadow t
              :nilness t
              :unusedwrite t)))

;; go-tag/gotest pull in classic `go-mode' as a dependency, and its
;; autoloads add global state that breaks unrelated buffers:
;;
;;   - `magic-mode-alist' entry `(go--is-go-asm . go-asm-mode)'.  It runs
;;     for EVERY visited file and autoloads go-mode; when go-mode is not
;;     on `load-path' that signals "Cannot open load file ... go-mode"
;;     and the buffer never reaches its real mode.
;;   - `auto-mode-alist' entries routing Go files to the classic modes.
;;
;; Only stripping the magic entry prevents the load error; a remap acts
;; after the predicate has already fired.  Both removals are no-ops when
;; go-mode's autoloads were never loaded.
(setq magic-mode-alist (assq-delete-all 'go--is-go-asm magic-mode-alist))
(dolist (classic '(go-mode go-dot-mod-mode go-dot-work-mode))
  (setq auto-mode-alist (rassq-delete-all classic auto-mode-alist)))

;; Emacs 31 maps the Go files and remaps `go-mode' and `go-mod-mode' itself
;; (`treesit-enabled-modes' in init-prog); this one it lacks.
(add-to-list 'major-mode-remap-alist '(go-dot-mod-mode . go-mod-ts-mode))

;;; @doc Struct-tag editing (`json:"..."`, `db:"..."`, ...) via the
;;; project's `gomodifytags`. Bound under the mode-local `C-c C-t` Go
;;; prefix, clear of the global `C-c t` theme toggle.
(use-package go-tag
  :after go-ts-mode
  :bind (:map go-ts-mode-map
              ("C-c C-t a" . go-tag-add-tags)
              ("C-c C-t d" . go-tag-remove-tags)))

;;; @doc Run the Go test or benchmark at point, the current file's
;;; tests, or the whole project, with compilation-mode error jumping.
;;; Shares the `C-c C-t` prefix with go-tag.
(use-package gotest
  :after go-ts-mode
  :bind (:map go-ts-mode-map
              ("C-c C-t t" . go-test-current-test)
              ("C-c C-t f" . go-test-current-file)
              ("C-c C-t p" . go-test-current-project)
              ("C-c C-t b" . go-test-current-benchmark)
              ("C-c C-t c" . go-test-current-coverage)
              ("C-c C-t r" . go-run)))

(provide 'init-lang-go)
;;; init-lang-go.el ends here
