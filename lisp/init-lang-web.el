;;; init-lang-web.el --- Web frontend language modes -*- lexical-binding: t; -*-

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

;; Web frontend modes: TypeScript/TSX, JavaScript, HTML, CSS/SCSS, Astro,
;; and `web-mode' for HTML templating languages.  JSON routes to
;; `json-ts-mode' through `treesit-enabled-modes', and all eglot wiring
;; lives in `init-prog.el'.

;;; Code:

;;; @doc Built-in tree-sitter TypeScript / TSX / JSX modes. Emacs 31
;;; opens `.ts' and `.tsx' in them itself; `.mts', `.cts' and `.jsx'
;;; are added here. Without them `vite.config.mts' reaches the stock
;;; `*.config.*' entry and opens in `conf-mode'.
;;; typescript-language-server is wired in init-prog.
(use-package typescript-ts-mode
  :ensure nil
  :mode (("\\.[cm]ts\\'" . typescript-ts-mode)
         ("\\.jsx\\'" . tsx-ts-mode)))

;;; @doc Built-in JavaScript major mode pinned to its tree-sitter
;;; variant, for `.js', `.mjs' and `.cjs'. Emacs 31 maps no mode to
;;; `.mjs' or `.cjs', so `astro.config.mjs' fell through to the
;;; `*.config.*' entry and opened in `conf-javaprop-mode'.
(use-package js
  :ensure nil
  :mode ("\\.[cm]?js\\'" . js-ts-mode))

;;; @doc Built-in CSS major mode pinned to the tree-sitter variant.
;;; `.scss` keeps the classic `scss-mode`, since the CSS grammar does not
;;; parse SCSS nesting, variables or mixins.
(use-package css-mode
  :ensure nil
  :mode (("\\.css\\'"  . css-ts-mode)
         ("\\.scss\\'" . scss-mode)))

;;; @doc Built-in tree-sitter HTML mode (Emacs 31) for plain
;;; `.html`/`.htm`, including embedded JS and CSS. Templating dialects go
;;; to web-mode below.
(use-package mhtml-ts-mode
  :ensure nil
  :mode "\\.html?\\'")

;;; @doc Tree-sitter Astro mode (`.astro` components), with embedded
;;; TypeScript and CSS. astro-ls is wired in init-prog.
(use-package astro-ts-mode
  :mode "\\.astro\\'")

;;; @doc One mode for HTML templating languages: ERB, Mustache, Django,
;;; ASP, JSP, PHP. `M-o` is rebound so web-mode-map does not shadow the
;;; global `other-window`.
(use-package web-mode
  :mode (("\\.phtml\\'"   . web-mode)
         ("\\.tpl\\.php\\'" . web-mode)
         ("\\.[agj]sp\\'" . web-mode)
         ("\\.as[cp]x\\'" . web-mode)
         ("\\.erb\\'"     . web-mode)
         ("\\.mustache\\'" . web-mode)
         ("\\.djhtml\\'"  . web-mode))
  :bind (:map web-mode-map
              ("M-o" . other-window))
  :custom
  (web-mode-markup-indent-offset 2)
  (web-mode-css-indent-offset 2)
  (web-mode-code-indent-offset 2)
  (web-mode-enable-auto-pairing t)
  (web-mode-enable-css-colorization t))

(provide 'init-lang-web)
;;; init-lang-web.el ends here
