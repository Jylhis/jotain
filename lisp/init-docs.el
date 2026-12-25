;;; init-docs.el --- Make the configuration's Info manual discoverable -*- lexical-binding: t; -*-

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

;; The Nix distribution (`emacsConfigPackages') wraps emacs with
;; INFOPATH pointing at emacs-config.info, so `C-h i d' already lists the configuration.
;; This module is the fallback for a host Emacs that isn't the configuration
;; wrapper: if a built manual is found (EMACS_CONFIG_INFO_DIR, or the
;; checkout's result-info/ from `nix-build nix/off-flake.nix -A
;; packages.x86_64-linux.info -o result-info'), add its directory to
;; `Info-additional-directory-list'.

;;; Code:

;; Not `Info-directory-list': `info-initialize' skips building it from
;; INFOPATH once it is non-nil, so seeding it would hide every other
;; manual.  Info appends `Info-additional-directory-list' afterwards.
(defvar Info-additional-directory-list)

(defvar my-info--candidate-paths
  (delq nil
        (list
         ;; Explicit override for unusual checkouts.
         (getenv "EMACS_CONFIG_INFO_DIR")
         ;; `nix-build nix/off-flake.nix -A packages.x86_64-linux.info -o result-info'
         ;; drops the result symlink here.
         (expand-file-name "result-info/share/info" user-emacs-directory)
         ;; Fallback: `nix build .#info -o result' without a custom name.
         (expand-file-name "result/share/info" user-emacs-directory)))
  "Directories to probe for a bundled `emacs-config.info' file.")

(let ((found
       (seq-find
        (lambda (dir)
          (and (stringp dir)
               (file-exists-p (expand-file-name "emacs-config.info" dir))))
        my-info--candidate-paths)))
  (when found
    (with-eval-after-load 'info
      (add-to-list 'Info-additional-directory-list found)))
  (when (and init-file-debug (not found))
    (message "init-docs: no emacs-config.info found in %S"
             my-info--candidate-paths)))

;; `:ensure nil': the package is built from projects/libs/dokja-el
;; (nix/local-packages.nix).
;;; @doc Query the dokja code graph (the `projects/libs/dokja-el' library).
;;; `M-x dokja-docs-for-symbol-at-point' lists the pages that document the
;;; symbol at point and opens one (a manual page opens as a manual page,
;;; `C-u' opens its source at the mention), `M-x dokja-code-for-doc' lists
;;; the code that the page in the buffer documents (mdoc source, Markdown
;;; file or Info buffer) and jumps to it. `M-x
;;; dokja-explore' searches the graph with consult and jumps to the symbol.
;;; `M-x dokja-xref-mode' makes xref use the index for definitions and
;;; references in the buffer; it is not enabled by default. All of them need
;;; the `dokja' program and a `.dokja' index (`dokja update --init'), and
;;; signal a `user-error' without them.
(use-package dokja
  :ensure nil
  :commands (dokja-explore dokja-docs-for-symbol-at-point dokja-code-for-doc dokja-xref-mode))

(provide 'init-docs)
;;; init-docs.el ends here
