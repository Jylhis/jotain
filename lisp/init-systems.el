;;; init-systems.el --- Sysadmin: secrets, log files, auth -*- lexical-binding: t; -*-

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

;; Sysadmin tools: the 1Password auth-source backend, SOPS-encrypted
;; file editing, and log file viewing.

;;; Code:

(defvar auth-sources)

;;;; auth-source-1password

;;; @doc Pulls credentials from the 1Password CLI (`op`), so every
;;; auth-source consumer (forge, gptel, smtpmail) can resolve them from
;;; the vault by host.
(use-package auth-source-1password
  :defer t
  :functions (auth-source-1password-enable)
  :custom
  (auth-source-1password-vault "Private")
  (auth-source-1password-op-executable "op")
  (auth-source-1password-cache-ttl 3600)
  :init
  ;; Register lazily, when a consumer first loads auth-source.
  (with-eval-after-load 'auth-source
    ;; Module-declared authinfo files (colon-separated EMACS_CONFIG_AUTH_SOURCES)
    ;; take priority over ~/.authinfo(.gpg).
    (when-let* ((paths (getenv "EMACS_CONFIG_AUTH_SOURCES")))
      (setopt auth-sources (append (split-string paths ":" t) auth-sources)))
    (require 'auth-source-1password)
    (auth-source-1password-enable))
  :config
  (setopt auth-source-1password-search-fields '("title" "website" "url")))

;;;; sops — transparent encryption for YAML/JSON/env files

;; sops-mode ships no keymap; define one and register it below.
(defvar sops-mode-map (make-sparse-keymap)
  "Keymap for `sops-mode'.")

;;; @doc Transparent SOPS encrypt/decrypt for YAML/JSON/env files.
;;; C-c C-d opens the decrypted edit view, C-c C-c saves it encrypted,
;;; C-c C-k cancels.
(use-package sops
  :commands (global-sops-mode)
  :functions (sops-save-file sops-cancel sops-edit-file)
  :init
  ;; after-init runs before command-line files are visited, so none are
  ;; missed.  The `sops' CLI is opt-in (`services.emacsConfig.sops.enable');
  ;; without it the mode logs "executable not found: sops" on every
  ;; candidate file.
  (when (executable-find "sops")
    (add-hook 'after-init-hook #'global-sops-mode))
  :config
  (keymap-set sops-mode-map "C-c C-c" #'sops-save-file)
  (keymap-set sops-mode-map "C-c C-k" #'sops-cancel)
  (keymap-set sops-mode-map "C-c C-d" #'sops-edit-file)
  (let ((entry (assq 'sops-mode minor-mode-map-alist)))
    (if entry
        (setcdr entry sops-mode-map)
      (add-to-list 'minor-mode-map-alist (cons 'sops-mode sops-mode-map)))))

;;;; logview — major mode for log files

(declare-function logview-initialized-p "logview")
(declare-function logview-choose-submode "logview")

(defconst my-logview-nix-fast-build-format
  (concat "<<RX:NAME:[^ >\n]+>>> "
          "<<RX:IGNORED:\\(?:\e\\[[0-9;]*m\\)*>>"
          "<<RX:THREAD:\\(?:[[:alnum:]_-]+ #\\)?>>MESSAGE")
  "Logview format of a nix-fast-build log.
A line is `BUILD> MESSAGE'; a NixOS test line adds `NODE # ' after an
ANSI escape.  NAME is the build and THREAD is the node with its ` #'.")

;; Logview stops guessing after three lines that fit no submode, and a
;; nix-fast-build log starts with more unprefixed lines than that.
(defun my-logview-nix-fast-build-h ()
  "Select the nix-fast-build submode in a log that nix-fast-build started."
  (when (and (not (logview-initialized-p))
             (save-excursion (goto-char (point-min)) (looking-at-p "INFO:nix_fast_build\\.")))
    (logview-choose-submode "nix-fast-build")))

;;; @doc Major mode for log files: level filtering, timestamp parsing,
;;; thread highlighting. Adds a ROS2 submode on top of the built-in ones,
;;; and a nix-fast-build submode with the build as name and the NixOS
;;; test node as thread.
(use-package logview
  :defer t
  :hook (logview-mode . my-logview-nix-fast-build-h)
  :custom
  (logview-cache-filename (my-var-file "logview-cache"))
  (logview-additional-submodes
   `(("ROS2" (format . "[LEVEL] [TIMESTAMP] [NAME]:")
             (levels . "SLF4J")
             (timestamp "ROS2"))
     ("nix-fast-build" (format . ,my-logview-nix-fast-build-format))))
  (logview-additional-timestamp-formats
   '(("ROS2" (java-pattern . "A.SSSSSSSSS")))))

(provide 'init-systems)
;;; init-systems.el ends here
