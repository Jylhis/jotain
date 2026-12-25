;;; init-dashboard.el --- Startup dashboard via enlight -*- lexical-binding: t; -*-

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

;; A menu of the commands used most often, shown when Emacs starts
;; without a file argument.  Every entry calls a command that is
;; autoloaded elsewhere, so the dashboard loads nothing extra at
;; startup.  `C-c f' opens it again.
;;
;; Inside the dashboard each entry has its own key, `g' redraws it and
;; `q' closes it.  The Magit entry uses `s' because `g' is taken.

;;; Code:

(declare-function enlight "enlight")
(declare-function enlight-menu "enlight-menu" (alist))

(defconst my-dashboard--menu
  '(("Projects and files"
     ("Switch project" project-switch-project "p")
     ("Recent file" consult-recent-file "r")
     ("Bookmark" consult-bookmark "b")
     ("Find file" find-file "f"))
    ("Org"
     ("Agenda" org-agenda "a")
     ("Capture" org-capture "c")
     ("Notes directory" (dired org-directory) "n"))
    ("Git and review"
     ("Magit status" magit-status "s")
     ("Review" repo-review-start "v")
     ("Land queue" magit-land "l"))
    ("Tools"
     ("devenv processes" devenv-processes "d")
     ("Terminal" ghostel "t")
     ("AI chat" claude-code-ide-menu "i")
     ("Manual" info "m")))
  "Value of `enlight-menu': groups of (LABEL ACTION KEY) entries.
ACTION is a command symbol or a form.  Keys must not be `g' or `q',
which `enlight-mode-map' binds itself.")

(defvar my-dashboard--starting t
  "Non-nil until `emacs-startup-hook' has run.")

(add-hook 'emacs-startup-hook (lambda () (setq my-dashboard--starting nil)))

(defun my-dashboard-initial-buffer ()
  "Return the buffer for `initial-buffer-choice'.
During startup that is the current buffer when it visits a file or
a directory, so `emacs FILE' shows only the file.  In every other
case, and for each later client frame opened without a file, it is
the enlight dashboard.  Never signals: an error here would abort
daemon startup, so a failure is reported as a warning and falls
back to *scratch*."
  (if (and my-dashboard--starting
           (or buffer-file-name (derived-mode-p 'dired-mode)))
      (current-buffer)
    (condition-case err
        (enlight)
      (error
       (display-warning 'init-dashboard (error-message-string err))
       (get-scratch-buffer-create)))))

;;; @doc Startup dashboard: a grouped menu of the commands used most
;;; often (projects and files, Org, Git and review, tools), each on one
;;; key.  `C-c f' reopens it, and `emacs FILE' skips it.
;;; The menu lives in `my-dashboard--menu'.
(use-package enlight
  :bind ("C-c f" . enlight-open)
  :custom
  (initial-buffer-choice #'my-dashboard-initial-buffer)
  ;; `enlight-menu' binds keys in `enlight-mode-map', which exists only
  ;; once enlight.el is loaded, so the content is set here and not in
  ;; :custom (that runs before the autoloaded package loads).
  :config
  (setopt enlight-content
          (concat (propertize "Emacs" 'face 'bold)
                  "\n\n"
                  (enlight-menu my-dashboard--menu))))

(provide 'init-dashboard)
;;; init-dashboard.el ends here
