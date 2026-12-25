;;; init-vc.el --- Version control: vc + magit + diff-hl -*- lexical-binding: t; -*-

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

;; Built-in `vc' lives next to `magit' because they are tweaked as a
;; unit.  diff-hl ties the two together with fringe indicators.

;;; Code:

;; Defined in init-project.el, which loads after this file; only magit's
;; deferred :config reads it.
(defvar my-repositories-roots)

;;; @doc Built-in version control, limited to Git and Jujutsu: every
;;; other backend probes each visited file's parent directories for
;;; nothing. JJ comes from `vc-jj' below; without it in this list
;;; project.el would not discover `.jj' roots.
(use-package vc
  :ensure nil
  :custom
  (vc-handled-backends '(Git JJ))
  :config
  ;; Rewriting pushed history is normal in jj and force-push workflows; a
  ;; `vc-dir' revert hides up-to-date entries.
  (setopt vc-allow-rewriting-published-history t)
  ;; `setq', not `setopt': Emacs 31.1 declares this option :type
  ;; boolean although its docstring documents `revert', so `setopt'
  ;; warns.  The option has no :set function.  Switch back to `setopt'
  ;; once upstream widens the :type.
  (setq vc-dir-auto-hide-up-to-date 'revert))

;;; @doc C-x G jumps to a file git status reports as changed (modified,
;;; added, renamed, copied, unmerged, type-changed or untracked).
;;; Adapted from Rahul M. Juliato's emacs-solo/switch-git-status-buffer.
(use-package vc-git
  :ensure nil
  ;; Not C-x C-g: a sequence ending in C-g would break C-g as abort.
  :bind ("C-x G" . my-switch-git-status-buffer)
  :preface
  (declare-function vc-git-root "vc-git" (file))
  (defun my-switch-git-status-buffer ()
    "Switch to a file git status reports as changed in this repo.
Parses `git status --porcelain=v1 -z -uall': -z keeps spaces and
non-ASCII paths verbatim, and -uall lists untracked files whatever
`status.showUntrackedFiles' says.  Deletions are omitted, since there
is no file to open."
    (interactive)
    (require 'vc-git)
    (let ((repo-root (vc-git-root default-directory)))
      (if (not repo-root)
          (message "Not inside a Git repository.")
        (let* ((expanded-root (expand-file-name repo-root))
               (default-directory expanded-root)
               (cmd-output (shell-command-to-string
                            "git status --porcelain=v1 -z -uall"))
               (target-files
                (let ((files nil)
                      (rest (split-string cmd-output "\0" t)))
                  (while rest
                    (let ((entry (pop rest)))
                      (when (> (length entry) 3)
                        (let ((status (substring entry 0 2))
                              (path-info (substring entry 3)))
                          (cond
                           ;; Rename/copy in -z mode: PATH (new) is
                           ;; on this entry, ORIG_PATH (old) is the
                           ;; next NUL chunk. See git-status(1).
                           ((string-match-p "^[RC]" status)
                            (let ((orig-path (and rest (pop rest))))
                              (push (cons (format "%s %s -> %s"
                                                  status
                                                  (or orig-path "?")
                                                  path-info)
                                          path-info)
                                    files)))
                           ((and (string-match-p "[MAUT?]" status)
                                 ;; Deleted in the work tree: no file to open.
                                 (not (string-match-p "\\`[MAT]D" status)))
                            (push (cons (format "%s %s"
                                                status path-info)
                                        path-info)
                                  files)))))))
                  (nreverse files))))
          (if (not target-files)
              (message "No changed files in this repository.")
            (let* ((selection (completing-read
                               "Switch to git-changed file: "
                               target-files nil t))
                   (file-path (cdr (assoc selection target-files))))
              (when file-path
                (find-file (expand-file-name file-path
                                             expanded-root))))))))))

(defun my-vc--jj-summary-path (text)
  "Return the file to open for the path field TEXT of a `jj diff --summary' line.
Renames and copies print \"{old => new}\", possibly inside a common
prefix and suffix; the result is the new path."
  (if (string-match "\\`\\(.*\\){[^}]* => \\([^}]*\\)}\\(.*\\)\\'" text)
      (replace-regexp-in-string
       "//+" "/"
       (concat (match-string 1 text) (match-string 2 text) (match-string 3 text)))
    text))

;;; @doc Jujutsu (jj) backend for built-in `vc' and `project', so
;;; `C-x v …', the modeline VC state and project.el work in jj repos.
;;; vc, diff-hl and smerge expect git-format diffs and conflicts, so set
;;; this via `jj config edit --user':
;;;   [ui]
;;;   diff-formatter = ":git"
;;;   conflict-marker-style = "git"
;;;
;;; C-x J is the jj twin of the C-x G status jump. The richer
;;; interactive view is `majutsu' (C-c j).
(use-package vc-jj
  :after vc
  :bind ("C-x J" . my-switch-jj-status-buffer)
  :preface
  (defun my-switch-jj-status-buffer ()
    "Switch to a file `jj' reports as changed in the working copy.
Parses `jj diff --summary -r @' (lines are \"<LETTER> <path>\").
Deletions are omitted, since there is no file to open."
    (interactive)
    (let ((repo-root (locate-dominating-file default-directory ".jj")))
      (if (not repo-root)
          (message "Not inside a Jujutsu repository.")
        (let* ((expanded-root (expand-file-name repo-root))
               (default-directory expanded-root)
               (cmd-output (shell-command-to-string
                            "jj --no-pager diff --summary -r @"))
               (target-files
                (let (files)
                  (dolist (line (split-string cmd-output "\n" t))
                    (when (> (length line) 2)
                      (let ((status (substring line 0 1))
                            (path (my-vc--jj-summary-path (substring line 2))))
                        (unless (string= status "D")
                          (push (cons (format "%s %s" status path) path)
                                files)))))
                  (nreverse files))))
          (if (not target-files)
              (message "No changed files in this jj working copy.")
            (let* ((selection (completing-read
                               "Switch to jj-changed file: "
                               target-files nil t))
                   (file-path (cdr (assoc selection target-files))))
              (when file-path
                (find-file (expand-file-name file-path expanded-root))))))))))

;;; @doc The Git porcelain. C-x g for status, C-x M-g for dispatch,
;;; C-c g for the file menu. Diffs refine hunks (ignoring whitespace)
;;; and status buffers list worktrees.
(use-package magit
  :bind
  (("C-x g"   . magit-status)
   ("C-x M-g" . magit-dispatch)
   ("C-c g"   . magit-file-dispatch))
  :custom
  (magit-diff-refine-hunk t)
  (magit-diff-hide-trailing-cr-characters t)
  (magit-diff-context-lines 5)
  (magit-save-repository-buffers 'dontask)
  :config
  ;; Not :custom: `my-repositories-roots' is defined later.
  (setopt magit-repository-directories
          (mapcar (lambda (root) (cons root 2)) my-repositories-roots))
  (add-hook 'magit-status-sections-hook 'magit-insert-worktrees t))

;;; @doc C-c C-v in the commit message buffer runs
;;; `conventional-commit-insert' from the in-repo package
;;; projects/libs/conventional-commit: it asks for a type, a scope
;;; ranked from the staged paths and a breaking-change flag, then sets
;;; the type(scope)!: prefix on line 1. C-c C-t stays `git-commit-test'.
(use-package conventional-commit
  :after magit
  :bind (:map git-commit-mode-map
              ("C-c C-v" . conventional-commit-insert)))

;;; @doc Commit message checks: summaries over 72 columns are flagged,
;;; and so is a non-empty second line.
(use-package git-commit
  :ensure nil
  :custom
  (git-commit-summary-max-length 72)
  (git-commit-style-convention-checks '(non-empty-second-line overlong-summary-line)))

;;; @doc The Jujutsu porcelain, a magit-style interface for jj that sits
;;; alongside magit in colocated repos. C-c j opens the log
;;; (`majutsu-log'); C-c M-j the transient dispatcher. Provided by Nix.
(use-package majutsu
  :ensure nil
  :commands (majutsu majutsu-log majutsu-dispatch)
  :bind
  (("C-c j"   . majutsu-log)
   ("C-c M-j" . majutsu-dispatch)))

;;; @doc Lists TODO/FIXME/HACK comments as a magit-status section.
;;; Scan depth 1 keeps it fast on large repos.
(use-package magit-todos
  :after magit
  :commands (magit-todos-mode global-magit-todos-mode)
  :custom
  (magit-todos-depth 1)
  :config (magit-todos-mode 1))

;;; @doc PRs, issues, and reviews from GitHub/GitLab/Forgejo inside
;;; magit. Uses Emacs's built-in sqlite, so no external emacsql binary is
;;; needed. Tokens come from auth-source (e.g. machine api.github.com
;;; login USER^forge password ghp_…).
(use-package forge
  :after magit
  :custom
  (forge-database-file (my-var-file "forge/database.sqlite"))
  (forge-post-directory (my-var-file "forge/posts/"))
  (forge-database-connector 'emacsql-sqlite-builtin))

;;; @doc Built-in transient menu system that magit/forge are built on.
;;; Its three state files live under var/.
(use-package transient
  :ensure nil
  ;; Deferred to keep transient off the startup path; the paths are set
  ;; when it loads, before any state file is read.
  :defer t
  :init
  (with-eval-after-load 'transient
    (setopt transient-history-file (my-var-file "transient/history.el")
            transient-values-file  (my-var-file "transient/values.el")
            transient-levels-file  (my-var-file "transient/levels.el"))))

;;; @doc Fringe indicators for added/changed/removed lines.
;;; `diff-hl-flydiff-mode` updates them before saving, too.
(use-package diff-hl
  :functions (diff-hl-flydiff-mode)
  :custom
  (diff-hl-draw-borders nil)
  (fringes-outside-margins t)
  :hook
  ;; No `:after magit': hooking before magit loads is fine, and gating on
  ;; it would miss after-init.  `diff-hl-magit-pre-refresh' is obsolete
  ;; (diff-hl 1.11); only the post-refresh hook is needed.
  ((after-init . global-diff-hl-mode)
   (magit-post-refresh . diff-hl-magit-post-refresh))
  :config
  (diff-hl-flydiff-mode 1))

;;; @doc VC change indicators next to files in dired. Its own block
;;; because `diff-hl-dired-mode' lives in diff-hl-dired.el: hooked from
;;; the `diff-hl' block, use-package would autoload it from "diff-hl",
;;; and with stale package autoloads that errors and empties every dired
;;; buffer.
(use-package diff-hl-dired
  :ensure nil
  :hook (dired-mode . diff-hl-dired-mode))

;; Backport of Emacs 32 (commit 0a8a5d4fadbe): without it a background
;; dired revert can ask "has a running process; kill it?" (diff-hl#295),
;; and on a daemon with no frame that prompt locks the keyboard.
(defun my-vc--dir-status-no-query (&rest _)
  "Clear the query-on-exit flag of the current buffer's process."
  (when-let* ((proc (get-buffer-process (current-buffer))))
    (set-process-query-on-exit-flag proc nil)))

(with-eval-after-load 'vc-git
  (advice-add 'vc-git-dir-status-goto-stage :after
              #'my-vc--dir-status-no-query))

;;; @doc An `N/M` mode-line counter (via `mode-line-misc-info`): N is
;;; uncommitted added+deleted lines, M is commits made today (since local
;;; midnight, merges excluded). Works in git and jj repos (a `.jj`
;;; directory selects jj). N changes face at configurable thresholds, a
;;; nudge that the WIP is getting too large for one commit. Probes run
;;; async, so rendering never blocks.
(defgroup my-vc nil
  "Version-control modeline knobs for the configuration."
  :group 'my-ui)

(defcustom my-git-stats-update-interval 30
  "Seconds between background refreshes of the git-stats counters."
  :type 'integer
  :group 'my-vc)

(defcustom my-git-stats-warning-threshold 250
  "Uncommitted-change count above which the counter uses `my-git-stats-warning'."
  :type 'integer
  :group 'my-vc)

(defcustom my-git-stats-urgent-threshold 500
  "Uncommitted-change count above which the counter uses `my-git-stats-urgent'."
  :type 'integer
  :group 'my-vc)

(defface my-git-stats-normal '((t :inherit success))
  "Face for the uncommitted-changes counter below the warning threshold."
  :group 'my-vc)

(defface my-git-stats-warning '((t :inherit warning))
  "Face for the uncommitted-changes counter above the warning threshold."
  :group 'my-vc)

(defface my-git-stats-urgent '((t :inherit error))
  "Face for the uncommitted-changes counter above the urgent threshold."
  :group 'my-vc)

(defface my-git-stats-commits '((t :inherit font-lock-keyword-face))
  "Face for the commits-today counter."
  :group 'my-vc)

(defvar my-git-stats--cache (make-hash-table :test 'equal)
  "Hash table keyed by git repo root.
Each value is a plist (:changes N :commits M :ts TIMESTAMP :busy BOOL).")

(defvar my-git-stats--timer nil
  "Idle timer that periodically invalidates every cache entry.")

(defcustom my-git-stats-max-dotgit-bytes 4096
  "Maximum number of bytes read from a regular `.git' file.
Worktree indirection files are tiny; larger files are treated as
untrusted and ignored by `my-git-stats--git-dir'."
  :type 'integer
  :group 'my-vc)

(defun my-git-stats--entry (root)
  "Return the cache plist for ROOT, creating a zeroed one if missing."
  (or (gethash root my-git-stats--cache)
      (puthash root (list :changes 0 :commits 0 :ts 0 :busy nil)
               my-git-stats--cache)))

(defun my-git-stats--fresh-p (entry)
  "Return non-nil if ENTRY's cached values are still within the update interval."
  (< (- (float-time) (plist-get entry :ts))
     my-git-stats-update-interval))

(defun my-git-stats--git-dir (root)
  "Resolve the git-dir for ROOT.
Handles both normal repos (`.git' is a directory) and worktrees
(`.git' is a regular file holding `gitdir: <path>'). Returns nil
when ROOT is not under git control or parsing fails."
  (let ((dotgit (expand-file-name ".git" root)))
    (cond
     ((file-directory-p dotgit) dotgit)
     ((file-regular-p dotgit)
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents dotgit nil 0 my-git-stats-max-dotgit-bytes)
            (goto-char (point-min))
            (when (re-search-forward "^gitdir: \\(.+\\)$" nil t)
              (let ((git-dir (expand-file-name (string-trim (match-string 1)) root)))
                (unless (file-remote-p git-dir)
                  git-dir))))
        (file-error nil)))
     (t nil))))

(defun my-git-stats--git-busy-p (root)
  "Return non-nil if ROOT has a long-running git op in progress.
Probes the files git leaves while a rebase, merge, bisect or
cherry-pick is in flight, so the refresh can stay out of its way."
  (when-let* ((git-dir (my-git-stats--git-dir root)))
    (or (file-exists-p (expand-file-name "rebase-merge" git-dir))
        (file-exists-p (expand-file-name "rebase-apply" git-dir))
        (file-exists-p (expand-file-name "MERGE_HEAD" git-dir))
        (file-exists-p (expand-file-name "BISECT_LOG" git-dir))
        (file-exists-p (expand-file-name "CHERRY_PICK_HEAD" git-dir)))))

(defun my-git-stats--parse-numstat (output)
  "Sum the added + deleted columns of `--numstat' OUTPUT.
Lines are \"ADDED<TAB>DELETED<TAB>FILE\"; binary files show \"-\" and
are skipped.  Unlike `--shortstat' prose, this is locale-independent."
  (let ((sum 0))
    (dolist (line (split-string output "\n" t))
      (let ((cols (split-string line "\t")))
        (when (and (>= (length cols) 2)
                   (string-match-p "\\`[0-9]+\\'" (nth 0 cols))
                   (string-match-p "\\`[0-9]+\\'" (nth 1 cols)))
          (setq sum (+ sum
                       (string-to-number (nth 0 cols))
                       (string-to-number (nth 1 cols)))))))
    sum))

(defun my-git-stats--count-lines (output)
  "Count non-empty lines in OUTPUT."
  (if (string-empty-p (string-trim output))
      0
    (length (split-string output "\n" t))))

(defun my-git-stats--count-diff-churn (output)
  "Count added + deleted lines in a unified-diff OUTPUT.
Used for jj's `jj diff --git'.  Skips lines starting with a doubled
marker (the `+++'/`---' headers), matching git's `--numstat'."
  (let ((sum 0))
    (dolist (line (split-string output "\n" t))
      (when (and (> (length line) 0)
                 (memq (aref line 0) '(?+ ?-))
                 (or (= (length line) 1)
                     (not (memq (aref line 1) '(?+ ?-)))))
        (setq sum (1+ sum))))
    sum))

(defun my-git-stats--run (root command extra-env parse-fn callback)
  "Run COMMAND (a full argv list) with `default-directory' set to ROOT.
EXTRA-ENV is a list of \"VAR=VALUE\" strings prepended to
`process-environment'.  PARSE-FN is applied to stdout; CALLBACK
receives the parsed value.  Errors and non-zero exits map to 0, and so
does a failing `make-process' (e.g. binary not on PATH), so the cache
never stays busy.

Git callers pass `GIT_OPTIONAL_LOCKS=0' so a background refresh never
takes `.git/index.lock' and races the user's own git commands; jj
callers pass `--ignore-working-copy' so jj does not snapshot (and lock)
the working copy."
  (let* ((buffer (generate-new-buffer " *my-git-stats*"))
         (default-directory root)
         (process-environment (append extra-env process-environment)))
    (condition-case nil
        (make-process
         :name "my-git-stats"
         :buffer buffer
         :command command
         :noquery t
         :sentinel
         (lambda (proc _event)
           (when (memq (process-status proc) '(exit signal))
             (let* ((buf (process-buffer proc))
                    (value
                     (condition-case nil
                         (if (and (eq 0 (process-exit-status proc))
                                  (buffer-live-p buf))
                             (with-current-buffer buf
                               (funcall parse-fn (buffer-string)))
                           0)
                       (error 0))))
               (when (buffer-live-p buf)
                 (kill-buffer buf))
               (funcall callback value)))))
      (error
       (when (buffer-live-p buffer)
         (kill-buffer buffer))
       (funcall callback 0)))))

(defun my-git-stats--root-and-backend (file-or-dir)
  "Return (ROOT . BACKEND) covering FILE-OR-DIR, or nil when uncontrolled.
BACKEND is `jj' when a `.jj' directory dominates (checked first, since
jj repos are typically colocated with a `.git'), otherwise `git'.  ROOT
is `expand-file-name'd."
  (when file-or-dir
    (let ((jj-root (locate-dominating-file file-or-dir ".jj")))
      (if jj-root
          (cons (expand-file-name jj-root) 'jj)
        (when-let* ((git-root (locate-dominating-file file-or-dir ".git")))
          (cons (expand-file-name git-root) 'git))))))

(defun my-git-stats--refresh (root backend)
  "Kick off the two async probes that populate the cache for ROOT.
BACKEND selects the command set (`git' or `jj')."
  (let ((entry (my-git-stats--entry root)))
    (unless (plist-get entry :busy)
      (plist-put entry :busy t)
      (let* ((pending 2)
             (after (lambda ()
                      (setq pending (1- pending))
                      (when (zerop pending)
                        (plist-put entry :busy nil)
                        (plist-put entry :ts (float-time))
                        (force-mode-line-update t))))
             (set-changes (lambda (n) (plist-put entry :changes n) (funcall after)))
             (set-commits (lambda (n) (plist-put entry :commits n) (funcall after))))
        (pcase backend
          ('jj
           ;; Changes: added + deleted lines in @.  Commits today:
           ;; non-empty changes authored since local midnight.
           (my-git-stats--run
            root '("jj" "--no-pager" "--ignore-working-copy"
                   "diff" "--git" "-r" "@")
            nil #'my-git-stats--count-diff-churn set-changes)
           (my-git-stats--run
            root '("jj" "--no-pager" "--ignore-working-copy"
                   "log" "--no-graph"
                   "-r" "author_date(after:\"00:00\") ~ root() ~ empty()"
                   "-T" "\"x\\n\"")
            nil #'my-git-stats--count-lines set-commits))
          (_
           (my-git-stats--run
            root '("git" "--no-pager" "-c" "core.fsmonitor=false"
                   "-c" "diff.external=" "diff-index" "--numstat" "HEAD")
            '("GIT_OPTIONAL_LOCKS=0")
            #'my-git-stats--parse-numstat set-changes)
           (my-git-stats--run
            root '("git" "--no-pager" "-c" "core.fsmonitor=false"
                   "-c" "diff.external=" "log" "--since=midnight"
                   "--oneline" "--no-merges")
            '("GIT_OPTIONAL_LOCKS=0")
            #'my-git-stats--count-lines set-commits)))))))

(defun my-git-stats--maybe-refresh (root backend)
  "Refresh ROOT's cache if it's stale and no refresh is already in flight.
BACKEND is `git' or `jj'.  For git, also wait while a rebase, merge,
bisect or cherry-pick is in progress, keeping the cached counts.  jj
needs no such wait: its probes pass `--ignore-working-copy'."
  (let ((entry (my-git-stats--entry root)))
    (unless (or (plist-get entry :busy)
                (my-git-stats--fresh-p entry)
                (and (eq backend 'git)
                     (my-git-stats--git-busy-p root)))
      (my-git-stats--refresh root backend))))

(defun my-git-stats--face-for-changes (n)
  "Pick the appropriate face for N uncommitted changes."
  (cond ((>= n my-git-stats-urgent-threshold)  'my-git-stats-urgent)
        ((>= n my-git-stats-warning-threshold) 'my-git-stats-warning)
        (t                                         'my-git-stats-normal)))

(defun my-git-stats--render (root)
  "Return the propertised `N/M' string for ROOT, or nil when empty."
  (let* ((entry (my-git-stats--entry root))
         (n (plist-get entry :changes))
         (m (plist-get entry :commits)))
    (when (or (> n 0) (> m 0))
      (concat " "
              (propertize (number-to-string n)
                          'face (my-git-stats--face-for-changes n))
              (propertize "/" 'face 'shadow)
              (propertize (number-to-string m)
                          'face 'my-git-stats-commits)
              " "))))

(defun my-git-stats--invalidate-current-buffer (&rest _)
  "Drop the cached freshness for this buffer's repo so the next render refreshes.
Uses `default-directory' in file-less buffers, so magit status buffers
also invalidate after `magit-post-refresh-hook'."
  (when-let* ((file-or-dir (or buffer-file-name default-directory))
              (rb (my-git-stats--root-and-backend file-or-dir)))
    (let ((entry (my-git-stats--entry (car rb))))
      (plist-put entry :ts 0))))

(defun my-git-stats--tick ()
  "Idle-timer callback: invalidate every cache entry so visible buffers re-fetch."
  (maphash (lambda (_root entry) (plist-put entry :ts 0))
           my-git-stats--cache)
  (force-mode-line-update t))

;; `mode-line-misc-info' is shown by doom-modeline's `main' and the stock
;; mode line alike, so there is no hand-copied segment list to drift.
(add-to-list 'mode-line-misc-info
             '(:eval (when-let* ((file buffer-file-name)
                                 ((not (file-remote-p file)))
                                 (rb (and (mode-line-window-selected-p)
                                          (my-git-stats--root-and-backend file))))
                       (progn (my-git-stats--maybe-refresh (car rb) (cdr rb))
                              (or (my-git-stats--render (car rb)) ""))))
             t)

(add-hook 'after-save-hook #'my-git-stats--invalidate-current-buffer)
(add-hook 'magit-post-refresh-hook #'my-git-stats--invalidate-current-buffer)
(unless my-git-stats--timer
  (setq my-git-stats--timer
        (run-with-idle-timer my-git-stats-update-interval t
                             #'my-git-stats--tick)))

(declare-function smerge-mode "smerge-mode" (&optional arg))
(defvar smerge-begin-re)

(defun my-vc--conflict-count ()
  "Return the number of conflict markers opening a conflict in this buffer."
  (require 'smerge-mode)
  (save-excursion
    (goto-char (point-min))
    (let ((n 0))
      (while (re-search-forward smerge-begin-re nil t)
        (setq n (1+ n)))
      n)))

(defun my-vc-mergiraf-solve ()
  "Re-resolve the conflicts of the current file with `mergiraf solve'.
Needs diff3-style markers (a base section), as `merge.conflictStyle
diff3' or `zdiff3' writes them.  Refuses when `mergiraf' is not on
`exec-path', the buffer has no file, is modified, or has no conflict.
Reverts the buffer, reports the conflicts left, and keeps `smerge-mode'
on while any remain."
  (interactive)
  (cond
   ((not (executable-find "mergiraf"))
    (user-error "mergiraf is not on `exec-path'"))
   ((not buffer-file-name)
    (user-error "Buffer is not visiting a file"))
   ((buffer-modified-p)
    (user-error "Save the buffer first, mergiraf rewrites the file"))
   ((zerop (my-vc--conflict-count))
    (user-error "No conflict markers in this buffer"))
   (t
    (let ((out (generate-new-buffer " *mergiraf*"))
          (file buffer-file-name))
      (unwind-protect
          (let ((status (call-process "mergiraf" nil out nil "solve"
                                      "--keep-backup=false" file)))
            (revert-buffer :ignore-auto :noconfirm)
            (let ((left (my-vc--conflict-count)))
              (if (zerop left)
                  (smerge-mode -1)
                (smerge-mode 1))
              (message "mergiraf: %s (exit %s)"
                       (if (zerop left)
                           "all conflicts solved"
                         (format "%d conflict%s remain" left
                                 (if (= left 1) "" "s")))
                       status)))
        (kill-buffer out))))))

;;; @doc Built-in conflict-marker editing; it turns on for files with
;;; markers and binds `C-c ^' (`smerge-command-prefix'). `C-c ^ S' runs
;;; `my-vc-mergiraf-solve', which re-resolves the file with mergiraf's
;;; syntax-aware merge and leaves smerge-mode on for what remains. The
;;; mergiraf binary rides the wrapper PATH; the markers must be diff3
;;; style. Enable the git merge driver per repository with
;;; `*.json merge=mergiraf' in `.gitattributes' and the driver
;;; `mergiraf merge --git %O %A %B -s %S -x %X -y %Y -p %P' in
;;; `merge.mergiraf.driver'.
(use-package smerge-mode
  :ensure nil
  :defer t
  :config
  (keymap-set smerge-basic-map "S" #'my-vc-mergiraf-solve))

(defcustom my-magit-delta-enable nil
  "Non-nil renders magit diffs through the `delta' pager.
Takes effect when magit loads; `M-x magit-delta-mode' toggles it live.
It changes how every magit diff looks, so it is off by default."
  :type 'boolean
  :group 'my-vc)

;;; @doc Renders magit diffs through delta (`magit-delta-mode'). Off
;;; until `my-magit-delta-enable' is non-nil, because it changes every
;;; magit diff; `M-x magit-delta-mode' toggles it per session. The delta
;;; binary rides the wrapper PATH.
(use-package magit-delta
  :after magit
  :commands (magit-delta-mode)
  :config
  (when my-magit-delta-enable
    (magit-delta-mode 1)))

;;; @doc Built-in interactive diff. The `plain` window setup keeps the
;;; control panel out of a separate frame; diffs ignore whitespace.
(use-package ediff
  :ensure nil
  :defer t
  :custom
  (ediff-window-setup-function 'ediff-setup-windows-plain)
  (ediff-split-window-function 'split-window-horizontally)
  (ediff-diff-options "-w")
  (ediff-custom-diff-options "-u")
  (ediff-merge-revisions-with-ancestor t))

(provide 'init-vc)
;;; init-vc.el ends here
