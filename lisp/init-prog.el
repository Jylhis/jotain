;;; init-prog.el --- Programming-mode glue: treesit, eglot, flymake, eldoc -*- lexical-binding: t; -*-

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

;; The shared substrate every language module builds on.  Eglot lives
;; here because it is the glue between `prog-mode', `flymake', `eldoc' and
;; `xref'.  All LSP wiring (auto-start, server programs) and formatter
;; wiring stays in this file; language modules own mode registration and
;; language-specific settings.

;;; Code:

(defgroup my-prog nil
  "Programming-mode, tree-sitter and LSP settings."
  :group 'convenience)

;;;; prog-mode

;;; @doc Built-in `prog-mode` parent. Turns on the fill-column
;;; indicator; hl-line and show-paren live in init-ui, as they apply
;;; beyond code.
(use-package prog-mode
  :ensure nil
  :hook
  (prog-mode . display-fill-column-indicator-mode)
  :config
  ;; No warning face past the column.
  (setopt display-fill-column-indicator-warning nil))

(defun my-prog-enable-code-features ()
  "Run `prog-mode-hook' in a `text-mode' code buffer and turn off the prose modes."
  (unless (derived-mode-p 'prog-mode) (run-hooks 'prog-mode-hook))
  (dolist (mode '(mixed-pitch-mode visual-line-mode visual-wrap-prefix-mode jinx-mode))
    (when (and (boundp mode) (symbol-value mode)) (funcall mode -1))))

;;; @doc Markup buffers are code. `sgml-mode` (the parent of the HTML
;;; modes and of `astro-ts-mode`) and `nxml-mode` derive from
;;; `text-mode`, so they would miss line numbers, flymake and the rest
;;; of `prog-mode-hook`, and get mixed-pitch fonts and visual-line
;;; wrapping instead. `my-prog-enable-code-features` swaps the two sets;
;;; YAML uses it too (init-lang-data).
(use-package sgml-mode
  :ensure nil
  :hook (sgml-mode . my-prog-enable-code-features))

(use-package nxml-mode
  :ensure nil
  :hook (nxml-mode . my-prog-enable-code-features))

;;;; Tree-sitter

;;; @doc Built-in tree-sitter. Font-lock level 4 enables every
;;; available syntactic decoration.
(use-package treesit
  :ensure nil
  :custom
  (treesit-font-lock-level 4))

;;; @doc Defer fontification of newly exposed text by 50 ms so heavy
;;; level-4 treesit font-lock never blocks keystrokes or scrolling.
;;; Pairs with `redisplay-skip-fontification-on-input' (init-core).
(use-package jit-lock
  :ensure nil
  :custom
  (jit-lock-defer-time 0.05))

;;; @doc Route classic major modes to their tree-sitter variants.
;;; Emacs 31 keeps the remaps in `treesit-major-mode-remap-alist' and
;;; applies the ones named in `treesit-enabled-modes'; there is no grammar
;;; check because the distribution ships every grammar. The classic modes'
;;; `auto-mode-alist' entries stay the source of truth. Three classic modes
;;; Emacs does not remap itself are added.
(setopt treesit-enabled-modes
        '(bash-ts-mode cmake-ts-mode dockerfile-ts-mode json-ts-mode
          lua-ts-mode toml-ts-mode yaml-ts-mode python-ts-mode rust-ts-mode
          css-ts-mode js-ts-mode typescript-ts-mode c-ts-mode c++-ts-mode
          go-ts-mode go-mod-ts-mode go-work-ts-mode))

;; A stray package autoload or stale quickstart entry still lands in the
;; tree-sitter mode.
(dolist (remap '((js-mode   . js-ts-mode)
                 (js2-mode  . js-ts-mode)
                 (json-mode . json-ts-mode)))
  (add-to-list 'major-mode-remap-alist remap))

;; Async native-comp workers skip site files, so they miss the
;; `treesit-extra-load-path' Nixpkgs' site-start.el sets.  Pass it on, or
;; compiling a `*-ts-mode' file logs a spurious "grammar unavailable"
;; warning.
(defvar treesit-extra-load-path)
(defvar native-comp-async-env-modifier-form)
(setq native-comp-async-env-modifier-form
      `(setq treesit-extra-load-path ',treesit-extra-load-path))

;;; @doc Code folding along treesit syntax nodes (functions, classes,
;;; blocks). Fringe indicators show fold state.
(use-package treesit-fold
  :hook (after-init . global-treesit-fold-indicators-mode)
  :custom (treesit-fold-indicators-priority -1))

;;; @doc Structural editing via treesit (move/clone/raise nodes,
;;; transpose siblings). Opt-in per buffer via M-x combobulate-mode or
;;; .dir-locals.el. Provided by Nix.
(use-package combobulate
  :ensure nil
  :defer t
  :commands combobulate-mode
  :bind (:map combobulate-key-map
              ("M-P" . combobulate-drag-up)
              ("M-N" . combobulate-drag-down)))

;;;; Eglot

;; LSP servers send multi-megabyte responses; a bigger read buffer means
;; far fewer read(2) calls.
(setopt read-process-output-max (* 4 1024 1024))

;;; @doc Security gate: the ESLint and Tailwind language servers can
;;; execute project-controlled JS config, so they are opt-in.
(defcustom my-prog-enable-risky-js-lsp nil
  "When non-nil, include ESLint and Tailwind LSP servers in TS/TSX `rass` sessions.
These servers may evaluate project JavaScript configuration files."
  :type 'boolean
  :group 'my-prog)

(defvar eglot-workspace-configuration) ; defined in eglot.el
(declare-function eglot--project "eglot" (server))

(defvar my-eglot--workspace-config nil
  "Workspace settings the `init-lang-*' files contribute, as a plist.")

(defconst my-eglot--loose-file-config
  '(:basedpyright (:analysis (:exclude ["**"])) :python (:analysis (:exclude ["**"])))
  "Settings for a server whose project is transient (a file outside any project).
Without them pyright enumerates the whole directory, such as ~/Developer/.")

(defun my-eglot-set-workspace-config (key settings)
  "Contribute SETTINGS under KEY to eglot's workspace configuration.
Eglot reads the global value of `eglot-workspace-configuration' (it
evaluates it in a temp buffer), so a buffer-local binding never reaches
the server.  Each language merges its own section into
`my-eglot--workspace-config', which `my-eglot--workspace-config-for'
serves; `copy-sequence' avoids mutating a shared value.  A project
`.dir-locals.el' entry still shadows the whole value.

Call it from the `init-lang-*' file that owns the settings."
  (setq my-eglot--workspace-config
        (plist-put (copy-sequence my-eglot--workspace-config) key settings)))

(defun my-eglot--transient-p (server)
  "Non-nil when SERVER's project is transient (a file outside any project)."
  (eq (car-safe (eglot--project server)) 'transient))

(defun my-eglot--workspace-config-for (server)
  "Workspace settings for SERVER, enumerating nothing for a transient project."
  (append (and (my-eglot--transient-p server) my-eglot--loose-file-config)
          my-eglot--workspace-config))

;; Eglot collects the directories to watch with `project-files', which for
;; a transient root such as ~/Developer/ walks the whole tree synchronously
;; and freezes Emacs.  So a transient project's watch request is accepted
;; and nothing is watched.
(defun my-eglot--skip-transient-watches (orig server method &rest args)
  "Around `eglot-register-capability' (ORIG SERVER METHOD ARGS): no transient watches."
  (if (and (eq method 'workspace/didChangeWatchedFiles) (my-eglot--transient-p server))
      (list t "OK")
    (apply orig server method args)))

;;; @doc Built-in LSP client. All LSP wiring lives here; mode regexes
;;; stay in the `init-lang-*` files. C-c r is the refactor prefix
;;; (rename/format/code-actions). Eglot auto-starts for any project file
;;; whose language server is on the buffer's devenv-applied PATH, so
;;; enabling `languages.X.enable` in a project's devenv lights up its LSP
;;; with no per-language config. A Python file outside any project starts
;;; it too, with a workspace that indexes nothing but the open files.
(use-package eglot
  :ensure nil
  :preface
  ;; eglot is not loaded at compile time.
  (declare-function eglot-ensure "eglot")
  (declare-function eglot--guess-contact "eglot")
  (declare-function eglot-alternatives "eglot")
  (defvar eglot--managed-mode)

  (defun my-prog--eglot-guess-program ()
    "Executable eglot would use for this buffer, or nil.
Uses `eglot--guess-contact', which evaluates function-valued
`eglot-server-programs' entries in the project's env.  Returns nil for
contacts that are not a program (TCP, class forms).  Assumes eglot is
loaded."
    (ignore-errors
      (let ((contact (nth 3 (eglot--guess-contact))))
        (cond ((stringp contact) contact)
              ((and (consp contact) (stringp (car contact))) (car contact))))))

  (declare-function devenv-env-loading-p "devenv")
  (defun my-prog--maybe-eglot-ensure ()
    "Auto-start eglot when the project's env provides a server for this buffer.
Runs from `prog-mode-hook' but defers to an idle timer: `envrc-mode' and
`devenv-env-mode' turn on later, from `after-change-major-mode-hook', and
connecting earlier would use the global environment instead of the project's.
Skips remote, non-file and already-managed buffers, Lisp buffers
(no server, and eglot must not load for every Elisp buffer) and JSON Lines
buffers (the JSON server rejects a second record).  Outside a project only
Python starts: its server gets a transient project whose workspace
`my-eglot--loose-file-config' leaves empty, while other servers would
index the file's whole directory."
    (when (and buffer-file-name
               (not (file-remote-p default-directory))
               (not (derived-mode-p 'emacs-lisp-mode 'lisp-data-mode 'jsonl-mode))
               (not (bound-and-true-p eglot--managed-mode))
               (or (project-current) (derived-mode-p 'python-base-mode)))
      (let ((buf (current-buffer)))
        (run-with-idle-timer
         0 nil
         (lambda ()
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (unless (bound-and-true-p eglot--managed-mode)
                 (require 'eglot)
                 (cond
                  ;; Env still loading, so `executable-find' cannot see
                  ;; devenv-only servers yet.  devenv's advice holds this
                  ;; `eglot-ensure' and replays it once the env lands.
                  ((and (fboundp 'devenv-env-loading-p)
                        (devenv-env-loading-p))
                   (eglot-ensure))
                  ((when-let* ((prog (my-prog--eglot-guess-program)))
                     (executable-find prog)) ; uses buffer-local exec-path
                   (eglot-ensure)))))))))))

  (defun my-prog--risky-js-extras ()
    "Optional ESLint/Tailwind `rass' companions, gated on the risky-JS opt-in.
Added only when `my-prog-enable-risky-js-lsp' is non-nil and the
servers are on PATH."
    (let (extras)
      (when my-prog-enable-risky-js-lsp
        (dolist (s '("eslint-lsp" "tailwindcss-language-server"))
          (when (executable-find s)
            (setq extras (append extras (list "--" s "--stdio"))))))
      extras))

  (defun my-prog--ts-server (&optional _interactive)
    "Resolve the TS/TSX server contact against the buffer's (project) PATH.
When `rass' and typescript-language-server are both on PATH, `rass'
wraps it (plus any risky-JS companions); else plain
typescript-language-server."
    (if (and (executable-find "rass")
             (executable-find "typescript-language-server"))
        (append '("rass" "--" "typescript-language-server" "--stdio")
                (my-prog--risky-js-extras))
      '("typescript-language-server" "--stdio")))

  (defun my-prog--python-server (&optional _interactive)
    "Resolve the Python server contact against the buffer's (project) PATH.
Prefers the `rass python' preset (basedpyright + ruff), then a lone
basedpyright/pyright, then pylsp."
    (cond ((and (executable-find "rass")
                (executable-find "basedpyright")
                (executable-find "ruff"))
           '("rass" "python"))
          ((executable-find "basedpyright") '("basedpyright-langserver" "--stdio"))
          ((executable-find "pyright-langserver") '("pyright-langserver" "--stdio"))
          (t '("pylsp"))))

  (defun my-prog--kotlin-server (&optional _interactive)
    "Resolve the Kotlin server contact against the buffer's (project) PATH.
Prefers JetBrains `kotlin-lsp', then the community
kotlin-language-server."
    (if (executable-find "kotlin-lsp")
        '("kotlin-lsp" "--stdio")
      '("kotlin-language-server")))

  (defun my-prog--likec4-server (&optional _interactive)
    "Resolve the LikeC4 server contact against the buffer's PATH.
Prefers the standalone `likec4-lsp' (on the distribution wrapper PATH),
falling back to the `likec4' CLI's `lsp' subcommand."
    (if (executable-find "likec4-lsp")
        '("likec4-lsp" "--stdio")
      '("likec4" "lsp" "--stdio")))

  (defun my-prog--astro-tsdk ()
    "TypeScript lib dir with the JS API for astro-ls, or nil.
Prefers the project's node_modules, then the package of the `tsc' on
PATH: an npm symlink (bin/tsc -> ../lib) or a Nix wrapper (bin/tsc
beside lib/node_modules/typescript).  TypeScript 7 ships no
lib/typescript.js, so each candidate is checked."
    (let ((tsc (executable-find "tsc")))
      (seq-find
       (lambda (dir) (file-exists-p (expand-file-name "typescript.js" dir)))
       (delq nil
             (list (when-let* ((pr (project-current)))
                     (expand-file-name "node_modules/typescript/lib"
                                       (project-root pr)))
                   (when tsc
                     (expand-file-name "../lib" (file-name-directory
                                                 (file-truename tsc))))
                   (when tsc
                     (expand-file-name "../lib/node_modules/typescript/lib"
                                       (file-name-directory tsc))))))))

  (defun my-prog--astro-server (&optional _interactive)
    "Resolve the astro-ls contact, passing a usable TypeScript SDK.
astro-ls needs `typescript.tsdk'; see `my-prog--astro-tsdk'."
    `("astro-ls" "--stdio"
      ,@(when-let* ((tsdk (my-prog--astro-tsdk)))
          `(:initializationOptions (:typescript (:tsdk ,tsdk))))))

  (defun my-prog--mdx-server (&optional _interactive)
    "Resolve the mdx-language-server contact with `my-prog--astro-tsdk' as its SDK."
    `("mdx-language-server" "--stdio"
      ,@(when-let* ((tsdk (my-prog--astro-tsdk)))
          `(:initializationOptions (:typescript (:enabled t :tsdk ,tsdk))))))

  (defun my-prog--robot-server (&optional _interactive)
    "Resolve the Robot Framework server contact against the buffer's PATH.
Prefers `robotcode language-server', falling back to `robotframework_ls'.
Both speak stdio by default."
    (if (executable-find "robotcode")
        '("robotcode" "language-server")
      '("robotframework_ls")))
  :init
  ;; One devenv-aware auto-start for every language, instead of per-mode
  ;; `eglot-ensure' hooks, which would connect before the devenv env exists.
  (add-hook 'prog-mode-hook #'my-prog--maybe-eglot-ensure)
  ;; `mdx-ts-mode' derives from `text-mode', not `prog-mode'.
  (add-hook 'mdx-ts-mode-hook #'my-prog--maybe-eglot-ensure)
  :custom
  (eglot-autoshutdown t)
  (eglot-extend-to-xref t)
  (eglot-confirm-server-edits nil)
  (eglot-events-buffer-config '(:size 0 :format short))
  (eglot-report-progress nil)
  :bind
  (:map eglot-mode-map
        ("C-c r r" . eglot-rename)
        ("C-c r f" . eglot-format)
        ("C-c r a" . eglot-code-actions)
        ("C-c r o" . eglot-code-action-organize-imports)
        ("C-c r q" . eglot-code-action-quickfix)
        ("C-h ."   . eldoc-doc-buffer))
  :config
  ;; A `defvar-local', not a defcustom: `:custom' would only record a
  ;; theme value that nothing applies, and every server would get no
  ;; settings.
  (setq-default eglot-workspace-configuration #'my-eglot--workspace-config-for)
  (advice-add 'eglot-register-capability :around
              #'my-eglot--skip-transient-watches)
  ;; The backend only reads the server's diagnostics, so it is safe in
  ;; untrusted buffers, where Emacs 31 flymake disables backends.
  (function-put 'eglot-flymake-backend 'flymake-always-safe t)
  ;; Show all eldoc sources together rather than Eglot's default strategy.
  (defun my-prog--eldoc-compose-eagerly ()
    "Compose eldoc sources eagerly in Eglot-managed buffers."
    (setq-local eldoc-documentation-strategy
                #'eldoc-documentation-compose-eagerly))
  (add-hook 'eglot-managed-mode-hook #'my-prog--eldoc-compose-eagerly)

  ;; Render hover/signature docs with the tree-sitter markdown viewer.
  ;; markdown-ts-mode.el has no autoloads, so require it.
  (require 'markdown-ts-mode)
  (setopt eglot-documentation-renderer 'markdown-ts-view-mode)

  ;; Hide the inline "code action available" indicators.
  (setopt eglot-code-action-indications nil)

  (defun my-prog--maybe-enable-inlay-hints ()
    "Enable inlay hints in the major modes that opt in to them."
    (when (apply #'derived-mode-p
                 '(go-ts-mode
                   rust-mode rust-ts-mode
                   typescript-mode typescript-ts-mode
                   python-mode python-ts-mode
                   neocaml-mode neocaml-interface-mode
                   zig-ts-mode
                   kotlin-ts-mode
                   c-mode c++-mode c-ts-mode c++-ts-mode cuda-ts-mode
                   nix-ts-mode
                   haskell-ts-mode))
      (eglot-inlay-hints-mode 1)))
  (add-hook 'eglot-managed-mode-hook #'my-prog--maybe-enable-inlay-hints)

  ;; QML (init-lang-qml).  `-E' makes qmlls honour QML_IMPORT_PATH from
  ;; the project env.  qmlls is appended to the wrapper PATH
  ;; (nix/runtime-deps.nix), so a project-provided qmlls wins.
  (add-to-list 'eglot-server-programs
               '((qml-ts-mode) . ("qmlls" "-E")))

  ;; HTML (init-lang-web).  `mhtml-ts-mode' does not derive from the
  ;; classic modes eglot's default HTML entry is keyed on, so mirror that
  ;; entry for the tree-sitter modes.
  (add-to-list 'eglot-server-programs
               (cons '(mhtml-ts-mode html-ts-mode)
                     (eglot-alternatives
                      '(("vscode-html-language-server" "--stdio")
                        ("html-languageserver" "--stdio")))))

  ;; `cuda-ts-mode' derives from `c-ts-base-mode', which eglot's clangd
  ;; entry does not match.  clangd treats `.cu' as CUDA by extension;
  ;; `.cuh' and a full index need a project `compile_commands.json' (and,
  ;; on Nix, `--cuda-path').
  (add-to-list 'eglot-server-programs '((cuda-ts-mode) . ("clangd")))

  ;; OCaml via neocaml (init-lang-systems).  neocaml also registers this
  ;; itself; kept here so all LSP wiring is in one place.
  (add-to-list 'eglot-server-programs
               '((neocaml-mode neocaml-interface-mode) . ("ocamllsp")))

  ;; Function-valued contacts resolve at connect time against the buffer's
  ;; project env, not once at startup.  `rass' (rassumfrassum) multiplexes
  ;; several servers behind one stdio connection; each resolver falls back
  ;; to a single server when it or a companion is absent.
  (add-to-list 'eglot-server-programs
               (cons '(tsx-ts-mode typescript-ts-mode typescript-mode)
                     #'my-prog--ts-server))
  (add-to-list 'eglot-server-programs
               (cons '(python-mode python-ts-mode)
                     #'my-prog--python-server))
  ;; Kotlin (init-lang-kotlin).
  (add-to-list 'eglot-server-programs
               (cons '(kotlin-ts-mode) #'my-prog--kotlin-server))
  ;; LikeC4 architecture models (init-lang-devops).
  (add-to-list 'eglot-server-programs
               (cons '(my-likec4-mode) #'my-prog--likec4-server))
  ;; Robot Framework (init-lang-devops).
  (add-to-list 'eglot-server-programs
               (cons '(robot-mode) #'my-prog--robot-server))
  ;; Astro (init-lang-web).
  (add-to-list 'eglot-server-programs
               (cons '(astro-ts-mode) #'my-prog--astro-server))
  ;; MDX (init-writing).  `mdx-ts-mode' also has `markdown-mode' as a
  ;; parent, so this entry must stay ahead of eglot's Markdown one:
  ;; `add-to-list' prepends, which keeps it first.
  (add-to-list 'eglot-server-programs
               (cons '((mdx-ts-mode :language-id "mdx")) #'my-prog--mdx-server)))

;;; @doc Wrap local stdio language servers in emacs-lsp-booster, which
;;; converts server JSON into Elisp bytecode and buffers I/O so a busy
;;; server cannot block the UI. Function-valued contacts (the `rass`
;;; resolvers) are boosted too. The binary rides the distribution wrapper
;;; PATH (nix/runtime-deps.nix) because the mode resolves it once at
;;; enable time. Remote (TRAMP) contacts are left unboosted, since the
;;; booster would have to exist on the remote host. Provided by Nix (not
;;; on MELPA); `:if' skips the block when the library is absent.
(use-package eglot-booster
  :ensure nil
  :if (locate-library "eglot-booster")
  :after eglot
  :custom (eglot-booster-no-remote-boost t)
  :config (eglot-booster-mode))

;;; @doc Workspace symbol search through consult: C-M-. lists symbols
;;; across the LSP workspace.
(use-package consult-eglot
  ;; Only needs `eglot-mode-map'; `consult-eglot-symbols' is autoloaded.
  :after eglot
  :bind (:map eglot-mode-map
              ("C-M-." . consult-eglot-symbols)))

;;; @doc Embark actions on consult-eglot workspace symbols.
(use-package consult-eglot-embark
  :after (consult-eglot embark)
  :demand t)

;;;; Debugging — dape (Debug Adapter Protocol)

(defun my-prog--kotlin-main-class ()
  "Guess the JVM main class of the current Kotlin file.
A top-level `main' in `Foo.kt' of package `a.b' compiles to `a.b.FooKt'."
  (let ((class (concat (file-name-base (or buffer-file-name "Main")) "Kt")))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (if (re-search-forward "^package[ \t]+\\([[:alnum:]_.]+\\)" nil t)
            (concat (match-string-no-properties 1) "." class)
          class)))))

;;; @doc Debug Adapter Protocol client, the debugging counterpart to
;;; eglot. Ships adapter configs for dlv (Go), debugpy (Python),
;;; codelldb (Rust/C/C++) and more; this config adds cargo (lldb-dap)
;;; and Kotlin (kotlin-debug-adapter). Adapter binaries come from the
;;; project/host PATH. `C-x C-a` is the prefix (the gud convention);
;;; stepping commands repeat, so `C-x C-a n n n` keeps stepping.
(use-package dape
  :bind-keymap ("C-x C-a" . dape-global-map)
  :custom
  (dape-buffer-window-arrangement 'right)
  (dape-default-breakpoints-file (my-var-file "dape-breakpoints"))
  :config
  ;; In :config, so a session that never loads dape never touches the file.
  (dape-breakpoint-load)
  (add-hook 'kill-emacs-hook #'dape-breakpoint-save)

  ;; Cargo launch config: dape's `lldb-dap' default (`:program "a.out"')
  ;; does not fit a cargo layout.  The `:program' prompt checks
  ;; `enable-recursive-minibuffers' because `dape--minibuffer-hint'
  ;; evaluates properties with it nil, where `read-file-name' would error.
  ;; The lambda is comma-unquoted so it compiles to a closure.
  (add-to-list 'dape-configs
               `(cargo-lldb
                 modes (rust-ts-mode rust-mode)
                 ensure dape-ensure-command
                 command "lldb-dap"
                 command-cwd dape-command-cwd
                 compile "cargo build"
                 :type "lldb-dap"
                 :request "launch"
                 :cwd "."
                 :program ,(lambda ()
                             (if enable-recursive-minibuffers
                                 (read-file-name "Binary: " (dape-cwd) nil t
                                                 "target/debug/")
                               "target/debug/"))))

  ;; Kotlin/JVM launch config for fwcd's kotlin-debug-adapter, which dape
  ;; does not ship.  The adapter reads the compiled classes of the Gradle
  ;; build, so `compile' builds them first.
  (add-to-list 'dape-configs
               `(kotlin-debug-adapter
                 modes (kotlin-ts-mode)
                 ensure dape-ensure-command
                 command "kotlin-debug-adapter"
                 command-cwd dape-command-cwd
                 compile "./gradlew --console=plain classes"
                 :type "kotlin"
                 :request "launch"
                 :projectRoot dape-cwd
                 :mainClass ,(lambda ()
                               (let ((guess (my-prog--kotlin-main-class)))
                                 (if enable-recursive-minibuffers
                                     (read-string "Main class: " guess)
                                   guess))))))

;;;; SonarLint

(defun my-sonarlint ()
  "Start SonarLint analysis in the current project.
Launches sonarlint-ls as a secondary eglot connection alongside any
existing language server, adding code-quality and security diagnostics."
  (interactive)
  (require 'eglot)
  (let ((eglot-server-programs
         (cons `(,major-mode . ("sonarlint-ls" "-stdio"))
               eglot-server-programs)))
    (call-interactively #'eglot)))

;;;; Flymake / eldoc

;;; @doc Built-in diagnostics, on in every programming buffer. Indicator
;;; chars (! ? ·) and end-of-line messages keep them visible
;;; without a side window; `short' shows only the most severe diagnostic
;;; per line. M-n / M-p navigate.
(use-package flymake
  :ensure nil
  :hook (prog-mode . flymake-mode)
  :custom
  (flymake-suppress-zero-counters t)
  ;; `short' needs Flymake 1.3.6+.
  (flymake-show-diagnostics-at-end-of-line 'short)
  (flymake-margin-indicators-string
   '((error   "!" compilation-error)
     (warning "?" compilation-warning)
     (note    "·" compilation-info)))
  :bind
  (:map flymake-mode-map
        ("M-n"     . flymake-goto-next-error)
        ("M-p"     . flymake-goto-prev-error)
        ("C-c ! l" . flymake-show-buffer-diagnostics)
        ("C-c ! p" . flymake-show-project-diagnostics))
  :config
  ;; shellcheck only reads stdin, so it is safe in untrusted buffers.
  (function-put 'sh-shellcheck-flymake 'flymake-always-safe t)
  (defun my-prog--disable-flymake-byte-compile ()
    "Disable `elisp-flymake-byte-compile' in non-file buffers like *scratch*."
    (when (and (derived-mode-p 'emacs-lisp-mode)
               (not buffer-file-name))
      (remove-hook 'flymake-diagnostic-functions #'elisp-flymake-byte-compile t)))
  (add-hook 'flymake-mode-hook #'my-prog--disable-flymake-byte-compile))

;;; @doc Built-in echo-area documentation: single-line display and a
;;; short idle delay.
(use-package eldoc
  :ensure nil
  :custom
  (eldoc-echo-area-use-multiline-p nil)
  (eldoc-print-after-edit t)
  (eldoc-idle-delay 0.2)
  (eldoc-echo-area-display-truncation-message nil)
  ;; Use the doc buffer instead of the echo area when it is visible.
  (eldoc-echo-area-prefer-doc-buffer t)
  :config
  ;; Also show `help-at-pt' text (flymake diagnostics, button help)
  ;; through eldoc.
  (setopt eldoc-help-at-pt t))

;;;; xref

;;; @doc Built-in cross-reference engine. Searches with ripgrep (on the
;;; wrapper PATH) instead of grep.
(use-package xref
  :ensure nil
  :custom
  (xref-search-program 'ripgrep))

;;;; tagref

;;; @doc Cross-reference checker for `[tag:x]'/`[ref:x]' directives. Adds
;;; completion, xref navigation (M-. jumps from a ref to its tag, M-? finds
;;; references), and `M-x tagref-check' (clickable compilation buffer).
;;; Needs the `tagref' CLI on PATH (dev shell / Home Manager wrapper).
;;; Provided by Nix (not on MELPA).
(use-package tagref
  :ensure nil
  :commands (tagref-mode)
  :hook (prog-mode . my-tagref--maybe-enable)
  :init
  (defun my-tagref--maybe-enable ()
    "Enable `tagref-mode' only inside a project, when tagref is installed.
Outside a project `tagref-mode' signals a `user-error', which in the
daemon's *scratch* buffer aborts startup before `server-start'.  The
library is Nix-only; without it the `:commands' stub would error in
every prog-mode buffer."
    (when (and (project-current)
               (require 'tagref nil t))
      (tagref-mode 1))))

;;;; Compile

;;; @doc Built-in compile / recompile. Skips the save prompt and kills
;;; a running compilation without asking.
(use-package compile
  :ensure nil
  :custom
  (compilation-ask-about-save nil)
  (compilation-always-kill t))

;;;; Per-project environment + format-on-save + grep refactor

;; The per-project environment comes from direnv (envrc, below) where a `.envrc'
;; exists, and from devenv (init-devenv.el) for the remaining devenv.nix
;; projects.  Both apply it buffer-locally.

;;; @doc Buffer-local direnv environments through `.envrc': every project of
;;; this tree has one, so LSP servers, formatters and the treefmt wrapper
;;; reach Emacs from the project's dev shell. The `direnv` binary must be on
;;; PATH. Buffers under a `.envrc` are skipped by devenv.el, so the two
;;; loaders never both apply.
(use-package envrc
  :init
  ;; Depth 90 enables it last in `after-init-hook'.  The globalized mode
  ;; pushes its `after-change-major-mode-hook' entry in front of the
  ;; others, so the environment is set before the other global modes act.
  (add-hook 'after-init-hook #'envrc-global-mode 90))

(defun my-prog--apheleia-formatter-safe-p (value)
  "Return non-nil when VALUE is a symbol or a proper list of symbols."
  (or (symbolp value)
      (and (proper-list-p value) (seq-every-p #'symbolp value))))

(defun my-prog--apheleia-skip-auto-save-p ()
  "Return non-nil during super-save's automatic saves.
A formatter such as ruff empties the indentation-only line point is on."
  (bound-and-true-p super-save-in-progress))

;;; @doc Async format-on-save through external formatters (ruff, nixfmt,
;;; rustfmt, prettier, …), all mapped in one place. Only explicit saves
;;; format: super-save's automatic saves are skipped, so the line being
;;; typed keeps its indentation and point. `apheleia-mode` and
;;; `apheleia-formatter` are safe as file-local or dir-local variables, so
;;; `.dir-locals.el` can opt a project out or pick a formatter (this repo
;;; selects `treefmt`). A formatter value is safe when it is a symbol or a
;;; list of symbols.
(use-package apheleia
  :hook (after-init . apheleia-global-mode)
  :config
  (add-hook 'apheleia-skip-functions #'my-prog--apheleia-skip-auto-save-p)
  (add-to-list 'apheleia-formatters
               '(meson-format . ("meson" "format"
                                  "--source-file-path" filepath
                                  "-")))
  (add-to-list 'apheleia-mode-alist '(meson-mode . meson-format))
  ;; goimports instead of apheleia's default gofmt for Go.
  (add-to-list 'apheleia-mode-alist '(go-ts-mode . goimports))
  ;; `-path' lets buildifier infer the Starlark dialect.  The `bazel-mode'
  ;; parent covers every Starlark-family mode but not the conf-derived
  ;; bazelrc/bazelignore modes.
  (add-to-list 'apheleia-formatters
               '(buildifier . ("buildifier" "-path" (or filepath "BUILD"))))
  (add-to-list 'apheleia-mode-alist '(bazel-mode . buildifier))
  ;; Newer nixfmt deprecates bare stdin invocation; pass "-" explicitly.
  (add-to-list 'apheleia-formatters '(nixfmt . ("nixfmt" "-")))
  ;; qmlformat edits in place (`-i'), so give it apheleia's `inplace'
  ;; temp copy.
  (add-to-list 'apheleia-formatters '(qmlformat . ("qmlformat" "-i" inplace)))
  (add-to-list 'apheleia-mode-alist '(qml-ts-mode . qmlformat))
  ;; ktfmt instead of apheleia's default ktlint for Kotlin.  The
  ;; kotlinlang style indents by 4, as `kotlin-ts-mode' does; ktfmt's
  ;; default style indents by 2.
  (add-to-list 'apheleia-formatters
               '(ktfmt . ("ktfmt" "--kotlinlang-style" "-")))
  (add-to-list 'apheleia-mode-alist '(kotlin-ts-mode . ktfmt))
  ;; robotidy also edits in place.
  (add-to-list 'apheleia-formatters '(robotidy . ("robotidy" inplace)))
  (add-to-list 'apheleia-mode-alist '(robot-mode . robotidy))
  ;; MDX: the stock `prettier-markdown' parser would mangle JSX.
  (add-to-list 'apheleia-formatters
               '(prettier-mdx . ("apheleia-npx" "prettier" "--stdin-filepath" filepath
                                 "--parser=mdx"
                                 (apheleia-formatters-js-indent "--use-tabs" "--tab-width"))))
  (add-to-list 'apheleia-mode-alist '(mdx-ts-mode . prettier-mdx))
  ;; ruff instead of apheleia's default black outside the tree.
  (add-to-list 'apheleia-mode-alist '(python-mode . ruff))
  (add-to-list 'apheleia-mode-alist '(python-ts-mode . ruff))
  ;; A project's `.dir-locals.el' may select apheleia's stock `treefmt' formatter:
  ;; the wrapper from the project shell echoes an excluded path unchanged.
  (put 'apheleia-mode 'safe-local-variable #'booleanp)
  (put 'apheleia-formatter 'safe-local-variable #'my-prog--apheleia-formatter-safe-p))

;;; @doc Edit grep result buffers in place and write the changes back to
;;; every matched file: consult-ripgrep, C-c C-o (embark-export),
;;; C-x C-q, edit, C-c C-c.
(use-package wgrep
  :defer t
  :custom
  (wgrep-auto-save-buffer t)
  (wgrep-change-readonly-file t))

;;; @doc Detect indentation width and tabs/spaces from file contents.
(use-package dtrt-indent
  ;; 0 silences the per-file "adjusted" message; detection is unaffected.
  :custom (dtrt-indent-verbosity 0)
  :hook (prog-mode . dtrt-indent-mode))

(provide 'init-prog)
;;; init-prog.el ends here
